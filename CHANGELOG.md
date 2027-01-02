# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/), and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Changed

- **The handler option `newlines_in_values` is gone.** A quoted value may
  always hold a line break, in memory and streamed. A specification that still
  has the key is refused with a message to delete the line: the DTA readers
  report it as a lint finding (`dta_lint_error`), `dta_dataset_from_list()`
  and `DTAFileFactory()` refuse it with `dta_file_unknown_key`.
  `DTAFileCSV()`, `DTAFileTSV()`, `DTAFileDelim()` and `DTAFileTabular()` no
  longer have the argument, so a script that passes it stops with an error. The
  checkbox in the app's file dialog is gone with it.
- **`check()` refuses a text file that DTAtools did not open**
  (`dta_dataset_not_counted`): an `arrow::open_dataset()` of your own, or a
  query over a loaded file or a union of loaded files. Its rows cannot be
  counted, so a short read cannot be told from a complete one. Load the file
  with `load_file()`, or convert it with `cache_as_parquet()`.
- **Malformed quoting is refused** (`dta_quote_malformed`): a quote that is
  never closed, or text after a closing quote, which used to be read by
  dropping the quote characters.
- **`validate_table()` refuses a lazy table** (`dta_lazy_table_refused`).
- Opening a delimited file now reads it once from start to end (a matrix file
  twice), to count its rows and check its quoting, before Arrow parses it. A streamed check takes
  that much longer, `fail_fast = TRUE` included. Loading into memory takes
  about 1.5 times as long (measured on 200 MB: 7.7 s became 11.6 s for UTF-8,
  23 s became 35 s for latin1).
  `validate_file_stream(on_missing_column = "stop")` reads the whole file once
  before it answers, where it read the header only. A file in another encoding
  than UTF-8 is converted to UTF-8 in `tempdir()` on both routes. A converted
  copy is reused only for a file with the same checksum.
  `options(DTAtools.container_max_bytes = )` limits that copy, so it now
  applies to such a file read into memory too.
- A line longer than 64 MiB, and than twice the read block, is refused
  (`dta_header_too_large`, `dta_line_too_long`) before it fills the memory.

- DTAtools requires arrow 14.0.0 or later and stringr 1.5.0 or later. No
  minimum version was declared before.
- `write_dta()`, `write_dataset_metadata()` and `export_with_template()` refuse
  a path whose extension names another output format than the one to be written
  (`write_dta(dta, "a.docx", format = "md")` wrote Markdown into `a.docx`), with
  a condition of class `dta_export_extension_mismatch`. A Word document needs
  the extension `.docx`: a path without one (`v1`, or `v1.2` with
  `format = "docx"`) is refused with the same class, where it stopped with an
  error of the officer package.
- A column, rule or row-label id with a control character, or with bytes that
  are not valid text, is refused. This is a new refusal: a column id with a
  control character matched a header that held the same one, so a delivery with
  such a header can no longer be specified. The character cannot be seen in the
  agreement, and a Word document drops those below U+0020 and so named another
  column than the one checked. An id that is not valid text could match no
  header, and hid a tab from the whitespace check.
- `as_json_schema()` of a collection states `type: object` for a row and
  `additionalProperties: false`, so a tool that applies the schema reports an
  undeclared column, as `check()` does for a tabular dataset. A collection
  without columns still allows any. For the `specs` of a matrix dataset, which
  declare its row labels and not its data columns, pass the new argument
  `additional_columns = TRUE`.
- `run_qualification()` stops on a deviation register with a status other than
  `open`, `pending` or `closed` (`Open` was read as not open and needed no
  test), with a closing date that disagrees with the status or is no date, with
  an entry without an id or with one that is blank, missing (`.na`), a list or
  a number, or with an unknown key, in an entry or at the top
  level (`Limitations:` was read as no limitations at all). Meta check M7 fails on an open deviation that is bound more than once.
  The `resolution` of a closed deviation is part of the evidence files.
- **`kind_unknown`, `id_missing` and `version_missing` are errors in
  `validate_template()` for a file whose name carries a template suffix.** They
  were warnings, though the app does not offer such a file (it only names it
  among the files it skipped), so a library with one passed
  `validate_template(strict = TRUE)` and `lint_template_repo()` at its
  default. They stay warnings for a single file
  named on its own that has no template suffix. A library that lints clean
  today may fail on these after the update; the message names the file.
- `validate_template()` reports a party profile contact that the reader drops
  (a bare string where a contact mapping belongs) as the new warning
  `party_contact_dropped`; it used to suppress the reader's own warning, so
  the profile was accepted and the contact was missing from the documents. In
  that check any other warning of the reader (an incomplete last line, say) is
  still muffled and is not a finding. The
  validator reports it once, against the profile, and does not signal the
  reader's warning itself either, though every dry build of a template that
  uses the profile reads it again; `write_template_guide()` does not signal it
  either.
- `export_with_template()` warns that it fell back to the standard layout also
  with `quiet = TRUE`, with the class `dta_template_fallback`. `quiet` still
  silences the progress message only; a document in another layout than the
  template's is never delivered in silence.
- `columns_specs_from_word()` reads the Nullable cell from two fixed lists:
  `yes`, `y` and `true` mean nullable, `no`, `n` and `false` not nullable, in
  any letter case, alone or with a remark in brackets or after `,`, `;`, `:`,
  a full stop or a dash (`Yes (see note)`, `Yes, if consented`, `No. Not
  applicable`, `Yes!`). A remark is words and plain punctuation and names no `Yes`, `No`, `Y`, `N`, `True` or `False`; one with
  a slash, a blank line, a box, an ellipsis or a question mark, or that says
  the answer is still open, is refused. So a template whose Nullable cell was
  never filled in no longer makes every column nullable. Any other text aborts
  with class `dta_word_import_error` and names the column and the cell:
  `Y / N`, `Yes or No`, `N/A`, `1`, `N.A.`, `y-axis`, `No-go`, `Nothing`, and
  also `Yes mandatory` and `Yes (if DTHFL = N)`. A check box inserted from a
  symbol font is no longer dropped from a Word Nullable cell. Before, anything but yes read as not nullable
  without a word.
- CI: the two `test-coverage` jobs stop with an error when `COVERAGE_FLOOR` is
  empty, not a number or outside 0 to 100, where they used to pass without a
  gate. `R-CMD-check`, `r-style` and `test-coverage` run with `contents: read`
  (and `pull-requests: read` where the tier job lists the pull request's files)
  instead of `read-all`; the release workflow declares `contents: write`, which
  only takes effect from the release after the next merge to `master`.
- `.github/scripts/sync_qualification_manifest.R` stops on a file it cannot
  hash instead of writing `NA` as its checksum, and on a file under `inst/` that
  R CMD build leaves out of the package (a `.gitignore`, a backup, a path
  `.Rbuildignore` matches), naming it; the other hidden files are pinned. It
  needs R 4.5 or later instead of writing an md5 manifest on an older R, and
  `bump_version.R` checks the R version before it rewrites anything.
- Benchmarks: `bench_validation.R` checks the typed table, as the app does,
  instead of the reader's text table; `bench_rules.R` puts unconvertible text
  in about 1% of the `AGE` rows instead of about five rows, and builds its
  fixture in seconds instead of minutes at 200,000 rows; `bench_block_size.R`
  names the first block size at which `batch_rows` binds, not the next.
  `baseline.csv` and `rules.csv` are measured again.

### Fixed

- The dialog that creates a document from a template hands a chosen or preset
  value to the document in the type the template declares. Before, every choice
  arrived as text: a whole number was refused for a field that holds a number,
  and a `yes`/`no` choice was written as `TRUE`/`FALSE`. For an option that
  writes a dataset's files, `validate_template()` now builds the listed answers
  in the same types.
- A creation template that writes a number or `yes`/`no` into the metadata or a
  dataset's files now writes its text wherever the field holds text (`default: 1`
  on `title`, a phone number, `files.filename`) instead of failing with a type
  error or keeping a number. Only `metadata.date`, `test_upload`,
  `blinded_transfer`, a contact's `signature`, `reviewer` and `backup`, and a
  file entry's `pattern`, file counts and `has_header` keep their type.
- `validate_template()` reports unquoted values from `base.metadata`, a
  `default:` or an `effects:` value that YAML can have changed (`1.10` reads as
  1.1, `0123` as 83, `No` as `FALSE`): any number or `yes`/`no` for the version
  of the document and of its `version_history` (`version_unquoted`) and for the
  study identity (`study_unquoted`), and a `yes`/`no` or a decimal for any other
  text field or file entry (`text_unquoted`). A listed choice is not reported,
  nor is the default of a `type: boolean` option outside the version and the
  study identity. A whole number in another text field is taken as its text, so
  quote one such as `0123`. An unquoted `yes`/`no` that is not reported is
  written as `TRUE`/`FALSE`.
- The finding table of a scaffolded template library's README and the linting
  reference of the authoring skill list `file_container_invalid`, which they
  left out.
- An option of a creation template whose `default:` lists several values for a
  metadata field that holds one is refused. Before, all but the first were
  dropped.
- An `effects:` key written as a number (`100000.0:`, `1.0e+5:`) is matched
  by a value the dialog shows in plain digits.
- `as_json_schema()` warns (class `dta_schema_data_columns_refused`) when it
  renders the row labels of a matrix without `additional_columns = TRUE`: that
  schema refuses the data columns.
- `.github/scripts/bump_version.R` refuses a version with a leading zero and one
  lower than the current version.
- The application no longer shows a verdict that does not belong to the data and
  the specification on screen:
  - A change to a column's name or type, to how a file entry reads its file, or
    to a matrix's cell type (in an editor or by applying Raw YAML) reads the
    loaded file again. Before, the values converted under the old specification
    were checked against the new one. A table that cannot be read again is
    unloaded, with a message. A matrix whose row labels are renamed or moved
    asks for its file again, as before.
  - A file that arrives in a `type: file` dataset drops its earlier result.
    The reports went on naming the file as not delivered.
  - Saving the column form without a change keeps the result; the data is not
    checked again.
  - Applying Raw YAML that changes how a file entry reads its file, or the
    number of files or the container it asks for, keeps the loaded files. They
    were unloaded without a word. A file also stays when its own entry is
    removed and another entry has the same `filename` and `pattern`, and is then
    read as that entry says. A change to an entry's `filename` or `pattern`
    still unloads its file, also where the changed entry would take it; the
    application now names the file and asks for it to be loaded again.
  - A loaded table stays counted against its file entry when entries change
    places or one is removed.
  - The validation report and summary count the files and their packaging as
    they are when written. After applying Raw YAML the report could drop a
    file-count failure the application still showed, and after a container edit
    it did not name files that now had to arrive inside one.
  - A check that fails as a whole leaves its datasets pending; earlier results
    are dropped.
  - "Restore previous session" brought a table streamed from its file back as an
    ordinary one with every column as text, under the old verdict. It is now
    streamed from the saved copy and checked again. A streamed matrix table is
    not restored; its dataset is pending and the file is loaded again.
  - "Restore previous session" shows no saved result as it was saved: the
    datasets that have one are checked again. It unloads a file of a file
    dataset that is no longer there.
  - The validation summary no longer reports as passed a dataset whose file
    changed after the check, and the CSV, TSV and XLSX exports of its messages
    say that the result is outdated instead of reading as clean.
  - Applying Raw YAML that changes a number only after its seventh digit no
    longer keeps the verdict reached under the old number.
  - A check of one dataset no longer changes the status of another: one that
    was pending after a file was removed turned back to passed. Removing a file
    now drops the dataset's results.
  - "Replace" no longer discards what was loaded while its dialog was open;
    the delivery is refused instead.
  - Editing a container checks the file datasets that had a result again.
- A failed PDF conversion by LibreOffice or Word whose output is not valid
  UTF-8 stopped with base R's "input string 1 is invalid UTF-8" instead of
  saying why. Such bytes are now shown as `<xx>`, and the failure has the class
  `dta_pdf_conversion_failed`.
- A YAML specification that writes, without quotes, a number YAML reads as
  another value is refused, and `lint_dta()` reports it as
  `yaml_value_rewritten`: `010` was read as 8 and `007` as 7, `0x1F` as 31, `+5`
  as 5, `2147483648`, `1,000`, `1,234.5`, `1.0e+400` and `1.0e-400` as missing
  and
  `9007199254740993.0` as 9007199254740992, so `not_in: [2147483648]` and
  `not_equals: 010` passed the very value they exclude. Quote the value where it
  is text. Other numbers with a decimal point are still read as before; against
  a text column they now warn for `not_equals` and `not_in` too, as a member of
  a list beside text, and also where the column declares `values`.
- A rule operand that YAML reads as `TRUE` or `FALSE` (an unquoted `Y`, `N`,
  `yes` or `no`) is refused on a column that declares no type too, in a list
  that holds text as well, and as a `pattern`: against text such a rule never
  applied, or excluded nothing. A rule about logical data needs the column
  declared `R logical`.
- `TRUE` or `FALSE` as a numeric bound is refused. `range: [no, 5]` was read as
  0 to 5.
- A logical column under a numeric type (`SAS Num`, `SAS Int`, `R numeric`,
  `R integer`) fails the type check. It was read as 1 and 0 and passed.
- A `NaN` in a numeric column that must not be missing is reported also when the
  table is backed by Arrow (a data frame read by Arrow, a Parquet delivery). It
  passed unless the column held another missing value.
- A `w.d` format reports more decimals than `d` in a large number too:
  `5000000.129` passed `12.2`. Floating-point noise, up to a thousandth of a
  unit of the last decimal on a large number, is still no decimal.
- A rule built in R with a `Date` bound on a date-time column, or a date-time
  bound on a `Date` column, compared days with seconds. A `Date` now means its
  midnight in the column's time zone, and a date-time is a date only at
  midnight.
- A rule that names a column twice in a clause, or an operator twice for a
  column, is refused (`dta_condition_duplicate_error`); only the first entry
  was read.
- 64-bit integers (`bit64::integer64`) are compared with numbers exactly in
  codelists, bounds and rules. A bound of 64 bits cut the fraction off the data,
  so a maximum of 1 let 1.5 pass, and `c()` or `unlist()` of such a bound beside
  a number read its bits. A numeric column now refuses a whole number past
  2^53 written as text that a double does not hold, in `values` and in rules
  (`dta_spec_number_inexact`, `rule_condition_value_unfit`): no value read from
  a file can be compared with it (from 2^63 on, up to 17 significant digits
  are read as the nearest double). A rule that spells such a number with an
  exponent or in hexadecimal is not run against 64-bit data of that size
  either. A rule with such a 64-bit operand, built in R
  or on a column without a type, is not run when the data holds a value of 2^53
  or more that was read as a double, instead of passing or failing it on a
  rounded number. A JSON specification's integer past 2^53 is read as
  written, not as its neighbour, and a range bound that a double does not
  hold is refused. A JSON number that had to be rounded is refused too
  (`dta_spec_number_inexact`): one past the 64-bit range or written with `.0`
  that a double does not hold, one too large for a double, and one that is not
  zero but would be read as 0. So a maximum of `12345678901234569001` no longer
  passes `12345678901234569216`, `1e400` is no longer read as infinity, nor
  `1e-400` as 0. A data cell written as a whole number from 2^53 to 2^64 is
  read as the nearest double on macOS arm64 too, where R's own reader misses
  it. A JSON list of permitted values or examples is also refused
  when it holds an integer that no double holds beside a number of more than
  15 digits, on a column not declared as text. An `in: [5, .na]` rule now
  selects a missing 64-bit integer, as it selects a missing number. A rule
  without an `id` is refused by name
  (`dta_rule_no_id`), not with R's missing-argument error. A specification
  holding such a 64-bit integer is not written
  to YAML or JSON (`dta_spec_number_not_writable`), where it came out as
  another number. `bit64` is now imported.
- A nested list in a rule, such as a YAML alias inside a list
  (`not_in: [*codes, C]`), is read as the flat list of its entries, on a column
  of any type. On a text column it was compared as one odd text, so `not_in`
  passed a listed value and `in` rejected it, while the rule text listed the
  entries. Verdicts change: `not_in: [[A, B], C]` on a text column now excludes
  `A`, `not_in: [[1, "UNK"], 2]` on a numeric column excludes 1, and
  `range: [{a: 1}, 2]` and `greater: [{a: 1}]` are evaluated with 1 where every
  row was reported. A `~` in a nested list is a missing entry, as in a flat
  one. An empty sequence inside a list holds no entry: `in: [A, []]` no longer
  accepts a missing value and `not_in: [A, []]` now passes one (write `~` for a
  missing value), and `in: [[]]` is refused.
- A list of one entry in a rule is read as that entry, as YAML reads `[x]`; a
  JSON specification, or a list built in R, kept the list (a list of one `NA`,
  which only R code builds, still does). `not_equals: ["UNK"]` on a numeric
  column reported every row, and `empty: [true]` was read as `empty: false`, so
  filled cells passed and empty ones failed. From JSON, `in: [true]` on a
  numeric column now accepts 1, and `in: [1]` accepts TRUE, as YAML does.
- A factor, date or date-time in a rule built in R was compared with a text
  column by the number stored behind it, when it stood in a list (a date-time
  vector too), so `in` accepted a day count and rejected the date itself. It is
  compared as its text, a date-time at midnight as its date, and
  `write_columns_to_yaml()` and `write_columns_to_json()` write that text, or
  its number under a numeric or integer column. For `equals`, `not_equals`,
  `in` and `not_in` the text holds no time zone: data that holds date-times
  reads it as a clock time in its own time zone (the session's where the data
  states none), so give such a date-time in that time zone. A single
  `equals = as.Date("2025-01-01")` changes too: it read the cells as dates, so
  `"2025-01-01 10:00:00"` passed, and now fails.
- A date-time bound of `greater`, `less`, `greater_equal`, `less_equal`, `min`,
  `max` or `range` can carry its offset from UTC
  (`"2025-01-01 10:00:00+01:00"`, or `Z` for UTC) and is then the same instant
  for data in any time zone; such a bound left the rule not evaluated before.
  `write_columns_to_yaml()` and `write_columns_to_json()` write a date-time
  bound of a rule built in R that way, so the file selects the rows the rule
  selects; the clock time alone moved the bound where the data was in another
  time zone. In a list of two bounds, a date-time built in R beside a text is
  read bound by bound, where the text was read in the session's time zone. The
  app's rule editor accepts the offset, and a document shows it.
- A rule built in R with a `Date` or date-time bound is not evaluated on a
  column that holds text or numbers, as the same rule read from a file is not.
  It compared the days or seconds since 1970 with the cell as a number, so
  `20240101100000` passed `greater_equal` 2025-01-01 10:00. A list of dates as
  the `range` of a numeric column is refused when the specification is built
  (`rule_condition_numeric_on_text`), as a single date is.
- An `in` list of more than 10,000 bytes, about 1,000 nine-character codes,
  stopped the loading of the specification with a plain R error.
- The linter refused an operand that stands in the column's `values`, such as
  `equals: "0.30000000000000004"`, because it compared 15 digits.
- An operator that takes one value, or `range`, counts a `~` as a value.
  `equals: [A, ~]` was taken for one value and then compared with both in turn,
  so its verdict depended on the order of the rows; it is now refused
  (`dta_condition_arity_error`).
- A rule with a list of thousands of numbers is evaluated quickly again: the
  exact check of each number took up to several seconds, for every batch of a
  streamed table.
- **A check could pass on part of a file.** Arrow sometimes ends a scan of a
  delimited file early without any error, so that a streamed check of a
  malformed file passed on the rows before the loss. Every complete read is now
  compared with a count made beforehand (`dta_read_incomplete`).
- **A quoted line break could be read wrongly without an error**: the line feed
  of a quoted CR LF was lost where a read block started on it, and a row could
  be split in two. The read block size is now chosen so that no quoted CR LF is
  split (`dta_block_size_unusable` if none in range does).
- **A cut-off `.csv.gz` or a zero-filled file in another encoding than UTF-8
  passed a streamed check.** Both are refused (`dta_archive_truncated`,
  `dta_nul_byte`).
- A quote never closed, or a stray quote closed by a later one with more text
  after it, hid the rows in between from a check. Two stray quotes that
  together form a valid value still do: no reader can tell them from a quoted
  line break (`?load_file`).
- `validate_table()` returned an `open_file()` dataset as valid without
  reading it.
- A file in another encoding than UTF-8 is read the same in memory and
  streamed: a UTF-8 byte order mark in it, a delimiter byte inside a
  multi-byte character, `UTF8` as a spelling of UTF-8 and an upper-case
  `.GZ` suffix are handled alike. Refusals name the delivered file, and a
  header without a final line break is a table of no rows.
- `apply_rules()`, `validate_rules()` and the `rule_check_*()` functions passed
  rules over a lazy table without reading a row of it. They now refuse it, as
  `validate_table()` does.
- `check()` opens a streamed delivery again when its file was replaced after
  `load_file()`. The column names were those of the header the file had when it
  was loaded, so a file delivered again with two columns swapped, or one
  renamed, was read under the old names and could pass. A file that can no
  longer be opened fails its table with the reason, and a matrix whose header
  changed fails and has to be loaded again. A query over a streamed table, and a
  union of streamed tables, is not judged: `check()` stops with
  `dta_dataset_not_counted`. Where a file in it is gone, can no longer be opened
  or has another header, or is in another encoding and was changed, its table
  fails instead and names the file.
  An export of a file changed and not yet checked again is refused
  (`dta_delivery_changed`); of a file in another encoding it wrote the old
  rows.
- `check(dta, datasets = )` no longer reports "All datasets are valid" with
  `last_validation_ok = TRUE` while another dataset of the object has a failure
  on record. That failure counts, and the console names the dataset. A verdict
  outdated since makes the run "INCOMPLETE". Datasets that were never checked
  are counted in the closing line, which then speaks of the checked datasets
  only.
- `results()`, `validation_status()` and the HTML report no longer show a pass
  for a table, a file or a specification that was changed after the check. The
  status is `"outdated"`, without a verdict or counts; the report shows it as
  pending with a note, and marks the changed input. Labels and descriptions
  are not checked, so a change to them no longer has a table validated again.
- `validation_status()` and `results()` of a file dataset list a file, a
  required entry or a file count that was not checked yet as `not_validated`.
  A file added after a passed check was not mentioned, and the report showed no
  pending target.
- A dataset whose file entries are all optional (`min_number_of_files: 0`) and
  for which nothing was delivered no longer makes the run "INCOMPLETE". The
  console says that nothing was delivered and that it is optional.
- A dataset written with `saveRDS()` no longer carries what the package remembers
  during a session, such as the paths of converted files. This happened when the
  package was installed with source references (`R_KEEP_PKG_SOURCE=yes`).
- `check()` on a streamed table restored with `readRDS()` stops with the class
  `dta_table_detached` and says to load the file again, where it ended in
  Arrow's "external pointer" error. `inspect()` and `write_table_to_file()` do
  the same, for a table in memory as well. `results()` and the report keep
  working.
- A larger `max_errors` takes effect on an unchanged table whose detail the
  previous check had cut. The table was skipped, so the detail stayed cut
  unless `force = TRUE` was given.
- A constraint of a specification is no longer dropped or altered on its way
  through another format or an editor:
  - The YAML the app shows for a document or a dataset, and a dataset written out
    in a creation template, keep the digits of every number; they were cut to 7
    (`min: 0.12345678` became `0.1234568`).
  - The missing member of `in: [x, ~]` survives the app's YAML and
    `write_columns_to_json()`; the rule used to stop applying to missing values.
    An `NA` inside a list (YAML `.na`) selects the same rows after JSON; where no
    JSON list does so, as for `[5, .na]` on a column without a type, the export is
    refused (`dta_json_export_error`). Write `~` for a missing value.
    The open side of a range rule is read back by `import_specs_from_json()`,
    which refused the file before.
  - A pattern comes back from the Word table of `export_specs_table()` with its
    quotes and spaces. A pattern with a line break, and a column whose own texts
    hold `#@values:` or `#@pattern:`, are refused
    (`dta_word_export_error`). The help pages say that the table holds no rules.
  - `import_specs_from_yaml()` and `import_specs_from_json()` refuse a top-level
    key that a tabular dataset does not have (`rule:`;
    `dta_dataset_unknown_key`), and JSON with a repeated one
    (`dta_duplicate_key`). The rules under it were ignored.
  - Saving the column form of the app leaves permitted values and the pattern as
    they were unless they were changed: spaces at the ends, line breaks, empty
    values and all digits. A changed list that has a value of several lines or an
    empty one is refused. A column that declares no type shows "(no type)" and
    keeps none; saving it used to give it the library's text type and turn its
    permitted numbers into text.
  - An unknown key in a `values_from:` mapping or a vocabulary slot (`exlude:`) is
    an error, `values_from_invalid` or `vocab_slot_invalid`, and the document is
    not built; the editor schema marks it.
  - An option of a dataset template with several values in `default:` writes all of
    them, not the first, and applies the `effects:` of each. A target that takes
    one value (`dataset.label`) refuses such a list.
- `validate_template()` reports a `remove_terms:` code the parent vocabulary does
  not have as the error `vocabulary_extends_failed` on the file that wrote it, an
  option, a party slot or a vocabulary slot without an `id` as the new error
  `entry_id_missing`, and metadata that uses `${version}` while nothing sets the
  version as the new warning `version_token_unanswered`.
- The app's dialog and the template guide take an option whose `choices:` are
  numbers or booleans, as the schema allows; both stopped with an error.
- The app's validation summary uses the configured document name in its title and
  its notes, the app looks for the same PDF engines as the package, and its list
  of example files has the same order in every locale.
- `{DTA_DATE}` in a Word template is no longer blank for a DTA without a date
  whose version history dates its current version; it reads the date the
  built-in documents print.
- `export_with_template()` no longer turns the characters U+E000 and U+E001 of a
  template or a value (glyphs of a symbol font) into braces.
- An agreement clause without text reads "(not specified)" in Word documents as
  well; it was a heading over nothing there.
- `import_specs_from_yaml()` and `import_specs_from_json()` no longer read a key
  that merely begins with `columns` or `rules` (`columns_draft`) as that section;
  such a key is refused.
- Qualification: section 8.2 of the report and `summary()` show for a failed
  case what failed; they showed a warning instead when the case had raised one
  before failing.
- Qualification: `SUMMARY.txt` no longer counts a skipped case as executed; the
  report lists the warnings of test cases (section 8.4), shows a missing value
  as "(not specified)" instead of `NA`, and states that a failure to write the
  developer suite's result file fails the run; the developer suite runs with
  `NOT_CRAN` set, so that its `skip_on_cran()` tests run.
- `write_table_to_file()` writes a line break inside a value as it is. On
  Windows every line feed, inside a value too, was written with a carriage
  return before it, so the file did not read back as the data. Rows still end
  with a carriage return and a line feed on Windows. The message downloads of
  the app are fixed the same way.
- `write_table_to_file(quote = TRUE)` writes a double quote inside a value
  twice. It was escaped with a backslash, which the readers of the package do
  not know.
- `write_table_to_file(append = TRUE)` is refused with a
  `dta_append_unsupported` error. With `overwrite = TRUE` it replaced the file
  by the appended rows alone.
- `write_table_to_file()` arranges a table with a factor column, by the text of
  the factor. It failed with an error of Arrow.
- A table with import errors is refused by `write_table_to_file()` also after
  the column with the missing value was renamed to a new name.
- The count in that refusal adds no more earlier values than were still
  missing when the table was typed again, and says "At most" where it adds any.
- `write_table_to_file()` refuses a column that holds a list or a struct in a
  cell (`dta_list_column_unwritable`). It wrote `<int>` for a list, and the
  text inside a struct without quotes. An `arrange_by` that names no column is
  refused with `dta_arrange_column_unknown`.
- A time of day held as `hms` (from R, or a time column of Parquet or Arrow
  data) is written, and shown in the report, as `HH:MM:SS`. Where the hms
  package had not been loaded, it appeared as its number of seconds (100000 as
  `1e+05`). DTAtools now imports hms.
- A gzip export that fails while compressing keeps the file it was to replace.
  It was removed before the compression started.
- `write_table_to_file()` of a lazily held table whose file is gone stops with
  a `dta_file_not_found` error naming the file, on every filesystem.
- The table of failing rows of the HTML report writes a large round number as
  `100000`, not `1e+05`.
- `inspect()` and that table keep a date a date and a time of day a time of
  day. Where the first finding had no such column, they showed the number of
  days since 1970 or of seconds.
- **A SAS transport file with a hole in it is refused instead of read as rows of
  zeros.** Zero bytes appended to an `.xpt` file, or left in it by an
  interrupted copy, were read as rows whose text is missing and whose numbers
  are 0, and passed `check()` when the text columns were nullable. A zero byte
  in a character variable, anything but blanks after the last row (a file cut
  inside a row), and nothing but zero bytes after the rows a version 8 header
  announces now stop with `dta_xpt_read_error`. A zero byte inside a text value, which cut the
  value short, is refused too. A hole that touches numeric values only still
  reads as zeros, because that is how SAS stores the number 0.
- **SAS date, datetime and time columns are recognised by their stored format,
  on every version of haven.** With haven before 2.6.0 a datetime under
  `DATEAMPMw.d` was read as a date (`2025-08-15 14:30:00` became
  `5671857-02-14`) and passed a `SAS Date` or `SAS DateTime` declaration
  without a format; columns under `MONYY`, `YYMM`, `YEAR`, `JULIAN`,
  `WORDDATE`, `DTDATE`, `NLDATM`, `TOD` and other SAS formats stayed raw numbers,
  so a true date failed its `SAS Date` declaration. A datetime under
  `TIMEAMPMw.d`, which SAS writes for times and datetimes alike, was read as a
  time (`575246:30:00`). `?DTAFileSAS7BDAT` lists the
  recognised formats. A number under a user-defined format stays a number, also
  when the format's name starts like a SAS one (`DATEFLAG.`).
- The row count of a version 8 transport file is read from its own 15
  characters. A count followed by zeros, as some SAS macros write it, was
  ignored, and trailing blank rows were lost.
- A version 8 transport file whose header states more rows than the file holds
  is read with a warning (`dta_xpt_rows_missing`) that names the file and both
  numbers. It was read without a message. The file may have been cut where a row
  and an 80-byte record both end, or be complete: the `%LOC2XPT` macro of SAS
  counts observations marked for deletion, which it does not write. The same
  warning is given for a file with a numeric variable in which less than 80
  bytes of blanks stand where the last stated rows should be; such a file was
  refused. The app shows the warning until it is dismissed. The documentation
  claimed that such cuts are refused.
- A version 5 or 8 transport file with a numeric variable in which 80 bytes or
  more of blanks follow the last row that holds data is refused with every
  version of haven, whether or not its header or layout gives a row count,
  unless a version 8 count equals the rows that hold data.
  Where rows are shorter than 80 bytes and the file gives no count (version 5,
  or a count of 0 or a placeholder), the blanked rows vanished without a
  message. With haven 2.6.0, blank rows of 80 bytes or longer were read as rows
  of numbers.
- A specification that lists an unquoted number beside text for a text column,
  such as `values: [007, "A"]`, warns like one that lists only numbers. The
  number was turned into text (`"7"`) without a word.
- `DTARuleFactory()` names the supported rule types when it refuses one, as the
  other factories do. An empty or double `type`, which ended in R's translated
  `switch()` error, and a missing one are refused in the same terms.
- `import_specs_from_yaml()` and `import_specs_from_json()` refuse a file that
  does not exist with a `dta_file_not_found` condition naming the path, as the
  other readers do. The YAML reader raised a translated connection error that
  did not name the file, and the JSON reader read the path itself as JSON text.
  A URL, a connection and, for JSON, the text itself (a string holding a `{`
  and a `"`) are read as before. No path, or two, is refused with
  `dta_file_argument_invalid`. `import_specs_from_yaml("stdin")` read the
  process's standard input and is now refused as a missing file; pass
  `file("stdin")` to read standard input. Where the working directory holds a
  file called `stdin`, the path is accepted and standard input, not that file,
  is still what is read.
- `inspect()` on a streamed table, or on a query over a dataset, whose file had
  been rewritten after `check()` showed the new file's rows as those of the old
  findings, and `write_table_to_file()` exported them. Both now stop with a
  `dta_delivery_changed` error, and the export writes nothing. A delivery in
  another encoding that is gone is no longer exported from its converted copy.
  `explain_messages()` says the values and rows could not be read, still naming
  what each column should have held, and the HTML report shows only the
  messages and warns. The report's "Inputs" table says "changed since
  validation" for such a file, where it gave the new file's size and time as
  those of the validated one. Run `check()` again after a delivery changes.

- `check()` of a query over a streamed file that had been removed, or whose
  converted copy had been cleaned up, aborted with an Arrow error; the table now
  fails and names the delivered file, also where only its converted copy is
  gone. A query over, or a union
  of, deliveries in another encoding of which one had changed was judged on the
  converted copy of the old file; it now fails. Load that file again.

- `check()` failed a streamed table over a file system other than the local one
  (an S3 bucket, a subtree) as "file not found". Such a table is now judged,
  and judged again by every `check()`; the report's "Inputs" table says its
  size is "not available", and a change to its files is not looked for, though a
  file that is gone fails its table.

- `inspect()` and `write_table_to_file()` raised an Arrow error for a streamed
  table whose converted copy had been cleaned up; the copy is made again.

- `explain_messages()` printed "Must be one of: .", "Must be of type: ." or
  "Must be at most  character(s)." for a finding whose rows could not be read.
  "Should be" now states what the check recorded, or else the finding's own
  message.

- `write_table_to_file()` refuses a table from which the import left values out.
  A value that cannot be read as its declared type (text in a `SAS Num` column,
  say) is missing in the loaded table, and it was written as an empty cell, so
  the written file could validate clean where the delivery had failed. The call
  now stops with class `dta_import_values_lost`, names the number of such values,
  the first one and the columns, and writes nothing. It refuses only while such a
  column is still in the table and still has a missing value, so a table repaired
  in R (the value filled in, the row or the column dropped) is written. A column
  that was repaired but holds another blank is refused too: fill or remove its
  missing values, or correct the delivery and load it again. A CSV or TSV
  delivery loaded with `stream = "always"` keeps the delivered text of such a
  value, and that text is what is written. Renaming the column, or building a
  new data frame from the table, loses the refusal (see
  `?write_table_to_file`).
- A template's `datasets:` reference with a directory part (`../x.yaml`,
  `sub/x.yaml`, an absolute path) that did not resolve inside the template's
  folder was answered with a bundled file of the same name, if there was one:
  the document was built from a different dataset and nothing said so. Such a
  reference now resolves to nothing and creation is refused; only a bare file
  name still reaches a bundled file, and only when the template's folder holds
  nothing of that name (a link there that leads outside it is refused too).

- Documentation: the help pages of `check()`, `load_file()`, `read_file_execution()`,
  `open_file_execution()`, `colspec()`, `rules()` and `min_number_of_files()` /
  `max_number_of_files()` showed the arguments of one method only, because each
  method's description of `x` and `...` replaced the others'; every class now
  has its own section or is named. The documented `results(dta)$ok` column does
  not exist; `max_errors` is not ignored for a table in memory, and checking
  again with a larger cap needs `force = TRUE`; the SAS date, time and
  date-time formats check the shape of a value only. The streaming memory
  figures were the object sizes of one batch and of the whole table, not the
  memory of the process: they are replaced by figures from
  `benchmarks/bench_streaming.R`, which now runs every measurement in a fresh
  process, and the statement that a streamed check is twice as slow is removed
  (the timings are in `benchmarks/streaming.csv`). A second copy of part of the 0.18.1 section of this
  file is removed. The README no longer says that `write_table_to_file()` writes
  only tables that passed validation. The help, the vignettes and the landing
  page no longer say that a streamed check's memory is bounded by the batch
  size or governed by the read block: Arrow reads ahead of the check, and
  uniqueness and grouped rules keep state per distinct key and group. The
  help of `load_file()` also said that `DTAtools.stream_block_size` is read
  during `check()`; it is read when the file is opened. The "no result
  changes either way" of the 0.25.0 entry did not hold for a file larger than
  one read block with a quoted line break (DEV-022, fixed above with DEV-023).
  Stale comments, test titles and statements in the qualification suite's
  documents are corrected too.

- The installation qualification fails on a file under the installed `shiny/`
  or `extdata/` folder that the released file list does not hold (IQ-ENV-025);
  only altered and missing files were detected.

- Qualification meta check M2 also fails for a test case whose id does not
  agree with the name of its file (stage and area), as `maintaining.md` said it
  did; it only looked for repeated ids.

- Six qualification requirements that had been taken from the software's
  behaviour (REQ-VAL-003, REQ-RULE-019, REQ-FILE-006, REQ-FILE-014,
  REQ-TYPE-012, REQ-TYPE-015) now name a source. What no document states is
  marked as an observation and recorded as a limitation (LIM-040, LIM-041;
  LIM-001 and LIM-002 name more requirements), so the traceability matrix shows
  it beside the statement. REQ-TYPE-012 writes out its table of values. Other
  requirements still name only source files.

- The qualification report's HTML, Word and PDF renderings show recorded text as
  the Markdown report does. Text in square brackets was typeset as a formula,
  `x^2^` as a superscript, `--`, `...` and straight quotes were replaced by
  typographic characters, and an address with an underscore gained a backslash.

- `run_qualification()` with `formats` holding "pdf" and not "docx" makes the PDF
  by way of a Word document where a PDF backend is installed, as documented; it
  used xelatex or lualatex only. A renderer that warns no longer costs the report
  that format, or replaces the converted PDF by a LaTeX one; the warning is
  written to `run.log`.

- `run_qualification()` refuses a `filter` that is no regular expression before
  it creates an evidence bundle; it failed in a stage and left a bundle holding
  only a log.

- `qualification_requirements()` quotes ids and YAML messages as written when a
  requirement file is invalid; text in braces was evaluated as R code.

- `columns_specs_from_word()` no longer drops a table row that has no id but
  other cells filled; it aborts with class `dta_word_import_error` naming the
  row (counted below the header row) and the table. Permitted values that
  contain the separator `;`, a quotation mark or a tab, an empty string, white
  space of any kind at the start or a space at the end survive the Word table:
  `export_specs_table()` writes such a value quoted where it has to be and the
  import reads it back as it was (a tab inside a value used to be dropped). A
  numeric value is written in plain digits (`100000`, not `1e+05`). A value
  with a line break, or another character a Word file cannot hold (a control
  character, U+FFFE, U+FFFF), cannot be written on one line and aborts with
  class `dta_word_export_error`; U+FFFE and U+FFFF used to give an untyped xml2
  error.
  Reading a long list of values in which one is quoted no longer takes time
  quadratic in its length.
- A number in a document written by `write_dta()` or `write_dataset_metadata()`
  is written in plain digits (100000, not 1e+05), also as a permitted value or
  an example in the column table, and a vector is written element by element;
  a logical vector used to read as a single Yes or No. A double is written as
  the first of its roundings to 15, 16 and 17 significant digits that reads back
  as exactly the same double (`9999999999999998` stays as it is, `2^70`, which
  is 1180591620717411303424, is `1180591620717411300000`,
  `12345678901234567890` is `12345678901234567000`, and `0.1 + 0.2` is
  `0.30000000000000004`, which is not the number `0.3`), so the text denotes the
  number and not a neighbour of it; that is not always the shortest text that
  reads back (`2^594` takes 17 digits, because its 16-digit rounding is the
  double just below it). The text has no exponent if it has at most 25
  characters (`1e23` as a 1 and 23 zeros) and one beyond (`1e+25`, `1e-300`).
  The digits written are no longer those the double happens to hold (a whole
  number of 20 digits used to be written `12345678901234567168`). The read-back
  by which the text is chosen uses the correctly rounded reader of `arrow`, not
  R's own conversion and not the `strtod` that `jsonlite` uses (it misreads
  some texts next to a power of two on Windows). R's `as.numeric()` is the
  reader of a data file (a CSV or text file) and of a permitted number in the
  table of a Word document: `columns_specs_from_word()` reads it with that, so a number typed into the table and the same text in a
  data file are the same number. A YAML specification is read by
  `yaml::read_yaml()`, a JSON one by `jsonlite`, and a SAS or XPT file holds
  binary doubles. R's parser is not correctly rounded: measured on Windows,
  `as.numeric()` reads about 1 in 4,000 ordinary decimals (1 in 3,300 to 1 in
  5,000 over eight seeded sweeps of 200,000 seven- and eight-digit decimals) as
  the neighbour of the correctly rounded double (`8.590808`, `5.763849` and
  `6.701349` are three), and some texts next to a power of two;
  `yaml::read_yaml()` read all of those decimals correctly rounded. Other
  platforms and architectures were not measured; R's parser is known to misread
  some literals on macOS arm64 (test-evaluateRules.R supplies the largest
  finite double read as `Inf`), which is why the tests build far-out numbers
  with `exact_double()`/`qa_exact_double()`.
  That is a known limit, to be removed by a correctly rounded reader of data
  files, and two things follow from it (LIM-039 of the qualification register).
  A double that R's parser has misread is written as the text of the double it
  holds: the data cell `8.590808` of a CSV file, read on Windows, is shown as
  `8.590807999999999` in a finding's Actual box and in its technical detail (it
  was `8.590808`), where the same value from a binary source or a YAML
  specification is shown as `8.590808`, and a permitted value given in R as the
  literal `8.590808` is written `8.590807999999999` in an exported specification
  and in a document's column table (it was `8.590808`). And a YAML specification and a CSV file holding the same
  text can disagree on Windows (a finding for a value the specification permits,
  as before this release), as can a Word table and an XPT file.
  A Length of 1000 or more is written in plain digits in that table
  (it was `1,000`, which the reader refused) and in the type cell of the column
  table of a document (a Length of 100000 read `SAS Char (1e+05)`). The 15- and
  16-digit texts are checked by the read-back, a text of 17 digits is written
  without that check: a correctly rounded one always reads back. On Windows,
  `sprintf()` differs from the correctly rounded text in the last digit for 305
  of 300,000 doubles in [1, 1.12) (measured), and none of those texts fails to
  read back; other platforms were not measured. A `pattern` of a number column is
  matched against the text `dta_numeric_text()` gives, not against the text a
  finding shows: a whole number below 1e15 with all its digits, a number of
  1e15 or more with the digits R prints for it rounded to a whole number (`2^60`
  as `1152921504606846976`, `1e15 + 0.25` as `1000000000000000`), any other
  number as `as.character()` renders it or, where that has an exponent, as
  `formatC(x, digits = 15, format = "fg")` gives it (`1/3` as
  `0.333333333333333`, where the finding shows `0.3333333333333333`; `0.00001`
  as `0.00001`); `dta_numeric_text()` has the rule. An integer, a 64-bit integer included, keeps all its digits, as
  does a bound of 64-bit integer type in a finding (`9007199254740993` was shown
  `9007199254740992`). The rule holds for the column table of a document, for
  the permitted values of that table and for the technical detail of a finding in the validation report: the offending value, the
  permitted values, the constant and the bounds of the specification (not the
  table of failing rows). The technical detail of a finding showed `0.1 + 0.2` as
  `0.3`, `100000` as `1e+05`, and a bound of `2^70` as `1180591620717411303444` on Windows (the
  exact value is `1180591620717411303424`).
  The rule descriptions in the documents read a bound back with the same
  correctly rounded reader (a bound of `2^594` was phrased as the double just below it).
- `write_table_to_file()` writes UTF-8 bytes whatever the session's native
  encoding is. In a session whose locale is not UTF-8 it wrote the native
  encoding (a code page) or `<U+00FC>` escapes, which the readers then
  refused or misread. `fileEncoding` is now an argument of its own: naming an
  encoding writes that encoding in any session (latin1 holds the single byte
  `E4` for a-umlaut in a UTF-8 session and in the C locale alike; naming it
  used to give `<U+00E4>` in the C locale), and text it cannot hold, a name no
  system knows, or a name with a `//` suffix (`latin1//TRANSLIT` would replace
  what it cannot hold, `//IGNORE` drop it, without a word) aborts with class
  `dta_encoding_unwritable` and writes no new file; a file it was to replace
  stays as it was. A wide encoding such as `UTF-16LE` is written, and a byte
  order mark (`UTF-16`, `UTF-32`) once, at the start of the file.
- The HTML validation report and `explain_messages()` call a value that is
  present and empty `(an empty string)`, not missing; the report writes counts
  and row numbers in plain digits, in the technical detail of a finding too
  (a finding at row 100000 of a streamed file read `1e+05` there); and the
  Inputs section lists a lazy query or a one-shot stream as such, where it
  listed both as in memory. `explain_messages()` says that the offending rows
  of a rule finding could not be read, and why, instead of saying none were
  captured, and does the same for the value of a column-spec or import finding
  that shows one instead of calling it missing (a matrix header finding is one
  of them: its field may hold a wrong text); a finding that shows no value
  (an absent or undeclared column, a check that was not run) says what it is as
  before. The reason is that of the finding's own dataset, without the line
  break the reader ends it with, so a dataset whose file is readable is not
  told of another's.
  `write_validation_report()` warns with class `dta_report_detail_unavailable`,
  whatever `quiet` says, when it could not build the detail of one dataset's
  messages; the report is still written with the rest.
- A LibreOffice conversion that wrote no PDF says what the converter printed,
  a line to a bullet and the last twenty lines at most, each cut at 300
  characters with `...`, and the exit status it returned.
- A bookmark inside a `{#DATASETS}` region of a Word template stays in the
  first repetition only; it was copied with the same name and id into every
  one.
- `write_template_guide()` keeps the problem rows of a referenced file whose
  name has a qualifier after its id (`<id>_v2.<suffix>`, `<id>-…`, `<id>@…`);
  only `<id>.<suffix>` was matched. It lists them for the version of a file
  that the template references only: a broken file of another version of a
  referenced id is no problem of that template.

## [0.32.0] - 2026-12-16

### Added

- Container filename globs support validated `<<...>>` date/time masks and
  study/date template variables, including in generated container references.

### Changed

- The app sends the token of a git template source over plain `http://` only to
  a loopback host (`localhost`, `127.x.x.x`, `[::1]`). Any other `http://`
  source is read without it and a warning says so; use `https://`.
- A git template source with a token no longer follows redirects; a source that
  is redirected says so.
- Controlled vocabularies are read strictly: a term with a key other than
  `code`, `label` and `description`, or an integer code that is not a whole
  number, is refused instead of being read as something else.
- The overwrite and remove-entry questions can only be answered with their
  buttons, not closed with Escape or a click beside them.
- **Column and rule `pattern` are matched with a match limit.** They are
  Perl-compatible regular expressions, as before. A value that reaches the
  limit, or that is not valid UTF-8, is reported as not checked (column) or
  leaves its rule unevaluated; it never passes. Before, a value on which PCRE
  gave up counted as not matching, so a rule whose `condition` or group
  condition tested it could pass. The limit is lower than PCRE's own, so a very
  long value can reach it with a pattern that matched it before:
  `^(A|C|G|T)+$` checks a sequence of SAS's 32,767 characters, but not one of
  200,000 `T`. After five values of a column have reached the limit, the rest of
  the column is reported as not checked. An example value that cannot be checked
  refuses its column, and an `equals` or `in` value that cannot be checked
  against its column's pattern refuses the specification. A pattern that sets a
  matching limit of its own (`(*LIMIT_`) is refused.
- **Values that used to be accepted, or to crash later, are refused where they
  are written**, with classed conditions: a column label, description, pattern
  or colclass that is not one string; a structure length that is no whole
  number of at least 1; a fractional or missing dataset index; arguments given
  to `DTA()` beside `metadata`; a metadata `title`, `version`, `header` or
  `error_handling` that is not one string; a group condition that tests no
  column; a constraint `id` or `message` that is no text; a condition assigned
  to a rule that construction would refuse; a rule `pattern` that is no
  regular expression.
- **A numeric rule operator with a bound it cannot read leaves the rule
  unevaluated.** Before, such a bound failed every row in a `then` and none in
  a `condition`, which let the rule pass without testing anything. A date bound
  is written `2025-01-31`, on a date-time column also with a time (a date alone
  is midnight); a form such as `2025/01/31` or with a trailing `Z`, and a time
  that the clocks of the column's time zone skip, are not read. The values of
  `equals`, `not_equals`, `in` and `not_in` are read the same way on a column
  that holds dates or date-times. A column read from a text file such as CSV
  holds its dates as text, even when declared as a date: there a numeric
  operator with a date bound leaves the rule unevaluated unless the file has no
  rows, and `equals`, `not_equals`, `in` and `not_in` compare text, so
  `2025-01-31` is not the cell `2025-01-31 00:00:00`. The rule
  description in exported documents and its reading guide say so, and say how
  a number is compared with text.
- `validation_errors()` takes exactly one table, and `source = "memory"` never
  reads the artifact. `messages()` and `inspect()` of a file dataset read the
  `source` they are given.

### Fixed

- A rule passed on data that violates it when a number was compared with a text
  column (`100000.0` did not equal the cell `100000`), when a numeric operator
  had a text bound, and when a date bound was written day first
  (`01/02/2025` was read as a day in the year 1, by `equals` as by
  `greater`). A date bound on a date-time column is read in the column's time
  zone, by `equals` and `in` too.
- `lint_dta()` warns with `rule_condition_value_unfit` when `equals`, `in`,
  `not_equals` or `not_in` holds a date written another way than ISO
  (`31.01.2025`) on a `SAS Date` or `SAS DateTime` column that declares no
  `format`, `values` or `pattern`. Such a value is compared as text: against ISO
  data it matches nothing, and a rule can then pass without testing anything.
- A version history date that cannot be read as written, and a transmission
  date that names no day (`2026-02-30`), are reported as metadata import issues
  instead of passing.
- `lint_dta()` reports a file entry that cannot be built, an unquoted history
  version, and reports a dataset `type` or row-label `id` that is not one value
  instead of stopping on it.
- Column checks: `enum` and `const` compare a number with text as the number's
  plain decimal text (`values: 100000` allows the cell `100000`, `values: 0.1`
  does not allow the cell `0.10`), `maxLength` counts only text columns, and a specification with an unknown
  backend, a mixed value list or an empty `values` no longer crashes or is
  silently misread.
- A matrix `load_file()` looks at the file name and existence before reading
  the header, and a header that cannot be read again says why. A history record
  with an unknown date survives `as.list()`. The print methods return their
  object. `get_receiver_reviewers()` returns a character vector when nobody is
  a reviewer.
- The Delivery view no longer reads "Packaging conforms" while a file entry of
  any dataset, also of one that belongs in no container, has too few or too many
  files, each entry counted on its own, and the sidebar shows no tick for a
  container with such an entry. The view stays reachable after a delivery into a document without containers, and its
  table keeps the names the delivery was made with.
- The app says when an entry was not kept: an emptied Title or Version, a
  document that could not be written as YAML, a version or history pasted into
  "Apply changes", a version summary that could not be written, and a YAML
  that was not embedded in a Word export.
- Editors refuse a number of files that is not whole and a change to a rule
  that no longer exists, and the specification size limit counts matrix row
  labels.
- The rule editor refuses a bound on a date or date-time column that is not
  written as an ISO date (`2025-01-31`, optionally followed by a time) instead
  of saving a rule that is never evaluated.
- A `|` in the version history is no longer replaced.
- Template files that are left out of the library are listed in the template
  picker, and messages about templates no longer show server paths.
- A closed column, rule, file or details editor no longer flashes its old table
  in the next one, and closing the template picker is noticed again.
- Staged copies of uploads are deleted when an upload is refused, replaced,
  removed or discarded.
- An unreadable `dta-app.yaml` or logo file is reported and the defaults used.

## [0.31.0] - 2026-12-05

### Added

- **A creation-template option can change the files a dataset accepts.**
  `effects:`, `effects_all:` and `target:` may write
  `datasets.<id>.files` or `datasets.<id>.files.<field>` (`type`, `filename`,
  `container`, …; `value: ~` removes a field), so answering "which data
  format?" also sets the file handler instead of only the sentence that
  describes it. `effects:` that writes only dataset files is added to the
  option's `target:`; `effects:` that writes metadata still takes its place. A
  path that matches no dataset of the document stops creation, a seal on a
  dataset or its files covers such writes when both name the dataset by the
  same id, and `validate_template()` builds the template once for every choice
  of such an option.
- `validate_template()` warns with `target_ignored` when an option's `target:`
  is not written because its `effects:` writes metadata without writing that
  field in every branch.

### Removed

- **Breaking: the layer that read objects saved by an older version.**
  Before 1.0.0 DTAtools promises nothing about a `DTA` or dataset that
  `saveRDS()` wrote under another release, so `upgrade_dta()` is gone, with no
  replacement, and so is the check that `load_file()`, `check()`,
  `load_delivery()`, `container_assignments()`, `container_findings()`,
  `file_name_conflicts()`, `lint_dta()` and the document exports ran on every
  call to re-stamp such an object with the current classes. An old object is no
  longer repaired: an old `DTA` stops with S7's `Property not found.` at the
  first property its saved class lacks (`containers` is the first), and an old
  dataset is used as it is. Build the document again from its YAML
  (`read_dta_from_yaml()`). The accessors that read a missing property as
  "none" (`container` on a handler, `containers` on a document, `provenance`
  on a dataset, the parse settings of a handler) now read it directly, so a
  genuinely broken object fails where it is broken instead of reading as an
  unconstrained one. A matrix dataset saved while its header texts were
  declared under `matrix.header.corner` is no longer recognised as such
  (`dta_matrix_format_outdated` is gone); the retired YAML keys stay refused as
  unknown fields. Qualification: REQ-CONT-029 and REQ-MATRIX-059 are retired
  with their cases OQ-CONT-047, OQ-CONT-064 and OQ-MATRIX-057.
- In the app, the flag `dataset_only` (always false since a dataset file is
  wrapped into a document, and only a restored old snapshot could set it) and
  the two unused template lookups `list_dta_creation_templates()` and
  `get_dta_creation_template_path()`; a document that still carries
  `selections` in its template record is no longer replayed from them when it
  is rebased.

### Changed

- **Qualification: a requirement is `verified` only if every one of its cases
  ran and passed.** One passing case beside a skipped or unrun one used to be
  enough; such a requirement now reads `partially_verified`, and section 7 of
  the report, `SUMMARY.txt` and the result's `summary` count it. A run of every
  stage without a filter fails when the case bound to an open deviation did not
  run its binding. The traceability matrix names the limitations that affect a
  requirement, and section 8.3 lists the affected requirements. IQ-ENV-016 now
  fails, instead of skipping, when the file manifest or its header is missing,
  and IQ-ENV-019 fails when no vignette is installed: install the built
  package, not the source directory. REQ-VAL-026, REQ-PERF-011 and
  REQ-STREAM-021 are reworded to the documented behaviour their cases assert.
  Qualification: REQ-CORE-016 to REQ-CORE-018 (OQ-CORE-016 to OQ-CORE-018).
- **The qualification CI gate no longer accepts an incomplete run.** It passes
  `PASS`, and `PASS WITH NOT-EXECUTED TESTS` only when every unexecuted case is
  listed with its reason in `.github/qualification-allowed-skips.csv`;
  `(PARTIAL)` verdicts fail. The workflow builds the package and installs the
  tarball, and installs TinyTeX, so that the vignette and PDF cases run.

- **Breaking: a specification is read strictly, so a specification that used to
  load can now be rejected.** A key the reader does not know used to be dropped,
  completed from its first letters, or read as its default, and nothing said so.
  Now it is an error that names it. Three places were lenient:
  - A `type: file` dataset that declares `columns:` or `rules:` is refused
    (`dta_file_columns_key`, `dta_file_rules_key`; `lint_dta()` reports
    `file_columns_key` and `file_rules_key`, and `validate_template()` does for a
    dataset template). A file dataset reads no rows, so the constraints were
    never evaluated, and the document read as passing without them. An empty
    `columns: []` or `rules: []` declares nothing and is still accepted. Describe
    the content with `type: tabular`, or delete the keys.
  - The keys of a group-condition constraint are checked against its type:
    `id`, `type`, `message`, `left`, `right`, `left_scope`, `right_scope` for
    `mutually_exclusive` (`not_both`), and `id`, `type`, `message`, `if`, `then`,
    `if_scope`, `then_scope` for `requires` (`implies`). Any other key is refused
    (`dta_group_constraint_unknown_key`), so a misspelt `then_scop: all` is no
    longer read as the default `any`, and neither is the scope of the other type
    (`if_scope` on a `mutually_exclusive` constraint) nor `if`/`then` written for
    `left`/`right`. A constraint that names no `left`, `right`, `if` or `then`
    is refused as such (`dta_group_constraint_missing_condition`); `left_scope`
    with no `left` no longer reads as a left condition called by the scope's
    value.
  - A column, and a matrix row label, takes exactly the keys of
    `DTAColumnSpec()` (`id`, `label`, `type`, `format`, `length`, `nullable`,
    `pattern`, `values`, `examples`, `description`, `colclass`; a row label also
    `header`). An abbreviation such as `example:` for `examples:` or `desc:` for
    `description:`, which R completed silently, is refused
    (`dta_column_unknown_field`, reported by `lint_dta()` as
    `column_spec_invalid`), and the error lists the keys a column accepts and
    names the unknown key without printing its value (R's own "unused argument"
    error printed the whole value, in the language of the system).
    `validate_template()` no longer drops an unknown key from the columns of a
    dataset template before it lints them, so the same finding appears there
    and not first when a creation template imports the dataset. The bundled
    `gf_dataset.yaml` and `gf_smrnaseq` dataset template wrote `example:`;
    they write `examples:` now, as does any template or specification of your
    own that did the same.
  Qualification: REQ-SPEC-038, REQ-SPEC-039, REQ-RULE-038, REQ-TMPL-067 and
  REQ-TMPL-068, with OQ-SPEC-064 to OQ-SPEC-067, OQ-RULE-061, OQ-TMPL-160 and
  OQ-TMPL-161.
- **Breaking: the strict reading reaches dataset keys, rule arguments,
  top-level keys and assigned constraints.** What used to load, or to be read as
  something else, and is now refused:
  - A dataset takes exactly the keys of its type. A misspelt key (`colums:`)
    linted clean and then failed with R's own "unused argument" message, which
    printed the whole value; an abbreviation was completed by the builder
    (`desc:` for `description:`, `template_vers:`, `ty =` in
    `DTADataSetFactory()`, and `row_label:`, which only the lint remarked on,
    as missing row labels); a singular `file:` or `column:` was read as the
    plural; and a
    singular `rule:` or `column:` on a file dataset passed `lint_dta()` and was
    refused only by the builder. All are `dta_dataset_unknown_key` now, naming
    the key without its value; `lint_dta()` reports `dataset_field_unknown`, and
    `validate_template()` does for a dataset template, whose option `target`
    that names no dataset key it reports as `target_invalid`.
  - `DTARuleFactory()` completed `ty` to `type` and `i` to `id`. An argument
    name that is not written exactly is refused (`dta_rule_unknown_argument`).
  - A specification holds `metadata`, `containers` and `datasets` and nothing
    else: any other top-level key, which `lint_dta()` only warned about, is an
    error (`document_field_unknown`), so `dta_from_list()` and
    `read_dta_from_yaml()` refuse the specification. The sections are read by
    their exact names, so `datasets_old:` is no longer built as `datasets:`,
    and a single dataset or a list of columns passed as a specification no
    longer builds an empty one (`dta_document_unknown_key`): read it with
    `read_dataset_from_yaml()` or `dta_dataset_from_list()`. A key of your own
    at the top level (a YAML anchor block such as `x-common:`) is refused like
    any other: define the anchor where it is first used instead.
  - A constraint list assigned to `rule@constraints` is held to the keys,
    scopes and types of the constructor and is stored as assigned. An alias
    (`not_both`, `implies`) or an unknown type assigned this way was stored and
    never evaluated, so the rule passed on data that violates it
    (`dta_group_constraint_unsupported_type`; the same for a factor or a named
    value holding the word). Each assigned constraint needs its `id`
    (`dta_group_constraint_missing_id`).
  - A group-condition scope must be the plain word `any` or `all`, at
    construction and in YAML too: a mapping, a list, a factor or a named value
    holding `all` (`left_scope: {x: all}`) was stored as written and read as
    `any` (`dta_group_constraint_invalid_scope`; the message shows a scope only
    where it is one plain word). A constraint `type` given as a list or mapping
    is refused (`dta_group_constraint_unsupported_type`).
  - The editor schema of a template library accepts only the keys of a
    dataset, a column and a row label, and no columns or rules on a file
    dataset.
  Qualification: REQ-SPEC-041, REQ-SPEC-042, REQ-RULE-039, REQ-RULE-040,
  REQ-TMPL-075 and REQ-TMPL-076, with OQ-SPEC-069 to OQ-SPEC-071, OQ-RULE-062,
  OQ-RULE-063, OQ-TMPL-173 and OQ-TMPL-174; REQ-CONT-026 changes with
  `document_field_unknown`.
- **Breaking: the strict reading reaches file entries, the mappings nested in
  `metadata:`, the dataset entries of a creation template and keys written
  twice.** What used to load, and is now refused:
  - A file entry takes `type` and the arguments of its type, written exactly.
    `typ: csv` or `t: csv` linted clean and built, and `file:` was read as
    `filename:`; with a further misspelt key (`delimeter:`) the build failed with
    R's own "unused argument" message, which printed the value. Such a key is
    `dta_file_unknown_key` now, also in `DTAFileFactory()` (which still takes
    its arguments by position), and a missing or unsupported `type` is
    `dta_file_type_invalid`. `lint_dta()` judges every file entry
    (`file_field_unknown`, and the new `file_type_invalid`).
  - `receiver`, `supplier`, their `affiliation` and `contacts`, `transmission`,
    a `version_history` record and a contact in `authorized_for_corrections`
    take only the keys `DTA_YAML_GUIDE.md` lists. A misspelt `receiver.nme`,
    `supplier.contcts` or `transmission.frequncy` linted clean and built. **A key
    of your own there, which `transmission` was documented to keep, is refused
    too** (`transmission.method`, say; `dta_metadata_unknown_key`, `lint_dta()`:
    `metadata_invalid`), and so is a value of the wrong shape
    (`dta_metadata_invalid_shape`): `affiliation: ""`, an `affiliation` written
    as a string, `contacts: ""` and a contact written as a string used to build
    and then failed when a document was exported. Both hold for a property
    assigned to a `DTAMetaData` object. Put free text in `sections:`.
  - An entry of a creation template's `datasets:` takes only the keys of its
    kind, a `patch:` only `columns`, `remove_columns`, `add_columns`,
    `modify_columns` and `set`, and `options:` only the ids of the imported
    dataset template. `descripton:`, `patch: {remove_column: [A]}` and an
    unknown option id were dropped without a finding; `patchh:`, `templatex:`
    and `removed: true` were read as `patch:`, `template:` and `remove:`.
    `validate_template()` reports `dataset_entry_unknown_key`,
    `patch_unknown_key` and `dataset_option_unknown`, and creating a document
    fails. A patch entry without an `id` now names the keys it writes.
  - A party profile takes `kind`, `id`, `version`, `role`, `label`,
    `description`, `date`, `affiliation` and `contacts`. `contactss:` was read as
    `contacts:`, `affiliaton:` and a `contacts:` written as one mapping were
    dropped. These, and a misspelt affiliation or contact key, are
    `party_profile_invalid`. A slot or option target naming an unknown key below
    `metadata.receiver`, `metadata.supplier` or `metadata.transmission` is
    `target_invalid`; a contact is still addressed by position
    (`metadata.supplier.contacts.1.email`).
  - A key written twice at the top level of a specification given as an R list,
    or in its metadata and the mappings nested there, a dataset, a column, a
    rule, a file entry or a container, is refused (`key_duplicate` or, below
    `metadata:`, `metadata_invalid` in `lint_dta()`; `dta_duplicate_key` in the
    builders). `list(datasets = list(), datasets = list(x))` built a document
    without a dataset. (A YAML file was already refused.)
  - The editor schema of a template library accepts only these keys.
  Qualification: REQ-SPEC-043, REQ-SPEC-044, REQ-META-024, REQ-TMPL-079 and
  REQ-TMPL-080, with OQ-SPEC-072, OQ-SPEC-073, OQ-META-024, OQ-TMPL-178 and
  OQ-TMPL-179; REQ-META-021, REQ-APP-022, REQ-TMPL-076, REQ-EXPORT-033 and
  REQ-EXPORT-034 change with them (OQ-META-021, OQ-APP-029, OQ-APP-032,
  OQ-TMPL-174, OQ-EXPORT-045, OQ-EXPORT-046, OQ-EXPORT-070, OQ-EXPORT-071).
- A validation result recorded before the import axis existed (no
  `result_version`), read from a persisted artifact or held in memory, is
  refused by `validation_errors()` (and so by `messages(source = "artifact")`
  of a tabular dataset) with a condition of class
  `dta_validation_details_outdated` instead of being migrated to "unknown";
  run `check(force = TRUE)` again.
- The app's Restore previous session reads back only a snapshot written by the
  version that is running (the snapshot carries `dtatools_version`); any other
  is refused with a message saying so. It no longer upgrades an old document or
  rebuilds it from its YAML text.
- **A check that cannot run is an error, never a pass. A specification that
  used to pass can now fail.** A column whose specification cannot be turned
  into a check lost every one of its value checks behind one warning, and the
  table was reported valid on data nobody had looked at. `check()` and
  `validate_table()` now report it as a finding of keyword `dta_check_not_run`
  (one per column, once for the scan, ahead of the other findings) and the table
  as not valid, in memory and streamed alike; the per-check report lists it as
  failed, `messages()`, `explain_messages()`, `inspect()` and the HTML report
  carry it, and the warning of class `dta_columnspec_schema_failed` stays as a
  hint at the cause. A column declared `type: SAS` with no type and no format,
  which used to build, lint clean and then lose its checks, is refused where it
  is built (class `dta_spec_bare_backend`), reported by `lint_dta()` as a
  `column_spec_invalid` error, and a YAML specification holding one no longer
  loads. A SAS structure built directly with a length and no type is still a
  valid object, and a column holding one is now an error at check time instead
  of being skipped. A bare `type: R` is unchanged: it validates as text.
- `validate_template()` no longer turns a `lint_dta()` that aborts into "no
  findings": over a creation template and over a dataset template it reports the
  error `lint_failed` with the cause, so `lint_template_repo()` fails on it.
- A table with a header and no rows is still valid (`ok` stays `TRUE`; see
  LIM-037 of the qualification register), but `check()` no longer says it
  "passed validation": the line reports the table as having 0 rows with no value
  check run, counting the tables with rows and those without when both are
  present, and the line of a dataset inside `check()` of a `DTA` and its
  `Validation PASSED` line add the number of such tables of the datasets that
  run checked. The row count is recorded in the validation index entry of each
  table.
- In the app, a packaging check that cannot be carried out is a state of its own,
  "not checkable", and never a pass. When `container_findings()` fails for the
  document the Delivery view reads "Packaging not checkable" instead of
  "Packaging conforms", a dataset whose content passed is not shown as passed in
  the dataset list, the validation summary button is not offered as a pass and
  the summary reads `VALIDATION INCOMPLETE`; a failure used to be read as "no
  findings".
- **Breaking: a file entry that lists several names means alternatives for one
  file, and its count is now judged.** `filename: [report.pdf, listing.pdf]`
  with `pattern: false` takes ONE file under either name; a literal entry's
  count is fixed at 1, and whoever expects two files writes two entries. What
  used to pass and now fails: a file dataset given a file under each of the two
  names passed, because the count of a literal entry was never judged, and now
  fails once, as the entry `report.pdf | listing.pdf` ("Expected 1 file(s)
  matching ..., got 2"); the same holds for a single-name literal entry that
  is given two files of one name. An entry with nothing delivered under either
  name used to be reported as two missing files and is now one failing target
  that says one of the names is expected. A pattern entry that lists several
  patterns is unchanged (each pattern with no file is still reported). A
  literal entry that sets only `min_number_of_files: 1` takes one file as well.
  Literal entries of one dataset that name a file in common compete for it
  (`load_delivery()` hands it to the first), so none of them is counted, as
  before: give each entry its own names, or use one pattern entry with
  `number_of_files`. The delivery summary lists a missing literal entry that
  names two files as `a.csv or b.csv`. The class help, the YAML guide and the
  README now say so, and the comments that promised a verdict per name are
  corrected. Qualification: REQ-FILE-048
  (OQ-FILE-074, OQ-FILE-075), REQ-FILE-041 widened to every entry.
- **Breaking: the file count of a tabular dataset is judged entry by entry
  where it can be.** It was judged only as one total (the sum of the entries'
  minimums to the sum of their maximums), so a surplus of one entry's files
  hid another entry's missing file: two chemistry files and no haematology file
  for two entries of exactly one file each passed. `load_file()` and
  `load_delivery()` now record the entry a table was loaded for (`handler` in
  its provenance record), and a dataset with two or more entries whose tables
  all carry that record is judged against each entry's own bounds; the finding
  names every entry out of bounds, and its numbers stay dataset-wide. A table
  assigned to the dataset directly has no record, and puts the dataset back on
  the dataset-wide total, as before; so does a table whose file another entry
  of the same kind (literal or pattern) takes as well, since `load_delivery()`
  hands such a file to the first of them. Qualification: REQ-VAL-042 (OQ-VAL-059);
  REQ-VAL-036 now says when the sum applies.
- `lint_dta()` reports a file name pattern that is not a regular expression
  (`lab_[0-9.csv`) as the error `file_pattern_invalid`. It used to abort with
  the regular-expression engine's own message once two datasets had pattern
  entries, and to report nothing for one. The same finding is given for a
  parsed list, a YAML file and a `DTA` object, and the file-name conflict scan
  is skipped while it stands. Reading a specification that holds such a pattern
  now stops at the read (class `dta_lint_error`) instead of at the first match,
  and `validate_template()` reports the template as `instantiate_failed` with
  the finding in its message (it was `lint_failed`). Qualification: REQ-SPEC-040
  (OQ-SPEC-068), REQ-TMPL-071 (OQ-TMPL-166); OQ-TMPL-162 now replaces the linter
  with one that aborts.
- `write_columns_to_json()`, `write_columns_to_yaml()` and `as_json_schema()`
  write a number with up to 15 significant digits. jsonlite rounded to 4
  decimals and yaml to 7 significant digits, so a bound of `0.123456789012345`
  was written `0.1235` (JSON, and the schema) and `0.1234568` (YAML) and read
  back as a different specification; any decimal of 15 digits or fewer now
  reads back bit for bit. A number computed with more digits is written to 15,
  except above `1.797693134862315e308` (the largest finite double included),
  which is written with 17 digits, so that a correctly rounding reader gets the
  double back (in a JSON file every number is then written with 17 digits).
  Qualification: REQ-EXPORT-050 (OQ-EXPORT-082).
- **The description of a rule follows the declared type of its columns.** A
  rule is evaluated on the table as its column specifications type it: a value
  a declared number cannot be read as becomes a missing value and is reported
  as an import error. The notes on non-numeric values said what happens to
  text -- "A value that is present but is not a number violates the rule" --
  and the notes on missing values told of an exception for a value that is not a
  number, so for every column a specification declares as a number the wording
  of the Word and Markdown exports, the template guide, the validation report
  and `explain_messages()` said the opposite of what the check does. A
  specification that passes validation cannot compare numbers in a text column,
  so this was the wording of every rule such a document showed. For a column
  declared as anything but text the description now says "A value in AGE that
  cannot be read as its declared type is an import error and counts as
  missing" (a range rule: "A value that cannot be read as the declared type is
  an import error and counts as missing") and leaves the exception out. A rule
  described without specifications, or over a column declared as text, reads as
  before. Qualification: REQ-EXPORT-036, with OQ-EXPORT-073 and the wording
  expectations that OQ-EXPORT-051, -056, -057 and -058 share rewritten.
- **A file that is not there, a header that cannot be read and an archive cut
  short are refused with classes of their own.** Arrow's refusals of an
  unreadable file reached the caller as the same unclassed `rlang_error` (out of
  `load_file()` of a file in memory) and `simpleError` (out of the scan that
  `check()` runs), so a caller could only tell them apart by matching message
  text. `load_file()` and `check()` now raise `dta_file_not_found` for a file
  that does not exist (so do `read_dta_from_yaml()`, `read_dataset_from_yaml()`,
  `lint_dta()` of a YAML path, `validate_file_stream()` and
  `cache_as_parquet()`), `dta_header_unreadable` for a delimited file
  whose first lines hold no usable header -- a binary file, an empty one, a row
  of the wrong width among the first rows, repeated names -- and
  `dta_archive_truncated` for a compressed archive that ends before its data
  does, in memory or streamed, naming the file; Arrow's message stays the
  condition's `parent`. The helper that gave bytes that are not valid in the
  file's encoding their class now gives these theirs too. A row of the wrong
  width further down a file is still refused without a class of its own.
  Qualification: REQ-ROBUST-015 and REQ-ROBUST-018 amended, with OQ-ROBUST-015
  rewritten (it asserted only `rlang_error`, which every package error carries)
  and OQ-ROBUST-019.

### Fixed

- App: an option of a dataset template that has no `default:` and gets no
  selection writes nothing. Before, it deleted what its `target:` or effect
  named, such as a column's permitted values, so values that should fail
  passed, and `validate_template()` reported nothing.
- App: a restored session sets a dataset whose saved table cannot be read
  back to pending and says so. Before, it kept its verdict, and the summary
  showed "VALIDATION PASSED" for data that was gone.
- `metadata_import_errors()` no longer reports a date that has been changed
  since loading. Before, a date corrected in the app's metadata editor kept the
  import notice and a failing metadata check until the document was saved and
  loaded again.
- App: opening the metadata form in edit mode no longer rewrites the
  document. Before, the values the fields reported on first rendering were saved
  as edits, which overwrote text typed in the Raw YAML editor and not yet
  applied.
- A delimited file whose header (or a run of empty lines before it) does not
  end within 64 MiB is refused with a condition of class
  `dta_header_too_large`. Before, a matrix header without a line end was read
  into memory whole before any size limit, also from a small gzip upload in
  the app.
- App: renaming a named condition in the grouped-condition rule editor moves
  every constraint that used it to the new name. Before, the constraint
  selectors lost the condition.
- App: **a constraint with an empty Left or Right is a save error that names
  it.** Before, such a row was left out of the saved rule and the save was
  reported as successful. A constraint row left entirely empty is still
  ignored.
- App: an uploaded specification (landing page and carry-over file) is judged
  by its name (`.yaml`, `.yml`) and its size before anything reads it; the
  limit is `options(dta_app.max_spec_bytes)`, 5 MB by default. Before, any
  dropped file up to the upload cap was read, parsed and sent back in the
  failure dialog.
- App: a failing autosave is reported (one notification per outage, the reason
  in the log) instead of swallowed. The snapshot is written beside the old
  one, read back and renamed over it, so a write that dies half-way keeps the
  last good state. A bound table that cannot be written fails the autosave;
  before, the snapshot was saved without that table.
- **Qualification: the scale generator wrote a nine-character subject id at row
  10,000,000**, so the largest tier reported a column-specification error that
  nobody had injected.
- `validate_template()` no longer warns "Dropping … parent entry with a missing
  or empty id" for a creation template that has `variants:` beside
  `options: {add: …, modify: …}`.
- `validate_template()` now checks the `target:` and effect paths of variant
  options written with `options: {add: …, modify: …}`. They were skipped.
- An option effect written as one operation instead of a list of them
  (`<choice>: {path: …, value: …}`, `effects: {set: …}`, or `effects_all:` as a
  single mapping) is now applied. It was ignored without a message, and took the
  place of the option's `target:` as well.
- **`inspect()` of a streamed table agrees with `check()`.** A table held lazily
  is untouched text that `check()` types batch by batch, and `inspect()` and
  `explain_messages()` re-read it as text before recomputing the rows a rule
  failed on. With AGE declared as a number, a range of 18 to 65 and the values
  30, abc and 70, `check()` counted one violation (row 3: abc is an import error
  and a missing value) and `inspect()` listed rows 2 and 3; with 1.50, 1.5 and 2
  in a unique AMOUNT, `check()` counted a duplicate and `inspect()` found no
  failing row, and `explain_messages()` said "No offending rows were captured".
  `inspect()` now types what it reads back by the column specifications, as the
  scan does, for the rule rows and for the row context of a column-specification
  or an import message alike. Qualification: REQ-STREAM-026 (OQ-STREAM-033).
- **`inspect()` no longer stops at a rule the table cannot answer, and no longer
  reports it as a rule with no failing rows.** For a rule that names a column
  the table lacks, `check()` reports "could not be evaluated"; `inspect()` raised
  the evaluator's refusal for an IF/THEN rule, which ended every message of the
  delivery behind it (`explain_messages()` swallowed it and printed no detail at
  all), and gave 0 failing rows for a range, a uniqueness and a group rule,
  which reads as a pass. It now returns a record with no failing-row count and
  a reason for each kind of rule, and `explain_messages()` gives the reason in
  place of "No offending rows were captured" (so it does for a table held as
  a one-shot stream already read to its end, which `inspect()` cannot re-read
  and which got that sentence too).
  Qualification: REQ-STREAM-027 (OQ-STREAM-034).
- **The summary of the violations of a streamed scan no longer depends on
  `max_errors`.** `summarised_error` (the first row, last row and count of each
  group of violations) was built from the head the scan kept, so once more than
  `max_errors` violations occurred it under-counted every group and left the
  later ones out, and with `max_errors = 0` it was missing, where the summary of
  a table in memory is exact at any cap. It is now the summary of every
  violation, folded over the retained head and the spilled parts one part at a
  time. A group is a distinct bad value, so the summary holds at most as many
  groups as the larger of `max_errors` and 10000; a group it holds is exact, and
  when groups were left out it carries `truncated` and `unsummarised_errors`.
  Qualification: REQ-STREAM-028 (OQ-STREAM-035).
- **`inspect()`, `explain_messages()` and the validation report read a streamed
  table once, not once per message.** For a column-specification or an import
  message `inspect()` opened a scanner and read the table from the first row to
  the message's row, so the cost of a report grew with the number of messages
  times the number of rows. The rows all the messages of a table are about are
  now picked out in one pass. Measured on a 1,000,000-row delivery with 300
  messages: `inspect()` took 60 s before and 1.4 s after, and
  `write_validation_report()` 63 s before and 2.2 s after.
- **Bytes that are not valid UTF-8, met when a streamed table is read back, are
  refused with `dta_encoding_invalid`.** `write_table_to_file()` (which reads
  every column, so it meets bytes in a column no specification declares, which
  the scan does not read) and the read-back of `inspect()` gave Arrow's own
  error. `explain_messages()` and `write_validation_report()` swallowed it: the
  report was written without that dataset's detail and showed values that are
  there as missing. Both now stop with the same class (and so for an archive cut
  short, `dta_archive_truncated`), and the report is not written. `tables()` and
  `get_table()` return the lazy table as it is, so converting it is the caller's
  own read. The scan still does not read a column nothing declares; the column
  is reported as undeclared, so no verdict is clean on account of it (LIM-038).
  Qualification: REQ-ROBUST-018 (OQ-ROBUST-019).
- **A row of the wrong width among the first rows of a file, holding bytes that
  are not valid text, no longer stops in a base-R error.** `grepl()` on Arrow's
  message, which quotes the row, ended in "input string 1 is invalid" in place
  of the refusal naming the file. It is now `dta_header_unreadable`, with the
  bytes spelled out in the message.
- **SAS files read correctly with haven 2.6.0.** haven 2.6.0 no longer reads
  compressed files, so every `.sas7bdat.gz` and `.xpt.gz` delivery failed with a
  read error. It also believes the observation count in the header of a version 8
  transport file outright: a count above the rows stored turned the padding into
  empty rows, and one below them cut rows off, which could then come back as
  blank ones. DTAtools now unpacks a compressed file itself and keeps that count
  from haven, counting the rows from the file's layout as before. Both happen in
  a temporary copy in `tempdir()` that is removed once read. haven 2.5.2 and
  later remain supported.
- **A PDF that came from a fallback backend now says so.** `write_dta()`,
  `write_dta(template = )` and `write_dataset_metadata()` (and
  `write_template_guide()`) convert a Word document to PDF with the first
  backend that works: Word, then LibreOffice, TinyTeX, pandoc. When Word failed
  on the day, the PDF came from TinyTeX or pandoc without a word, although those
  two routes re-typeset the document and leave out the running page header and
  footer. The fallback is kept (many machines have only TinyTeX), but it always
  warns now, whatever `quiet` says, with a condition of class
  `dta_pdf_backend_fallback` that names every backend that failed with its
  reason, the backend that made the file and, for TinyTeX and pandoc, that the
  header and footer are not in it; the condition carries `used`, `failed` and
  `furniture_lost`. A machine whose only backend is TinyTeX or pandoc is not
  warned. The qualification report's PDF keeps such a fallback result and
  records it in the run log.
- **A template's unrendered block placeholders and broken `{#DATASETS}` markers
  are always reported.** They were reported only with `quiet = FALSE`, and
  `write_dta(template = )` and the app's Word export both pass `quiet = TRUE`,
  so a template with a typo such as `{COLUMN_SPECS:ADLS}`, a block inside a
  table cell or an unclosed region produced a document with the literal text in
  it and no warning. The warning (class `dta_template_blocks_unrendered`, plus
  `dta_template_region_malformed` when a region marker is among the leftovers;
  both carry the `tokens`) is raised whatever `quiet` is: `quiet` no longer
  silences it, only the progress message. The warning for an inline placeholder without a value
  now has its own class, `dta_template_placeholders_unresolved`. The app shows
  both to the user as a notification and still delivers the document. The
  internal functions behind this no longer take a `quiet` argument.
- **An open maximum number of files is no longer exported as a range ending at
  0.** A file entry with a minimum and no maximum (`min_number_of_files: 2` only)
  accepts any number of files from the minimum up, as `check()` and `print()`
  already treated it, but the Word, PDF and Markdown documents printed
  "2 to 0" in the file table, and "3 to 1 files are expected" for a dataset with
  such an entry next to a single file. They read "2 or more" and "3 or more
  files are expected for this dataset in total". A failure to read the count of
  a file entry is an error now and is no longer turned into 0.
- **The qualification verdict is no longer a PASS when nothing was executed.** A
  run with no test case that passed (`stages = character()`, or a filter that
  selects only skipped cases) read `PASS (PARTIAL)`, printed as a success, and
  the CI gate accepted it. Its verdict is `NOT EXECUTED`, and
  `.github/scripts/qualification_verdict.R` now fails on every verdict that does
  not begin with `PASS`, not only on `FAIL`.
- **The qualification report names the hash manifest it asks the auditor to
  check.** The report is written before the manifest name was recorded, so every
  report's evidence inventory read "Verify with `sha256sum -c ` from the bundle
  directory" with no file in it.
- **A dataset template that no longer builds is reported by the template guide
  with its cause.** The guide read every failure of the dataset-template build
  as "no template to compare with", so a dataset template rejected by the strict
  specification reader (a misspelt column key, columns on a file dataset) lost
  its change marks, or its cause, without a word. Each way that build can fail
  is now a row of the guide's problem list with the reason, and
  `write_template_guide()` warns with class `dta_template_guide_problems`
  whenever the guide of a template lists a problem, not only when its own
  sample could not be built.
- **A template with a required party slot can be guided, tracked in the history
  and rebased.** `validate_template()` fills a `required: true` party slot with
  the first profile the slot accepts and passes the template, but the template
  guide, the version history in the template picker and the rebase built it
  with no selection, so the guide showed "A sample DTA could not be built" and
  no Datasets chapter, every history entry showed "Party slot ... is required",
  and every rebase stopped at "Could not build target template". All four now
  use one selection function (`dta_template_party_dry_selections()` in the
  app's `party_profiles.R`; the validator's private copy is gone). A rebase
  builds its ancestor and target with that stand-in profile, which the
  document's author did not choose, so the fields a required party slot fills
  (`supplier.*` or `receiver.*`) are listed in the plan's `not_rebased` table
  instead of as changes or conflicts: the document keeps its own supplier, and a
  document made before the slot existed is not handed one. A rebase of a
  template whose vocabulary slot has a `min:` its default does not reach
  stopped the same way ("requires at least 1 selection") and is fixed with it.
- **A child template can no longer change the permitted values of a sealed
  column through a vocabulary slot.** The seal compared the template's
  definition, which a slot never changes (it replaces the column's `values` and
  drops its `values_from` when a document is created), and the paths an option
  or party slot writes, so a deviation template could add `vocabulary_slots:`
  on a column its ancestor had sealed and the validator reported nothing. A
  slot on a sealed column, on its `values` or `values_from`, or on a dataset or
  column list containing it, is now `sealed_violation`, also when it comes
  from a mixin; a seal on another field of the column, or on a column whose id
  merely begins like it (`Wt` and `Wt. (kg)`), does not catch it.
- **A rebase writes a list of records (a supplier's contacts) by position.**
  `supplier.contacts.1.email` was written as an element literally named `"1"`:
  a changed contact email appended a second, nameless contact holding the email
  and left the old one unchanged, and a contact the new template version added
  became a record named `"2"`. `list_set_path()` now reads a digit key as a
  position when the list it is looked up in has no names, appends at the next
  position, removes a record whose last field is removed, and refuses a write
  that would leave a gap with a condition of class `dta_list_path_gap`;
  `list_get_path()` reads such a key by position too. `rebase_apply()` writes
  what the target has in the order the target lists it (ascending positions,
  the fields of a record as the template declares them, so more than nine
  records are one list) and what it dropped last, from the highest position
  down. A record is still rebased field by field, and records are matched by
  position: a document that lacks an earlier record the template still has
  cannot take a later one and the rebase fails with that message.
- **An option that targets a field of a listed record writes into that
  record.** `target: metadata.supplier.contacts.1.email` used to append a
  record named `"1"` when it was answered. It now writes the first contact's
  email, and an option nobody answers keeps the template's own value there (its
  default is read back from the same position).
- **The version history no longer reports the stand-in profile as a change.**
  A template with a required party slot is built with a stand-in profile on both
  sides of a comparison, so narrowing the slot's `profiles:` (which moves the
  stand-in) or adding the slot showed `supplier > affiliation > name` as a
  change of the metadata. The slot's own change is one line of the Template
  area; the supplier or receiver it fills is left out of the comparison.

Qualification: REQ-EXPORT-047 to REQ-EXPORT-049, REQ-CORE-014, REQ-CORE-015,
REQ-TMPL-070 and REQ-APP-066, with OQ-EXPORT-078 to OQ-EXPORT-081,
OQ-CORE-014, OQ-CORE-015, OQ-TMPL-164, OQ-TMPL-165 and OQ-APP-085; the case
OQ-CORE-004 now also tries the statuses `error` and `file_error`.

Qualification (templates): REQ-TMPL-021 now covers vocabulary slots, REQ-TMPL-072
to REQ-TMPL-074 are new, with OQ-TMPL-167 to OQ-TMPL-172.

## [0.30.0] - 2026-11-25

### Added

- `create_template_repo()` writes two JSON Schemas to `schemas/`
  (`dta-template-library.schema.json` for the four template file kinds,
  `dta-app.schema.json` for `dta-app.yaml`) and a `.vscode/settings.json` that
  points the Red Hat YAML extension at them, whatever `examples` says. The
  editor then marks a wrong `kind`, an unquoted `version`, a misspelt key, an
  invalid `role` and the wrong shape of options, slots and vocabulary columns
  while a template is written. The schemas check the shape of one file only;
  `validate_template()` stays the authority. The generated `README.md`
  documents where the two differ. `jsonvalidate` is a new suggested package,
  used only by the tests.
- **File-name forms of the study tokens.** `${study.id_underscore}` and
  `${study.protocol_id_underscore}` are the study ID and protocol ID with every
  hyphen written as an underscore and nothing else changed, so `1001-0190`
  becomes `1001_0190`. They work wherever `${study.id}` and
  `${study.protocol_id}` do -- in a dataset body, including a `filename:` and
  its pattern, and in the document metadata -- are escaped inside a regular
  expression in the same way, and fail in the same way when the document has
  no value for the identifier. The study identity stored in the document keeps
  its hyphens. `validate_template()` treats them as known placeholders, counts
  one as a use of the study field it comes from (`study_token_unanswered`),
  and names the stand-in as the token writes it (`STUDY_ID`) when a dry run
  fails on it; the template guide spells them out.
- A specification's `metadata:` now records which DTAtools release wrote it, in
  a new `dtatools_version` field (new last argument of `DTAMetaData()`). The
  app sets it every time it writes the specification as YAML, which is a save
  and also the text shown in its YAML editor and an exported file, so it names
  the release that last wrote the document; a file the app has not written has
  none, and nothing is filled in retroactively. It is machine-owned like
  `template`: a template can neither set nor carry it over, it never shows up
  as a change in a version summary or a rebase, and the linters accept it only
  as a bare version number. A document with no other metadata is not stamped.
  A DTAtools release older than 0.30.0 rejects the field as an unknown metadata
  key, so a file the app has saved is not readable by one until the line is
  deleted.
- **Bytes that are not valid in a delimited file's encoding are refused with a
  condition class of their own, `dta_encoding_invalid`.** For UTF-8, the
  encoding such a file is read as unless its handler declares another, the
  refusal was Arrow's: an `rlang_error` out of `load_file()` and a `simpleError`
  out of the scan that `check()` and `validate_file_stream()` run over a lazy
  table, the same kinds of condition a row of the wrong width or a truncated
  archive arrive as, so a caller could tell them apart only by matching message
  text. `load_file()` now raises `dta_encoding_invalid` for such bytes in a
  column it reads, and `check()` and `validate_file_stream()` for those their
  scan reaches further down (naming the file where there is one), with Arrow's
  message, which locates the bytes, as the condition's `parent`. A header that
  is not valid UTF-8, in a tabular or a matrix dataset, used to stop in a bare
  base-R "invalid UTF-8" error that named neither the file nor the column; it is
  now refused, naming the file, with the same class. A file declared in another
  encoding is refused with it too, by the in-memory reader and by the lazy one.
  A row of the wrong width and a truncated archive are refused as before and do
  not carry it. A declared encoding that iconv does not know is now refused by
  the in-memory reader as the lazy one already refused it, as
  `dta_encoding_unsupported` naming the file and the encoding, instead of by a
  base-R error. Two gaps remain: the scan reads only the columns the validation
  uses, so bytes in a column nothing declares are not met by it, and `tables()`,
  the exports and the report writer still meet Arrow's own error for such bytes
  in a lazily held table. SAS transport and SAS7BDAT files keep their own
  classes. Documented under `?load_file`, `?check` and `?validate_file_stream`;
  qualified by `REQ-ROBUST-018` and `OQ-ROBUST-018`.

### Changed

- **DTAtools now requires S7 1.0.0 or later, and R 4.2.0 or later.** S7 1.0.0
  (CRAN, 2026-11-19) renamed the first argument of `new_object()` and the
  attribute in which an object keeps its class, and itself needs R 4.2.0. The
  lockfile and the Connect manifest record S7 1.0.0, and CI no longer pins S7
  to 0.2.2. An object saved with `saveRDS()` by this version can no longer be
  read under an S7 older than 1.0.0; objects saved by earlier versions are read
  and upgraded as before.
- **A range rule given both `range` and `min`/`max` is refused** (condition
  class `dta_rule_range_conflict`); `range` used to be ignored without a word
  when `min` and `max` were both given. A
  lower bound greater than the upper bound now carries the class
  `dta_rule_invalid_range`.
- **The rule editor writes the engine's normal form of an operator.** Saving a
  rule written with `range: [lo, hi]` stores `min: lo` and `max: hi`, `equal`
  becomes `equals` and `not_equal` becomes `not_equals`. The test is the same;
  only the spelling in the saved YAML changes, on the first save of such a rule.
- **A vocabulary slot with no `default:` that the author leaves empty now builds
  its column with no permitted values.** The options dialog reports a control
  holding nothing the same way whether the author cleared it or never filled
  it, so such a slot used to leave the column bound to the dataset template's
  whole vocabulary and now removes that list check, as "None" does. Give the slot
  `min: 1` to keep the column constrained; the document is then not created
  until a term is chosen. No bundled template is affected.
- **The template-repository guide and the `private-templates` vignette now say
  that the CI file only gates a merge when the check is required.** The app
  reads the deploy branch (`#main` in `DTATOOLS_TEMPLATE_SOURCES`), so a merge
  is a release, and the generated GitHub and Bitbucket pipelines run on pull
  requests (a Jenkins job runs when its own trigger says so) but cannot stop one
  by themselves. Both documents tell a library owner to make
  `validate-templates` a required check on that branch, and say that a Jenkins
  build only counts for Bitbucket's merge check when Jenkins reports its build
  status back. The generated CI files are unchanged.

### Fixed

- **The rule editor changed a long decimal by one unit in the last place on
  Apple-silicon Macs.** R's own `as.numeric()` is not correctly rounded there,
  so a number such as `123456789.12345679` came back from the Value box as the
  next double up when only the operator had been changed. The box is now read
  by the same correctly rounded parser the rule phrasing already uses
  (`jsonlite`), after the text has been rewritten in JSON's number grammar so
  that every spelling the editor accepted before (`+5`, `5.`, `.5`, `007`,
  `1E5`) is accepted still.
- **Ten classes could not be built under S7 1.0.0.** They passed their
  parent to `new_object()` by the name `.parent`, which S7 1.0.0 no longer
  has: constructing a file handler, a dataset, a column structure or a rule
  failed with `argument "_parent" is missing`. The parent is now passed by
  position, which every S7 version accepts.
- **`upgrade_dta()` and the upgrade the entry points run by themselves saw
  nothing to do under S7 1.0.0.** The class an object was saved with is read
  and re-stamped through S7 instead of through the attribute `S7_class`, which
  S7 1.0.0 stores as `_S7_class`; an object restored from an older version is
  detected as stale and upgraded as it was before.
- **Removing a container, or clearing a file entry's container reference,
  failed under S7 1.0.0** with `invalid type of argument[3]: 'symbol'`: S7
  1.0.0 stores an unset (`NULL`) property as a symbol, which the document's
  container check read as a container id.
- **`names`, `print` and `labels` no longer leave placeholder objects in the
  package namespace** (S7 1.0.0 creates them for every method registered on a
  base generic; the package now removes them when it is built).
- The app no longer shows a dataset as passed, and its validation summary no
  longer reads "VALIDATION PASSED", while a table bound to it has not been
  validated. One validated table was enough for the status map to call the
  whole dataset passed: after a second file was uploaded, a file replaced or a
  delivery added to a dataset that had already passed, the next check of any
  other dataset turned it green again and offered the certifying summary,
  although "Loaded files" still listed the new table as not validated yet. A
  dataset now reads "pending" until every table bound to it has been
  validated; a failing table still reads "fail".
- **A range rule with only a minimum or only a maximum can be saved in the
  app.** A blank Minimum or Maximum box is now an open side, saved as `-.inf`
  or `.inf`, and the rule reopens with that box blank; before, the save failed
  with a type error. A range rule whose minimum equals its maximum was refused
  and is now accepted.
- **The metadata of a `DTA` saved by an older release is upgraded by the entry
  points.** Such a `DTA` (saved with `saveRDS()`) has metadata without the
  properties added since, and the check that decides whether a document needs
  upgrading looked only at the document and its datasets, so no entry point
  noticed: the metadata could not be read or written until `upgrade_dta()` was
  called by hand. The check now looks at the metadata too. The app was not
  affected, because it upgrades a restored session unconditionally.
- **"None" in a vocabulary slot of the "Create from template" dialog now does
  what it says.** Emptying a slot (the **None** link, or clearing the chips)
  showed "0 of n selected", but the document still came out with every term of
  the vocabulary the template had bound the column to, which is more terms than
  the default the author had just cleared. An emptied slot and a slot nobody
  had touched were reported as the same "nothing to do", so the column kept its
  `values_from:` binding. The column is now built with no permitted values at
  all (no `values:`, no `values_from:`, nothing else about it changed), so no
  value is checked against a list; this holds for an imported dataset template,
  an inline dataset and a matrix row label. A slot with `min:` above 0 still
  refuses to create the document while it is empty, and the dialog stays open.
- **An `open` vocabulary slot given only the author's own terms no longer adds
  the whole vocabulary.** Typing `UNSCHED` into an open slot and selecting
  nothing else produced every term of the vocabulary plus `UNSCHED`, even the
  terms the slot's own `include:` had left out of its menu. The column now gets
  exactly `UNSCHED`.
- **A rule opened in the app's rule editor and saved without a change keeps its
  meaning.** The editor modelled a clause as one row per column, with one
  operator and the value as a number-or-text guess, and rewrote what it could
  not show. `VISIT: {not_equal: SCREENING}` was saved as `equals`, the opposite
  test; `LBORRES: {range: [0.5, 40]}` as the text `0.5, 40` (the spec check
  then refused the save on a numeric column); a column with
  `{greater_equal: 18, less: 65}` lost its second operator, and two rows for one
  column overwrote each other; a Char column's `"001"` and `"007"` were saved as
  the numbers 1 and 7, so `in: ["001", "002"]` could no longer select any row
  and the rule could never fail; `"1.50"` became 1.5, and `"Smith, John"` was
  split into two values. The editor now shows one row per column and operator,
  keeps the value of a row you did not touch exactly as it was (type and
  spelling; the operator is saved in its normal form, see Changed), reads a row
  you changed by the declared type of its column (a number for a numeric
  column, text for any other; greater, less and between always read a number,
  except on a date column, where the text of the date is kept), and takes a
  quoted list (`"Smith, John", Doe`; a missing value is `~`). A rule it cannot
  show faithfully (an operator it does not know, or two spellings of one
  operator on one column such as `range` with `min`) is not opened and says
  why, instead of being rewritten, and the same operator twice for one column
  is an error on Save, not an overwrite.
- **A value the rule editor cannot read is refused, not dropped.** A range
  rule's minimum of `0,5` (a decimal comma) was saved as no minimum, a between
  row such as `18 - 65` vanished from the rule, `0,5, 10` became the bounds 0
  and 5, and `empty` took any word to mean true; a row with a value and no
  column, or a grouped row with a column and no condition name, was skipped, and
  a blank Value box was saved as an empty text. Each is now an error on Save
  that names the text (a grouped row without a condition name has none, so it
  names its column), and the rule is left as it was. A blank Value box of an
  `empty` row is still read as true. Decimals are written with a point. A range
  rule's bounds are kept as they were (`max: 100000` is not rewritten as
  `100000.0`).
- **The qualification case `OQ-ROBUST-012` can now fail.** It is the only case
  for `REQ-ROBUST-012` (bytes that are not valid in the declared encoding "shall
  be reported rather than silently reinterpreted"), and its assertions accepted
  every outcome the case could produce, including a reader that replaced the
  bytes with U+FFFD and validated the delivery clean, so the requirement was
  recorded as verified whatever `load_file()` and `check()` did with them. The
  case now accepts an error condition, or a table whose verdict is not ok, with
  a message naming the row and column `ID`, and whose stored ID is the delivered
  bytes unchanged, and nothing else. It runs on the in-memory and the streaming
  reader, with the bytes in the only row and in a row after the streaming
  reader's first read block (where the refusal comes from `check()`), and reads
  a delivery of valid multi-byte text through both as a control, so a refusal
  can be attributed to the bytes. The package is unchanged: it refuses the bytes
  today.
- **A rule's `pattern` no longer matches an empty string.** The documented
  behaviour (a missing value and an empty string do not match a pattern) held
  for a missing value only: `""` matched `^$`, `.*` and every other expression
  that accepts nothing, as an ordinary text. A pattern now matches neither an
  empty string nor a missing value (`NA`, `NaN`), whatever the expression, in a
  `condition` and in a `then`, in a table held in memory and in one scanned in
  batches. **Specifications that relied on the old behaviour now fail:** a
  `then` pattern such as `^[A-Z]*$` or `.*` used to accept an empty string and
  now reports it, exactly as it already reported a missing value, and a
  `condition` pattern no longer puts such a row in scope. Files are not
  affected by the empty string itself, because an empty field is read as
  missing; the change shows in a table whose columns hold a literal `""`, such
  as a data frame handed to `check()` or `rule_check_col_condition()`. To test
  for a missing or empty value, use `empty`. Text of spaces only stays text for
  `pattern`. A column's own `pattern` is a different check and is unchanged.
- **A rule's `pattern` now matches a number as its plain decimal text.** It
  matched a number as R's `as.character()` writes it, in scientific notation
  for round and small values: `100000` was `"1e+05"` and `0.00001` was
  `"1e-05"`, so `^100000$` did not select a double 100000 but selected the
  integer 100000, and a column read as `SAS Int` and the same column read as
  `SAS Num` reached different verdicts. A number in a numeric column is now
  matched as `100000` and `0.00001`: a whole number is written out in full,
  whatever its size, and a fraction keeps at most 15 significant digits (so a
  fraction that needs more can read as a whole number, as it does for a
  column's own `pattern`, which already used this text). A pattern written
  against the exponent form (`^1e[+]05$`) no longer matches. The rule reading
  guide in the exported documents, `DTA_YAML_GUIDE.md`, the vignette and the
  README now say what a pattern does with an empty, a missing and a numeric
  value.
- **A column's own `pattern` no longer misreads a `bit64::integer64` column.**
  The plain decimal text it matches a number against wrote an `integer64`
  value as `"0"` (the arithmetic read the 64-bit integer's bits as a double),
  so a valid `integer64` value was reported as breaking `^100000$`. An
  `integer64` value is now written exactly, as the rule operator `pattern`
  writes it.
- **Two qualification cases and one app test can now fail.** None of them
  changes what the package or the app does.
  - `OQ-ROBUST-003` (a delivery that is not readable as the declared format
    "shall raise a condition rather than validate as an empty or partial
    table") also passed when the delivery was read and given any verdict that was
    not exactly `TRUE`, and when it produced no table. `OQ-ROBUST-013` (a
    truncated compressed delivery) also passed when it produced no table, on an
    archive of four lines cut after its header and the start of its first row, a
    cut that left nothing a reader could validate. Both now accept one outcome,
    an error condition from `load_file()` or `check()`, on the in-memory and the
    streaming reader. `OQ-ROBUST-003` holds binary content and 3000 good rows
    followed by a row of the wrong width, which is where a reader that stopped
    would hold a partial table; `OQ-ROBUST-013` holds an archive of 20000 rows cut
    in half, of which over a thousand complete rows can still be read by base
    R, so that a refusal cannot be put down to an unreadable start. Each is
    held against a twin that is read in full, so a refusal can be attributed to
    the content.
  - The app test of the sidebar's `suspendWhenHidden` contract read the setting
    back with `outputOptions(output, id)`, which under `shiny::testServer()`
    returns `NULL` for every output, so it passed whatever the app asked for. It
    now records the `outputOptions()` calls the server makes and asserts the
    exact set of outputs told `suspendWhenHidden = FALSE`: the sidebar's, the
    two Delivery flags, and the outputs inside the modal dialogs. `edit_gate`,
    which the app opts out with the sidebar, was not named by the old test at
    all.
- **Three qualification cases were added and five were strengthened.**
  `OQ-CONT-064` pins that the metadata of an object saved by an older release
  is upgraded by the entry points (`REQ-CONT-029`), `OQ-VAL-054` that a column's
  `pattern` reads a `bit64::integer64` column correctly (`REQ-VAL-009`), and
  `OQ-APP-084` that the rule editor refuses a value left in a row whose column
  was cleared, an `empty` row given a word it cannot read as true or false, and
  a grouped row whose condition name was cleared (`REQ-APP-064`). `OQ-APP-082`
  also covers a rule with an operator the editor does not know. `OQ-APP-078`
  and `OQ-APP-081` failed to notice an editor that did not open or a Save that
  did nothing, and now fail on both; `OQ-TMPL-151` compared only the id and the
  type of a column, where `REQ-TMPL-065` says nothing else about it changes,
  and now compares every property. Strengthening `OQ-APP-080` showed that the
  rule editor's refusal of a list did not quote the list it refused, as
  `REQ-APP-064` says it does: a list with a double quote that is never closed,
  text after a closing quote and a quote inside an unquoted value are now
  refused with the text named. That message is the only change to the app in
  this entry.
- **The documentation was corrected where it contradicted the code.**
  `DTA_YAML_GUIDE.md` said that a missing value in a `then` clause is a
  violation under every operator; a missing value satisfies `empty: true` and
  `not_in`. The template-authoring skill said that the errors of `lint_dta()`
  never appear as rows of their own in `validate_template()`'s result; for a
  dataset template they do, with the linter's severity, and the skill and the
  template repository's README now list the places where the JSON Schemas and
  `validate_template()` differ, among them that a misspelt key inside an
  option, a party slot or a vocabulary slot is marked by neither. The help of
  `validate_template()` gave two `lint_dta()` codes as errors only. The
  `private-templates` vignette listed neither the schemas nor
  `.vscode/settings.json` among the files `create_template_repo()` writes, and
  said `examples = FALSE` writes only the README, `.gitignore` and CI files.
  The installation sections state the requirement of R 4.2.0 and S7 1.0.0, the
  operator tables name the accepted spellings `equal` and `not_equal`, and the
  README and the site say what a range rule does with an open side, equal
  bounds and `range` next to `min` or `max`.

## [0.29.0] - 2026-11-23

### Added

- `create_template_repo()` writes an agent skill to
  `.claude/skills/dta-template-authoring/` (new argument `agent_skill`,
  default `TRUE`). It gives coding agents the working method for a template
  library: a layered layout (vocabularies, dataset templates, an abstract
  standard, mixins, thin deviations), releasing a change by freezing the
  released version beside the edited one, when a reference follows `@latest`
  and when it pins, when to use `extends:` and when `mixins:`, and how to
  triage and fix every validator finding. The package's tests rebuild its
  worked example library from the text and validate it, and check that it
  covers every validator code the README documents. Existing repositories
  copy it from
  `system.file("extdata", "agent-skills", package = "DTAtools")`.
- **Date masks in patterns.** A pattern `filename`, a column `pattern:` or a
  rule `pattern` condition may contain `<<yyyyMMddHHmm>>`-style masks
  (`yyyy yy MMMM MMM MM dd d HH H mm ss`, other characters literal) that
  accept only in-range dates and times, instead of a hand-written
  `[0-9]{12}`. A malformed mask (`<<yyy>>`, `<<YYYY>>`, or `MM`/`mm` mixed up
  as in `<<yyyyMMddHHMM>>`) is refused when the specification is built; the
  specification keeps the mask as written.
- **A second type system, `R`, next to `SAS`.** A column can be declared
  `type: R character`, `R numeric` (`R double` is accepted), `R integer`,
  `R logical`, `R Date`, `R POSIXct` or `R hms`; the new exported class
  `DTAColumnSpecStructureR` holds it and `DTAColumnSpecStructureFactory()`
  accepts the `R` prefix. The prefix is always required (a bare `Char` or
  `character` is still refused) and is written `R`; the type after it is not
  case-sensitive and is stored in the spelling above. A `format` is allowed
  only on `R Date`, `R POSIXct` and `R hms`, a `length` only on
  `R character`, and one dataset, or one matrix, may mix both type systems.
  `SAS` columns, files and templates behave exactly as before.
- **Date and time formats for the `R` types.** `format: R %d/%m/%Y` is built
  from `%Y %m %d %H %M %S`, `%OS1` to `%OS6` (seconds with an optional
  fraction), `%F` and `%T`, with a space, `- / . , : ; _` and the letters `T`
  and `Z` as literals, so ISO 8601 is `%Y-%m-%dT%H:%M:%SZ`. Every field has a
  fixed width and range, the day is checked against its month (leap years
  included), a value from a text source (CSV, TSV) is matched exactly (not
  trimmed, case-sensitive), and `R hms` is a time of day (`00:00:00` to
  `23:59:59`; `SAS Time` accepts longer times). A `Date` format needs year,
  month and day, a `POSIXct` format also hour and minute, an `hms` format hour
  and minute and no date. Month names, AM/PM, two-digit years and time zones
  are not supported and are refused when the specification is built, as is a
  repeated directive or a format of the wrong kind for the type. Leap seconds
  have no directive: a seconds field of `60` is a value that does not fit
  `%S`, reported as a `format` finding. With no `format`, the default
  (`%Y-%m-%d`, `%Y-%m-%d %H:%M:%S`, `%H:%M:%S`) is written into the
  specification, so `R Date` becomes `R Date` with `R %Y-%m-%d`. The three
  types are validated as text and stay text after import; a typed `Date`,
  `POSIXct` or `hms` vector in memory is not class-checked and skips the format
  check. A format with a colon followed by a space must be quoted in YAML.
- **`R logical` columns.** The text `TRUE`, `T`, `true`, `True` and `FALSE`,
  `F`, `false`, `False` is converted to logical at import, in memory and in
  streamed batches alike; a blank is missing and anything else, including
  `yes` and `1`, is an import error (`not_convertible`). The text `NA` is
  already a missing marker in a CSV or TSV file, so it raises no finding there;
  read from a `.sas7bdat` or `.xpt` file, or passed to `dta_coerce_column()`,
  it is not convertible. `values` and `examples` must be quoted (`["TRUE", "FALSE"]`, since YAML reads
  a bare `true` as a boolean; the error now names `R logical`), and `pattern`
  is refused (`dta_spec_logical_pattern`). In a `col_unique` rule on such a
  column `T`, `true` and `TRUE` are one key, also when the file is streamed.
- **Rules on logical columns.** `equals`, `equal`, `not_equals`, `not_equal`,
  `in` and `not_in` on an `R logical` column take `true` or `false`, or any of
  the eight tokens, so `equals: T` matches `TRUE`; `lint_dta()` reports any
  other operand as `rule_condition_value_unfit`. A rule condition with the
  `pattern` operator on an `R logical` column is refused when the
  specification is checked, since it could never match a logical value.
- **Matrix cells in the `R` vocabulary.** A matrix `cells.type` may be
  `R numeric`, `R integer` or `R character` (`R logical`, `R Date` and the
  other date types are refused), with `range` and `infinite` behaving as for
  `SAS Num` and `SAS Int`. Row labels may use either type system.
- **`.sas7bdat` and `.xpt` columns declared with an `R` date/time type** arrive
  as text in the stored R format (a datetime in UTC), when the declared type is
  the kind SAS stored (`R Date` for a date, `R POSIXct` for a datetime, `R hms`
  for a time). The typed value is rendered under the declared format, so
  anything finer than it is cut (`14:30:45` under `R %H:%M` reads `14:30`,
  `.1234` under `%OS3` reads `.123`) and then passes, as under `SAS TIME5.`.
  Any other pairing arrives as ISO 8601 text, which then fails the format. `R character`, `R numeric`, `R integer` and
  `R logical` keep the SAS number.
- **`data_types.default` in `dta-app.yaml`** (`SAS`, the default, or `R`, in any
  case) sets which type system the app starts new columns and new matrix cells
  with. It never restricts a type written in YAML (which keeps its prefix) or
  an existing column: the column editor offers both type systems and a column
  keeps its own. A new matrix is offered the cell types of the default system.
  Any other value is reported as `app_config_invalid` by `validate_template()`
  and the app keeps `SAS`.

### Changed

- `get_arrow_type()` follows the backend of the column's type: `R character`,
  `R numeric`, `R integer` and `R logical` give `"utf8"`, `"double"`, `"int32"`
  and `"bool"`, and the date/time types of either backend give `NA_character_`.
  SAS results are unchanged.
- A rule's `equals`, `not_equals`, `in` and `not_in` with a text operand that is
  a logical token (`T`, `true`, ...) now compare as logical against any column
  that holds logical values, whatever its declared type. Before, `TRUE == "T"`
  never matched. A column of text keeps comparing as text.
- The validation report words an R format as "Must fit the R date/time format:
  ..." (a SAS format still reads "Must fit the SAS format: ..."), and the
  linter names an `R` type with its prefix in its findings (`R character`).
- The matrix cell messages name both type systems. `cells.type` (class
  `dta_matrix_cells_type`) now reads "must be a numeric or text type" and lists
  `SAS Num`, `SAS Int`, `SAS Char`, `R numeric`, `R integer` and `R character`;
  the range error (`dta_cell_range_type`) says "numeric cells only" and the
  `infinite` error (`dta_cell_finite_type`) names `SAS Num` and `R numeric`;
  the header error (`dta_matrix_header_invalid`) asks for a non-nullable text
  column. The classes are unchanged.
- The app's list of type systems (`dta_supported_backends()`) now includes `R`,
  so the column editor offers both.
- The app's sidebar Delivery zone (the drop area for the whole delivery) is
  offered only to a document that names containers, in its containers section
  or in the container reference of a file entry. A document without any shows
  no drop area; in edit mode the sidebar still offers the Containers… link to
  the container manager, and the drop area appears as soon as the first
  container is added. A dataset's own drop zone is unchanged, and its hint
  names the sidebar zone only when there is one.

### Fixed

- `validate_template()` reported a concrete template with a required party
  slot (`required: true`) as `instantiate_failed`, though the app builds it:
  the dry run selected no party profile. It now selects, for each required
  slot, the first profile the app would offer; a slot no profile in the
  directory being validated can fill is still reported.
- `validate_template()` checked the party slots, vocabulary slots and option
  targets a child template writes only in the plain-list form, and only as
  complete entries. Written with collection verbs (`modify:`, `add:`), they
  went unchecked, so a misspelt profile id passed, and the run printed
  "Dropping 1 party slot with a missing or empty id."; a plain-list entry
  that changed one field of an inherited slot was reported as having an
  invalid target, a false error for a vocabulary slot. Slots are now checked
  as merged with what they inherit, once, on the file that wrote them; when
  a parent cannot be found, the entries complete as written still are.
- **The app's page no longer loses its scrollbar after a dialog closes.**
  A dialog opened again while it was already on screen left the page locked
  once it closed: no scrollbar, and a mouse wheel that did nothing, so
  everything below the window was out of reach until the page was reloaded.
  It followed *Load example*, *Create new* and *Create new from template*
  whenever the button's dialog was requested twice, and the "Could not
  load" dialog when a corrected YAML still failed to load. It shows only
  once a document is taller than the window. The page is now unlocked
  whenever the last dialog has closed.
- **A dialog asked for twice in quick succession no longer leaves a dead
  copy on top.** If the second request reached the app while the first
  dialog was still opening, a second copy appeared over it whose *Load* or
  *Create* button did nothing. It most often followed a click the app took
  several seconds to acknowledge, on a busy machine: the button is released
  after five seconds, a second click goes through, and the two requests are
  then answered together. The second dialog now simply replaces the first.

## [0.28.0] - 2026-11-18

### Added

- **Templates can reuse the study identity.** `${study.id}` and
  `${study.protocol_id}` in a dataset body (a dataset template's `dataset:` or
  an inline `datasets:` entry) or in the document metadata (a title, a clause)
  become the document's `metadata.study.id` / `protocol_id` when it is
  created, so one answer drives a file name pattern
  (`filename: ^s${study.id}_[0-9]{12}\.csv$`) and a column's allowed value
  (`values: ${study.id}`). Inside a regular expression -- a pattern
  `filename`, a column `pattern:`, a rule `pattern` condition -- the identifier
  is escaped, so `1199.187` does not also accept `1199x187`. Creating a
  document that uses a study token it has no value for fails and names the
  dataset or metadata field. The value is copied in at creation; editing the
  study identity later does not update the datasets. `validate_template()`,
  the template guide and the template history stand in the study option's
  first `choices:` suggestion, else `STUDY-ID` / `PROT-ID`; a rebase uses the
  document's own study identity.
- **`validate_template()` warns about a placeholder that stays literal text**
  (`token_unknown`): a `${...}` token other than `${today}`, `${version}`,
  `${study.id}` and `${study.protocol_id}` in a creation or dataset template,
  or a `${version}` inside a dataset, is never substituted, and a filename
  pattern containing one matches nothing.
- **`validate_template()` warns about a study token nothing can answer**
  (`study_token_unanswered`): the template uses `${study.id}` /
  `${study.protocol_id}` but neither an option nor its base metadata supplies
  that field, so a new document cannot be created from it. Both new codes are
  warnings: `strict = TRUE` aborts on errors alone, but a pipeline that runs
  `lint_template_repo(fail_on = "warning")` will now fail on a library that
  triggers either.
- **A Copy button on the Raw YAML tab.** One click puts the editor's whole
  text on the clipboard, including edits not yet applied. It is shown while the
  document is read-only as well.
- **Containers are a section of the specification.** A top-level `containers:`
  list names the delivery archives once (`id`, `filename`, `description`,
  `default`); file entries refer to a container by its id in `container:`, so
  renaming an archive is one edit. In R, `DTAContainer()` builds one and
  `DTA(containers = )` takes them. A reference with a dot is still a file name
  (`container: sdtm.zip`, as in 0.27.0) and works without a `containers:`
  section; `container: none` exempts an entry.
- **A default container.** `default: true` on one container makes every file
  entry without a container of its own belong to it, datasets added later
  included: "everything arrives in the zip". `container_assignments()` lists
  where every file entry must arrive.
- **Individual checks.** A file that is not inside its container is still
  loaded and its content validated, so a supplier can check a file while the
  rest is still being produced. Packaging is a verdict of its own:
  `container_findings()` lists every file that is `outside` its container
  (delivered loose or in another container: "Validation FAILED"), `unverified`
  (loaded on its own with `load_file()`) or `unrecorded` (no record of how it
  arrived; both "Validation INCOMPLETE"). `check()` prints them under
  "Containers", signals a warning of class `dta_container_mismatch`, and
  returns them in the new `last_container_findings` attribute. A dataset's
  `validation_status()` still judges content only. Every loaded file now carries
  a provenance record (`DTADataSet@provenance`) of the file name and containers
  it arrived in.
- `load_delivery()` gains `route` and `datasets`. A file that fits the file
  entries of several datasets equally well is no longer guessed: its row in
  `last_delivery` has the status `ambiguous` and lists the `candidates`, and
  `route = list("lb_supp.csv" = "lb_supp")` chooses (`character(0)` loads it
  nowhere). `datasets` loads only those datasets' files from a delivery; files
  meant for the others are `unused`, and only the chosen files are extracted.
  `last_delivery` gains the columns `conformant` and `candidates`.
- The validation report names the container of every input (a Container column
  in the inputs table) and lists files outside their container in its rows and
  messages.
- Exported agreements (Word and Markdown) get a Containers section after
  Process Information, with each container's file name, description and files;
  the "Delivered In" column shows the container's file name, default included
  (`Not required` for `none`). A new block marker `{CONTAINERS_TABLE}` renders
  the same intro and table in a custom Word template.
- `file_name_conflicts()` finds file entries of different datasets that could
  take the same file name, with an example name both take. `lint_dta()` reports
  such a pair as the warning `file_name_conflict`, `validate_template()` as an
  error, and the app refuses an edit that introduces one (documents that are
  opened or applied as raw YAML are accepted and show the conflict as a warning). The check
  is sound but not complete: it reports only conflicts it can show with a real
  file name, and does not analyse look-arounds or back-references.
- New lint codes: `container_invalid`, `container_duplicate`,
  `file_container_unknown` (errors), `container_unused`,
  `container_reference_by_filename` and `document_field_unknown` (warnings).
- `upgrade_dta()` re-stamps a `DTA` or dataset saved by an older version with
  the current classes. It is also done automatically when such an object is
  used, and when the app restores a session.
- The app has a **Delivery** zone in the sidebar, under the datasets and shown
  for every document (also one with a single dataset), that takes containers and
  loose files for the whole document, routes the unambiguous files and opens a
  **Delivery view** (containers, members, the routing table, "Check all"). Files
  that match several datasets are asked in a dialog, one row per file with the
  candidate datasets and "Don't load". A **container manager** (a Containers
  section on the Metadata tab, or "Containers..." in the sidebar) edits
  containers and assigns files to them, and the file editor's "Delivered inside"
  is now a select of the document's containers. Findings appear wherever a
  verdict is shown: the summary banner, the validation summary, the sidebar, the
  Delivery view and the loaded-file chips.
- **Matrix datasets (`type: matrix`, `DTADataSetMatrix`).** For omics-style
  matrices (gene counts, miRNA counts, genotypes) where the data columns are
  samples and are far too many, or too variable, to list one by one. A matrix
  dataset lists its leading row label columns under `row_labels:` and describes
  the data columns once under `matrix:`, in three blocks: `columns` (what every
  column label must look like, and how many data columns there may be), `rows`
  (the row key and the number of rows) and `cells` (type, range, missing,
  infinite; `NaN` is never a value). A row label is an ordinary column
  specification with one more key, `header`: the text the header line holds
  above the column. Left out it is the row label's `id`, as for a tabular
  column; `""` is an empty field (R `write.csv()`, a pandas index without a
  name) and `No` says the header line has no field there at all (R
  `write.table()` with row names; first row label only). A count is a whole
  number or `min`/`max`. It works in memory and streamed, inside containers and
  `load_delivery()`, in exported documents (a "Matrix layout" table that states
  the file layout and the header line in words) and in the app, where a matrix
  dataset can be added (Add dataset -> Matrix asks for the ID of the first
  column, the header text above it and the cell type), its row labels edited
  like columns, each with its header text, its data columns, size and cell
  values edited under Matrix layout, and its rules edited on the row label
  columns. The format is documented key by key in `DTA_YAML_GUIDE.md` section 6
  and in the README. Example data: `inst/extdata/matrix_dta.yaml`.
- **`validate_template()` warns about a dataset that declares no files**
  (`dataset_no_files`). A template dataset with no `files:` entry used to
  validate clean and create a dataset nothing could be loaded into, whose Edit
  files list in the app read "No files declared yet". It is reported for a
  dataset template whose body declares none (`files: []` included; the singular
  `file:` counts) and for each dataset a non-abstract creation template builds,
  so a creation template that gets its files from a patch or a mixin is not
  reported itself; a dataset template that declares none still is, wherever it
  is imported. A warning only: `strict = TRUE` aborts on errors alone, but a
  pipeline that runs `lint_template_repo(fail_on = "warning")` will now fail on
  a library with such a dataset template.
- **Spaces and punctuation in column ids.** A column `id` is the exact text of
  its header, so a header such as `Subject ID`, `Visit Date (UTC)` or
  `Dose mg/kg` can now be declared and validated. The id is compared with the
  header character for character: case-sensitive, so `Subject  ID` (two spaces)
  is not `Subject ID`. An id cannot start or end with a space or contain
  whitespace other than spaces between characters (a tab or a line break, say).
  Matrix row-label ids still cannot contain any whitespace (a row label's exact
  header text is its `header:`), and neither can rule ids (a space in one is
  written as an underscore when a YAML file is read). The app's column editor
  accepts spaced column ids as well. `DTA_YAML_GUIDE.md` lists the ids YAML
  reads as something other than text and which need quotes: `Y`, `No`, `null`,
  `007`, `0.5`, `%Change`, `{id}`, `*x` and more.
- New lint codes: `matrix_row_label_id_invalid` (error: a matrix row-label `id`
  contains whitespace; write the exact header text under `header`) and
  `column_id_shadows_field` (warning: a column `X.<field>` beside a column `X`,
  such as `Specimen` and `Specimen.type`, where a template path reads
  `columns.Specimen.type` as the field of `Specimen`).

### Changed

- **`${today}` is now resolved in an inline dataset of a creation template.**
  It always was in a dataset template's body; in a creation template's own
  `datasets:` entries it was left as literal text.
- **A creation template builds its datasets after its metadata.** The study
  identity has to be settled before a dataset body can use it. Visible only in
  which error a template with several faults reports first.
- **Breaking:** a file that arrives outside the container its entry names is
  now loaded (it was listed as unused), and `check()` reports it: a file `outside` its
  container fails the run ("Validation FAILED") and an `unverified` or
  `unrecorded` file leaves it incomplete, so a `DTA` can fail or be incomplete on
  packaging alone. `last_validation_ok` is `FALSE` for either.
- **Breaking:** pattern entries of different datasets that match the same file
  no longer both take it: the file is `ambiguous` and is not loaded until
  `route` (or the app) chooses. Containers now rank an entry instead of
  excluding it, and an entry whose container fits the file outranks one of the
  same kind with no container, within a dataset and across datasets.
- **Breaking:** `load_file()` refuses a `.zip` (and an `.xpt` the dataset's entry
  does not read) with class `dta_load_file_container`, pointing to
  `load_delivery(datasets = )`.
- **Breaking:** `validate_template()` fails a template whose datasets' patterns
  overlap (`file_name_conflict`), so a template library that passed before can
  fail.
- **Breaking:** a dataset's own drop zone in the app takes only that dataset's
  files; a dropped `.zip` or `.xpt` is opened for that dataset alone
  (`load_delivery(datasets = )`) and no longer routes across all datasets. Use
  the sidebar Delivery zone for a whole delivery.
- `last_delivery` has 12 columns instead of 10 (`conformant` and `candidates`
  added; the `status` `ambiguous` is new).
- Exported agreements get a Containers section for implied containers too (a
  `container: sdtm.zip` without a `containers:` section).
- `DTAFile` accepts a container id as `container`, as well as a file name or
  `none`.
- Objects saved by an older version (autosaved sessions, `.rds` files) are
  upgraded when used (see `upgrade_dta()`), which also fixes the failure of
  restored objects that lacked newer properties such as `file_handlers`.
- A dataset-only YAML no longer flags an undotted `container:` value at lint
  time: it is a container id, which only the document can resolve, and it fails
  at `load_delivery()` instead.
- The app's sidebar dataset list scrolls in its own box once it is long, with
  the "Datasets" label pinned, so what follows it stays in reach.
- Validation of very wide files is faster: columns are coerced one by one, and
  the reader is given a schema instead of inferring one.
- **A file the app refuses to load says why, and keeps saying it.** The reason
  (for a matrix, which header field is missing or which delimiter the file
  seems to use) is shown with its line breaks, the notice stays until it is
  closed, and the refusal is listed in that dataset's validation messages until
  a file loads in its place. Before, the reason was run together into one line
  and disappeared after ten seconds.
- **Breaking:** the Word specification import
  (`columns_specs_from_word()`) keeps the spaces typed in an id. A cell
  `STUDY ID` now imports as `STUDY ID`, not `STUDYID`, so a specification
  imported again from an unchanged Word file can come out with different column
  ids. The ends of a cell are still trimmed, and any other whitespace inside it
  (a line break, a tab, a thin or ideographic space) is still dropped (`CONSENT_` +
  line break + `DATE` is `CONSENT_DATE`).

### Fixed

- **The app's pickers no longer stop working after the validation messages
  have been shown.** Once the messages table had rendered, a picker opened
  afterwards (the container of a file entry, the columns of a uniqueness rule,
  the people authorized for corrections) stayed a plain list, and the fields of
  its dialog could stop responding with it. The table's filter
  row loaded an older copy of the picker library that lacks a component every
  picker needs; the app now loads its own copy with the page.
- On macOS arm64, the largest finite number, `1.7976931348623157e308`, is no
  longer read as infinite. A numeric column holding it was reported as not
  finite, and an integer column as not whole rather than out of range. R's own
  parser rounds inexactly on that platform, so a value it reads as infinite is
  now checked again with a correctly rounded reader.
- A quoted header longer than 1 MiB no longer aborts as a "quoted line break"
  when the file is read, for tabular files as well as matrices.
- A numeric cell holding the text `NaN` (or `nan`, `-nan`) is now missing after
  import, like every other value that cannot be converted. It used to stay `NaN`
  in the loaded table, so a non-nullable column got no `type` finding when read
  eagerly while the streamed scan reported one. Both now report the
  `not_convertible` import finding, plus the `type` finding when the column is
  not nullable.
- `explain_messages()`, `inspect()` and the HTML validation report no longer
  show "Actual: (missing / not present)" or duplicated empty rows for a finding
  with no row number or no column (a matrix header or dimension finding) once
  the table also has other findings. A missing field now selects only the
  entries that are themselves missing it.
- A `fail_fast` scan that stopped early no longer reports the unsettled import
  check as "validation artifact predates import checking"; it says the scan
  stopped before every value was read.
- The `validate-templates` workflow written by `create_template_repo()` uses
  `r-lib/actions` v2.14.0. With v2.12.1 it failed on Ubuntu 26.04 runners
  (now `ubuntu-latest`) before installing anything, because `sudo-rs` ignores
  `sudo -E`.
- The app's template comparison no longer aborts with "argument 1 is not a
  vector" when both sides have nothing to compare, for example two documents
  with no datasets and no metadata fields. It now reports no differences.
- **A header with an unpaired quote at its edge is no longer stripped.** A
  header such as `Length 5"` (inches) was read as `Length 5`, because the header
  cleaning removed a quote at either end of the name, so no specification could
  declare the column under its real name. Only one matched pair of double quotes
  around the whole header (`"Subject ID"`) is removed now; a quote at one edge
  only stays part of the name. This changes which specification matches such a
  file: a specification that declared the stripped name (`Length 5` for the
  header `Length 5"`) used to match, and now reports one column missing and one
  undeclared, because the header keeps its quote. If you declared the stripped
  name, declare the real header.
- **Template paths, seals, required fields, vocabulary targets, history labels
  and the template guide now handle ids that contain a dot** (a column
  `Wt. (kg)`, `No. of Doses`, a rule `age.range`). Every path was split at each
  dot, so `columns.Wt. (kg).description` looked for a column `Wt`. A seal on such
  a column was silently ignored, so a child template could change what its
  parent had sealed without a `sealed_violation`, and `validate_template()`
  reported a false `patch_incoherent` or `target_invalid` for the template. A
  path now reads an id whole. For a column or a row label that is the longest
  declared id followed by a column field name, then (in a `sealed:` or
  `required:` path) the longest declared id, which may end the path at the
  column itself. For a rule, an option or a dataset it is the one-segment id
  when that is declared and a segment remains after it, as in every earlier
  release, otherwise the longest declared id. So for columns and row labels a
  longer id is read whole unless a column field name follows it (`Wt` and
  `Wt. (kg)`, or `a` and `a.b`, read the longer id whole; `X` and `X.values`
  reads the field `values` of `X`, and the column `X.values` can then be sealed
  only through one of its own fields, which `lint_dta()` warns about). For rules,
  options and datasets the shorter id always wins when it is declared: with rules
  `chk` and `chk.description`, a longer rule, option or dataset cannot be named
  by a seal or `required:` path at all. Every path that an earlier release could
  address keeps its meaning except one that ends with a dot (`version.`,
  `options.`): that was changed on purpose so that an id such as `Dose No.`
  resolves, and such a path now reads nothing, so a `required:` on it fails and a
  `sealed:` on it is reported as dead, loudly.
  A path that writes, such as `set:`, refuses a column id that no field follows
  (condition class `dta_template_path_no_field`, reported as `target_invalid`),
  so `columns.Wt. (kg)` is not written into a column `Wt` as a field. The
  template guide names such a column whole ("Column Wt. (kg) in inl"); having no
  declared ids, it reads the id as everything before the first column field
  name, so with only `Dose.length` declared it says "Length of column Dose".
  Still not addressable: a `set:` path to the `condition` or `then` key of a
  rule on a dotted column id, and a dotted dataset id in a vocabulary slot
  target.

### Security

- **Compressed uploads are bounded by what they inflate to.** A loose `.csv.gz`
  or `.sas7bdat.gz` dropped on a slot was read whole with no limit on its
  inflated size, unlike the same file inside a delivery; `load_file()` now
  refuses a gzip file that inflates past `DTAtools.container_max_member_bytes`
  before an in-memory read, and the app runs every load under its own limits (2
  GB per file, 10 GB written). The SAS transport scan applied
  `DTAtools.container_max_bytes` to gzip streams only, so a bzip2 or xz `.xpt`
  was uncapped; it now applies to any stream that inflates past its size on
  disk. The UTF-8 conversion of a non-UTF-8 file stops at
  `DTAtools.container_max_bytes` and removes its partial copy, and refuses a
  single line longer than 64 conversion blocks (256 MiB by default) with a
  condition of class `dta_transcode_line_too_long`.
- **A specification cannot hold the shared worker with sheer size.** The app
  refused an alias-expanded YAML past a million values but not one that simply
  declares a very large number of columns and rules, each of which is built and
  linted several times per load; it now refuses a document with more than
  10,000 columns and rules in total (`dta_app.max_spec_objects` raises it).
  File-name patterns and container globs were matched by a regular-expression
  engine with no time or stack limit, so a short pattern such as `^(a+)+$` kept
  the process busy for as long as a name was long; they are now matched under
  a step and stack limit, and a pattern that hits it matches nothing and
  warns (class `dta_regex_limit`). When one call matches many names, it stops
  after five that hit the limit and warns once for the call, instead of
  spending the full limit on every name. A container glob may use at most three `*`.
  A matrix header whose labels chain through the generated `<column n>` names
  was renamed with one pass over all labels per link; it is now one pass, and
  a header or first row of more than 250,000 fields is refused (class
  `dta_matrix_header_too_wide`) before a schema is built from it.
- **A specification cannot bind server paths.** A `paths:` key in a dataset
  of a specification YAML (also `tables:` and `specs:`) became the paths a file
  dataset checks, so the check and the report revealed whether, and how large, any
  file the server could see was. The linter now reports it as an error
  (`dataset_invalid`) and building a dataset from a list refuses it (class
  `dta_dataset_runtime_key`); `DTADataSetFile(paths = )` in R is unchanged.
- **The app's working copies are removed with the session's other files.** The
  UTF-8 copy of a non-UTF-8 file and the spilled rows of a check with more
  than `max_errors` errors were written to the shared `tempdir()` and lived as
  long as the R process, outside "Start over", the 24-hour sweep and the other
  retention. The app now gives each session a scratch directory for them
  (`DTAtools.temp_dir`, set for the duration of a load or check), which "Start
  over" deletes, the sweep ages out and the sweep spares while the session
  lives; `dta_transcode_` copies and `dta_error_spill_` directories left in the
  `tempdir()` of a worker known to be dead are swept too (a running process's
  own are not, since an object may still stream from them), and a copy that is
  gone no longer leaves a cache entry behind.
- **A worker that ended without cleaning up no longer leaves its files
  forever.** The sweep only saw the temp directory of the process that ran it,
  so the autosave, staged uploads and extractions of a worker that was killed or
  recycled stayed for good. Every worker now leaves a heartbeat file in its temp
  directory (touched at each session start and hourly while one is open), and
  when a session starts the sweep also visits the `Rtmp*` directories beside its
  own that hold such a file with a heartbeat older than the retention window,
  removing what carries the app's prefixes and is older than the window, and the
  directory itself once nothing else is left in it. Directories without the
  heartbeat are never touched, and neither is one whose process is running or
  cannot be checked (Windows, macOS), since it may be a live idle worker.
- The **Bump version** workflow runs in a `release-bump` environment and only
  from `dev`. The optional `BUMP_PAT` secret belongs in that environment (with
  its deployment branches limited to `dev`), no longer at repository scope,
  where any workflow a contributor pushes on their own branch could read it.
- **A Word template from a template library can no longer write outside its
  scratch directory on R older than 4.5.1.** The app scans every library
  `.docx` when it builds its configuration, and an export extracts the chosen
  one; R's `unzip()` only neutralises an archive member such as `../x` from
  4.5.1 on, while the package supports R 4.1.0. Both places now read the member
  names first and treat an archive with an absolute, drive-lettered or
  `.`/`..` name as an unreadable template, whatever R version runs.
- **The git token for a private template library is now sent only to the
  library's own host.** `DTATOOLS_TEMPLATE_GIT_TOKEN` was handed to git as an
  unscoped `http.extraHeader`, so every server git, or a helper git started
  while checking out the repository (a git-lfs filter reading a `.lfsconfig`
  from the cloned content, say), contacted received it. It is now scoped to the
  scheme, host and port of the source's locator; a locator that is not
  `http(s)://` (an ssh address, a local path) is cloned without the header.
- **A template library can no longer redirect the app's refresh stamp.** The
  stamp that dates a cached git library sat inside the checkout, so a library
  that tracked a symlink named `.dta-last-refresh` made the app overwrite the
  link's target with the time on every refresh. It now lives next to the
  checkout (`<hash>.stamp`), where the repository cannot reach it. Existing
  caches refresh once more on first use to create it.
- **`read_file()`, `open_file()` and `load_file()` refuse a directory.** A path
  that is a directory passed the existence check, so a delimited-text reader
  was handed the directory and its error message named a file inside it and
  quoted one of its rows, and a file dataset bound the directory as if it were
  a delivered file. Such a path is now refused before any reader runs, and
  aborts with a condition of class `dta_file_is_directory` when the handler
  accepts the directory's name (for a tabular or file dataset, a name the
  handler does not accept is still refused by the name check first).
- **The app's upload controls only act on files that were uploaded in the current session.** A
  browser can set the value of an upload control itself, and the app used the
  file path in that value as given, so a user could make the server read a file
  they had never uploaded and see its content. A value that did not arrive
  through an upload of the session, or that does not point at a file in one of
  Shiny's own upload folders, is now refused before anything is read.
- **An uploaded file is always staged inside its own folder.** An upload whose
  name was `..` was staged into the temporary directory shared by all sessions,
  and a path that could not be copied was passed on unchanged; either way the
  loader could be handed that directory. The staged copy now keeps to its own
  folder under a safe name, and only a path to a file that exists and is not a directory is accepted.

## [0.27.0] - 2026-11-12

### Added

- `load_delivery()` loads loose files, `.zip` archives and SAS transport
  (`.xpt`) libraries in one call: every file is routed by name to the datasets
  whose file entries match it, a library holding several datasets is split into
  one file per dataset (member `AE` is offered as `ae.xpt`), and the result
  carries a `last_delivery` table of what was loaded, opened, unused, ignored
  or refused.
- File type `xpt` (`DTAFileXPT`) reads a SAS transport file holding one dataset
  through haven, normalised like a `.sas7bdat`, always in memory. A transport
  file records no character encoding, so its text must be UTF-8 (or ASCII);
  other bytes are refused with `dta_xpt_read_error`. Trailing rows whose values
  are all blank, which haven drops, are restored from the row count the file
  itself records (a V8 file, or a V5 file whose rows are 80 bytes or longer).
- A file entry may declare `container: sdtm.zip` (`*` and `?` are wildcards,
  e.g. `sdtm_*.zip`; letter case must match); `load_delivery()` then gives that
  entry only files that came out of a matching container. Exported
  specifications show it in a "Delivered In" column. A `.zip` or `.xpt` that a
  `type: any` entry takes as a deliverable stays one file and is not opened,
  unless an entry declares it as its container.
- The app loads a `.zip` or `.xpt` dropped on any upload slot into every dataset
  it belongs to, asks once before replacing loaded files, and its file editor
  gains a "Delivered inside" field. Four options bound what one delivery may
  extract or read into memory: `DTAtools.container_max_members`,
  `DTAtools.container_max_bytes`, `DTAtools.container_max_member_bytes` and
  `DTAtools.container_max_ratio`. In R the two byte limits default to `1e13`,
  effectively off; the app sets its own, tighter ones. Extracting needs free
  disk space for every member taken out, streamed or not.
- `lint_template_repo()` checks a template repository: every
  `validate_template()` finding plus `folder_name_case`,
  `id_filename_mismatch` and `file_ignored`, printed one per line, and an
  error (class `dta_template_lint_error`) when a finding reaches `fail_on`.
  The CI assets written by `create_template_repo()` (GitHub Actions,
  Bitbucket Pipelines, Jenkins) now call it.
- A SAS dataset (`.sas7bdat`) can be read as input data and validated against a
  specification, like a CSV or TSV file. Declare it with the new
  `DTAFileSAS7BDAT` handler (`type: sas7bdat` in YAML,
  `DTAFileFactory(type = "sas7bdat", ...)`). Values are taken as stored: a blank
  character value is missing, trailing blanks are not part of a value, the text
  `NA` is a value, and column names are exact, case included. A SAS date,
  datetime or time column arrives as the display text of the format the
  specification declares for it (`15AUG2025`), as ISO 8601 text when no format
  is declared, or as the SAS number (days or seconds since 1960-01-01) when the
  column is declared with a non-date type such as `SAS Num` or `SAS Int`. A
  number where the specification wants text, a fraction under `SAS Int`, or a
  date of another kind than the declared one is reported as a column-spec
  violation, not an import error; text in a column declared `SAS Num` or
  `SAS Int` is parsed, and a value that does not parse is an import error. The
  dataset is always read into memory: `stream = "auto"` reads it whatever its
  size, with a message when the size alone would have streamed it, and
  `stream = "always"` is refused. A `.sas7bdat.gz` needs no separate
  decompression step, but haven unpacks it to a temporary file of the
  uncompressed size in `tempdir()`. The `.sas7bcat` format catalog is not read;
  ship it as a `type: file` deliverable. Text that is not valid in the encoding
  the file declares is refused with `dta_sas7bdat_read_error`, naming the column
  and row.
- The app's file editor offers `sas7bdat` as a file type for a tabular dataset.
- **Breaking:** `check()` on a `DTA` now enforces the file count its tabular
  datasets' handlers declare, so a delivery that passed before can fail. The bound is the dataset-wide sum over all its handlers,
  not checked per handler. A dataset holding more or fewer tables than the
  declared bounds signals a warning of class `dta_file_count_mismatch`, adds an
  `n_file_count_errors` column (placed before `n_import_errors`) to
  `last_validation_summary`, is listed in the new `last_file_count_findings`
  attribute, sets `last_validation_ok` to `FALSE`, is named in the console
  summary alongside other failures, and turns the HTML validation report's
  overview and messages to failed. Checking some datasets by name keeps the
  findings of the others, each judged again on the dataset as it now is (a
  dataset fixed since is no longer reported); a dataset that had no finding is
  judged only when it is checked. A dataset checked on its own is unaffected.
- `dta-app.yaml` gains `header_tag:`. `label` (plain text, at most 32
  characters) is shown as a pill beside the app title on every page, the start
  page included; `color` (a quoted hex value) fills it, with an automatically
  chosen text colour that meets WCAG AA contrast. Use it to mark a deployment,
  for example `GxP` or `non-GxP`. No label shows nothing, and bad values are
  reported by `validate_template()` as `app_config_invalid`.

### Changed

- `read_file()` and `open_file()` still refuse a `.zip`, and the message now
  points to loading it as a delivery.
- The specification lint reports file-entry keys a file type does not take
  (`file_field_unknown`), a `container` written on a dataset
  (`file_container_misplaced`) and an invalid container
  (`file_container_invalid`).
- `zip` 3.0.0 or later is required.
- **Breaking:** `export_with_template()` gains `overwrite` (default `FALSE`)
  and now aborts when `output` already exists, consistent with `write_dta()`
  and `export_column_value_table()`. Callers that relied on silent replacement
  must pass `overwrite = TRUE`.
- **Breaking:** `export_column_value_table()` gained an `overwrite` argument,
  default `FALSE`: it now refuses to overwrite an existing file, as the other
  export functions do. Pass `overwrite = TRUE` for the old behaviour.
- The qualification runner's `filter` is now matched against the test file
  name (`IQ-ENV`, `OQ-VAL-check`), so a filter that contains the stage prefix
  or is anchored, such as `"OQ-VAL"` or `"^OQ-VAL"`, selects its files; before,
  it selected nothing. The match is still unanchored unless you anchor it.
- `run_qualification()` removes the half-written evidence bundle when its
  `filter` matches no test and it aborts.
- **Breaking:** `DTARuleColRange()` now rejects a rule naming more than one
  column at construction (condition class `dta_rule_range_columns`), instead of
  only when the rule is evaluated, so a specification holding such a rule no
  longer loads.
- **Breaking:** a file entry's `number_of_files`, `min_number_of_files` and
  `max_number_of_files` must each be a non-negative whole number, and the
  minimum may not exceed the maximum (condition class
  `dta_file_count_bound_invalid`; `lint_dta()` reports such bounds as
  `file_count_bound_invalid`). Such bounds used to be accepted, and since
  `check()` enforces file counts they would fail every delivery.
- `load_file(stream = "never")` refuses a UTF-16 or UTF-32 file with the same
  advice as the streaming readers (convert to UTF-8 first), instead of failing
  in the Arrow reader with an unrelated message.
- **Breaking:** Word, PDF and Markdown exports (including the
  `{VALIDATION_RULES}` and `{DATASETS}` template blocks and
  `write_dataset_metadata()`) no longer show a rule's exact definition as YAML
  (the monospace `Definition` column in Word/PDF and the fenced YAML block per
  rule in Markdown, both introduced in 0.26.0). They now describe every rule
  completely in plain English, never as code: no YAML, code block or monospace
  font. The description names every parameter of the rule (each column, test,
  value, grouping column, condition, requirement id, scope and message) and
  says how missing and non-numeric values are treated, so nothing of the rule
  is lost. Values are written in full, numbers at full precision. A rule's own
  description is shown as its "Purpose" above the mechanical wording and never
  replaces it. The Word rules table has two columns, `Rule ID` and
  `Description`, with bold labels and bulleted lists; a short guide to reading
  the rules precedes the first rules table of a document. The console
  `print()` of a column-condition rule uses the same wording.
- The HTML validation report, `explain_messages()`, the template guide and the
  Shiny app describe a rule with the same wording as the Word and Markdown
  exports instead of three different dialects. A uniqueness rule over several
  columns is worded as one combination of values, not as if each column had to
  be unique on its own. The template guide lists a rule as `Rule ID` and
  `Description` and reports any change to a rule (a bound, a requirement, a
  condition) as changed, not only a change to its author's description. The
  app's rules overview shows every operator of a column and no longer sets the
  text in a monospace font.
- **Breaking:** the Markdown export of `write_dta()` and
  `write_dataset_metadata()` is redesigned and follows the Word layout. It has
  numbered chapters in the same order (approval and signatures, document
  information, study, parties, process information, agreement sections,
  datasets), a linked table of contents, and tables for the document facts,
  the parties' organisations and contacts, the transmission, the files and
  their format, the columns and the approval block. Allowed values are listed in
  full, not cut after five. Every author text is escaped, so it cannot change
  the structure of the document. The footer carries no timestamp, so the same
  specification always produces the same bytes. A parser of the old format
  (`**Title:**` lines, `Exact rule definitions`, per-column headings) must be
  adapted.
- `write_dataset_metadata()` honours `include_file_specs`, `include_rules` and
  `include_signatures` for Markdown as well, and its Word document is built
  like the agreement document: numbered chapters, the full description, the
  same `Files` chapter name, and a title page with the dataset's facts.
- A missing file name or column type reads "(not specified)" and an unset
  `nullable` reads "No (default)", the same in Word, Markdown and the template
  blocks. The contact and dataset blocks of a Word template (`{*_CONTACTS_TABLE}`,
  `{DATASETS}`, `{SUPPLIER_CONTACTS}`, `{PROCESS_INFORMATION}`) use the same
  tables and labels as the built-in layout, with "Yes" instead of "yes".
- The app builds a PDF from the new Markdown with working table-of-contents
  links and line breaks inside table cells.
- haven (>= 2.5.2) is now in `Imports`, so SAS datasets can be read wherever the
  package is installed, the deployed app included.

### Fixed

- A delimited-file handler accepts `quote = ""` to declare a file with no quote
  character; the class validator used to reject it although the readers already
  supported it.
- The Shiny app no longer reports a DTA whose supplied file count is outside the
  declared bounds as passed: the dataset is marked failed, the reason is listed
  in the completion message, and the HTML summary report shows VALIDATION
  FAILED with the file-count finding.
- The Word document of `write_dataset_metadata()` no longer prints the day it
  was generated, shows the full description instead of its first 80 characters,
  and no longer labels the document version with the template version in its
  footer.
- A rule that cannot be evaluated (a range over two columns, an unknown
  operator) is described as such instead of as a valid rule; `equals: true` is
  no longer worded as "is present"; a list of values is worded as "one of", not
  as all of them; large numbers are written in full instead of as `1e+08`.
- An empty YAML entry in an `in` or `not_in` list (`in: [A, ~]`) now matches a
  missing value, as documented. It used to be dropped on numeric columns and,
  on text columns, to match the literal text `"NULL"` instead of a missing
  value, so such a rule passed or failed the wrong rows. A number in a list
  that also holds text or a missing entry keeps its full precision on a
  numeric column (`in: [0.30000000000000004, "5"]` used to match 0.3).
- `export_with_template()` and `write_dta(template = )` write to a relative
  output path. They used to fail with "not a valid DOCX" (or, with the default
  `fallback = TRUE`, fall back to the built-in layout with a warning), because
  the document was zipped relative to a temporary folder. Closes DEV-017.
- The `{PROCESS_INFORMATION}` and contact blocks of a Word template no longer
  abort when a transmission, error-handling or contact field holds several
  values (a YAML list); the values are joined with ", " as the single
  placeholders already did. Transfer dates in the block use the same date
  format as the single placeholders.
- A version-history entry may list several `changes`. A YAML list or character
  vector used to fail with an internal R error, and `get_version_history_df()`
  kept only the first change; the change descriptions are now joined with
  "; " in every export. An empty list, an empty string or a missing entry is
  rejected with a clear message.
- `validate_template()` now reports `kind_suffix_mismatch`,
  `party_profile_invalid` and `export_template_no_placeholders`, which the app
  silently skipped while validation passed.
- Streaming: Int-key uniqueness checked through Arrow now agrees with the eager
  path. A `fail_fast` scan that stopped early reports `NA` instead of a clean
  column-specification axis and skips the uniqueness pre-pass.
  `set_dta_compute_threads(Inf)` raises the classed error instead of failing
  obscurely.
- Reading: leading blank lines before a header (CRLF, BOM and CR-only files)
  no longer turn the header into data. CR-only files are converted with bounded
  memory. The UTF-16/UTF-32 refusal no longer suggests a workaround that fails,
  header-parse errors carry a specific hint, and a header with a quoted line
  break is refused.
- `write_table_to_file()` refuses unquoted cells that would not read back (a
  leading quote, the separator, CR or LF).
- `DTADataSetFile` no longer keeps stale "not delivered" rows and now enforces
  `min_number_of_files` / `max_number_of_files` for pattern handlers. Each
  pattern entry counts the files routed to it: a literal entry beside it, or an
  entry that differs only in its `container`, keeps its own files out of the
  count. A pattern entry with `min_number_of_files: 0` is optional. An
  unbounded maximum file count prints as open-ended.
- Rule evaluation: group conditions look groups up by position (it was
  quadratic); an unconvertible `IF` value no longer exempts a group (eager and
  streaming); `messages()` ordering no longer depends on the locale; huge row
  numbers are no longer narrowed to integer; `inspect()` duplicate wording corrected.
- `lint_dta()`: a logical operand (unquoted `Y`/`N`) on a non-`Bool` column is
  an error; a numeric operand on a text column, and numeric operators on SAS
  Date, Time or DateTime columns, are warnings. Unknown metadata keys are
  reported by name without printing their values, which also closes an
  alias-bomb hang.
- S7 classes: column and rule ids must be a single non-empty string without
  whitespace; a column with only a `length` gets a clear error; `DTA()` with no
  datasets works; `datasets()` and `files()` reject bad name arguments; `DTA`
  rejects non-dataset entries; an `NA` transmission date round-trips through
  YAML; `nullable` and range `min`/`max` are validated; unnamed column
  collections are rejected; `check()` stubs on rules abort instead of returning
  `NULL`; YAML values written unquoted as `Y`/`N` get a quoting hint, also in a
  list of allowed values that holds other entries (`[Y, N, U]`); the
  `create_example_*()` index is guarded.
- Export: `export_specs_table()`, the column value table and the validation
  report write through the staged writer; empty `colnames` gives the `cli`
  error; markdown export escapes author text; the LibreOffice profile argument
  is quoted; the HTML report no longer loses capped rows after sort and filter,
  and lists its filter choices in the same order in every locale. A character
  XML does not allow (`\v`, `\f`, another control character, U+FFFE) anywhere
  in an author's text -- a title, a contact, a column label, a description --
  no longer aborts the Word or PDF export of `write_dta()`,
  `write_dataset_metadata()` or `export_with_template()`.
- `validate_template()`, `lint_template_repo()`, `collect_full_errors()` and
  the app's template list no longer abort with "Character encoding must be
  UTF-8, Latin-1 or bytes" on a template file, repository folder, package
  library or temporary directory whose path holds a non-ASCII character.
- The Jenkins and Bitbucket CI files written by `create_template_repo()`
  install from Posit Package Manager's current snapshot. The
  `rocker/r-ver:4.4` image they use is frozen at a 2025 snapshot that lacks
  `zip` 3.0.0 and `S7` 0.2.2, so installing DTAtools there failed.
- Template DOCX: substitution keeps tabs, breaks and other text in a run; text
  boxes no longer leak into the outer paragraph; `\v`, `\f` and control
  characters no longer produce an invalid DOCX. `create_template_repo()`
  escapes braces in paths. The DEV-016 documentation is corrected.
- Shiny app: a YAML alias-bomb guard (1e6 leaf cap); a stale carry-over upload
  is no longer reused; overwritten tables are removed from every slot; the
  maximum-files gate counts only matching files; the messages dock is keyboard
  accessible and re-selecting a message works.
- Qualification: report text is escaped, so test messages can no longer inject
  HTML or TeX; a filter that selects nothing aborts; IQ-ENV-016 uses the
  manifest's hash algorithm and IQ-ENV-020 reads the real defaults.
  `bump_version.R` now also updates the qualification `_index.yaml` and
  regenerates its manifest.
- CI: workflow input injection closed, `r-style` also fails on untracked `man/`
  or `NAMESPACE` files, and the `pre-commit` checkout is safe for forks. The
  source-tree tests now run once with `DTATOOLS_REQUIRE_SOURCE_TREE=true`, so
  a skip fails the build.
- Packaging: the unused `doconv` is dropped from `Suggests`, and a stray
  top-level markdown file is excluded from the tarball. `validation_status()`,
  `validation_errors()` and `as_json_schema_length()` gained runnable examples.

### Security

- Archives are inspected before anything is extracted, and refused as a whole
  when an entry name is absolute, climbs out with `..` or uses a drive letter,
  is a symbolic link or is encrypted, when two entries collide, or when the
  archive exceeds the size limits; an entry whose name cannot be written on
  some file systems (a device name, a colon, a character Windows does not
  allow) refuses the archive when something needs it, saying so, and is
  otherwise never extracted. A name of 511 bytes or more, which the zip library
  cannot read in full, is treated the same way. Each needed entry is then
  extracted on its own
  into a fresh directory. `zip::unzip()` does not refuse such names itself, and
  writes absolute names below its target under their full path.

## [0.26.0] - 2026-11-07

### Added

- A template library can customise the Shiny app that serves it with a
  `dta-app.yaml` at the library root: organisation name and unit, app and
  window title, footer text, a logo, the colour scheme, the report-issue, about,
  repository and documentation links, which start buttons, the raw YAML tab and
  YAML downloads are offered, a read-only mode (`features.editing: false`),
  which export formats and validation downloads are offered, and the label and
  order of the library's own Word templates for "Export DTA". Disabled features are refused by the
  server, not only hidden. Colours, links and file paths are validated, and a
  bad value falls back to its default with a warning instead of stopping the
  app. With several template sources the first `dta-app.yaml` wins as a whole.
  Every key is optional, and a library without the file looks as before.
- `dta-app.yaml` can say what the library calls its documents: `document.name`
  and `document.abbreviation`, each one string or a list of one to three (for
  example `Data Transfer Agreement` / `DTA`, or both it and `Data Transmission
  Specification` / `DTS`). The app's labels and notifications ("Create DTA",
  "Export DTA", "Untitled DTA", ...) use the abbreviation.
- `write_dta()`, `write_dataset_metadata()` and `write_validation_report()` take
  `organisation` and `organisation_unit`, and `write_dta()` and
  `write_dataset_metadata()` take `document_name`
  (`write_dta()` also `document_abbreviation`). The organisation is shown on the
  front page and in the running header of Word/PDF exports and in the header
  block of Markdown and HTML exports. Four new Word template placeholders,
  `{DOCUMENT_NAME}`, `{DOCUMENT_ABBREVIATION}`, `{ORGANISATION_NAME}` and
  `{ORGANISATION_UNIT}`, are filled from them. All default to `NULL`.
- `features.raw_yaml_editable` (default `true`) in `dta-app.yaml`: `false`
  keeps the Raw YAML tab but makes it read-only, with no "Apply changes"
  button, and the server refuses applying edited YAML. `features.editing:
  false` implies it.
- `validate_template()` checks `dta-app.yaml` with the app's own parser and
  reports `app_config_invalid` (error), `app_config_unknown_key` and
  `app_config_warning` (warnings), `app_config_duplicate` (error, both `.yaml`
  and `.yml` present) and `app_config_misplaced` (error, for a copy anywhere
  but the library root).
- `create_template_repo()` scaffolds a `dta-app.yaml` at the repository root
  with every key commented out next to its default, and its README documents
  the file.
- Seven Word template placeholders for the free-text `transmission` fields,
  which no template could reach before: `{TRANSMISSION_EXTENT}`,
  `{TRANSMISSION_SCOPE}`, `{TRANSMISSION_PACKAGING}`,
  `{TRANSMISSION_SECURITY}`, `{TRANSMISSION_CHECKSUM}`,
  `{TRANSMISSION_TEST_REQUIREMENTS}` and
  `{TRANSMISSION_BLINDING_REQUIREMENTS}`.
- Creation templates can compose reusable building blocks with a new
  `mixins:` key: a list of abstract, flat, add-only templates whose options,
  datasets, slots and `base:` content are folded in next to the `extends:`
  parent. Anything contributed twice is an error the child resolves by writing
  the value itself, so the order of the list never matters. A template that
  uses only mixins may omit `base:` and `datasets:`. Provenance records the
  mixins, and `validate_template()` reports `mixin_unresolved` (warning),
  `mixin_invalid` and `mixin_conflict` (errors).

- `write_template_guide(path, dir)` writes one Word (or PDF) document per usable
  DTA template into a folder, named `<id>_v<version>_template_guide.<ext>`, for
  readers who never open the app or a YAML file. Each document has a cover
  titled with the template, a running header (organisation, "Page X of Y") and
  footer (template id, version and date; generation date and package version),
  a question card for every option with its answer type, choices, pre-filled
  answer and where the answer lands in the DTA, the parties and term lists to
  choose, the datasets it creates with landscape column tables (columns the
  template adds or changes are tagged), and what it changes compared with the
  template it extends. Abstract building blocks get no document and are refused
  by id; an existing file is not replaced unless `overwrite = TRUE`. The
  function returns the written paths, named by template id.
- Microsoft Word is now the preferred PDF backend on Windows, tried before
  LibreOffice, TinyTeX and pandoc. PDFs from `write_dta()`,
  `write_dataset_metadata()` and `write_template_guide()` keep their running
  headers and footers and have their page-number fields updated when Word is
  installed; the TinyTeX and pandoc routes re-typeset the document and lose them.
- Word templates for export are discovered automatically: every `.docx` in a
  library's `export-templates/` folder that contains at least one
  `{PLACEHOLDER}` marker is offered in the app's export dialog, labelled with
  its file name without the extension, from every configured source. A `.docx`
  without markers (a styles-only reference document, which would export a Word
  file without the DTA in it) or one that cannot be read is skipped with a
  warning naming it; a file listed under `exports.word_templates` is offered
  whatever it contains. Other files, dotfiles and Word lock files (`~$x.docx`)
  are ignored.
  `exports.word_templates` in `dta-app.yaml` is now only an optional override
  for label and order, with `file:` paths relative to `dta-app.yaml`'s folder
  (the library root), for example `export-templates/report.docx`.
- The app reports template files in the wrong folder: a warning in the log and
  a note in the template picker ("starter: templates/starter_supplier.dta-party.yaml -
  a party profile belongs in parties/ (library layout: ...)"), naming the
  source and the path relative to its root, never an absolute path. A source
  pointed at a kind folder is reported once, with the advice to move the files
  of a flat library into `templates/`, `parties/` and `vocabulary/`. An empty
  picker now explains the folder layout.
- `validate_template()` reports `template_misplaced` (error, a template file
  outside its kind's folder, for example at the root or a party in
  `templates/`), `library_subfolder_given` (error, the path given is itself
  `templates/`, `parties/` or `vocabulary/`; validate its parent) and
  `export_template_invalid` (warning, a file in `export-templates/` that is not
  a `.docx`; `README`, `README.md` and `README.txt` are not reported, other
  `README*` files are). The messages note that folder names are case-sensitive
  on the server.

### Changed

- **Breaking:** template libraries are now read from `templates/` (creation
  and dataset templates), `parties/` (`*.dta-party.yaml`), `vocabulary/`
  (`*.dta-vocabulary.yaml`) and `export-templates/` (Word `.docx`), with
  `dta-app.yaml` at the library root. A flat library, the layout of released
  versions, is no longer read and must be reorganised: move each file into its
  folder and run `validate_template(".", strict = TRUE)`. The app warns about
  misplaced files and `validate_template()` reports them. An older app does
  not read the new layout either, so reorganise on a branch and merge it when
  the new version goes live.
- The document name is now the main title of every document-style export, with
  the DTA's own title beneath it: the Word/PDF cover, the Markdown top
  heading (`# Data Transfer Agreement`, formerly `# Data Transfer Agreement
  Metadata`), the dataset specification document, the HTML validation report
  (`<h1>`; the page `<title>` is unchanged) and the app's validation summary.
  Without `document_name` the name is "Data Transfer Agreement". A DTA without
  a title no longer prints an empty `**Title:**` line in Markdown.
- The app's validation summary heading is now the document name, with
  "Validation Summary" beneath it.
- In the template options dialog, a free-text option with exactly one
  suggestion is now a vertically resizable text box instead of a one-line
  field.
- The app's footer no longer shows "Boehringer Ingelheim" by default. Set
  `organisation.name` (or `branding.footer_label`) in the library's
  `dta-app.yaml` to show an organisation.
- Word, PDF and Markdown exports (including the `{VALIDATION_RULES}` and
  `{DATASETS}` template blocks and `write_dataset_metadata()`) now give every
  rule its exact definition, not only a description: a monospace YAML
  `Definition` column in Word/PDF and a fenced YAML block per rule in
  Markdown. The YAML carries every parameter of the rule and reads back into
  the same rule. In Word and PDF the nesting is indented with non-breaking
  spaces (pandoc drops ordinary leading spaces); replace them with spaces
  before pasting a definition into a YAML file.
- A column-condition rule that has a description now also shows its
  `IF ... -> THEN ...` reading in the `Description` column, as group-condition
  rules already did.
- Tables written into a user's Word template by block placeholders such as
  `{DATASETS}` and `{VALIDATION_RULES}` now have a fixed column grid scaled to
  the template's text width. Before, Word sized the columns from their
  content, which squeezed the `Rule ID` column next to the long `Definition`
  column in portrait templates. In a template with several sections, the grid
  is scaled to the section the table lands in (one column's width in a section
  of equal columns); a section whose width cannot be determined, such as one
  with unequal columns, keeps tables at 100% of the text column.
- The built-in Word/PDF layout of `write_dta()` is redesigned. Every page after
  the cover carries a running header (DTA title, study ID, "Page X of Y") and
  footer (document name, version, date of the current version, and in small
  print the template the document was generated from, e.g. "Template: Biomarker
  GF DTS (biomarker_gf) · version 1.0 · 2026-11-05"). Headings are numbered
  flush left (`1`, `1.1`, `1.1.1`) and each chapter is a top-level heading, so
  datasets no longer sink to `1.10.1.2`. The cover shows a summary of version,
  date, study, parties and template. Tables share one width and a lighter
  style, key/value tables lose their "Item | Details" header row, and each
  party's contacts form one table. The trailing "Generated: …" line is gone.
- The Word export now shows data it used to drop: template provenance, every
  contact field (address, company, …), dataset type and template
  source/version/date, how each tabular file is to be parsed (delimiter,
  header row, quote, missing values, encoding, line breaks in values), column
  length, SAS format and R class, every allowed value (no longer cut off after
  ten), and nested transmission extension values. Transmission fields carry
  readable labels ("First transfer" rather than `date_first_transfer`).

- The Shiny app's "Export DTA YAML" file name keeps the dots in the version
  (`..._v1.2.0_<date>.yaml`) instead of turning them into underscores.

- The bundled `clinical_dta_template.docx` is redesigned: a compact title
  block with a key-facts strip and supplier/receiver cards, numbered sections
  (agreement and parties, data transmission, datasets, governance), one
  section per dataset through a `{#DATASETS}` region, and an appendix that
  sets the embedded YAML specification (`{YAML_EMBEDDED}`) in two columns. It
  now covers every metadata field, including study, agreement sections,
  version history and signatures. The template is generated by
  `.github/scripts/build_clinical_template.R`.

- A DTA created from a template no longer records the option answers
  (`selections:`, `vocabulary_selections:`) under `metadata.template`; they
  already appear as the field values they set. Rebasing onto a newer template
  version reads them back from the document instead, so the answers are kept.
  Documents that still carry `selections:` rebase exactly as before.
- `metadata.template` now records the template's `label` and the `date` of the
  template version (a new optional `date:` field on creation templates, never
  inherited through `extends:`). `source_ref` holds the full file path only for
  a local `dir:` source; for git, package and bundled templates it is the path
  within the source (`templates/<file name>`, or the folder of the template's
  kind) rather than a machine-specific cache path.
- In "New DTA from template", an option with a single suggestion (and free
  text allowed) is a text field pre-filled with that suggestion, edited in
  place, instead of a one-entry dropdown.
- In "New DTA from template", a text option with several suggestions is now an
  editable text field with a "Choose a suggestion" picker that fills it, instead
  of one dropdown that hid the fact that you could type your own value. The
  bundled Biomarker GF template's "Error handling" is a multi-line field, and its
  "Authorized for corrections" offers only "Trial Data Manager (TDM)" (the
  duplicate "TDM" choice is gone, and it is the new default).
- In the same dialog, a party dropdown starts on the template's own party,
  shown by its name, instead of a "(template default: …)" row.

### Fixed

- PDF export through the TinyTeX backend now retries with `xelatex` when
  `pdflatex` cannot typeset a character, for example the "≠" in the
  description of a not-equal rule. `write_dta(format = "pdf")` used to fail for
  such a DTA.

- `validate_template()` no longer rejects a creation template that writes
  `datasets:` in the verb form (`add:` / `modify:` / `remove:` / `order:`). It
  walked the verb keys as if they were datasets and reported
  `dataset_id_missing` for a valid template, so a library using the explicit
  form could not pass CI. It now checks the entries under `add:` and `modify:`
  and leaves the ids under `remove:` and `order:` alone.
- The app's Markdown export with "store as PDF" now always delivers a PDF. On
  a server with neither a LaTeX engine nor Chrome/Edge it used to give up with
  "neither produced a PDF. Exporting Markdown instead."; it now falls back to
  the app's built-in PDF writer, in a simpler layout.
- The app's built-in PDF writer no longer produces no file where the cairo
  graphics library is installed but cannot be loaded (macOS without XQuartz).
  R reports that as a warning and opens no device; it now falls back to the
  base PDF device like any other cairo failure.

- The app's Markdown export with "Export as PDF" ticked wrote its Markdown
  into a file named `.pdf` and then asked Pandoc to read and write that one
  path. When no PDF could be made, the Markdown text was delivered under a
  `.pdf` name that no PDF viewer can open. The working file is now always
  Markdown, the PDF is derived from it, and the download is renamed to `.pdf`
  only once a PDF exists; otherwise the Markdown arrives as `.md`.

- Exported rule text (Word and Markdown) now reads every condition operator in
  words. `greater`, `less`, `equal`, `not_equal` and `pattern` were printed as
  the raw key ("'AGE' greater '18'"), and `range` was printed as
  "one of ('1', '5')", which says something different from an interval.
  `print()` of a column-condition rule listed operator names where column names
  belong; it now prints each clause with its column and operator.

- `run_dta_app()` now checks for **shinyjs** up front, with the install hint,
  instead of failing inside the app, which attaches it unconditionally.

- `print_info()` of an "any" file handler no longer errors when the number of
  files has no upper (or lower) bound; it prints "unbounded", as the other file
  handlers do.

- `create_example_DTA()` aborts for an index with no example. Index 2 used to
  return `NULL` without a message, as did any index past the last example.
  `get_arrow_type()` now raises package (cli) errors like the rest of the API.
  `names()` of a column-spec structure no longer fails by reading a `columns`
  property it does not have. The "not found" error from `files()` named
  datasets, and `datasets()` printed "datasetss" for two missing names.

- The numbered Word base template no longer silently falls back to a stock
  template without a 'heading 4' style, which made the export fail later on its
  first level-4 heading. A missing bundled template now aborts with a
  reinstall hint. The qualification report's "Evidence inventory" section no
  longer promises a list of files "below" that it never contained.

- The "Create new from template" dialogs now use the full window height. The
  template list and its details grow with the window instead of stopping at a
  fixed height, and both steps open at the same size, no longer hanging low
  with a wide gap above them.

- The template picker's search box is now empty whenever the picker opens,
  including after Cancel and after "Back to templates". Previously the old
  search text came back and silently narrowed the list. "Back to templates"
  still returns to the template whose options were open.

- The app's "Export DTA YAML" file name now writes version dots as underscores
  (`..._v1_0_...` instead of `..._v10_...`), so versions `1.0` and `10` no
  longer produce the same name.

- In the app's rule editor, removing the first IF, THEN, grouped-condition or
  constraint row no longer leaves the remaining rows without field labels;
  every row now carries its labels for screen readers and the first row on
  screen shows them; every row's remove button is now a consistent ×.

- A grouped-condition row removed in the rule editor is no longer offered in
  the constraints' Left/Right lists; choosing it used to make Save fail with
  an unknown-condition error, and the lists were not refreshed when a row was
  removed.

- Platform templates now work with explicit dataset identities. The picker
  describes the required platform choice rather than reporting no datasets,
  and multiline suggestion callbacks close correctly so suggestions remain
  selectable. Computed histories compare every platform explicitly, including
  changes to followed dependencies, without choosing an implicit default.

- Child creation-template variants can no longer bypass ancestor seals through
  metadata defaults, option effects or dataset replacement. Unchanged
  ancestor-authored choices retain their existing seal exemption.

- `pattern` is now applied to numeric columns (it was silently skipped before),
  declared SAS formats are checked, a whole value beyond the 32-bit integer
  range in an Int column of a table typed in R is reported as a `type`
  violation, and an invalid regex no longer aborts `check()` later on; it is
  reported when the specification is built.

- **All ten open defects in the qualification register are fixed**
  (DEV-001, 003, 004, 005, 006, 007, 010, 012, 014, 015). Each register entry
  is closed and its pinning test now asserts the correct behaviour.

- A declared `SAS Int` column no longer silently accepts values outside the
  32-bit integer range: `5000000000` used to validate completely clean, so a
  receiving system could narrow and corrupt it with nothing in the transfer
  record. Such a value is now an import error (`out_of_range`), stored as `NA`
  with its raw text kept; the column-specification integer check enforces the
  range too (DEV-006).

- A declared `SAS Int` column is now always stored as an R `integer`. The
  storage type used to depend on the values in hand, so the in-memory and
  streaming engines could type the same file differently depending only on how
  it was batched (DEV-004). **Behaviour change:** a fractional or non-finite
  value in a declared Int column (e.g. `8.5`) is now an import error
  (`not_whole`) and becomes `NA` in the typed table. It used to keep the
  column as a double and be reported only on the column-specification axis.

- A `BESTw.` SAS format with no explicit type now infers `Num` instead of
  `Int`. `BESTw.` is SAS's general numeric format, and the generated JSON
  schema used to reject a legitimate decimal such as `1.25` (DEV-001). An
  explicit `type: Int` with a `BESTw.` format is still accepted.

- `messages()` no longer aborts for a dataset whose specification declares no
  columns; it returns zero rows. Any loop collecting messages across datasets
  used to fail outright on such a dataset, with an error that blamed
  `persist = TRUE` (DEV-005).

- The HTML validation report keeps its click-to-inspect detail when the
  transfer has a metadata issue. One metadata import error used to strip the
  detail from every message in the report. Metadata messages now get detail
  of their own, a failure to build detail for one dataset no longer affects
  the others, and a message whose detail could not be built says so (DEV-012).

- A questionable metadata date (such as `2026-12-31 at the earliest`, or a
  top-level date such as `after approval`) no longer turns into a clean one
  after a single save and reload. The original text is written back, so the
  import issue is still reported, unless the field has been changed since it
  was read (DEV-010).

- `export_column_value_table()` now aborts with a package error naming the
  expected class when given something other than a column specification
  collection, instead of a raw base R error (DEV-003).

- `write_table_to_file()` now returns `md5sum` as the single checksum string
  it documents (`NA_character_` when no checksum is requested), plus `n_rows`
  and `n_cols`. A transfer-integrity check written to the documented contract,
  such as `if (!is.na(res$md5sum))`, used to fail on a three-element list
  (DEV-007).

- The Word specification exchange now completes. `export_specs_table()` writes
  each format with its backend prefix, and `columns_specs_from_word()` accepts
  an empty Format or Length cell and, for documents written by earlier
  versions, an unprefixed format. A specification exported to Word could not
  be read back by the package that wrote it (DEV-014).

- A specification written with `write_columns_to_json()` no longer contains
  `{}` for unset properties, so it can be read back (DEV-015).

- **A conditional rule whose operator has the wrong number of values is now
  rejected when it is built.** `equals: [A, B]` used to be compared row by row
  with recycling, so the verdict depended on row order; `range: [0, 100, 5]`
  silently dropped the third bound, `range: 25` flagged every row, and a vector
  `pattern` used only its first element. Such a rule now aborts with a
  `dta_condition_arity_error` naming the column and operator (and pointing a
  multi-value `equals` at `in:`). A missing value no longer counts as a
  bound for the single-value operators or `range`, and `empty:` must be
  `true` or `false` (any other value used to mean "not empty" silently). A
  missing member of `in`/`not_in` remains allowed. Specifications that load
  today are unaffected unless they contain one of these clauses.

- **`columns_specs_from_word()` no longer truncates patterns.** A `#@pattern:`
  was cut at its first letter "n" (`^(Screening|Baseline)$` came back as
  `^(Scree`), because the regex's `[^\\n]` excludes the letter, not the line
  break. The export's six-column layout (no Length column) is now matched by
  header, and the function is stricter about what it reads. A Nullable cell starting with yes, y
  or true (in any case) means nullable, and a blank one leaves it unset rather
  than reading as "no". A table or `colnames` of the wrong width, or a Length
  cell that is not a number, is an error instead of a misaligned or silent read.

- **A dataset value inside a `{#DATASETS}` region is no longer read as a
  placeholder** (DEV-016). A description of "Title is {DTA_TITLE}" or
  "{YAML_EMBEDDED}" now renders as that text. A real block placeholder
  elsewhere in the template that shares a value's spelling now renders too;
  it used to be left as text.

- `colspec()` now raises a `dta_colspec_not_found` error for a column name or
  position the specification does not contain. It used to return `NULL` for an
  unknown name, silently truncate a fractional position and leak a raw
  subscript error for one past the end. `get_table()` now rejects a name vector
  longer than one with its own message, and `column_preview()` reports an empty
  specification as "not set" and validates `n`.

- The app's "Export as PDF" no longer hands out a title-only page when the
  document text cannot be generated: the export now fails with the reason.

### Changed

- **Posit Connect now deploys the repository root, and the app runs the
  DTAtools of the same commit.** Before, Connect deployed
  `inst/shiny/dta_app/` and installed DTAtools separately from GitHub, at a
  SHA pinned in that folder's `manifest.json`. The pin was set to the pull
  request's *base*, so the deployed package never included the change that
  deployed it. The new root `app.R` installs the deployed checkout with
  `R CMD INSTALL` (base R only), then serves the app bundled inside that
  install. The install is cached in the bundle directory under a hash of the
  package sources, so only the first worker after a deploy pays for it
  (45–60 s on a Windows dev machine, 2 s warm). That is at Connect's default
  60 s initial timeout, so raise it in the content's Runtime settings (for
  example to 180 s).
  The root `manifest.json` carries no DTAtools entry. `check_manifest.R` now
  checks that it lists every `Depends`/`Imports` package, because a missing
  one fails the install on Connect. On Connect (`POSIT_PRODUCT=CONNECT`),
  `.Rprofile` skips renv activation and turns off Shiny's `R/` autoloading;
  otherwise Shiny would source the package's `R/` loose before `app.R` runs.
  `app.R` turns autoloading back on for the app's own helpers.
  **Migration, once per Connect instance:** create a new Git-backed content
  item from the repository root (`/`), on `master` and `dev` respectively. Move
  the vanity URL and content variables (`DTATOOLS_TEMPLATE_*`, …) across, then
  delete the old item. Connect cannot repoint an existing item to another
  directory, and the old items stop updating once their manifest is gone.
- The deploy-pin machinery is gone: `bump_version.R --set-deploy-sha`,
  `--set-deploy-ref` and `--set-release-sha`, `ref_shape.R`, the
  `manifest-release-sha` and `manifest-sync` workflows, and the manual pin PR
  that finished every release. A release no longer touches the manifest, so
  the recurring `manifest.json` conflict between `master` and `dev` cannot
  occur. The manifest's only checksum is `app.R`'s: run
  `bump_version.R --sync-manifest` after editing it, which `r-style` enforces.
  REQ-ENV-017 (app files match the app manifest) is retired with its test.
  The app files are still covered by the IQ-ENV-016 baseline.
- CI is tiered. A pull request into `dev` runs `R CMD check` on
  `ubuntu-latest (release)` only, the qualification quick scale on Linux only
  (and only when `R/`, `inst/`, `tests/`, `DESCRIPTION` or `NAMESPACE`
  changed), and no coverage jobs; style and pre-commit run as before. A pull request into `master`, one labelled `full-ci`, a manual
  dispatch and a new nightly run on `dev` get the full suite: all five
  `R CMD check` legs, the qualification standard scale on three operating
  systems, and both coverage jobs with their floors. The tier is decided once,
  in `.github/workflows/ci-tier.yml`, which absorbs R-CMD-check's inert-diff
  classifier. The `push: dev` runs of the qualification and coverage workflows,
  which repeated the pull request's own run, are gone.

- The bundled Biomarker GF creation template now uses the latest source DTS
  version, 5.0 (2025-11-28), with a single matching version-history entry.

- Data that passed before may now fail the `format` or `pattern` checks,
  including numeric columns with a pattern.

- A column spec whose declared `values` or `examples` do not fit its own type,
  length, format or pattern is now refused when it is built, so older YAML or
  Word specs and saved sessions with such values no longer load until they are
  corrected (for example an ISO date example under `DATE9.`, or `TIME8.2` with
  a fractional-seconds example that needs 11 characters).

- A column specification set whose rules name an undeclared column, repeat a
  rule id, put a range on a non-numeric column, or compare against a value the
  column cannot hold is now refused when it is built. Older YAML with such
  rules no longer loads; `lint_dta()` lists what to fix.

- In the app, deleting a column that rules use is blocked, and renaming a
  column renames it inside its rules.

- A non-integer `length` in the column form is rejected instead of being
  silently dropped.

### Added

- A creation template can record the versions it went through before it
  entered the template library with a hand-written `prior_versions:` block
  (version, optional date, free-text changes). The picker's history shows them
  after the first library version, whose computed history has nothing earlier
  to compare against. `validate_template()` reports a malformed entry as
  `prior_versions_invalid`.

- `lint_dta()` reports every problem in a DTA YAML file, list or object at
  once, using the codes of the check catalogue. `strict = TRUE` aborts on
  errors with the findings attached. The app runs the same check on load,
  apply and restore, and shows a spec-check list under the YAML editor.

- Column specifications reject `values` and `examples` that do not fit the
  declared type, length, format or pattern. `validate_template()` reports
  `column_spec_invalid` for such columns, and the app re-validates loaded data
  after a column or rule edit.

- `import_specs_from_json()` reads a specification written by
  `write_columns_to_json()`, rules included, so JSON is no longer a
  write-only format.

- IF and THEN condition rows in the app's rule editor can now be removed, like
  grouped-condition rows. Removing the only row empties it instead.

- **"Authorized for corrections" is now a picker in the app.** The Metadata
  tab offers the Receiver and Supplier contacts to choose from, accepts any
  other name typed in, and allows several people or none (empty leaves the
  field unset). A document whose `authorized_for_corrections` is a list is now
  shown in full instead of only its first entry, in edit and read-only mode
  alike. A single comma-separated string stays one entry.

- **The validation report now records what it was run over.** The header shows
  the generation time with its UTC offset, the DTAtools and R versions and the
  specification's version, and a new Inputs section lists every table and file
  the verdict rests on: a streamed or file dataset's delivered files with
  their size and modification time, and an in-memory table's content-hash
  stamp. Nothing is re-read to produce it.

- **The qualification suite and code coverage now run in CI.** The quick
  qualification tier runs on every pull request into `dev` or `master` and on
  every push to `dev`; until now its OQ/PQ cases had never run in CI, because
  the scheduled workflow fires only from `master`, where it did not yet exist.
  A new `test-coverage` workflow publishes line coverage of `R/` and the list
  of lines no test executes. It also measures, separately, the coverage of the
  package's product code by the qualification suite alone, without the unit
  tests (75.5% at baseline, with a floor that rises toward 95%); the scope is
  stated in the validation plan.

- **A computed version history for every creation template.** The app's
  template picker now shows what changed in the selected version and, behind
  "Full history", every version of the template since the first. Nothing is
  written by hand: each version is built exactly as "Create new from
  template" would build it and compared with its predecessor, covering the
  template's options and slots, the document metadata and every dataset
  column. A new release of a template that another one follows (`extends:`,
  dataset imports or vocabularies referenced bare or as `@latest`) is listed
  in the follower's history too, because it changes what the follower builds
  without changing its version number. Pinned references produce no such
  entry.

- `explain_messages()` prints each validation message in plain language: the
  violated constraint (for example "Must be one of: 1234, 5678.") next to the
  offending value, using the same wording as the HTML report. `check()` now
  points to it when a run finds errors.

- **The column editor opens its vocabulary picker on the right vocabulary.**
  A vocabulary can name the columns it is for with a new optional `columns:`
  field: a bare id gets the codes, and `{id: GFTEST, field: label}` gets the
  labels. "Choose from vocabulary…" then preselects that vocabulary for the
  column being edited. A column without a declaration is matched by its
  current values instead, so a column built from a `values_from:` binding finds
  its vocabulary again. The picker gains a "Write as: Codes / Labels" choice,
  which lets the decode half of a code/decode pair take the labels. When none
  of a column's values are in the chosen vocabulary yet, every term starts
  ticked.

  The picker's terms are now a checklist instead of a box of chips. Each term
  shows its code, label and description, and the list keeps a fixed height and
  scrolls, so a 300-term vocabulary no longer pushes the buttons off the
  screen. From 11 terms up a filter narrows the list. All and None act on the
  terms shown, and a live count says how many are selected and shown. Values
  the column already holds that the vocabulary lacks are listed as "Not in this
  vocabulary" and stay ticked, so adding a term no longer drops them. In the
  "Create new from template" dialog, a vocabulary choice with hundreds of terms
  selected now scrolls inside its box instead of growing the dialog. When a
  vocabulary's `columns:` names the column being edited, the "Choose from
  vocabulary…" button is highlighted and a line under it says which vocabulary
  (it follows the column ID as you type; a column whose values already belong
  to a different vocabulary is not highlighted, because the picker opens on that one). The term filter now matches every
  word you type, in any order, and takes the cursor as soon as the terms
  appear, so picking a few terms out of 300 needs no scrolling. The shipped `gf_test`,
  `gf_tstdtl` and `starter_terms` vocabularies declare their columns.
  `validate_template()` reports a malformed `columns:` entry as
  `vocabulary_invalid`.

- Creation templates can offer an explicit structural platform choice before
  agreement editing. Each choice selects its own datasets, metadata defaults
  and source suggestions; missing or unsupported choices are rejected.
  Template validation checks every variant, and document provenance records
  the selected platform and source revision.

- Creation-template narrative options with source suggestions now retain an
  editable multiline input; choosing a suggestion or `(leave blank)` updates
  the value collected by the existing template creation flow.

- **Structured study identity and ordered agreement clauses.** `DTAMetaData`
  accepts optional `study` identifiers and named `sections` with titles and
  plain-text paragraphs. They round-trip through YAML and template inheritance
  without changing dataset constraints. The app provides study editing,
  section editing/reordering and additional transmission fields for delivery
  scope, packaging, security, checksums, test transfers and blinding requirements.
  Default document exports include the new metadata; custom Word templates
  can use `{STUDY_ID}`, `{PROTOCOL_ID}`, `{STUDY_TABLE}` and
  `{AGREEMENT_SECTIONS}`. Legacy metadata remains valid, with empty new
  properties omitted. Study identity carries over by default when drafting a
  revision; agreement sections require explicit opt-in.

- template libraries are organised into folders by file kind: `templates/`
  (creation and dataset templates), `parties/`, `vocabulary/` and
  `export-templates/`, with the optional `dta-app.yaml` at the library root.
  `validate_template()`, the Shiny app's `dir:`/`pkg:`/`git:` sources, a
  package's `inst/dta-templates`, `./dta-templates` and
  `DTAtools.template_dir` all read this layout. The bundled demo library is
  `system.file("extdata", "library", package = "DTAtools")`; the CI workflow
  files moved to `extdata/ci/` and the bundled Word templates to
  `extdata/word-templates/`.

- **A qualification suite that produces audit-grade evidence for an installed
  copy of the package.** `run_qualification()` runs an installation,
  operational and performance qualification against the *installed* namespace
  and writes an evidence bundle: a Validation Summary Report, a requirements
  traceability matrix, per-step expected-versus-observed records anchored to
  the file and line that produced them, a record of the environment, a
  contemporaneous run log, and a hash manifest covering all of it. The suite
  ships in `inst/qualification/`, so it is available wherever the package is
  installed, and needs nothing beyond R, the package and `testthat`; reports in
  HTML, Word and PDF are produced when the tooling for them exists and are
  recorded as unavailable when it does not.

  It answers a question the developer test suite cannot. Those tests are not
  installed with the package, are not traced to requirements, and record only
  whether something held rather than what was expected. This suite states its
  expected values before it runs, never takes one from a stored snapshot of the
  software's own output, and keeps a register of known defects that fails the
  run if a registered defect stops reproducing.

  The suite covers every exported function across fifteen functional areas,
  from reading a specification to the behaviour of the streaming engine at ten
  million rows, and its performance stage checks that the same delivery yields
  the same verdict whatever the scale tier, thread count, batch size or locale.
  Expected results are computed from how the test data was built rather than
  recorded from a run, which is what lets a correctness claim survive a change
  of scale.

  Writing it surfaced a number of defects and documented limitations in the
  package itself. They are listed in `inst/qualification/deviations.yaml`, each
  open entry bound to a test that asserts it still occurs, and each reported at
  every run; a registered defect that stops reproducing fails the run rather
  than passing quietly. Nothing here changes validation behaviour -- the
  findings are recorded so that they can be assessed and fixed deliberately.

  Before release, five defects were introduced into the package one at a time
  to confirm the suite is capable of failing, and each was caught by the test
  cases whose subject was the behaviour broken. The results are recorded in
  section 4a of `inst/qualification/docs/validation-plan.md`, including one
  control that at first did not fire: an equivalent mutation in the branch for
  a lazily held table whose file has vanished, which no case exercised. That
  branch is now covered by REQ-ROBUST-017 and OQ-ROBUST-017, and a mutation
  that changes its behaviour is caught.

  The developer test suite is executed too, when the package was installed
  with its tests, and reported as supplementary evidence. It runs in a separate
  process under a time bound, so it cannot influence the qualification and a
  developer test that blocks cannot stop the run.

  `qualification_requirements()` returns the requirements being verified.
  See `inst/qualification/README.md` for how to run, review and sign a
  qualification, and how to verify a bundle has not been altered.

- **Word templates can now emit real tables, not just text.** Every
  `{PLACEHOLDER}` in a `.docx` template used to resolve to a character string
  written into a single Word text run, so the richest thing a template could
  produce was one paragraph with manual line breaks and leading-space
  indentation. Column specifications and validation rules had no table
  representation at all — a template could ask for `{TOTAL_COLUMNS}` and
  `{TOTAL_RULES}`, two integers, and nothing more.

  Nine **block placeholders** now expand to document structure instead:
  `{COLUMN_SPECS}`, `{VALIDATION_RULES}`, `{FILE_SPECS}`, `{DATASETS}`,
  `{SUPPLIER_CONTACTS_TABLE}`, `{RECEIVER_CONTACTS_TABLE}`,
  `{SIGNATURES_TABLE}`, `{VERSION_HISTORY_TABLE}` and
  `{AUTHORIZED_CORRECTIONS_LIST}`. The first four accept a dataset argument —
  `{COLUMN_SPECS:ADSL}` renders one dataset, the bare form renders every
  applicable one under its own heading. They are rendered by the same builders
  the built-in layout uses, so a templated document and a built-in one now say
  the same thing about the same `DTA`.

  A block placeholder must be the only text in its paragraph, and must sit in
  the document body — not inside a sentence, a table cell, a header or a
  footer. Anything left over is reported in a single warning naming the tokens
  and why. A `variables` entry of the same name still wins and still renders as
  plain text, so existing callers are unaffected.

  Tables are sized to 100% of whatever text column the template's page has
  rather than to a fixed inch width: the built-in layout gives its widest tables
  landscape pages of their own, but a user template's page geometry is not the
  exporter's to change. Headings use the template's own `heading N` style when
  it defines one — so the block joins the template's table of contents — and
  fall back to direct formatting when it does not.

  `dta_template_placeholders()` reports the block tokens alongside the inline
  ones, tagged by a `"kind"` attribute.

- **Word templates can repeat a region once per dataset.** A body paragraph
  holding only `{#DATASETS}`, paired with a later paragraph holding only
  `{/DATASETS}`, now marks a repeating region: everything between the two —
  paragraphs and tables alike — is emitted once per dataset the transfer
  declares, in the transfer's own dataset order, and the marker paragraphs
  themselves are removed. A transfer with no datasets produces no region at
  all.

  Six placeholders resolve inside a repetition to that one dataset's own
  values: `{DATASET_NAME}`, `{DATASET_TYPE}`, `{DATASET_DESCRIPTION}`,
  `{DATASET_FILE_COUNT}`, `{DATASET_COLUMN_COUNT}` and `{DATASET_RULE_COUNT}`
  (the last two are zero for a non-tabular dataset). A dataset block
  placeholder written bare inside the region — `{COLUMN_SPECS}`,
  `{VALIDATION_RULES}`, `{FILE_SPECS}` or `{DATASETS}` — binds to the current
  dataset and contributes only its table, without the heading it would
  otherwise generate, because the region's own paragraphs are what supply
  that heading; an explicit `{COLUMN_SPECS:ADSL}` is left exactly as written,
  the same as it renders anywhere outside a region. A value supplied through
  `variables` still wins over any marker in every repetition, and images
  inside a region are repeated with fresh drawing ids (bookmarks, footnote
  and comment references inside a region are copied as they are).

  A region marker must be the only text in its body paragraph, the same rule
  a block placeholder already follows, and regions do not nest — an inner
  `{#DATASETS}` is left as ordinary text. Sequential regions in the same
  document are fine. A marker that is not alone in its paragraph, or that has
  no counterpart to open or close it, is left as written and named in the
  existing warning about block placeholders left unchanged, which now also
  explains the region rules. The marker prefix is part of the placeholder
  grammar, so any `{#word}` or `{/word}` a template contains is treated like
  an unknown placeholder and named in the unresolved-placeholder warning — a
  mistyped `{#DATASET}` is reported rather than silently left in place, where
  such text used to pass unnoticed.

  `dta_template_placeholders()` lists `{#DATASETS}` and `{/DATASETS}` with
  kind `"region"` and the six dataset placeholders with kind `"dataset"`;
  both keep their description rather than a single value even when called
  with a transfer, exactly as a block placeholder does.
- **The app's column editor has a search box.** "Edit columns" now filters
  the column specs as you type, and the filter stays in place when you edit
  a column and come back to the list. While the list is searched or sorted
  by a header, the move arrows are hidden — they swap a column with its
  neighbour in the specification, which is no longer the row next to it on
  screen — and a "Show all in spec order" link brings them back. Edit and
  remove keep working on the filtered list.
- **Contacts can be reordered in the app.** The Receiver and Supplier people
  lists have move up/down buttons in edit mode, and the order is saved to the
  YAML.

- **The app's rule editor has the same search box.** "Edit rules" filters
  the rules as you type, keeps the filter across edits, and hides the move
  arrows while the list is searched or sorted, exactly as the column editor
  does.

### Changed

- **The "Create new from template" options dialog is redesigned.** It is now a
  wide dialog whose title and buttons stay in view while the form scrolls. A
  sidebar names the template (id, version, library, lineage, description),
  lists the datasets it creates and links to each part of the form,
  highlighting the one being read. Every field is one row, label and help on
  the left and the control on the right, so the controls line up in a single
  column. Options are grouped by the metadata block they fill (for example
  "Transmission"), yes/no options are switches that read "Yes" or "No",
  required parties and vocabularies carry a "Required" tag, and carry-over is
  a visible section whose field list only appears once a source is chosen.
  "Back to templates" moved to the left of the footer.

- **The app's "Export DTA YAML" file name now carries the document version.**
  The download is named `<title>_v<version>_<date>.yaml`, with the dots of the
  version removed (version `1.2.0` gives `Title_v120_2026-11-04.yaml`; any
  other non-alphanumeric character goes too, so `1.2.0-beta` gives `v120beta`).
  A document without a version keeps the old `<title>_<date>.yaml`.

- **The qualification report no longer calls a requirement with a known
  defect against it "verified".** A requirement whose test cases all passed
  but that an open or pending deviation affects is now reported as
  `verified_with_deviation`, and the traceability matrix names the deviations
  against it in a new column. SUMMARY.txt, the report and
  `results/requirements.csv` count these separately from clean verifications.
  Previously a reproduced defect's binding step passed like any other, so the
  requirement it contradicts read as verified in section 7 while section 8
  listed the defect. The verdict rules are unchanged (REQ-CORE-011).

- **The qualification suite now reproduces DEV-002 and DEV-016 itself.** Both
  were registered as `pending`, so no run checked that they still occur.
  OQ-VAL-038 binds DEV-002 (an unchanged table with an unnamed-timezone
  timestamp is revalidated after a rebuild; its `affects` is corrected to
  REQ-VAL-015, the skip requirement), and OQ-EXPORT-048 binds DEV-016 (an
  inline placeholder spelled by a dataset value is resolved inside a region).

- **`validate_template()` now rejects a dataset without an `id`.** A dataset
  template or an inline template dataset whose `id` is absent, null or empty
  is reported as `dataset_id_missing`, an error. The app already refused to
  load such a dataset template, even when every import names it with `as:`,
  but `validate_template()` used to pass it. An `id`, `name` or `description`
  written as a list or as a missing value is reported as
  `dataset_field_invalid`, naming the key as written. A dataset in the old
  shape (`name:` with no `id:`) has no id and is reported the same way.

- **Datasets now have an `id`, a `name` and a `description`.** The identifier
  a dataset used to carry in `name` is its `id` (the key in a DTA, in every
  validation message, in `load_file()` and in `{COLUMN_SPECS:<id>}`); `name`
  is now the human-readable label that `description` used to hold; and
  `description` is a new long free-text field. `DTADataSet()`,
  `DTADataSetTabular()` and `DTADataSetFile()` take `id` as their first
  argument and abort when called without one. **Breaking:** there is no
  backwards compatibility. YAML written in the old shape -- a dataset with
  `name:` but no `id:`, including dataset templates and inline template
  datasets -- is refused with "A dataset needs an `id`" rather than
  reinterpreted; rename the identifier key to `id:`. (A reinterpretation
  would also silently turn a new-shape entry that merely forgot `id:` into a
  different dataset.) A DTA's dataset list must now be keyed by each dataset's
  `id`. In the app, the sidebar and the dataset heading show the name with the
  id beneath it, the long description appears under the heading, and the
  add-dataset and Details dialogs edit all three. Exported documents head a
  dataset "Name (id)". Word templates gain `{DATASET_ID}` and `{DATASET_IDS}`;
  `{DATASET_NAME}` and `{DATASET_NAMES}` now render the name (the id where none
  is set) and `{DATASET_DESCRIPTION}` the long description, so a template that
  printed `{DATASET_NAME}` for the identifier should switch to `{DATASET_ID}`.
  A template `patch:` that sets `description` now sets the long description;
  set `name` for the label. In a template whose inline datasets still use the
  old shape, its own `sealed:`/`required:` paths into them are remapped along
  with the fields (`datasets.<x>.description` → `.name`, `.name` → `.id`).

- **The "Create new from template" picker narrows to any number of template
  libraries.** The source filter was a radio group that could show one
  library or all of them; it is now a set of library chips, each with its
  template count, and any combination of them can be checked (nothing checked
  shows every library). A template whose parent lives in a library that is
  filtered out is listed at the top level instead of disappearing, and still
  names the template it extends.
- The picker is a wider dialog with the template list and the selected
  template side by side, so its version, lineage, description and what it
  creates are in view without scrolling. Rows use the full width of the list
  (they filled under half of it), the library badge on each row is legible
  (it was white on white), search highlights no longer insert stray spaces,
  "Refresh templates" moved to the dialog footer, and a double-click on a row
  goes straight to the options step.
- Two templates that both extend a template not in the list (an abstract
  base, or one in a filtered-out library) are separate families again: each
  counts and expands only its own variants.
- `create_template_repo()` writes the starter files into `templates/`,
  `parties/`, `vocabulary/` and `export-templates/` and ships a comprehensive
  README documenting every template feature, app configuration and validation
  codes.
- `template_in_subdirectory` messages name the library folder to move files to.

- **Choosing a template is now a search, not a dropdown.** "Create new from
  template" used to list every template in one flat dropdown, grouped only by
  source. The picker now groups templates into families derived from
  `extends:` and shows them as a collapsible tree: a deviation sits indented
  under its base with an "extends …" line, and a family collapses to its top
  row with an "n variants" badge until one of its members is selected.
  Searching matches the start of any word in the label, id, description and
  every ancestor's label and id, so "biomarker" finds a whole family, "acme"
  finds only the vendor deviations, and "one" does not drag in every
  "stand-alone"; matches are highlighted and shown as a flat list rather
  than a tree. A "Source" filter appears once more than one template library
  is configured, and pressing Enter in the search box continues with the
  selected template — the first match, unless another one was picked. A
  panel below the list always describes the selection: its versions, the
  exact resolved lineage ("based on …"), and a summary of what it will ask
  for — or, for a template that fails to load, its error, shown before *Use
  this template* can be pressed rather than after. The list itself no longer
  re-renders on every click, only when the search or the source filter
  changes, and going back to it keeps the search text and selection intact.

- **Filling in a template got shorter and clearer.** Every option with
  `choices:` is now one combobox instead of a dropdown padded with
  "(leave blank)" and "Custom..." rows plus a companion text field: pick a
  suggestion, choose "(leave blank)", or type a value directly. Typing is
  allowed only when the template allows it — `allow_custom:` still governs
  this, and `type: select` is strict by default unless the template opts in
  with `allow_custom: true` (no bundled template uses `type: select`, so
  nothing changes for any template shipped today). Boolean options are
  checkboxes rather than Yes/No dropdowns, and options now lay out in a
  two-column grid so long forms read shorter. Party slots name the template's
  own default affiliation instead of an opaque "(use template default)".
  Vocabulary pickers show each term's description, chosen terms as removable
  chips, "All", "None" and "Default" links with a live "n of m selected"
  count, and a "Choose at least n." hint for `min:`; an open-mode slot still
  lets you type a term and press Enter to add it. The dialog's back button
  now reads "Back to templates".

- **The app has a calmer, document-like look.** Same workflow, same
  controls: the masthead is flat deep green with the logo's accent rule, the
  landing page opens on one large drop target, the sidebar summarises
  validation as a segmented status bar, and status is shown as a coloured
  left rail on dataset rows, the dataset header and loaded files instead of
  tinted backgrounds. Type is IBM Plex Sans with IBM Plex Mono for
  identifiers, tabs are underlined, and dialogs, menus and notifications share
  one set of surfaces.

- **A pull request that cannot affect `R CMD check` no longer runs it.**
  `.github/workflows/R-CMD-check.yaml` gains a `changes` job that classifies
  the pull request's diff and skips the five-leg matrix when every changed
  path is inert for the check. The release-finishing manifest pin is the case
  that prompted it: #124 was four lines of `inst/shiny/dta_app/manifest.json`,
  and it spent 91 minutes of matrix time across five platforms establishing
  that four lines of JSON had not broken the package.

  The set of inert paths is an *allowlist*, so a file nobody has classified
  runs the full matrix by default. It holds `docs/`, `thoughts/`, `.claude/`,
  `CLAUDE.md`, `CLAUDE.local.md` and `CHANGELOG.md` — every one of which
  `.Rbuildignore` already keeps out of the built tarball, so the check never
  sees them at all — plus two paths that do ship: `inst/shiny/dta_app/manifest.json`,
  a Posit Connect deployment descriptor that no R code, test, roxygen example
  or vignette reads, and `README.md`, which `R CMD check` reads only under
  `--as-cran` and only to scan for URLs, reporting what it finds as a note
  that cannot fail a build configured to error on warnings. `.github/` is
  deliberately *not* on the list, so a change to the workflows themselves
  still runs everything.

  This is a job-level conditional rather than `paths-ignore` on the trigger,
  and the distinction is not a stylistic one. The five matrix legs are
  required status checks on `master`, and a workflow skipped by path filtering
  never reports its contexts at all — they would sit at pending and the pull
  request could never be merged. Since every release ends in a manifest-only
  pull request into `master`, `paths-ignore` would have deadlocked the release
  process itself. A job skipped by a conditional reports success, which is why
  the decision is spent there instead.

  Nothing about what actually gets checked changes. `r-style.yaml` is gated by
  none of this, so `check_manifest.R` — the check that genuinely validates a
  manifest-only change — still runs on every pull request.

### Removed

- **Breaking: the legacy rule spellings are gone.** The `check_range`,
  `check_unique`, `check_col_condition` and `check_group_condition` rule types
  are no longer accepted; a rule is `col_range`, `col_unique`, `col_condition`
  or `group_condition`, and `@type` now holds exactly that value. The singular
  `column:` key on `col_range` / `col_unique` rules is gone too: write
  `columns:`. `DTARuleFactory()` now rejects any argument that is not an exact
  argument of the rule's constructor, where it used to let R partially match an
  abbreviation such as `column` onto `columns`.

### Fixed

- The shipped example specifications and the documentation now write
  `columns:` on `col_range` / `col_unique` rules; they had relied on partial
  argument matching to load.
- "Include YAML in document" is no longer offered with PDF export, where the
  hidden comment printed as a paragraph of literal text. In the Markdown file,
  a `-->` inside the YAML no longer ends the comment early: it is written as
  `--&gt;`, the one change made to the embedded YAML.

- A Markdown export that fell back from PDF is saved as `.md`, not as a
  `.pdf` file holding Markdown.

- The CI files `create_template_repo()` writes now work once their DTAtools
  install placeholder is filled in. The GitHub workflow passed
  `packages: none` to `setup-r-dependencies`, which asks for a package called
  `none` and failed the job before validation ran; it now installs `remotes`,
  which the install examples in all three files call and none of them used to
  install. The Jenkinsfile now installs into a library of its own (set through
  `R_LIBS`), since Jenkins runs the container as a user who cannot write to
  the image's site library.
  The files' header comments no longer describe DTAtools' own deployment as
  if it were the user's repository, and they list `*.dta-vocabulary.yaml`.
- The authoring guide `create_template_repo()` writes as `README.md` now
  covers creation-template `variants:` and lists the `variant_invalid`
  validator code.
- `create_template_repo(examples = FALSE)` no longer ends by suggesting
  `validate_template(path, strict = TRUE)`, which always fails with
  `no_templates` on a repository with no templates; it says to add templates
  first.
- A creation-template option that has both `target:` and `effects_all:`, and no
  `effects:`, now writes the selected value to its target. Before, the
  `effects_all:` block took the place of the missing `effects:`, so the value
  was silently dropped and the option lost its default inherited from
  `base.metadata`.

- In a `{#DATASETS}` region, a bare `{COLUMN_SPECS}` or `{VALIDATION_RULES}`
  now renders nothing for a file dataset, instead of a "No tabular datasets."
  note that was false for a document that has tabular datasets.

- The app's contact editor no longer loses its open dialog when a "closed"
  report from an earlier dialog reaches the server late. Before, Save in the
  freshly opened editor could then silently do nothing.

- `inspect()` on a streamed table reads the row context in the same order the
  validation scan numbered its rows, so the row shown is the row the message
  names also when the file is read in several batches.

- The Markdown exports escape a dataset's name, description and template
  fields, as they already did for agreement sections, so a `#` or `*` in them
  no longer restructures the document.

- Custom Word exports retain complete transmission statements and additional
  transmission fields rather than truncating or omitting them. Unspecified
  test-upload and blinding decisions are no longer rendered as an explicit
  "No"; a supplied `FALSE` still renders as "No".

- metadata-only `abstract: true` creation templates can serve as shared bases
  without dummy datasets; concrete descendants must still supply or inherit
  at least one dataset. Empty resolved concrete templates now fail loading
  and are reported as `instantiate_failed` by `validate_template()`.

- **`run_qualification()` now rejects a bad `scale` or `include_unit_tests` the
  same way it rejects its other arguments.** Both went through `match.arg()`,
  whose failure is a base R error: no condition class a caller can match, and a
  message rendered in the system language, sitting two lines above four
  arguments that abort with a package condition. A caller could not branch on
  it portably, and a test could assert nothing about it beyond "some base R
  error occurred" -- which any unrelated failure in the same call satisfies
  equally. Both now abort with a package condition naming the argument and its
  permitted values. The accepted values and the defaults are unchanged.

- **A table carrying the same column name twice is no longer certified clean
  with one of those columns never checked.** `table[[name]]` returns the first
  match, so every per-row check inspected one column and never saw the other,
  while the structural gate compared the declared names against the table's
  with `setdiff()` -- a set operation, blind to repetition, so three columns
  bearing two distinct names looked like an exact match for the two that were
  declared. A delivery whose duplicated column held values that must fail came
  back with no errors at all. Duplicate names arise in practice from merged
  extracts, a copy-paste in an export program, or two long names truncating to
  the same string. Such a table is now refused rather than reported on, because
  it is not invalid but undecidable: nothing in the package may choose which of
  the two columns the specification describes. The refusal is reached from the
  column names, before a row is read, so a large source is not scanned to the
  end to be told something its header already settled. Tables with distinct
  column names are unaffected.

- **The validation report's overview no longer says every target passed when
  the metadata failed.** The summary cards were built from `results()`, which
  carries one row per dataset target and none for metadata -- so a transfer
  that was invalid *only* because of a metadata import error, a transmission
  date carrying trailing text for instance, headlined as one target passed and
  none failed, with the fault visible solely as a message row further down the
  same page. The overview is the first thing a reviewer reads and for many it
  is the only thing, and it disagreed with the transfer's own verdict, which
  has always counted metadata import errors. The report now carries a row for
  the metadata axis when, and only when, metadata has something to report. A
  transfer with sound metadata renders exactly as before.

- **A failed export no longer replaces a good delivery with a header-only
  file.** `write_table_to_file()` wrote straight to the destination, and base
  R truncates that file and writes the header before it converts the data
  columns -- so a conversion that failed partway left a header sitting where a
  complete export used to be. That is worse than leaving no file: a
  header-only file still reads as a table, with no rows, and a table with no
  rows breaks no constraint and so validates perfectly clean. Both the plain
  and the gzip branch now write to a temporary file beside the destination and
  put it in place only once the whole table has converted, so a write that
  cannot finish leaves the previous contents exactly as they were.

- **`validate_table()` no longer reports a clean pass when its specification is
  not a specification.** This function signals "nothing wrong with this
  delivery" by returning the table unchanged. A `specs` argument that was not a
  `DTAColumnSpecCollection` -- a path where an object was meant, a `NULL`
  coerced along the way, a list still being assembled -- produced no schema, no
  rules and therefore no errors, and the table came back unchanged. The caller
  was told the data was clean by a run that had never looked at it, and nothing
  in the answer distinguished it from a real one. The specification is now
  checked before anything else, at the point both the in-memory and the
  streaming paths pass through, and a specification that is not one raises.

- **The bundled Word template no longer prints its own placeholder.**
  `clinical_dta_template.docx` contains `{DATASETS_DETAIL}`, which was never in
  the placeholder catalogue and was supplied only by the Shiny app. Exporting
  with it from plain R — `write_dta(dta, template = ...)` — left the token
  printed literally and the dataset section empty. `{DATASETS_DETAIL}` is now a
  recognised alias for the `{DATASETS}` block, so the bundled template produces
  its dataset section wherever it is used.

- **The export dialog no longer offers a template with nothing to fill in.**
  "Use custom template" listed every `.docx` under `inst/extdata/templates`,
  which includes `dta_numbered_template.docx` — the reference document the
  *built-in* layout opens for its numbered heading styles, and which contains no
  placeholders at all. Choosing it produced a Word file with none of the user's
  DTA in it, silently. A template must now prove it contains at least one
  placeholder to be listed; a blocklisted filename would only have deferred the
  problem to the next styles-only document dropped in that directory.

- **A deviation of an abstract template no longer inherits `abstract: true`.**
  `extends:` merged the flag like any other scalar, so every concrete child of
  an abstract base was refused by *Create new from template* ("is abstract
  and exists to be extended") unless it wrote `abstract: false` itself, which
  nothing documented. `abstract:` now describes only the file that carries
  it, like `id:` and `version:` do.

- **Every modal whose body is built on the server now actually shows it.**
  Shiny decides whether to render an output from a visibility snapshot taken
  when the browser binds it, and re-checks that only for the containers it
  knows about -- a tab, an accordion. Nothing re-checks a modal, and Bootstrap
  5 shows one behind its backdrop's fade, so the dialog was still invisible at
  the moment everything inside it was bound: the renders were suspended and
  their HTML never sent. **Create new from template** was the visible
  casualty -- the picker opened with an empty body, and *Next* then reported
  that no template had been selected -- but *Create new*, *Add dataset*, the
  column/rule/file/details editors and the inline messages that report a
  rejected value were all blank the same way. The app now re-asserts the
  visibility of everything inside a dialog once it is really on screen.

- **Repeat clicks on an overloaded server no longer stack up the same
  dialog.** The button guard released a click after 1.5 seconds of silence
  from the server; a machine busy enough not to acknowledge the click in that
  time then let every further click through, and the *Edit contact* dialog
  opened once per click when the server caught up. The guard now waits five
  seconds, and the contact editor itself ignores a request for the dialog
  that is already open -- it learns from the browser when that dialog is
  closed, dismissed, or replaced, so reopening it deliberately still works.

- **A column spec that declares `values`, `pattern` or `nullable` but no
  `type`, `format` or `length` had every one of those constraints silently
  skipped.** Both the materialising and the streaming validation engines built
  their checks from the column's compiled JSON Schema, and a column with no
  declared type compiled to no schema at all, so a value list a specification
  author had written down -- the one thing that column actually constrained --
  was never checked against the data. Such a column is now checked like any
  other; a column whose schema still cannot be compiled now raises a warning
  of class `dta_columnspec_schema_failed` instead of failing silently.

- **`missing_values` on a tabular handler stopped the reader's own defaults
  from applying.** The declared tokens replaced the readers' default missing
  set of `""` and `"NA"` instead of adding to it, so a handler that declared,
  say, `"."` as missing also made a literal `"NA"` in the data stop being
  treated as missing. Declared tokens now add to the reader defaults rather
  than replacing them (REQ-FILE-004).

- **A DTA with duplicate, empty or `NA` dataset names is now rejected outright
  instead of silently validating the wrong one twice.** `check()` looks a
  dataset up by name, so two datasets sharing a name had the first validated
  twice and the second never -- and a `datasets` list assembled with no names
  at all, or with an empty string among them, was just as unrecoverable. The
  class validator now refuses such a `datasets` list, naming the duplicate
  names in the message.

- **A file dataset handler that declares several file name patterns no longer
  hides a missing one behind a delivered match for another.** When
  `pattern = TRUE`, one delivered file satisfying any of the declared patterns
  used to mark the whole handler as satisfied, so a second, still-missing
  pattern was never reported. Every declared pattern with no delivered file
  matching it is now reported missing on its own. Handlers using
  `pattern = FALSE`, where several names are alternates for one file, are
  unaffected.

- **A free-text top-level metadata date now records why it could not be read,
  instead of disappearing without a trace (closes DEV-009).** The top-level
  `date` field is `Date`-typed, so a phrase with no leading ISO date -- unlike
  the same phrase in a transmission date field, which is legitimate free
  text -- still becomes `NA`, but it now records an import issue for field
  `"date"` with reason `"not_convertible"`, carrying the original text.
  `check()` on the DTA now reports metadata as not ok for such a delivery
  instead of passing a date that was silently discarded. Transmission-date
  phrases are unchanged.

- **A descendant template can no longer overwrite a metadata field its parent
  chain sealed through an `options:` or `party_slots:` entry.** Only a direct
  edit of the definition tree was checked before, so a sealed field reachable
  through an option's `target:`, `effects:`, `effects_all:` or `set:` map --
  written only once the template is instantiated and a value is chosen --
  could still be overwritten from a descendant template with no warning. Such
  an entry must now be inherited unchanged from the parent that declared it;
  a violation aborts inheritance resolution with the sealed message, and
  `validate_template()` reports it under code `sealed_violation`.

- **A failed document export no longer replaces a good file with a corrupt or
  truncated one.** `write_dta()` (DOCX, Markdown and PDF),
  `write_dataset_metadata()`, the template-based DOCX writer, and the
  DOCX-to-PDF conversion all wrote to the destination directly, and each of
  their backends -- `officer::print()`, `writeLines()`, the PDF converters --
  truncates or creates its target before the write finishes, so a failure
  partway left a corrupt or empty file where a good export, possibly untouched
  for months, used to sit. Every one of these writers now writes to a staging
  file beside the destination first and puts it in place only once the output
  is complete and valid; a failed export now leaves an existing destination
  file byte-for-byte unchanged and no staging file behind.

- **The Shiny app's column and rule editors no longer lose or destroy data
  silently.** Renaming a column onto an id another column already holds is
  now refused with "A column named ... already exists." instead of the
  rename overwriting that column outright; saving a column in the editor no
  longer drops its examples and column class, since the editor form has no
  field for either and previously rebuilt the spec from the visible fields
  alone; and removing a group-condition or group-constraint row in the rule
  editor now actually removes it, instead of a deleted row's stale inputs
  being re-read and saved again.

- **`run_qualification()` no longer reports a clean pass over an evidence
  bundle it failed to write.** A results CSV or `results.json` that could not
  be written used to either go unnoticed or, for `results.json`, be replaced
  with a `"{}"` stub that then hashed and verified as if nothing were wrong.
  Any evidence file that fails to write is now recorded, the verdict is
  downgraded to `FAIL` (or `FAIL (PARTIAL)`), the missing files are named in
  `SUMMARY.txt` and the report, and no stub is written or hashed in their
  place; the remaining evidence, report and hash manifest are still produced.

- **Inspecting one message from a streamed table no longer materialises the
  whole table.** `inspect()` on a lazily-held (Arrow) table called
  `as.data.frame()` on the full delivery to show a few rows of context around
  a single failing row -- exactly the read `check()` had streamed to avoid.
  Only the columns, and, where a single row is shown, the rows actually
  needed for that message, are now read; row context on a one-shot stream
  already consumed by validation is reported as unavailable rather than
  silently empty.

### Security

- **"Restore previous session" is bound to the signed-in user.** The saved
  session was found by a random id kept in the browser's local storage, which
  every other app or page published on the same Posit Connect server can read.
  Where Connect authenticates viewers, the session file is now also keyed to
  and checked against the user, so a copied id no longer restores someone
  else's data. Deployments without authentication still rely on the id alone.

- **Uploaded data no longer stays on the server indefinitely.** The autosave,
  its tables, the staged copy of every upload and every export are deleted
  once they are older than `DTATOOLS_SESSION_TTL_HOURS` (default 24) and no
  live session is using them; exports go when the session ends, and
  "Start over" deletes everything at once. Autosaving also no longer copies
  every loaded table in memory and rewrites it to disk on each click: each
  table is written once and reused until it changes.

- **The PDF export no longer fetches images named in a document.** Markdown
  image syntax survived the earlier hardening, so a title like
  `![](http://internal-host/...)` made the server request that URL, and a local
  image path was embedded in the PDF. Images are now dropped before conversion,
  and the browser route's page may load nothing at all.

- Template sources whose git locator or `#ref` starts with `-` are rejected:
  git read them as options, and `--upload-pack=` runs a command.

- Validation messages downloaded as CSV or TSV no longer carry spreadsheet
  formulas: a cell starting with `=`, `+`, `-` or `@` (often a column name or
  value from the uploaded data) is prefixed with `'`.

- Export errors show only the error message, no longer the R call with its
  server paths.

- The app's headless-browser PDF route now blocks scripts with a
  Content-Security-Policy in the printed page. The `--disable-javascript` flag
  it passed before is not a Chromium switch and blocked nothing; the switch
  that does block scripts also stops the browser from printing.

- **The PDF export no longer lets a document's own text act as markup.** A DTA
  is a file that arrives from outside -- a supplier, a partner lab -- and its
  free-text fields were written into the intermediate Markdown unchanged. Both
  PDF routes then read that Markdown with Pandoc's default dialect, which has
  raw LaTeX and raw HTML passthrough switched on, so a metadata title of
  `\input{...}` typeset a file from the server into the delivered PDF, and one
  containing a `<script>` ran in the headless browser that prints the
  second route's PDF -- a document could reach the network from inside the
  server. Both conversions now pin the reader to a dialect without raw
  passthrough, and the browser is started with scripting disabled. Text that
  looks like markup renders as the text it is.

- **The file, column and rule editors escape the document text they display.**
  All three tables disabled HTML escaping for the whole table so that a row's
  action buttons would render, which also handed every other column -- file
  names, column labels and descriptions, rule descriptions and the values in a
  rule's conditions -- to the browser as live HTML. Escaping is now disabled
  for the button column alone.

- **A template's dataset reference can no longer name a file outside the
  template's own directory.** A `datasets:` entry is document content, not
  configuration, but it was resolved as an absolute path, or joined to the
  template directory and followed wherever it led, so a reference could climb
  out and load an unrelated file into the workspace. A reference now resolves
  only inside the directory the template was found in, or to a bundled file by
  bare name; an absolute path resolves nowhere. This is the rule
  `get_dta_creation_template_path()` already applied to template names.

- **A dataset value that spells a block placeholder renders as text inside a
  repeating region.** Expanding a `{#DATASETS}` region substitutes each
  dataset's values, and the pass that decides what is a block placeholder then
  read those values back as if the template had written them: a dataset
  described as `{SIGNATURES_TABLE}` grew a real approval-and-signatures table
  in the document people sign. The two passes now agree that a value is a
  value, which is the rule the rest of the mechanism already followed.

- **Text taken from a specification could execute as a `cli` format string in
  a validation failure message.** Rule ids, rule and constraint messages,
  column names, and template file names and paths all reach a condition
  message built with `cli`, which treats `{...}` in its input as R code to
  evaluate -- so a rule id or a template file name containing `{some.expr}`,
  arbitrary text chosen by whoever wrote the specification or template rather
  than by the person running validation, was evaluated instead of shown.
  `validate_rules()`, `validate_table()` and `validate_template(strict = TRUE)`
  now reproduce such text literally in their condition messages, and so does
  `summary()` of a qualification result when it prints a failure message.

## [0.25.0] - 2026-09-07

### Added

- **A specification can now be started from nothing.** The app's landing page
  gains a **Create new** button alongside *Create new from template* and *Load
  example*. It asks only for a title and a version, then opens the workspace on
  an empty DTA — metadata only, no datasets — ready to build up by hand with
  **+ Add dataset** and the Metadata tab. Its version history opens with a
  single entry for the version just chosen, so an exported specification
  records the version it started at rather than first appearing in the history
  at whatever it is next bumped to. Until now every way into the app read an
  existing document: a YAML file, the bundled example, or a template
  expansion. A newly created document arrives in edit mode, because an empty
  specification is only worth creating if you can immediately start filling
  it in.

- **An ancestor template can now constrain its descendants.** `sealed:` names
  paths a descendant may not change, and `required:` names paths that must hold
  a value before a document can be built; both take the same dotted paths the
  merge itself uses, so `options.header.default` addresses exactly what
  `modify:` would. Both accumulate down the chain and are never subtractive — a
  child cannot unseal what an ancestor sealed, nor drop an inherited
  requirement — and a template's own `sealed:` binds its descendants rather than
  itself, since a seal that bound its declarer would forbid it from writing the
  field it seals.

  The two are checked at different moments, and deliberately so. A seal is
  checked when the chain resolves, by comparing the value at each sealed path
  before and after the merge: one check covers every route a child could take —
  a `base:` override, a `modify:`, a `remove:`, an explicit `null`, a whole
  section replaced. A requirement is checked when a document is created, because
  an abstract parent is *supposed* to be allowed to leave it unset. A `base.`
  path is satisfied either by a descendant template setting it or by the person
  creating the document choosing it; a blank does not satisfy it.

  `validate_template()` reports `sealed_violation`, and warns
  `sealed_path_unknown` for a seal that matches nothing and so protects nothing.
  Note that rebasing a document does not consult `sealed:` — a seal constrains
  template authors, not every document.

- Party slots take `required: true`, the counterpart of a vocabulary slot's
  `min:`. A required slot refuses an absent selection and an explicitly empty
  one alike — the latter matters, because an empty selection means "deliberately
  none", which is the answer a required slot exists to reject.

- **Template collections take verbs, so a deviation can say what it means.**
  `options:`, `datasets:`, `party_slots:`, `vocabulary_slots:` and a dataset
  patch's `columns:` now accept an explicit mapping of `inherit:` / `remove:` /
  `add:` / `modify:` / `order:` alongside the existing bare list of entries,
  which is unchanged and still supported. Three operations that had no spelling
  before are now expressible: `inherit: [ids]` keeps only a named subset (a
  child wanting two of twenty inherited entries no longer writes eighteen
  removals), `inherit: none` replaces the parent's set wholesale, and `order:`
  applies to every collection rather than only `options:`. `add:` additionally
  requires its key to be new and `modify:` requires its key to be inherited, so
  a mistyped id is an error naming the mistake — in the bare form the same typo
  silently becomes an extra entry instead of the modification that was meant.
  `remove_columns:`/`add_columns:`/`modify_columns:` remain the original names
  for three of these verbs and keep working.

- Template values now have four states rather than two, uniformly in every
  section and at every depth: an omitted key inherits, a written key overrides,
  an explicitly empty one (`""`, `{}`, `[]`) is present but blank, and `null`
  drops the key from the template and from the written DTA. `label: ""` and
  `label: null` used to be the same instruction; so did an absent and an
  explicitly empty vocabulary or party selection.

- **A delimited handler can now describe a file whose values contain line
  breaks, or whose bytes are not UTF-8.** `newlines_in_values` (default
  `FALSE`) tells the reader that a quoted value may span lines, which such a
  file needs before it can be read at all; `encoding` (default `"UTF-8"`)
  names the file's character encoding. Both are ordinary handler fields, so
  they can be written in the YAML beside `sep:` and `quote:` and survive a
  round trip. `encoding` is honoured when the file is read into memory. A
  streamed load refuses a non-UTF-8 declaration outright and says why: the
  dataset scanner has no re-encoding step, so it would read the bytes as
  though they were UTF-8 and report the damage as data errors.

- `options(DTAtools.stream_block_size = )` sets the number of bytes Arrow
  reads per block when it scans a delimited file, **defaulting to 8 MiB**.
  That block, not `batch_rows`, is what a batch of a delimited scan actually
  is — `batch_rows` only caps a batch that is already larger — so peak memory
  during a scan follows the block size times Arrow's read-ahead. `load_file()`
  and `check()` now document that relationship instead of implying
  `batch_rows` governs it.

  The default is eight times Arrow's own 1 MiB because the cost of the
  difference was measured rather than assumed, by `benchmarks/bench_block_size.R`
  (new), which runs each block size in a fresh process — Arrow's memory pool
  has no reset, so its `max_memory` is a per-process high-water mark and a
  second block size measured in the same process would inherit the first's
  peak. Every replicate is committed in `benchmarks/block_size.csv`, so the
  figures quoted here can be checked against the rows rather than taken on
  trust.

  On a 204 MB, 1e6 × 20 CSV across eight CPU threads, the pool peaked at
  230 MB with a 1 MiB block and 277 MB with an 8 MiB one — a difference of
  48 MB, against a floor of 230 MB that is the error and grouping accumulators
  rather than read-ahead. Memory is the reproducible half of the measurement:
  across three replicates the pool peak varied by at most 4.4 MB, and at five
  of the seven block sizes not at all. Its marginal cost is flat only where
  read-ahead dominates — 2.9–5.0 MB per MiB from 1 to 4 MiB, then 8.6–9.2 MB
  per MiB from 4 MiB up, about one block in flight per CPU thread.

  What the 48 MB buys is batches roughly eight times larger (4,897 rows at
  1 MiB, 39,185 at 8 MiB) and, because a batch now exceeds
  `DTAtools.stream_arrow_numeric_min_rows`, the Arrow numeric parse where it
  previously could not engage at all. The second is why the default is 8 and
  not 4 MiB: at 4 MiB the *largest* full batch held 19,594 rows, under the
  20,000-row gate, so the parse fires nowhere in the scan.

  Wall time improves too, but it is the noisy half and is not quoted as a
  single figure: medians over three replicates were 19.5 s at 1 MiB, 14.7 s at
  8 MiB and 12.9 s at 16 MiB, the last two with overlapping ranges of
  12.7–15.6 s and 10.7–13.2 s. 16 MiB is the faster setting and a fair
  override where there is memory to spare — it is not the default because its
  extra 69 MB of read-ahead scales with core count, costing several times as
  much on a large host as on the small one a default has to be safe on. Past
  16 MiB there is nothing left to buy: 32 MiB yields the same thirteen batches
  as 16 MiB, the `batch_rows` cap of 131,072 having begun to bind, and 64 MiB
  costs 487 MB more than 8 MiB without beating 16 MiB on time.

  Two things to know before overriding it. Rows per batch is about the block
  divided by the width of a row, so 8 MiB clears the 20,000-row numeric gate
  only up to roughly 420 bytes a row; a much wider delivery wants a larger
  block for the same benefit, at the same cost. And a memory-starved machine
  can still have the old behaviour with
  `options(DTAtools.stream_block_size = 1024^2)` — no result changes either
  way.

- **Both delimited readers now read on the same block.** The block size
  reached only the lazy path; a table read into memory always used Arrow's own
  1 MiB whatever the option said. Because a quoted line break is refused
  exactly when it straddles a block boundary, the two paths could disagree
  about whether a file was readable at all — a file between the two block
  sizes was refused when read eagerly and accepted when streamed, which is the
  one outcome the shared reader plan exists to prevent. Raising the default
  would have made that divergence the normal case rather than an opt-in one.

- The details a streamed check returns now carry `import_typing_errors`: the
  import-typing failures on their own, beside the merged `import_errors`.
  That is the axis a table read into memory records at load, so a lazily
  loaded table's recorded import issues now hold the same thing as an eagerly
  loaded one's, and the two paths can be compared on it directly.

- **The file editor can set the two newer reader options.** The Edit-files
  dialog gains a file-encoding selector (`UTF-8`, `latin1`, `windows-1252`,
  or free text) and a "quoted values may contain line breaks" checkbox,
  shown for any parsed file type. Saving a handler now round-trips every
  reader setting it carries -- `has_header`, `quote`, `missing_values`,
  `newlines_in_values` and `encoding` -- including the ones the form shows
  no control for, so editing a file name or pattern no longer resets the
  file's other reader settings to their defaults.

### Changed

- **The Edit menu's way into editing is a toggle again.** "Edit current
  version" is now **Enable edit mode**, and it and **Stop editing** are one row
  that flips: exactly one of them is on offer at any moment, decided only by
  whether editing is currently on. Previously both could be listed at once
  while editing in place, and the enable row was withheld whenever a version
  entry was open — see the fix below for what that cost.

- **The edit-mode status pill says "Edit mode" in every state.** It used to
  name the route taken in — "Editing new version", "Editing new document",
  "Edit mode" — three labels for one fact, whether editing is allowed. Every
  editing surface is gated on a single flag, so the pill now names that flag
  and nothing else; which version the document is on, and what it has been
  through, is on the Metadata tab where it can be read in full.

- An explicitly empty collection (`options: []`, `datasets: []`) now means
  *none*, the same way `base: {}` already replaced the parent's section rather
  than inheriting it. It previously inherited the parent's entries, which was
  the last place the sections disagreed. Omit the key to inherit; write
  `inherit: [ids]` to take a subset.

- **`base:` and the other sections now follow the same rules.** The template
  reader used to fill in `options:`/`datasets:` with an empty list before
  inheritance ran, which destroyed the difference between "the child wrote
  nothing" and "the child wrote nothing *deliberately*" — so an empty
  `options:` inherited the parent's while an empty `base:` replaced it, the
  same YAML gesture meaning opposite things in different sections. Shape
  defaults now apply after the merge instead of before it.

- A metadata field that is absent is no longer written to the DTA at all.
  `as.list()` on `DTAMetaData` wrote four fields unconditionally, so a field
  nothing had ever set could still reach the file as `header: ~`. NULL is now
  absent for every property, and an empty list is absent only for the
  properties whose unset state *is* an empty list (`receiver`, `supplier`,
  `transmission`, `version_history`, `template`). A field that is present but
  blank — `""`, or an explicitly empty `authorized_for_corrections`, which
  defaults to NULL and so can tell the two apart — is still written, blank.

- An explicitly empty vocabulary selection now means *no terms* instead of
  falling back to the slot's `default:`, and an explicitly empty party-slot
  selection empties that slot instead of being ignored. A selection that is
  simply absent still takes the default, as before.

- Dataset patches merge with the same function as the rest of the engine
  rather than `utils::modifyList()`. The two agreed on every shape a column
  holds today, but on a sequence of mappings `modifyList()` returned the
  parent untouched and discarded the child's value in silence.


- **Styling the package no longer breaks the next commit on Windows.** styler
  writes files through a text-mode connection, so on Windows every file it
  restyled came back with CRLF line endings; the `mixed-line-ending`
  pre-commit hook then reverted them and rejected the commit, which had to be
  staged and run a second time — after every single styling run. The styler
  calls now live in `.github/scripts/style.R`, which returns the files it
  touched to LF before the commit ever sees them. A new `.gitattributes`
  (`* text=auto eol=lf`) makes line endings a property of the repository
  instead of each contributor's `core.autocrlf` — whose Git-for-Windows
  installer default, `true`, would otherwise reproduce the same fight on every
  checkout. It renormalises nothing: no tracked file held a CR byte.

- `.github/scripts/style.R` is also what the `r-style` workflow runs, as
  `Rscript .github/scripts/style.R --check`, rather than the workflow inlining
  its own copy of the styler calls. There is now one definition of "styled"
  shared by the check and the fix, so the two cannot drift apart, and the
  documented local command covers `inst/` — 15 files and more R code than `R/`
  itself — which a bare `styler::style_pkg()` never descends into. The check
  now also names every unstyled file rather than aborting on the first.

- **One "Edit" menu in the app replaces the "Create new version" button and
  the "Edit mode" switch.** Editing a specification used to have exactly one
  door: a loaded document was read-only until you created a new version, and
  only then did a toggle appear. That forced a version bump on anyone who
  wanted to correct a typo, and it offered no way to start a fresh
  specification from an existing one. The brandbar now carries a single Edit
  menu with three routes — **Create new version** (the same dialogue as
  before), **Edit current version**, and **Create new from current** — plus
  **Stop editing** to return to the read-only view. While editing, a tag
  beside the menu names which of them you are in.

  **A loaded document can now be edited without creating a version.** That is
  the point of "Edit current version", and it is a deliberate relaxation of
  the rule introduced one release ago: nothing is written to the version
  history on that route, so an export records no change summary for it. The
  menu row says so where you choose it. Take "Create new version" instead
  whenever the change is one the recipient of the specification should be able
  to see in its history.

  **"Create new from current" keeps the specification and discards its past.**
  Every dataset, column and rule is carried over; the version becomes 0.1 and
  the version history is replaced by a single entry recording which document
  and version it was derived from. The title and date are left alone for you
  to change. It asks for confirmation first, because the old history cannot be
  recovered afterwards.

  The switch is gone rather than hidden, and with it the four places the app
  had to reset it by hand: edit mode is now server-owned state, so it cannot
  be left armed behind a control that has been removed from the page — the
  trap that the landing-page fix below was written for.

- **Given a specification, every column of a delimited file is now read as
  text, on both paths.** The in-memory reader pinned only the declared columns
  to text and left Arrow to infer the rest, while a streamed read left the
  whole file as text — so a column the specification does not mention arrived
  as a number in memory and as a string when streamed. Both readers now build
  one plan from one reading of the header, and a specification-driven read
  types nothing by inference. A bare `read_file()` on a handler, which has no
  specification to go by, still infers every column as before.

- A table's identity is stamped when it is imported instead of being
  recomputed on every `check()`. The old signal wrote the whole table to a
  gzipped temporary file and hashed that, which on a large table cost more
  than the validation it was there to skip; the stamp now travels with the
  table, and the fallback hashes the frame directly. What the signal means is
  unchanged — editing a cell, or carrying different import issues, still
  changes it — so the skip-if-unchanged gate behaves exactly as before.

- `max_errors` now also bounds the detail retained for a table held in
  memory, where it previously applied only to a streamed scan. It bounds
  retained detail alone: the reported counts and the verdict are computed from
  the complete frames either way, and a capped frame is marked as truncated.
  There is no spill for an in-memory table, so re-checking with a larger cap
  recovers the dropped rows.

- A uniqueness rule keyed on a declared-numeric column can now be answered by
  Arrow's grouped aggregation rather than row by row in R. The key is
  normalised inside the query the same way R normalises it, so the verdict is
  the same one; a value Arrow cannot parse makes the query fail and the scan
  falls back to the per-batch accumulator, as it already did for anything else
  it could not take.

- A delimited file whose header repeats a column name is refused with a
  message naming the file, on both paths. Names can collide after quotes and
  spaces are trimmed as well as before, and the old failure surfaced from deep
  inside Arrow with no mention of the trimming, the column, or the file.

- `collect_full_errors()` warns when it cannot give back everything: a table
  checked in memory under a `max_errors` cap keeps only the retained rows,
  since nothing was spilled to disk, and the function now says how many of the
  counted rows it is returning instead of handing over the head in silence. It
  also accepts `axis = "import_typing"` for the import-typing rows of a
  streamed scan, which are spilled and recoverable like the other two axes.

- An unusable `max_errors` -- `NA`, negative, or more than one value -- is an
  error rather than being read as "no cap", which is what it silently meant
  for a table checked in memory.

- **A streamed check parses declared-numeric columns in Arrow.** The reader
  pins every column to text, and turning that text back into numbers in R
  was the largest single cost of a scan -- 58% of a clean 1e6 x 20 file by
  profile. Each batch is now parsed by Arrow instead, but only for the
  columns in which every value has a form the two parsers are known to
  agree on bit for bit: at most 15 digits with at most 3 after the point, or
  at most 9 digits for a declared `Int`. No exponents, no 16th digit, no
  fourth decimal: R's parser is not correctly rounded, and a one-ULP
  difference would be enough to make a streamed uniqueness verdict disagree
  with the in-memory one. A batch holding anything else is typed in R
  exactly as before, so no result changes; a column found dirty is not
  retried for a growing number of batches, so a file that is dirty
  throughout does not keep paying for a test that cannot succeed. The step
  only pays when a batch is large: every Arrow call costs the same whatever
  the batch holds, so a batch of a few thousand rows cannot repay it.
  Measured on a 1e6 x 20 file: 34% slower at 1 MiB blocks, 18% faster at
  8 MiB (about 50,000 rows a batch), 26% faster at 32 MiB; the dirty variant
  is unchanged throughout. It therefore engages only for batches of at least
  `DTAtools.stream_arrow_numeric_min_rows` rows (default 20,000). The 8 MiB
  default block clears that on a file of ordinary width, so the parse
  engages; the threshold is what stands it down where a lowered
  `DTAtools.stream_block_size`, or a row wide enough that 8 MiB holds fewer
  than 20,000 of them, keeps a batch small.
  `options(DTAtools.stream_arrow_numeric = FALSE)` sends every column
  back down the R path; it is a diagnostic switch for comparing the two
  parsers, not a supported way to change a result.

- **A file declaring a non-UTF-8 encoding can now be validated lazily.**
  `stream = "always"` (and `"auto"` on a large file) used to refuse such a
  declaration, because Arrow's dataset scanner has no re-encoding step. The
  file is now converted once, in bounded memory, to a UTF-8 copy under
  `tempdir()` that the scan reads; the copy is cached for the session and
  the table is still identified by the delivered file, so an unchanged
  delivery is skipped on the next `check()` exactly as a UTF-8 one is.
  UTF-16, UTF-32 and UCS-2/4 stay refused, since a newline byte is not a
  character boundary in them.

- Constructing a `DTADataSetTabular` from a data frame is about 30% faster
  and holds a quarter of the transient memory it did: the frame is typed
  and turned into an Arrow table once, and stamped with its content hash on
  the way, instead of being converted to Arrow, back to a frame and to
  Arrow again. `check()`, `DTADataSetTabular()` and `collect_full_errors()`
  now say that a table built in memory for an immediate check with complete
  error detail should be checked with `max_errors = Inf`; the counts and
  the verdict are exact at any cap.

### Fixed

- **The reference documentation says what the functions actually do.** A review
  of every exported roxygen block found nineteen help pages stating something
  untrue, and they are corrected. `?DTAFileTabular` described a class called
  `C`; `?DTAFileCSV` called CSV "Tab-Separated Values"; `DTAFileCSV`,
  `DTAFileTSV` and `DTAFileDelim` each named `DTAFile` as their parent when all
  three descend from `DTAFileTabular`; `?DTADataSet` printed the internal object
  name `__DTAtools_supported_dataset_types__` where it should have listed
  `"tabular"` and `"file"`; `columns()` claimed to return metadata;
  `validate_rules()` pointed at an `applySchemaRules()` that does not exist;
  `write_table_to_file()` documented `@return NULL` although it returns the
  table, its name and its checksum; and `rule_check_range()` and
  `rule_check_unique()` named slots (`@column`, `@range`) that no object in the
  package carries. The rule pages now describe both spellings their resolver
  accepts.
- **Help pages shared by many classes are readable again.** Eighteen `print()`
  methods, ten `as.list()` methods and the `print_info()`, `print_short_info()`,
  `names()`, `as_json_schema()` and `as_json_schema_type()` families each merged
  onto a single page, stacking one title, description and return value per
  method. `?print` opened as "Print DTA Object", described its argument as a
  `DTARuleGroupCondition`, and repeated "Invisibly returns the input object"
  seven times. Each of these pages now carries one authored description covering
  every class it documents, and the individual methods contribute their call
  signature only.
- **`?check` describes validation rather than the package's file layout.** Its
  first paragraph explained why the generic is defined in `00_helpers.R` given
  R's alphabetical collation -- a note for maintainers, which now lives beside
  the code it explains. The page says what `check()` does, which classes have
  methods, and where to read the verdict afterwards.
- **Examples run.** Six exported functions shipped an `@examples` section
  containing only comments, so they had no worked example and no smoke coverage:
  `rule_check_range()`, `rule_check_unique()`, `rule_check_col_condition()`,
  `export_specs_table()`, `export_column_value_table()` and
  `columns_specs_from_word()`. Thirteen further pages had no examples at all,
  among them the whole result-reading API -- `validation_status()`,
  `validation_errors()`, `inspect()` and `apply_rules()`. Both gaps are filled.
  `write_dta()` and `write_dataset_metadata()` were wrapped in `\dontrun{}` only
  because they wrote into the working directory; they now write to `tempfile()`
  and are executed like any other example. The 47 redundant `library(DTAtools)`
  lines that opened examples have been removed.
- **There is a front door.** `?DTAtools` previously did not exist. The package
  now has a help page introducing the read-load-check-report workflow, the class
  hierarchy, document export, the template system, and the options that govern
  streaming, error retention and Arrow compute.
- **Ten help pages show their call signature.** `datasets()`, `labels()`,
  `matches_filename()`, `names()`, `open_file()`, `read_file()`, `as_r_type()`,
  `as_json_schema()`, `as_json_schema_length()` and `as_json_schema_type()`
  rendered with no `\usage` section at all, because their generic is declared
  behind a guard roxygen cannot derive a signature from. Seven pages that
  documented no return value now do, and titles that merely repeated the
  function name have been replaced.

- **Editing a metadata field no longer stores the whitespace around it.** A
  title or version typed with a leading or trailing space was saved exactly as
  typed, even though the same code already counts a field of nothing but
  spaces as empty. Those two fields identify the document — they reach the
  exported Word file, the download filename and the version history — so a
  stray space registered as a change to a version that renders identically to
  the one before it. Every metadata field the Metadata tab writes is now
  stored trimmed. A document already holding a padded value keeps it until
  that field is next edited, rather than being rewritten on load.

- **Restoring a previous session no longer invents a change baseline.** A
  document created in this session (from a template, or from nothing)
  deliberately has no "as loaded" baseline: the first "Create new version"
  establishes one at the moment of the bump. The restore path could not tell
  that legitimate NULL from a session file written before the versioning
  feature existed, and substituted the document as of the last autosave for
  both. The effect was that the first version's change summary depended on
  whether the author happened to reload the page before bumping: reload in
  between, and edits made before the bump were folded into that version's
  summary; don't, and they were not. Restore now tells the two cases apart
  the same way it already does when deciding whether the restored document
  opens read-only.

- **Restoring a specification with no datasets no longer leaves "NA" in the
  interface.** The restore path took the first dataset name of a document
  that has none, which in R yields a missing value rather than an empty one,
  so it reached user-visible text: the validation dock offered to "Run a
  check on NA", and downloaded files were named "NA_validation_messages". It
  now leaves no dataset selected, exactly as every other route through the
  app already does.

- **A specification with no datasets no longer looks broken.** Its workspace
  opened on an empty panel with nothing to read, and the sidebar's "Check all
  datasets" button did nothing at all when pressed. The workspace now
  explains that the specification has no datasets yet and points at "+ Add
  dataset", and the button, pressed with nothing to check, says so rather
  than sitting silent. This state was always reachable by removing a
  specification's last dataset; starting one from nothing makes it the first
  thing an author sees.

- **Creating a new version no longer strands the document with no way back
  into edit mode.** The Edit menu withheld its enable-editing row whenever a
  version entry was open, and the observer behind it refused to fire for the
  same reason. But an entry stays open for the rest of the session once a
  version is created, whereas editing stops the moment the author asks it to —
  so "Create new version", then "Stop editing", left the only remaining route
  into editing being to create *another* version. The row now follows edit
  mode itself, and choosing it resumes the open entry rather than starting
  anything: the entry, its note, and the baseline its change summary diffs
  against all survive the round trip.

- **A collection can no longer hold two entries under the same identity.**
  `datasets:` matched each child entry to at most one parent entry and appended
  the rest unconditionally, so a child could write the same key twice; every
  rule here addresses an entry by key and takes the first match, which made the
  second entry unreachable — and made it a way past a seal, since the sealed
  path compared equal on the untouched first entry while the second carried the
  value the author actually wanted. `options:` collapsed the same mistake the
  other way, shadowing the earlier entry and losing it silently. Both are now
  rejected, naming the repeated key.

- A `required:` path pointing at a list field is no longer satisfied by a list
  that is structurally non-empty but blank throughout — `supplier: {affiliation:
  ""}` counted as filled, which is precisely the compound-field case the feature
  is documented with.

- **The "Edit mode" switch no longer appears in the brandbar on the landing
  page.** There is no document there to edit, so the slot now stays empty
  until a specification is loaded or created, and empties again on "Start
  over". Nothing changes once a document is open: a loaded document still
  offers "Create new version" until it is versioned, and the switch after
  that.
- **The edit control no longer appears in the brandbar on the landing page.**
  There is no document there to edit, so the slot stays empty until a
  specification is loaded or created, and empties again on "Start over".

- **Loading a new file over an existing table no longer leaves the old file's
  verdict in place.** Replacing a table kept the validation result recorded
  under that name, so `validation_status()` and `messages()` went on
  reporting the previous delivery as though it described the new one until
  the dataset was checked again. A replaced table now returns to
  `not_validated`, as a replaced file target already did.

- **A tabular dataset with no tables loaded is reported as incomplete instead
  of aborting.** `check()`, `results()` and `messages()` on a DTA containing
  such a dataset failed outright, which made an ordinary intermediate state —
  a specification whose deliveries have not arrived yet — impossible to
  report on at all. The dataset now yields a zero-row status, counts as
  undelivered rather than passed in the overall summary, and the summary lines
  say that no tables are loaded.

- **A table or file name containing `{` or `}` no longer aborts the output of
  `check()`.** Such names reached the console formatter as part of the message
  text rather than as a value, so a brace in one was read as the start of an
  interpolation and the run died while printing its own progress. The
  "cannot be found" and "does not match" messages about a file path had the
  same fault.

- **A lazily loaded table whose file has since been deleted is reported as a
  failed target instead of aborting the check.** The scan now records the
  missing file as a rule error naming the table and the path, and the run
  carries on to the remaining tables.

- **`check()` on a DTA now forwards `fail_fast`, `on_missing_column` and
  `use_threads` to its datasets.** They were accepted only one level down, so
  from the DTA there was no way to ask for `on_missing_column = "stop"` — the
  structural-only check that answers a table missing a declared column without
  scanning the file at all.

- `handler_index` on a tabular dataset accepts a character index and defaults
  to `1`, as its documentation had always promised, and refuses an absent,
  missing or multiple index with the same message the file-dataset method
  gives. It previously demanded a number and had no default.

- A `.gz` delivery is stored under the same table name as its uncompressed
  twin. `sales.csv` and `sales.csv.gz` became two tables, `sales` and
  `sales.csv`, so re-delivering a file in compressed form quietly added a
  table instead of replacing one. The names the app binds a file to follow the
  same rule.

- An object checked with `persist = TRUE` stays usable after its artifact
  directory disappears. The directory only has to exist while artifacts are
  being written; requiring it of every later modification meant a cleaned-up
  temporary directory left the object impossible to edit.

- A DTA holding an entry that is not a dataset aborts `check()` whether or not
  it is quiet. The check sat inside the branch that prints progress, so
  `quiet = TRUE` walked straight past a malformed document rather than
  reporting it.

- **The same file now yields the same rule verdict whether it is read into
  memory or streamed.** A column the specification does not declare was
  inferred as a number in memory but read as text when streamed, so a rule
  reading it — a uniqueness rule over values written `1.5`, `1.50` and `2`,
  say — could report duplicates on one path and none on the other. Undeclared
  columns are now read as text on both.

- Looking up a column's declared type while assembling an import-error frame
  is done once per column rather than once per row, which is what made a large
  frame of import errors take time out of all proportion to its size.

- **A dataset, table, column or rule whose name contains a literal `{` no
  longer crashes `print()`, `print_short_info()` or column-spec
  construction.** Several print methods and the `DTAColumnSpec` validator
  built their message text by splicing the name next to `{.field ...}`
  markup (or, for `DTAColumnSpec`, by resolving the message with `glue`)
  before handing the finished string to `cli`, which parses `{...}` in
  whatever text it is given; a brace in the data was read back as an
  expression to evaluate. Affected: `print(DTA)`, `print(DTADataSetTabular)`,
  `print_short_info(DTADataSet)` and through it `DTADataSetFile`, the
  `DTAColumnSpec` validator's messages, `print(DTARuleColUnique)` and
  `print_short_info(DTAMetaData)`. Every value now reaches `cli` through its
  own interpolation, which escapes braces in the substituted value.

- A table loaded lazily from a file whose declared encoding is not UTF-8 is
  scanned through a UTF-8 copy made at load time. When the delivery changed
  afterwards, `check()` correctly saw the change but then rescanned the
  stale copy, reporting the previous data's verdict and row count as a
  fresh result. The copy is now re-made and re-opened before the scan.

- A quoted value containing a line break reached the streaming reader one
  character shorter than the in-memory reader, because the conversion of a
  non-UTF-8 file normalised CRLF and a lone CR to LF. The copy is now
  byte-faithful, so both readers see the same value in every cell, and the
  conversion is about 15% faster than the line-based one it replaces
  (21 MB/s on a 172 MiB Latin-1 CSV).

- An encoding name `iconv()` does not know (`"latin-1"` for `"latin1"`, say)
  surfaced as a base-R error in the system language, naming neither the file
  nor the handler that declared it. It is now reported by this package
  before the file is opened, naming both and pointing at `iconvlist()`.

- Re-delivering a file whose declared encoding is not UTF-8 left the
  previous session-temporary UTF-8 copy on disk. A session now holds at most
  one copy per delivered path.

## [0.24.0] - 2026-08-31

### Added

- **A new private template repository is now one function call, not a
  newcomer reverse-engineering the four file kinds from the vignette.**
  `create_template_repo(path)` creates `path` and writes a small,
  cross-referencing worked example of all four template kinds (a creation
  template, a dataset template, a party profile, a controlled vocabulary)
  plus a `README.md` explaining them and a `.gitignore` — and, by default, a
  ready-to-run `.github/workflows/validate-templates.yml` that lints the
  repository on every push and pull request. `ci` now also accepts
  `"bitbucket"` and `"jenkins"` — singly or combined as a character vector,
  e.g. `ci = c("github", "jenkins")` — to scaffold `bitbucket-pipelines.yml`
  and a declarative `Jenkinsfile` alongside or instead of the GitHub
  workflow. The Jenkins option matters on its own: Bitbucket Pipelines only
  exists on Bitbucket **Cloud**, so a **Server / Data Center** deployment —
  this project's own production — has nothing to run
  `bitbucket-pipelines.yml` at all, and the `Jenkinsfile` is what actually
  works there instead. The result already passes
  `validate_template(path, strict = TRUE)` with zero issues, unmodified, so
  it is a starting point to edit rather than a stub to fill in from nothing.
  `examples = FALSE` gives the bare scaffold with no template files;
  `overwrite = FALSE` (the default) refuses to touch a directory where any
  target file already exists, and writes nothing at all rather than leave a
  repository half-written from two different calls whose halves a caller
  cannot tell apart.

- **Editing a loaded specification now starts by cutting a new version.** A DTA
  opened from an existing file — an upload, a bundled example, or a restored
  session — arrives read-only, and where the Edit-mode switch normally sits the
  app offers **Create new version** instead. Confirming the version (the dialog
  prefills the next minor one, and takes an optional note) bumps
  `metadata.version`, opens a fresh `version_history` entry for it, and unlocks
  editing. A document created from a template is new rather than loaded, so it
  stays directly editable as before.

  The point is the history that falls out of it. When the document is exported
  or downloaded, that entry's `changes` is filled in with what actually changed
  between the version that was loaded and the version being written — grouped
  counts first, then every differing field named individually, so the history
  reads version by version rather than recording that *something* was edited.
  The comparison is specification-only, so binding data files to a dataset
  never shows up as a change. Applying pasted YAML in the Raw tab no longer
  overwrites the document's version or its history: a paste edits the
  specification, it does not replace the document's identity.

- **Controlled vocabularies in the template library.** A reusable, versioned
  term set (`kind: dta_vocabulary`, `*.dta-vocabulary.yaml`) that a column's
  permitted `values:` can be drawn from, so a list of visit codes or test
  codes is written once and shared across datasets and templates instead of
  being retyped into each one. A column binds to one with
  `values_from: visit@1.0`, or restricts it for that dataset with
  `include:`/`exclude:`. One vocabulary can serve both halves of a code/decode
  pair through `field: code` / `field: label` — the shipped `gf_smrnaseq`
  dataset template now drives GFTESTCD and GFTEST from a single
  `gf_test@1.0`, so the two can no longer drift apart. A vocabulary can
  `extends:` another with `add_terms:`/`remove_terms:`.

  Where the choice belongs to whoever creates the document rather than to the
  template author, a creation template offers a `vocabulary_slots:` picker —
  the party-slot shape, one concept over — which the "Create new from
  template" modal renders as a multi-select. `mode: open` additionally lets
  the author enter a value the vocabulary does not have. The column editor
  gained a "Choose from vocabulary…" picker for the same job on an existing
  document.

  Vocabularies are **expanded into a plain `values:` list at creation time**:
  nothing in `DTAColumnSpec` or the validation engine changed, and a produced
  document is still readable without access to the vocabulary library that
  shaped it. `validate_template()` learned the new kind and the new failure
  modes (`vocabulary_invalid`, `vocabulary_unresolved`,
  `vocabulary_extends_failed`, `values_from_unresolved`,
  `values_from_terms_invalid`, `values_from_pattern`, `vocab_slot_invalid`).

- **A deviation template can follow the standard it deviates from.**
  `extends: biomarker_gf@latest` (or a bare `extends: biomarker_gf`) resolves
  to the newest version of the parent, so publishing a new release of a
  standard no longer means editing every supplier's deviation file to pick it
  up. Finished documents do not drift: creation resolves `@latest` once and
  records the concrete version in `metadata.template`, so a specification stays
  pinned to what it was actually built from and still rebases against the right
  ancestor. The shipped `biomarker_gf_acme` example now uses it, while keeping
  its `datasets:` import pinned — a `patch:` names specific columns and is only
  known to be coherent against a dataset template it has been checked against.

- **Private templates: the Shiny app's "Create new from template" family can
  now live outside the package entirely.** `DTATOOLS_TEMPLATE_SOURCES`
  (`"[name=]scheme:locator[#ref]; ..."`) points the picker at one or more
  `dir:`, `pkg:`, or `git:` sources instead of the packaged examples — a
  private git repository (Bitbucket Data Center in production, mirrored to
  GitHub for CI), a companion R package, or a local directory, entirely
  configured through environment variables so a Posit Connect deployment
  never has to redeploy to change its template family. A `git:` credential
  (`DTATOOLS_TEMPLATE_GIT_TOKEN`) is passed to the git child process purely as
  an environment variable, never as part of the clone URL or a command-line
  argument, so it cannot persist into `.git/config` or leak via the process
  table. Configuring any private source switches the app to private-only —
  the packaged demo is dropped from the search path unless
  `DTATOOLS_TEMPLATE_INCLUDE_BUILTIN` says otherwise — and a private source
  that fails to refresh serves its last-good cache with a staleness warning
  rather than breaking template creation; a cold start with no cache at all
  offers no templates, deliberately never falling back to the packaged
  example.

  Templates are addressed `id@version` (bare `id` means the newest version),
  and a `dta_creation_template` can `extends:` another one — a supplier- or
  study-specific deviation states only what differs (a changed option
  default, a patched dataset column, a removed inherited field via an
  explicit `key: null`) instead of copy-pasting and drifting from a shared
  parent. A child that inherits is free to omit `base:`/`datasets:` entirely
  to mean "unchanged from the parent" — `base: {}` is a different, explicit
  instruction that wipes the parent's section instead.

  A new `dta_dataset_template` kind (`kind: dta_dataset_template`) makes a
  single dataset's column/rule set reusable across creation templates, or
  addable to an existing DTA on its own: a creation template's `datasets:`
  entry can now be `{template: id@version, as:, options:, patch:}`, with the
  patch's four operations (`remove_columns`, `add_columns`, `modify_columns`,
  `set`) always applied in that fixed order.

  A new `dta_party_profile` kind (`kind: dta_party_profile`) supplies a
  reusable supplier/receiver affiliation-and-contacts block a template can
  offer as a pick-one dropdown via its own `party_slots:`, instead of every
  template author retyping (or drifting) the same block by hand. Creating a
  document from an ancestor (e.g. a rebase, below) can additionally carry
  over a fixed, default-on set of the ancestor's own metadata fields
  (`receiver`, `supplier`, `transmission`, `error_handling`,
  `authorized_for_corrections`) — title, version, date, and version history
  are deliberately excluded, since those describe the ancestor document
  itself, not the relationship it recorded.

  Every document built from a template now carries a `metadata.template`
  provenance record (which template, which source, a content hash, the
  `extends:` lineage, and the selections actually made) — machine-owned, so
  no template author can set or forge it. That record is what powers
  **rebase**: moving a document created from template `T@1.0` onto a newer
  `T@1.1` without discarding hand edits made since creation, by
  reconstructing the ancestor from the recorded selections and three-way
  classifying every metadata field as a template change, a user change, an
  agreement, or a conflict requiring an explicit choice. Rebase is
  metadata-only (dataset structure is reported, never rewritten),
  `version_history` is only ever appended to, and a document with no
  provenance — anything created before this feature, or without a template
  at all — cannot be rebased.

  `validate_template(path, strict = TRUE)` runs the same structural checks
  the picker relies on — unresolvable `extends:`, an option target that does
  not resolve to a real (or is a machine-owned) metadata field, a party slot
  naming an unknown profile, an incoherent dataset patch, an unquoted
  `version:` — plus, as a final check, an actual dry-run build of every
  non-abstract creation template, all without starting the app. A
  ready-to-copy GitHub Actions workflow for a private template repository's
  own CI ships at `inst/extdata/templates/validate-templates.yml`. See
  `vignette("private-templates")` for the full walkthrough.

- **Buttons now show that they were pressed, and a second click no longer
  runs the action twice.** Every button and download link in the Shiny app
  enters a busy state on the first click -- a spinner in place of its label,
  after a short delay so a fast action never flashes one -- and further
  clicks on it are ignored until the work finishes. This is what stops an
  impatient double-click on Export from producing two documents, or a
  double-click on a download link from saving the file twice.

  The guard runs in the browser, because neither half of the problem can be
  fixed from the server: an `actionButton` click that lands while R is busy
  is queued and replayed afterwards, and a `downloadButton` click is native
  browser navigation that never reaches the server at all. Action buttons are
  released the moment Shiny reports the session idle, download links after a
  short fixed cooldown, and every hold carries independent failsafes so a
  dropped connection can never leave a button stuck.

### Changed

- The two summary lines are built by `dta_dataset_summary_message()` and
  `dta_overall_summary_message()`, pure functions of the counts, rather than
  inline in `check()`. Both defects listed under **Fixed** lived in branch
  combinations that no document could produce at the time they were written,
  and so could not be tested where they lived; every combination is now reachable directly, and
  the invariant they violated -- success is unreachable while anything is
  unchecked -- is asserted over the whole grid rather than at the two points
  that happened to be reported.

### Fixed

- **A table carrying a column the specification does not describe is now
  rejected.** It used to validate clean. The check itself had always been
  computed — `dta_structure_findings()` returns both the declared columns the
  table lacks and the columns the table has that no spec declares — but only
  the first half reached a verdict: the error frame rendered the missing
  columns alone, the structural `ok` flag was derived from the missing columns
  alone, and the streaming path announced the undeclared ones as a console
  warning and then returned `ok = TRUE`. The materialising path never asked the
  question at all, because it evaluates the specs column by column and an
  undeclared column is not one it visits. A file with a stray column therefore
  passed, silently, on every path.

  An undeclared column is now an ordinary column spec error: keyword
  `additionalProperties`, message `must NOT have additional property 'X'`,
  carried in `full_error`, counted in `n_columnspec_errors`, and reported by
  `messages()` and `inspect()` like any other. It is reported **once**, about
  the table, rather than once per row — it is a fact about the header, no more
  true of the four-hundred-millionth row than of the first. The per-check
  report gains an **Extra columns** line beside **Presence**, so a passing run
  now states that the table carried nothing beyond what was declared instead of
  leaving it unsaid.

  Both halves are independent: a table can be missing a declared column *and*
  carrying an undeclared one, and both are now reported rather than the first
  masking the second. `on_missing_column` is unchanged and still decides only
  what its name says — an undeclared column never triggers its header-only
  early return, because the rows are still worth reading.

  **This is a behaviour change.** A dataset that passed only because a spare
  column went unnoticed will now fail, which is the point: a specification
  describes a transfer, and a column nobody agreed to carry is as much a
  departure from it as a column that was promised and never arrived.

- **A private template repository's CI can no longer go green having
  validated nothing.** An otherwise-empty directory used to report zero
  issues and pass `validate_template(path, strict = TRUE)` silently — a
  workflow pointed at the wrong path (a typo, a stale working directory, a
  checkout that put the templates one level down) went green without ever
  checking a single file. `strict = TRUE` now fails on such a directory: a
  new `no_templates` error names exactly where it looked and found nothing.

- **A template kept below the top level of its repository is now flagged
  instead of silently ignored.** Both `validate_template()`'s directory scan
  and the Shiny app's own template loader are non-recursive, so a file placed
  in a subdirectory was invisible to both — not an error, not a warning,
  simply never found. `validate_template()` now walks the directory a second
  time to catch exactly that, reporting each such file as
  `template_in_subdirectory` (a warning, since keeping an archived or
  work-in-progress file below the root is a legitimate choice).

- **A column that only ever set `values_from:` was wrongly reported as also
  setting `values:`.** The `values_and_values_from` check read a column's
  `values` field with `col$values`, and R's `$` on a list falls back to
  partial-name matching — for a column with no literal `values:` of its own,
  that silently returned the `values_from` value the check already knew was
  present, so it fired on every column that used a vocabulary binding
  correctly. It fired six times against the package's own shipped example
  templates; with the fix (`col[["values"]]`, which matches only the exact
  name), those now validate with zero issues.

- **Zero-padded and Y/N term codes are no longer silently destroyed by the
  YAML parser.** Vocabulary files are read with a wider set of scalar handlers
  than the rest of the template family: under an ordinary parse `01` and `007`
  are read as octal and become `1` and `7`, `0x1F` becomes `31`, and `Y`, `N`
  and `NO` become booleans. Zero-padded visit numbers and Y/N flags are two of
  the most common controlled vocabularies there are, so a code in a
  `*.dta-vocabulary.yaml` is now kept exactly as written, quoted or not.

- **`check()` went silent on the axis that failed.** The column spec axis
  printed one lumped success line -- `Table format, length, pattern, and values
  are valid` -- and, when a check failed, printed nothing at all. A failing run
  showed the section heading, then the rules passing, then `0 of 1 table valid`,
  with no stated cause on the axis that had actually found the errors. On the
  streaming path the axis reported nothing either way.

  It now reports one line per check kind -- presence, format, length, values,
  pattern -- naming the check that failed, how many values broke it and which
  columns they were in, followed by a summary line, exactly as the rule axis
  already reported one line per rule. Both the materialising and the streaming
  path render it from the same summary, so they cannot disagree.

  The lumped line was over-broad in the other direction too: it asserted that
  patterns were valid on a table where no column declared one. A check nothing
  declares now reports as *not applicable*, and one the run could not settle --
  a table with no rows, a column the table does not have, a `fail_fast` scan
  that stopped at the first problem, a structural early return that read no
  rows -- reports as *not checked*. Neither is a pass.

- **A table with no rows skipped its structure check.** The column spec axis
  returned before evaluating a single constraint whenever the table had no
  rows -- column presence included -- so a table that was both empty and
  missing the columns its specs declare reported completely clean:
  `columnspec_valid = TRUE`, no errors, `ok = TRUE`. The same missing column on
  a table with one row failed correctly.

  An empty table is a legitimate result: an analysis that yielded nothing, whose
  formatted output says the process ran and found no results. That is only true
  if the table still carries the columns it promised -- a table missing them
  says something went wrong upstream, and said it silently. Column presence is
  decidable from the column names alone, so it is now checked whether or not
  there are rows, on both the materialising and the streaming path. The finding
  is reported once, with `row = NA`, since there is no row to attach it to.

  The value checks -- type, length, pattern, permitted values -- are properties
  of values, of which an empty table has none, so they continue to report as
  `not_checked` rather than as a pass. A well-formed empty table therefore
  reports `Presence check passed` alongside them, and remains valid.

- The per-check breakdown is carried on the validation result as
  `columnspec_checks`, so it is written to the persisted artifact and is
  readable via `validation_errors()`: one row per constraint keyword with its
  status, how many columns declared it, how many could be checked, how many
  failed, and the failing column names. On a streamed table the counts are
  accumulated per batch rather than read off the retained error frame, so the
  `max_errors` cap cannot deflate them -- without that, a check whose only
  violations had spilled to disk would have been reported as passed. An
  artifact written by an earlier version does not carry the field and is not
  backfilled with a guess: whether a check passed or was never run cannot be
  recovered from a stored error frame, which is the distinction the field
  exists to make. Re-run `check(force = TRUE)` to record it.

- **`check()` printed a green summary over a dataset it never judged.** The
  per-dataset line was reached whenever no target had failed, without
  consulting the count of targets carrying no verdict -- a count already
  computed two lines above it, for the rollup that does consult it. A dataset
  whose specs declare no columns therefore printed
  `0 tables validated: all valid`, directly contradicting the dataset's own
  `0 of 1 table valid; 1 not checked` on the line immediately above. It now
  reports `0 of 1 table valid; 1 target not checked`, as a warning.

- **Unchecked targets are now named alongside a failure rather than hidden
  behind it.** Both the per-dataset line and the overall summary let the
  failure branch win outright, so a run holding one failing dataset and one
  that checked nothing reported only `Validation FAILED` -- and repairing the
  failure turned the very next run into `Validation INCOMPLETE` for a reason
  that had been true, and silent, all along. The summary now reads
  `Validation FAILED: 1 table with validation errors; 1 target not checked`.

  The wording of every previously reachable outcome is unchanged.

- The incomplete line agreed its noun with the wrong count, reading
  `1 of 3 table valid`. The noun is governed by the number of targets; the
  count it was taken from is the number actually validated, which is precisely
  the one that is low when targets went unchecked.

- **Three template readers signalled a warning they were written not to
  signal.** Each is documented as reporting failure by return value -- "returns
  `NA` when the file cannot be read", "cannot tell; do not manufacture a false
  positive", or handing the message back for the caller to attach to a file
  name -- and each wrapped its read in `tryCatch(error = )` to achieve it.
  `tryCatch()` intercepts only the condition class it names, and a file that
  cannot be opened raises a warning from the connection *before* it errors, so
  base R's `cannot open file '...': No such file or directory` escaped
  `dta_template_read_field_exact()`, `.dta_template_read_raw()` and
  `.dta_template_version_plain_is_exact()` regardless.

  It surfaced as an unexplained warning attached to a passing test that
  deliberately reads a missing file -- the assertion checked the return value
  and never that the reader stayed silent. In the app it reached the R console,
  and on a non-English session not even in English, so nothing downstream could
  match on it either.

  The three now share one `dta_template_read_yaml_quiet()` helper that muffles
  the read's warning channel and returns `list(ok, value, error)`, so a caller
  that reports the message still gets it. A path that exists but cannot be read
  as a file -- a directory, which raises `Permission denied` instead -- is
  covered by the same fix.

  `dta_try()` is deliberately unchanged. It captures errors from arbitrary
  expressions, including validation calls whose warnings are the point, so
  muffling there would trade a cosmetic leak for a silent one.

## [0.23.0] - 2026-08-27

### Added

- **Uniqueness at any scale: eligible `check_unique` rules now run inside
  Arrow's engine.** On a streamed table, a uniqueness rule whose key columns
  are text is answered by Arrow's grouped aggregation over the lazy dataset —
  one extra streaming pass over just the key columns, with the distinct keys
  held compactly in C++ instead of as R strings in a hash that grew with key
  cardinality. This is what makes a per-row-unique subject ID checkable on a
  hundreds-of-millions-of-rows file without either an abort or an
  out-of-memory kill, and it removes the per-key R loop that dominated scan
  time on such rules. Non-text keys and consumable readers keep the per-batch
  accumulator. `options(DTAtools.stream_arrow_unique = FALSE)` opts out; the
  path is on by default (unlike `DTAtools.use_arrow_compute`) because text
  grouping is byte-exact equality with no floating-point latitude, and the
  streamed and in-memory verdicts are corpus-tested to agree.

- **Error detail past `max_errors` spills to disk instead of being lost.**
  The sinks still hold at most `max_errors` rows in memory (default 10000),
  but overflow now lands in a session-temporary spill, and the new
  `collect_full_errors(details, axis = )` reassembles the complete per-cell
  detail — head plus spill — for the column-spec or import axis. Counts and
  verdicts were always exact; now the row-level identities survive too, for
  the lifetime of the R session.

- **Column projection for streamed scans.** The scan now reads only the
  columns the specs and rules actually consult; everything else is never
  parsed, converted, or materialised into R. On a wide file with a narrow
  specification this removes most of the per-batch work outright. Projection
  disables itself when a rule's column set cannot be enumerated.

- **Declared `missing_values` are finally honored.** A tabular handler's
  `missing_values` property was stored but never consulted — a handler
  declaring the SAS convention `"."` got one spurious import error per `.`
  cell in every numeric column. Both the eager reader and the lazy open now
  forward the declared markers (in addition to the empty string) to Arrow's
  reader.

- **`stream = "auto"` understands compression.** The size test now compares
  an estimate of the materialised size (on-disk bytes × 4 for `.gz`) against
  the threshold, so a large compressed table streams by default instead of
  being read into memory — previously "auto" under-triggered on exactly the
  inputs big enough to be shipped compressed.

- **A manuscript-draft vignette in Nature Methods format**
  (`vignette("DTAtools-manuscript")`). Abstract, introduction, and a full
  methods section are drafted; the benchmark subsections of the results and
  the discussion are explicit `[TO BE FILLED IN]` placeholders, with
  `eval = FALSE` scaffold chunks wired to the package's own instrumentation
  (`check(benchmark = TRUE)` / `validation_benchmark()`) so the campaign's
  numbers can be dropped in without restructuring the text.

- **A file handler for deliverables that are never parsed: `DTAFileAny`,
  written `type: any` in YAML.** A `DTADataSetFile` exists to confirm that
  PDFs, archives, reports and raw instrument output arrived intact, but the
  only handler types on offer were `csv` and `tsv` — so such a file had to be
  declared as something it was not.

  The handler optionally carries `extensions`, an **open** allow-list of file
  endings (`extensions: [pdf, zip]`). Left unset, any ending is accepted.
  Because the list is open rather than a fixed enum, a delivery of `.xpt` or
  `.sas7bdat` files needs no change to this package. Entries are normalised on
  construction — lower-cased, leading dot removed — so `.PDF` and `pdf` declare
  the same thing, and a compressed delivery satisfies the ending underneath it
  (`report.pdf.gz` passes `extensions: [pdf]`, exactly as `data.csv.gz` already
  matches a handler declared `data.csv`).

  The restriction is enforced by `matches_filename()`, so a file with the wrong
  ending is refused as it is offered rather than at validation time.

- **`load_file()` for `DTADataSetFile`.** A file dataset can now be populated
  the same way a tabular one is, binding each file to a declared handler as it
  arrives, instead of only through the `paths =` constructor shortcut.

  Nothing is read or stat-ed when a file is bound: whether it exists, is
  non-empty and can be opened remains the whole contract of `check()`, which is
  what lets a specification bind a file that has not arrived yet and report it
  as missing. The delivered name is still checked against the handler, as it is
  for a tabular dataset.

- **`clear_validation()` for `DTADataSetFile`**, matching the tabular method.

- **A bundled example that validates a file dataset alongside a tabular one:
  `inst/extdata/clinical_dta_with_file_dataset.yaml`.** `DTADataSetFile` and
  `type: any` had no worked example — all three shipped specifications were
  pure `type: tabular` — so the Shiny app's *Load example DTA* dialog could not
  show one either.

  The new specification carries the familiar `clinical_data` table plus a
  second dataset, `raw_export`, declared `type: file` with a `type: any`
  handler naming the bundled `clinical_data2.csv.gz`. Both deliverables are
  files that ship with the package, so the example validates end to end:
  the table is parsed and rule-checked as usual, while the export is only
  confirmed to have arrived, be readable and be non-empty.

### Changed

- **Equality and set operators compare numbers as numbers.** In rule
  conditions, `equals`/`not_equals`/`in`/`not_in` against a numeric column
  now coerce a bound that parses as a number, exactly as the numeric
  comparison operators always have — so `equals: "1000000"` and
  `equals: 1000000` agree, and the verdict no longer depends on R's
  scientific rendering of a double (`1e+06`) or on the int-vs-double storage
  decision, which legitimately differs between the streamed and in-memory
  paths (this closes the divergence previously pinned as a KNOWN DEFECT).
  The path-parity guarantee applies to spec-declared columns, which both
  paths type identically; an *undeclared* column is still inference-typed
  in memory but text when streamed, so a quoted bound there takes the
  numeric branch on one path and the textual one on the other — as before,
  declare the column to pin its semantics. `integer64` columns are exempt
  from bound parsing: `as.numeric()` would round past 2^53 and break an
  equality bit64's own comparison keeps exact.
  A bound that does not parse (`equals: "UNK"`), and every non-numeric
  column — `Char` ids with leading zeros above all — keep the textual
  comparison unchanged; `in`/`not_in` switch only when every element of the
  set parses. Grouped-rule labels likewise render numeric group values
  canonically (`SITE=1000000`, never `SITE=1e+06`), identically on both
  paths.

- **Grouped-rule accumulation is columnar.** The streaming scan used to hold
  one nested R list per distinct group (a label string plus seven fields per
  condition, ~1–2 KB each) and update it through an interpreted per-group
  loop — the remaining scale lever after the uniqueness rework. Group state
  now lives in parallel vectors indexed by a dense group id: per-batch
  updates are vectorized indexed assignments, redundant fields are derived
  instead of stored (`false` counts from `n_seen − true_n`), each group's
  label is rendered once when the group is first seen rather than rebuilt,
  and the row-evidence extraction short-circuits once a group's capped heads
  are full. Verdicts, messages, and group order are byte-identical.
  Measured: memory per group falls by about 2.5–3× (roughly 294 bytes per
  group per condition, against 1.1–3 KB before), per-batch cost stays flat as
  groups accumulate, and folding 40,000 groups takes about a third of the
  accumulator time it used to.

- **The streaming resource budgets are gone.** `DTAtools.max_unique_keys`
  (50 million) and `DTAtools.max_groups` (5 million) aborted the entire scan
  with `dta_stream_budget_exceeded` once an accumulator crossed the line —
  discarding hours of work at exactly the per-row-unique-key scale streaming
  exists for, with "raise the option and re-scan" as the only remedy. Both
  options, the condition class, and the aborts are removed: uniqueness memory
  is now handled inside Arrow's engine for the common (text-key) case, and
  the remaining accumulator growth is documented at the entry points instead
  of enforced mid-scan.

- **Streamed scans read every column as text.** Only spec-declared columns
  were pinned to `utf8`; undeclared columns kept Arrow's first-block type
  inference, so a value that no longer fit the inferred type — `"0.01"` in a
  column that looked like integers, 300 million rows in — aborted the whole
  scan with an uncatchable `CSV conversion error`. Every scanned column is
  now pinned, all typing happens in R against the specs, and a malformed
  value is a reportable finding rather than a mid-scan crash. (One knowable
  consequence: a string-comparison rule against an undeclared numeric-looking
  column now compares the file's own text rather than a re-rendered number.)

- **Grouped-rule violations report in byte order, identically everywhere.**
  Group ordering (and the import-error frame's column tiebreak) used locale
  collation, so the same file assembled its violation text in a different
  order on a `de_DE` machine than under CI's C locale. Both the streamed and
  materialised paths now sort with `method = "radix"`, which also removes a
  collation-tie edge where the two paths could disagree with each other.

- **`check()` on a `DTA` no longer certifies a run with unchecked targets.**
  Datasets whose specs declare zero columns (and any other `ok = NA` target)
  previously vanished from the rollup, so an all-unspecified DTA printed
  "Validation PASSED: All datasets are valid" with `last_validation_ok =
  TRUE`. The summary now carries an `n_unchecked` column, the banner reports
  "Validation INCOMPLETE" when anything was skipped over, and
  `last_validation_ok` is `TRUE` only when every target was actually checked
  and clean.

- **`write_table_to_file()` defaults to `overwrite = FALSE`,** matching what
  its documentation always claimed; an existing file now requires the
  explicit flag instead of being silently clobbered. It also no longer
  mangles non-syntactic column names (`Subject ID` was written as
  `Subject.ID`) on the way out.

- **`fail_fast` reports only failures no unread batch could overturn.** A
  grouped `requires` constraint that looked violated in the batches read can
  still be satisfied by a later row; the partial report previously asserted
  it as a definite failure. Partial results now list only settled failures,
  and everything else stays `NA`, as the partial-scan contract always said.

- **The *Load example DTA* dialog lists the bundled examples in a taught
  order** — one tabular dataset, then one dataset fed by several files, then a
  never-parsed file dataset alongside a tabular one, then the genomics
  specification. The list was plain alphabetical, which made the sequence a
  coincidence of the filenames and of the reader's collation locale; it is now
  stated explicitly, and any example not named in that list is appended in
  C-collation order.

- **The generated Raw YAML is laid out in blank-line separated sections.** A
  serialised specification ran to several hundred unbroken lines, so finding
  where `metadata:` ended and `datasets:` began — or where one dataset stopped
  and the next started — meant counting indentation.

  A blank line now surrounds every block down to a dataset's own sections:
  `metadata:` separates from `datasets:`, `receiver:`/`supplier:`/
  `transmission:` from each other, each dataset from the next, and
  `files:`/`columns:`/`rules:` from what follows. Column entries, rule entries
  and `values:` lists stay tight, where blank lines would only add noise. The
  single-dataset serialisation gets the same layout at its own root.

  This is cosmetic and additive: nothing but whitespace changes, the documents
  parse identically, and an **uploaded or hand-edited** YAML is still shown and
  kept exactly as the user wrote it — only generated text is laid out.

- `__DTAtools_supported_file_types__` gains `any`, and stays a single list.
  `DTAFileFactory()` builds what it is asked for; **which handler a given
  dataset may hold is enforced by the dataset itself**, not by this list — a
  tabular dataset requires a readable `DTAFileTabular` (see below), and a file
  dataset normalises whatever it is given to a `DTAFileAny`. Judging the
  handler by the dataset that holds it is what avoids threading a dataset type
  down into the factory.

- `DTADataSetTabular` now requires every file handler to be readable (a
  `DTAFileTabular`). A tabular dataset parses everything it is given, so a
  reader-less handler used to construct happily and then abort deep inside the
  read, naming the wrong problem long after the document that caused it was
  accepted. This is also what keeps `type: any` out of a tabular dataset without
  threading the dataset's type through the YAML reader.

- `DTADataSetFile(paths = ...)` builds `DTAFileAny` handlers rather than bare
  `DTAFile` ones, so a dataset built that way round-trips through YAML.

- **The Shiny app no longer lets a Files dataset's handler be declared `csv` or
  `tsv`.** Adding a file to such a dataset offered a choice of `any`, `csv` and
  `tsv`; a `DTADataSetFile` never reads a row, so the two parsing types
  described a parse that never happens and invited a PDF or an archive to be
  declared as something it was not. The type is now fixed at *Any file (not
  parsed)* and shown read-only, and a `csv`/`tsv` save is refused with a
  sentence saying why. Tabular datasets are unaffected — they still choose
  between `csv` and `tsv`, and are still never offered `any`.

  A document written by hand that declares a parsing handler inside a file
  dataset still loads and still works; opening that handler in the editor and
  saving it will retype it to `any`.

- The bare `stop()` in the `load_file()` fallback is now a `cli::cli_abort()`
  naming the class it could not dispatch on.

### Fixed

- **An empty-string value in a uniqueness or grouping key no longer crashes
  the streaming scan.** The key set rejects `""` as a hash key, and the error
  escaped every handler, so one blank cell in a key column (or a zero-column
  key) aborted `check()` outright while the in-memory path returned a normal
  verdict. The empty key is remapped to a byte the encoding can never produce,
  so equal rows still compare equal.

- **Violation messages no longer crash — and no longer lose row evidence —
  past 2³¹.** The message builders formatted the deliberately-double stream
  counters with `sprintf("%d", ...)`, which errors for doubles beyond the
  integer range, so a rule violated on more than ~2.1 billion rows completed
  its multi-hour scan and then died while composing its own message; grouped
  row evidence was separately narrowed through `as.integer()`, whose `NA`s
  `sort()` silently dropped. Both now render through a plain-digit formatter
  at any magnitude, and `validation_status()` stopped forcing the import
  count through `as.integer()` (which turned an over-range count into `NA`
  that summed as zero).

- **Header cleaning and type pinning now agree on every entry point.** The
  eager readers pinned declared columns against the raw header before names
  were cleaned, so a padded or quoted header (` SUBJECT_ID`) silently lost
  its `Char` pinning and `"007"` arrived as `7` with no import issue under
  `stream = "never"`; `validate_file_stream()` and `cache_as_parquet()`
  never cleaned names at all, so the same file reported its clean column as
  missing — and the Parquet cache persisted the dirty names. All entry
  points now share the normalized open/read.

- **A header-only file no longer certifies rules on absent columns.** With
  zero rows, no batch ever ran, so a rule naming a column the table lacks
  finalised as passed on the streaming path while the in-memory path failed
  it. The stream driver now evaluates rule applicability once against the
  source's real column set when no rows arrive.

- **Import-error counts stopped inflating k-fold past the retention cap.**
  Every rule pushed its own copy of a shared column's unconvertible cells
  into the sink, and deduplication ran only over the retained rows — 20000
  bad cells read by two rules reported as ≈40000 once the cap hid the
  duplicates. Duplicates are now removed per batch, before anything is
  counted.

- **`fail_fast` / structural results are no longer served as full totals.**
  The validation index recorded partial counts with no marker, so a later
  plain `check()` reported the table as "skipped" with a first-bad-batch
  count presented as its total. Partial results are marked in the index and
  never satisfy the unchanged-skip; the next `check()` rescans.

- **A streamed table's `@import_issues` is populated after `check()`.** The
  lazy `load_file()` branch promised the issues would be "found later", but
  `check()` never wrote them back, so the property stayed empty forever and
  the Shiny app showed no import issues for streamed tables.

- **The `DTADataSetTabular` constructor no longer materialises lazy
  tables.** Passing an Arrow `Dataset`, query, or reader through `tables =`
  collected it into memory at construction (draining readers, skipping spec
  typing) — defeating the validator's documented reason for admitting lazy
  holdings. Lazy inputs now pass through untouched, typed at scan time.

- **Re-`check()`ing a consumed `RecordBatchReader` no longer records a
  hollow pass**, and `.zip` inputs are refused with a clear message naming
  gzip as the supported transport instead of Arrow's opaque "Is this a 'csv'
  file?" schema error.

- Assorted smaller repairs found in the same review: `print()` on a handler
  declaring only a minimum or maximum file count no longer errors;
  `DTAFileTabular(sep = NA)` reports the intended validator message instead
  of a bare condition error; `get_table()` rejects fractional and vector
  indices instead of silently truncating; the streamed grouped
  "could not be evaluated" message carries the same condition-definition
  bullet as the in-memory one; the export writer and structural gate reuse
  the shared helpers they had drifted from.

- **A file dataset stopped reporting the deliverables that never arrived, and
  certified the delivery as passed.** `dta_file_dataset_targets()`
  short-circuited on `@file_paths`, so the *first* `load_file()` switched the
  dataset from "the handlers it declares" to "the paths it holds" and every
  undelivered handler silently stopped being a target. A dataset declaring
  `report.pdf`, `audit.log` and `raw.zip` with only the first one delivered
  reported **one** target, `n_valid = 1, n_invalid = 0`, and the app rendered it
  green and offered a summary reading *VALIDATION PASSED* — for a delivery that
  was two thirds missing. Before any file was bound the same dataset correctly
  reported all three as missing, so binding one file made the other two
  disappear.

  Targets are now the **union**: every delivered path, plus every declared name
  no delivered file satisfies, carried as `NA` rather than as a path. Two
  further defects fall out of the same rewrite. A declared filename is no
  longer handed to the filesystem, so a same-named file in the process's
  working directory can no longer stand in for one that was never delivered
  (a deployed app's working directory is its own app folder, which makes names
  like `report.pdf` a realistic collision). And a handler declaring several
  names no longer aborts `check()` with a `vapply` length error — the app's own
  Files editor accepts several names per handler, so that was one form
  submission away.

- **A tabular dataset with no column specification validated as a clean pass.**
  Since `specs_from_list()` began accepting an absent `columns:` key, a dataset
  with zero columns ran through `check()`, found zero errors on every axis, and
  reported `ok = TRUE`. That is the starting state of every dataset created by
  the app's *+ Add dataset* button, so: add a dataset, declare a file, upload
  it, press Check, and the app issues a green certificate covering **zero
  checks**.

  Such a table now reports status `unspecified` with `ok = NA`. `NA` rather
  than `FALSE` is deliberate: it makes both `n_valid` and `n_invalid` skip the
  row, so the dataset reads as *incomplete* rather than as a data failure, and
  the summary can no longer say *PASSED*. `check()` also says so on the console
  instead of printing "N tables passed validation".

- **`load_file()` on a file dataset could unbind a different file, or append
  forever.** `name` was matched against keys derived from the bound paths but
  never stored, so `load_file(ds, file = "b.pdf", name = "a.pdf")` overwrote
  a.pdf's slot — a.pdf silently vanished from the dataset and b.pdf was keyed
  as b.pdf anyway. Separately, once two bound paths shared a basename the keys
  became full paths, the basename never matched again, and every re-delivery
  appended, minting phantom `x.pdf_1` targets in every report. A divergent
  `name` is now refused outright, and a re-delivery is matched on the path
  first, so it replaces in both cases.

- **`read_file()` and `open_file()` aborted with R's "the condition has length
  > 1"** when a handler declared several patterns, because they tested
  `matches_filename()`'s per-name result without reducing it. Both now reduce
  with `any()`, as the file-dataset path already did.

- **An ending restriction could not express a multi-part ending, and a YAML
  boolean silently became one.** `extensions: [tar.gz]` never matched
  `arch.tar.gz`, because only the final segment was compared — the same for
  `nii.gz` and `sas7bdat.gz`, and the resulting rejection blamed the *filename*.
  Endings are now matched as suffixes. And because `no`, `off`, `y` and `n` are
  ordinary YAML booleans, `extensions: [no]` parsed to `FALSE` and was stored as
  the unmatchable string `"false"`, refusing every upload; a non-character entry
  is now refused with a message telling the author to quote it. Assigning
  `@extensions` directly is validated too, instead of quietly producing a
  handler that matches nothing.

- **`clear_validation()` on a file dataset aborted for a target that exists.**
  It resolved `tables` against the *validated* entries rather than the dataset's
  targets, so naming a bound-but-unchecked target raised "Table not found",
  where the tabular method is a harmless no-op. The app hit this on **every**
  overwrite of a file upload and swallowed the error silently.

- **`DTAFileAny` printed as `<DTAFile>` and never showed its ending
  restriction**, so a handler that refuses every `.csv` was indistinguishable
  from one that accepts anything. It now prints its own class and an
  `Allowed endings` line.

- **A file dataset accepted a reader handler.** `type: file` with `type: csv`
  handlers constructed happily and loaded from YAML, contradicting the app,
  which offers only `any` there — and opening such a handler in the editor
  rewrote it to `any` on save, silently discarding `has_header` and `quote`.
  Reader handlers are now normalised to `DTAFileAny` on construction, so
  existing documents keep loading and converge on the honest declaration, and
  the editor no longer discards a prefilled type.

- **`handler_index` was compared as a string.** A character index — which the
  `load_file()` generic documents as supported — made `"2" > 12` true, so a
  valid index was rejected while an invalid one slipped through to fail much
  deeper. `NULL`, `NA` and length-2 values raised raw base-R conditions rather
  than the package's own errors.

- **Removing the last dataset produced a document the app could not read back.**
  `dta_from_list()` aborted with a base subscript error on a missing, `NULL` or
  empty `datasets:` key, so *Apply changes* on the resulting YAML — or
  reopening an export of it — failed with a message naming nothing the user
  did. A zero-dataset document now round-trips.

- **The app's column and rule editors were reachable on a file dataset.**
  `ds_edit_menu()` only *hides* those two rows for a dataset with no `@specs`;
  the observers behind them checked edit mode but never the dataset type, and
  an input that is not on screen can still be driven over the websocket. Doing
  so opened an empty editor and surfaced raw S7 internals — `Can't find
  property <DTAtools::DTADataSetFile>@specs` — to the user. Both the open and
  the save observers now re-check the type, matching the double-gating every
  other editing surface already used.

- **Read-only mode left the Raw YAML editor fully typeable.** The Ace editor
  was created without `readOnly`, and the only thing that set it was an
  observer depending solely on the edit-mode switch — which last fired before
  the editor existed, since it is only drawn once a document is loaded. The
  pane said *read-only*, hid Apply and Revert, and accepted typing anyway; the
  edits were then silently discarded. The editor is now born in the correct
  state.

- **The ending restriction leaked into the exported specification document.**
  The display suffix was appended inside the shared `handler_expected()`
  accessor, so the Word/PDF/HTML export rendered
  `- ^report_.* (pdf, zip) (3 files) — ...`: two adjacent parenthesised groups
  in a formal deliverable, from which the declared filename could no longer be
  read back verbatim. The filename is verbatim again and the endings have their
  own labelled field.

- **A contact field holding several values showed only the first.** In
  read-only mode a two-line `address:` rendered as one line, and an empty one
  could render the literal text `NULL` — and read-only is the only place these
  fields appear, so the dropped lines were unreachable.

- **The remove-dataset confirmation could delete a dataset other than the one
  it named.** The dialog captured the dataset when it opened but the confirm
  handler re-read the active dataset at click time, on an irreversible action
  with no undo. It now acts on the name the dialog actually displayed.

- **The "this dataset expects no files at all" warning is back** in the Files
  editor — it was dropped in the same change that made zero handlers the
  starting state of every newly added dataset.
- **Removing a dataset could blank the Shiny app's sidebar — the workspace
  overview and the Datasets list disappeared until the window was resized.**
  The removal itself was sound; what vanished was the render. Adding or
  removing a dataset rebuilds the whole workspace (`output$main`), and when
  the browser re-binds the sidebar's dynamic outputs it snapshots their
  visibility — a snapshot that can race the DOM swap and misreport a visible
  output as hidden. Shiny then suspends the render server-side
  (`suspendWhenHidden`, the default) and never sends the HTML, and unlike a
  tab pane, nothing in the sidebar ever triggers the re-check that would have
  healed it. The five sidebar outputs are now excluded from
  `suspendWhenHidden`, so the server pushes them regardless of what the
  visibility snapshot claimed; the race can still misreport, but it can no
  longer blank the panel.

- **Editing the document no longer rebuilds the Shiny app's whole workspace.**
  Adding, removing or renaming a dataset, editing its file handlers, and
  applying Raw YAML all replaced the entire workspace DOM — snapping the view
  back to the Datasets tab, clearing every file-picker's displayed name, and
  re-opening for every main-content output the same visibility race the
  sidebar had to be immunised against. The main layout now re-renders only
  when the document itself changes identity (a load, *Start over*, a restored
  session); everything inside it already updates through its own outputs, and
  the Raw YAML editor is synced in place after each edit as before. The active
  tab and the file inputs now survive all of the mutations above.

- **The Shiny app offered the Validation messages downloads before any check
  had been run.** The dock's CSV, TSV, XLSX and Report buttons were live from
  the moment a DTA was loaded, and exporting produced a file whose only row
  read *No validation messages for this dataset.* — indistinguishable from the
  clean result of a check that really did run.

  The buttons are now inert until there is something to export, and say why on
  hover. The three table exports are scoped to the active dataset and follow
  its status; *Report* is the whole-DTA report and follows whether any dataset
  has been checked, so the two can legitimately disagree. Neither *pending*
  (data bound, never validated) nor *No data* (skipped for missing files)
  counts as a check. The handlers refuse the request server-side as well, so
  the rule holds even though a download URL stays reachable whatever the
  button looks like.

- **The Shiny app's downloadable validation summary announced *VALIDATION
  PASSED* while a dataset was still missing its data.** With several datasets
  in a DTA, checking them all leaves any dataset whose files never arrived at
  *No data* — it is skipped, not validated. The summary counted only the
  datasets that were actually validated, found no failures among them, and
  certified the whole DTA as passed; the skipped dataset appeared in the table
  below the banner, contradicting it.

  The banner is now three-state and is only green when **every** dataset in the
  DTA was validated and passed. A dataset that is *No data* or *Not validated*
  yields *VALIDATION INCOMPLETE* (amber) together with a line naming what is
  missing, and any failure yields *VALIDATION FAILED* — previously a failure
  was also reported as merely "incomplete". The counts line now includes
  datasets still awaiting validation, not just those without data.

- **Two different downloads were both called the validation report.** The
  sidebar button is now **"Validation summary"** — the whole-DTA outcome, one
  row per dataset, downloading as `validation_summary_<timestamp>.html` — and
  is styled amber rather than green when it would report an incomplete run. The
  **"Report"** button in the Validation messages dock is unchanged and remains
  the message-level `write_validation_report()` output; both now carry tooltips
  saying which is which.

- **Uploading into a Files dataset reported *"subscript out of bounds"* in the
  Loaded files panel, and the file was bound anyway.** The upload itself
  succeeded — which is why a second attempt offered to overwrite a file the
  user had never seen arrive — and the panel then threw while drawing the
  per-file pass/fail tick.

  The tick looks a bound item up in the dataset's status map, defaulting to
  *pending* when it is absent, and absent is the normal state for a file that
  has just arrived: a file dataset's `validation_status()` is empty until
  `check()` runs, where a tabular dataset already carries a pending row per
  loaded table. That default was written `map[[name]] %||% "pending"`, which
  cannot work — the status map is an atomic character vector, `[[` on an atomic
  vector *throws* for an absent name rather than returning `NULL`, and the
  error is raised while evaluating the left operand, so `%||%` never runs. On a
  list the same expression is fine, which is why only the file datasets broke.

  Every read of a status map now goes through one helper that is null-safe for
  both shapes. Only the Loaded files panel was reachable from the reported
  steps; the other five reads — the dataset nav's per-dataset icon, the dataset
  status line, two in the Raw YAML apply and the validation report builder —
  spell the lookup the same way and are safe only because each happens to
  iterate the map's own names. Nothing enforced that, so they go through the
  helper too.

  The suite drove this whole journey already — add a Files dataset, declare a
  file, upload, validate, overwrite — and still missed it, because it only ever
  inspected the reactive state afterwards and never asked for the output. The
  Loaded files panel is now rendered by two tests, one either side of
  `check()`.

- **Files could not be uploaded into a Files dataset in the Shiny app.**
  Dropping a file reported *"This method needs to be implemented in derived
  classes"* — the text of the unimplemented `load_file()` stub, surfaced
  verbatim to the user. Three further defects sat behind it, each of which would
  have surfaced as soon as the first was fixed:

  - `clear_validation()` had no `DTADataSetFile` method either, so the *second*
    upload of a file, and every specification edit, would still have failed.
  - The app keyed a bound file by its basename *without* the extension, while
    the package keys it *with* — silently breaking overwrite detection, the
    per-file pass/fail tick and the remove button. Both sides now agree, through
    one helper.
  - `validation_status()` returned `NULL` rather than an empty table for a
    dataset with nothing validated yet, which `check()` then measured with
    `nrow()`.

- The Files editor announced *"This dataset expects no files at all, so nothing
  can be loaded into it"* in the red styling used for save failures, for a
  dataset the user had merely not finished configuring — and neither the Columns
  nor the Rules editor has any equivalent. The empty state now sits in the table
  where the eye already is, and the dataset page points at the editor rather
  than stating a dead end.

- A dataset that could not report its results made every *other* dataset look
  unvalidated. The app asks `results()` for the whole document at once, and that
  call aborts outright if any one dataset cannot answer — a tabular dataset with
  no data loaded raises *"No tables found in dataset."* — so checking a dataset
  that passed left nothing turning green. Each dataset is now asked separately
  when the combined call fails, keeping the failure local to the dataset that
  actually cannot report.

- `load_file()` on a `DTA` chose the name a bound item is stored under before it
  knew which kind of dataset it was dispatching to, always stripping the file's
  extension. That is right for a tabular dataset, whose tables are named after
  the file, and wrong for a file dataset, which keys by the delivered name in
  full — so a file re-delivered through the `DTA` API was *appended* rather than
  replaced, growing `file_paths` on every call and leaving the duplicate entries
  disambiguated as `<path>_1`, `<path>_2`. The name is now left to whichever
  dataset method receives it, each of which already had the right default.

## [0.21.0] - 2026-08-24

### Added

- **Datasets can be added and removed in the Shiny app.** A new
  **+ Add dataset** button under the dataset list creates an empty dataset,
  choosing between a **Tabular** dataset (validated column by column against a
  specification) and a **Files** dataset (which only checks that the expected
  files arrive). Tabular is the default. A dataset is removed through
  **Edit → Remove dataset**, below a divider and styled as destructive because
  it deletes the dataset and unloads its files rather than opening an editor.

  A dataset's `type` is fixed when it is created. The property is a plain
  character whose validator only checks set membership, so assigning it would
  produce an object claiming to be file-backed while still carrying `@specs`
  and `@tables` — everything downstream dispatches on the S7 class, not the
  string. Changing a type therefore means adding a new dataset and removing the
  old one, and no control offers to do it in place.

  New datasets are appended to the end of the list. Every nav button, upload
  slot and example picker is keyed by a dataset's *position* and resolves its
  name only at click time, so appending is the one way the list can grow
  without silently repointing an existing control at the wrong dataset.

- **An Edit mode switch in the header, off by default.** Until it is turned on
  the document is read-only: the dataset **Edit** menu is hidden, the Metadata
  tab renders its values as plain text instead of form controls (contacts
  included, with no add/edit/remove controls), the Raw YAML editor is read-only
  with no **Apply changes** button, and datasets can be neither added nor
  removed.

  Every surface that writes to the specification is gated twice — the control
  is not rendered, *and* the observer behind it re-checks. Hiding a control is
  not sufficient on its own: an input that is off screen can still be driven
  over the websocket, the contact observers are registered for every contact
  the moment a document loads, and the Metadata tab's fields save through a
  700ms debounce that would otherwise flush after the switch was already turned
  off. Turning Edit mode off also closes any open editor and clears the dataset
  it targeted, so a save handler armed earlier in the session cannot fire
  against a document that has since become read-only.

  What Edit mode gates is the *specification* — columns, rules, file handlers,
  dataset and document metadata, contacts, the raw YAML, and adding or removing
  datasets. It deliberately does not gate working with *data* against that
  specification: loading a document, uploading and unloading files, and running
  checks all stay available, since validating a transfer is what most users
  open the app to do.

  While read-only, a contact is shown in full — email, department, phone,
  address and the signature/reviewer flags. Editable mode keeps those one click
  away behind the edit modal, but read-only has no click to offer, so the
  information would otherwise be unreachable.

### Changed

- The dataset Edit menu's **Metadata** entry is now called **Details**, and the
  modal it opens is titled to match. The input id is unchanged.
- The **+ Add dataset** button is quieter — it sat directly above "Check all
  datasets" and read as a competing primary action rather than a small addition
  to the list above it.
- The Edit mode switch is vertically centred against the "Report issues" and
  "About" links. `.app-actions` had no `align-items`, so it defaulted to
  `stretch` and the switch, which has no vertical padding of its own, sat off
  the pills' centre line.

### Fixed

- **The Columns and Rules editors are no longer offered for a file dataset.**
  Both act on `ds@specs`, which only `DTADataSetTabular` has. This was not
  merely a redundant menu entry: `dta_column_ids()` swallows the missing
  property with `tryCatch(...) %||% list()` rather than erroring, so on a
  `DTADataSetFile` the column editor opened *empty* and let the user add a
  column that had nowhere to be stored. The Edit menu now takes the dataset's
  type and offers Files, Details and Remove for both kinds, Columns and Rules
  for tabular only.

- **The Raw YAML editor can be resized, and Ace follows.** The editor is taller
  (70vh, down to 30vh) and the box has a drag handle. A CSS `resize` handle
  alone is not enough twice over: `shinyAce::aceEditor(height =)` writes a fixed
  inline style that only `!important` overrides, and Ace does not observe its
  own container, so its canvas has to be told to re-lay-out. The
  `ResizeObserver` that does that is now started on `DOMContentLoaded` — the
  script is registered in `tags$head()`, where `document.body` is still `null`,
  and `MutationObserver.observe(document.body)` threw there and aborted the
  whole script silently, leaving the editor permanently unwired.

- **A tabular dataset with no columns can be read back after being written.**
  `specs_from_list()` rejected an absent `columns:` key outright, while the
  serializer omits that key entirely for a dataset that has none — so the
  package could not parse YAML it had itself just produced. Reaching it needed
  no new feature: deleting a dataset's last column in the column editor was
  enough, after which **Apply changes** on the Raw YAML tab, and reloading an
  exported document, both failed with `` `columns` must be a list. `` An absent
  key is now read as "no columns declared", which is also what every newly
  added dataset starts as.

## [0.20.1] - 2026-08-24

### Fixed

- **The Shiny app can be deployed to Posit Connect again.** Both `master` and
  `dev` shipped an app manifest whose `DTAtools` entry had no `GithubSHA1` /
  `RemoteSha`. Connect builds the package's archive download URL from that SHA,
  so every deploy failed in Connect's installer with
  `if (!grepl("^http", archiveUrl)) : argument is of length zero` before
  anything else ran. `dev` was doubly broken: its `GithubRef` named `v0.20.0`,
  a tag that was never cut.

  The cause was that the version tooling assumed a release tag is the only
  thing ever deployed. `bump_version.R` rewrote the ref to `v<version>` on
  every bump and cleared the SHA, on the reasoning that an absent field fails
  loudly until the release exists. That holds for `master`, deployed at a tag;
  it does not hold for `dev`, which is deployed continuously from the branch.
  Refs are now either release-shaped (`v1.2.3`, tracks `DESCRIPTION`, clears
  the SHA on a bump) or a branch (left alone by a bump, since neither the ref
  nor its SHA is invalidated by a version change).

### Changed

- `check_manifest.R` now **requires** `GithubSHA1` / `RemoteSha` rather than
  treating an absent one as expected. That single exemption is why CI reported
  the manifest healthy through the entire outage. A release ref must equal its
  tag's commit; a branch ref must merely contain the recorded one, and how far
  the pin trails the branch is reported without failing the build.
- `bump_version.R` gains `--set-deploy-sha` (replacing `--set-release-sha`,
  still accepted as an alias) and `--set-deploy-ref`. The release-vs-branch
  predicate that both scripts turn on now lives in one place,
  `.github/scripts/ref_shape.R`, so the writer and the checker cannot drift
  apart on the one distinction the fix depends on.
- The deploy pin is now maintained entirely through pull requests, because
  neither long-lived branch accepts a direct push: `dev` and `master` both
  carry a ruleset requiring changes to arrive via PR (`master` with no bypass
  at all), so any workflow pushing to them is rejected with `GH013`. A
  push-triggered pinner was written first and failed on its only run; the
  pre-existing `manifest-release-sha.yml` would have failed the same way, which
  had never been discovered because it had never run at all.
  - `manifest-sync.yml` now points the manifest at the branch each PR merges
    into, pinned to that branch's tip, alongside the checksum resync it already
    did. It skips that when the PR's *head* is itself a protected branch — the
    `dev` → `master` release PR — since the commit is pushed to the head branch
    and `dev` rejects pushes just as `master` does.
  - `manifest-release-sha.yml` opens one PR per release to supersede that with
    the tagged commit. It cannot happen in the release PR itself: `master`
    gains its release commit only when that PR merges, so nothing can name
    that SHA while the PR is open.
- The app manifest now identifies its deploy target by **branch** on both
  branches (`dev` / `master`) rather than by release tag. Connect resolves the
  archive URL from the SHA, not the ref, so a SHA pins strictly more precisely
  than a tag — and a tag ref cannot be validated in the release PR that
  introduces it, since the tag does not exist yet.

## [0.20.0] - 2026-08-24

### Added

- **A dataset's metadata is now editable in the Shiny app.** The dataset **Edit**
  menu has a fourth entry, **Metadata**, after *Files*. It opens a dialog over
  the `DTADataSet`-level properties — `name`, `description`, `template_source`,
  `template_version` and `template_date` — which until now could only be changed
  by hand-editing the Raw YAML. Clearing a field removes it from the
  specification entirely rather than storing an empty value.

  Renaming a dataset re-keys everything that referred to it by name (loaded
  files, per-file controls, validation status, the selected dataset) while
  leaving it in its original position in the document, and clears its
  validation — stored results carry the name they were checked under, so they no
  longer describe the dataset once it is renamed. Editing only the description or
  the template fields does not touch validation, since none of them take part in
  it.

  A dataset's `type` is deliberately **not** editable. It is fixed by the
  concrete class (`DTADataSetTabular` / `DTADataSetFile`) and everything
  downstream dispatches on that class, so assigning the property would yield a
  dataset whose declared type and actual behaviour disagree. It remains visible
  as a chip on the dataset page.

## [0.19.0] - 2026-08-22

### Fixed

- **Roxygen parameter documentation coverage:** Fixed parameter documentation
  for `as_json_schema()`, `as_json_schema_length()`, and `as_json_schema_type()`
  generics to ensure argument `x` is properly documented in Rd pages. Added
  missing `@param` descriptions to internal helpers
  `dta_validate_table_stream()`, `dta_error_sink_add()`, and
  `validate_table_detailed()`.

- **The numeric conversion cache held about ten times the column it cached.**
  `dta_as_numeric_strict()` built an `as.character()` copy of every column it
  converted and returned it as `raw`. On a 200,000-row numeric column the
  source was 1.53 MB and the returned entry 16.02 MB, of which the character
  copy alone was 12.97 MB. `dta_build_numeric_cache()` holds one such entry per
  column that any rule reads numerically, all at once, so the cost was paid per
  column per batch — and, on the materialising path, over the whole table.

  The copy was only ever read at the rows that failed to convert, which is
  usually none of them. The conversion now keeps the *source vector* — shared,
  not copied — and renders the text on demand at those indices through
  `dta_numeric_raw()`. A batch of 131,072 rows across 20 numeric columns now
  adds about 20 MB of cache instead of about 190 MB.

  This regressed in 0.17.2, in the rule-evaluation speed work. That speed win
  is untouched: it came from converting each column once per batch rather than
  once per rule, which never depended on how the source text was obtained.

- **A violating group could be reported as passing past 2.1 billion rows.**
  Four accumulators in the streaming path were R integers, which overflow to
  `NA` with a warning rather than an error: the driver's row offset, the
  grouped-rule row offset, and a grouped condition's `n_seen`, `true_n` and
  `false_n`.

  The row offsets corrupted reported row numbers — every error pointed at `NA`
  while the counts and the verdict still looked authoritative. `n_seen` was
  worse: `dta_group_stream_truth()` evaluates `n_seen > 0 && all_true` for an
  `"all"` scope, an overflowed `n_seen` makes that `NA`, and `isTRUE(NA)` is
  `FALSE`, so a group that genuinely violated its constraint was silently
  reported as passing.

  All four are now doubles, which count whole numbers exactly to 2^53.
  Reported row numbers are narrowed back to integer when they fit, so the type
  callers see is unchanged for any realistic file. This is the same class of
  defect fixed for the error-sink counters in 0.18.1; these are the instances
  that fix did not reach.

### Changed

- **Uniqueness and grouping keys are built about 2.1x faster, and now agree
  with `duplicated()` on the atomic types validation deals with, where they
  previously did not.**
  `dta_unique_key()` and `dta_group_key()` now share a single encoder, the new
  internal `dta_row_key()`, instead of each length-prefixing or
  `gsub()`-escaping every value on every batch. The encoding stays injective:
  the rows `c("x", "y<US>z")` and `c("x<US>y", "z")` are different rows and get
  different keys, where a plain separator join would have merged them and
  reported a duplicate -- or a group rule violation -- that the data does not
  contain. A reserved byte is escaped only when the column actually contains
  one, which is a pure optimisation rather than a second encoding, because the
  escape is the identity on text that does not contain it; equal rows therefore
  still key equally across batch boundaries, and strings are normalised to
  UTF-8 first so that the marked encoding of a value cannot change its key
  either.

  Several verdicts that disagreed between the streaming and materialising
  paths are fixed along the way, all of them on key columns holding doubles:
  `0.1 + 0.2` and `0.3` are no longer reported as a duplicate pair (keys render
  doubles with `%.17g` rather than through `as.character()`, which rounds to 15
  significant digits), `NaN` is no longer treated as a missing value, and a
  sub-second `POSIXct` now keys on the instant it names. The same applies to
  grouping, where two doubles that render alike are now two groups rather than
  one, on both paths -- so a `check_group_condition` grouped by a double or a
  timestamp column can report differently than before, and correctly. `0` and
  `-0` remain one value, as `duplicated()` has them, and `integer64` is
  rendered by bit64 rather than reinterpreted as the double it is stored as. A
  value that merely looks like the internal missing-value marker is also no
  longer read as missing. Measured on 5e5 rows over three key columns: 0.58s
  before, 0.28s after.

- **Column schemas are now compiled once per scan instead of once per batch.**
  On the streaming path `dta_columnspec_errors()` runs once per batch, and it
  previously re-derived every column's schema through `as_json_schema()` on each
  call. A column's schema is a pure function of its `DTAColumnSpec` and does not
  change while a table is being validated, so the derivation is now hoisted out
  of the batch loop by the new internal `dta_compile_columnspec_schemas()`. The
  cost is now proportional to the width of the spec rather than to the number of
  batches; validation results are unchanged, which
  `tests/testthat/test-streaming-validation.R` asserts over the whole
  validation corpus.

- **The streaming scan no longer summarises every batch and discards it.**
  `dta_columnspec_errors()` always built both a per-row error frame and a
  grouped summary of it. The streaming driver reads only the frame and
  recomputes the summary once at the end, so every batch paid for a `dplyr`
  grouped summarise whose result was thrown away.

  The cost scales with the error frame and with how distinct the offending
  values are, because the offending value is part of the grouping key:
  measured at 0.318 s versus 0.006 s per call on a 10,000-row frame of
  distinct bad values. On a dirty file at the default batch size this was tens
  of seconds per batch. `dta_columnspec_errors()` gained a `summarise`
  argument; the streaming driver passes `FALSE`. Both other callers are
  unchanged.

  `dta_build_numeric_cache()` gained a `columns` argument. The streaming driver
  already computed the numeric columns once for the whole scan, but the cache
  re-derived them from the rules on every batch, re-parsing each rule's clause
  structure. It now uses the list that was already computed.

### Added

- **`check()` can reach the levers that make a very large scan survivable.**
  `fail_fast`, `on_missing_column` and `use_threads` were documented on
  `validate_file_stream()` and recommended for exactly this scale, but were
  unreachable through `check()`, which is the documented entry point. All three
  are now forwarded, with defaults that reproduce the previous behaviour
  exactly.

  `on_missing_column = "stop"` decides a missing required column from the
  column names alone and reads nothing, instead of scanning the whole table to
  restate the same fact once per row. It reaches the same verdict as a full
  scan. Unlike the other two it applies to a table held in memory as well.

- **Progress reporting during a scan.** A scan of a table large enough to take
  hours previously printed one line and then nothing, making a healthy run
  indistinguishable from a hang. When `verbose` is set, the scan now reports
  rows read and the current rate, throttled by wall time via
  `options(DTAtools.progress_seconds = )` (default 30) so that short runs stay
  silent. There is no total row count for a stream, so no percentage or ETA is
  invented.

## [0.18.2] - 2026-08-17

### Added

- **Opt-in benchmark metrics for `check()` and `validate_file_stream()`.**
  Passing `benchmark = TRUE` or setting `options(DTAtools.benchmark = TRUE)`
  attaches elapsed time, CPU time, memory, and throughput metrics to the
  validation result. The new `validation_benchmark()` function retrieves them.

### Fixed

- **Float value in a declared `Int` column no longer aborts the read.**
  Arrow infers a column as `int64` when early rows look like integers and then
  aborts with `CSV conversion error to int64: invalid value '0.01'` if a
  fractional value appears further down. All declared columns are now pinned to
  `utf8` at read time; `dta_coerce_table_to_specs()` handles conversion and
  leaves the fractional value as a double so the schema-validation axis can
  report it as a type violation.

- The Shiny app manifest is now synchronized with the files on disk, including
  live checksums and the `v0.18.2` package reference. Release SHA fields remain
  empty until the release tag exists, preventing a new version from inheriting
  the previous release's commit.

## [0.18.1] - 2026-08-16

A bug-fix release for the validation error counters. It also carries the Shiny
app manifest verification work, which had been merged to `dev` without a release
of its own and so ships here.

### Fixed

#### Validation error counting

- **`validate_file_stream()` stopped counting errors — and stopped judging the
  file — once a scan passed `.Machine$integer.max` errors.** The error sink
  accumulated its totals as integers, so on a file dirty enough to exceed the
  integer range the addition returned `NA` with a
  `NAs produced by integer overflow` warning rather than a count. Because
  `NA > 0` is `NA`, the `NA` then propagated into `columnspec_valid`,
  `import_valid`, and the fail-fast check, so the files too broken to count were
  exactly the files that stopped receiving a verdict. Retention is capped but
  counting deliberately is not, which is what makes these counters the one
  unbounded quantity in the streaming path. They are now accumulated as doubles,
  exact for whole numbers to 2^53.
- The same overflow was reachable on the import-typing axis outside streaming:
  `dta_coerce_table_to_specs()` accumulated its per-cell count as an integer,
  and `dta_import_error_count()` round-tripped the recorded total through
  `as.integer()`. The latter was the more damaging of the two — an `NA` count is
  read as "no count recorded", which falls back to the *capped* row count and
  under-reports by however much the cap discarded.
- Counts are still reported as integers wherever they fit, so the `details`
  contract is unchanged; only a count that cannot be an integer without becoming
  `NA` is now widened.

#### Shiny app manifest verification

- **The Shiny app's `manifest.json` was verified on two lines out of 3,143, and
  the unverified remainder had been wrong in every release that touched the
  app.** `bump_version.R` kept the `DTAtools` `Version` entry and the `VERSION`
  file's checksum in step with `DESCRIPTION`; everything else was maintained by
  hand. The consequences, all present in released tags:
  - **Six of the eight file checksums were checked by nothing.** Release 0.16.0
    shipped with `app.R` recorded as `df2b7079…` while the file on disk was
    `9d798811…`. App source changed in two releases with no accompanying
    manifest commit.
  - **The version-bearing fields contradicted each other.** 0.17.3 shipped with
    `RemoteRef` still reading `v0.17.2`; 0.18.0 shipped with hand-added
    `GithubSHA1`/`RemoteSha` pointing at the *0.17.3* release commit.
  - **Nothing checked the file was even parseable**, though it is patched by
    text substitution.
- `RemoteRef` and `GithubRef` are now version sites in
  `.github/scripts/bump_version.R`, so the writer and the checker cannot
  disagree about them. `GithubSHA1`, `RemoteSha`, `Packaged`, and `Built` were
  **removed** from the `DTAtools` entry rather than checked: a bump commit
  cannot know the SHA of the release commit that will contain it, so there is no
  value they could ever be verified against, and each hand-maintained attempt
  recorded the previous release's commit.

### Added

All of the following belong to the manifest verification work above.

- `.github/scripts/check_manifest.R`, run by the `r-style` workflow: asserts the
  manifest's file list matches the app directory exactly, that every checksum is
  live, that the removed fields stay removed, and that every package the app
  loads has a `packages` entry. It deliberately does not police the `packages`
  block's contents, which is a frozen snapshot of one developer's `renv` library
  and is not reproducible on another machine.
- `Rscript .github/scripts/bump_version.R --sync-manifest`, which rebuilds the
  manifest's `files` block from the app directory — handling added and removed
  files, which a line patcher cannot see. Entry order is sorted with
  `method = "radix"` so it does not depend on the collation locale; plain
  `sort()` orders the block differently under `de_DE` than under CI's `C`
  collation, which would have made the file flip on every hop between machines.
- `.github/workflows/manifest-sync.yml`, which runs that repair on pull requests
  and pushes the result to the PR branch, so checksums are never copied by hand.
  Only the mechanical half is auto-committed; a version mismatch, a missing
  package entry, or a re-added unverifiable field still fails `r-style` and must
  be fixed deliberately.
- The `check-json` pre-commit hook, covering the parse check that nothing
  performed before. It is pure Python, so the `pre-commit` workflow still
  installs no R.

### Added

- **Opt-in benchmark mode for `check()` and `validate_file_stream()`.** Passing
  `benchmark = TRUE` (or setting `options(DTAtools.benchmark = TRUE)`) attaches a
  one-row metrics `data.frame` — elapsed time, CPU time, R heap peak, process
  RSS, Arrow's memory-pool peak, and rows/sec — as a `"benchmark"` attribute on
  the result, retrievable with the new exported `validation_benchmark()`. Off by
  default, so the normal call path is unaffected. R's heap peak is read from
  `gc()`'s `max used` counters rather than a before/after delta, which would
  miss transient allocations entirely.
- The instrument is built not to distort or break what it measures. `gc()` runs
  outside the timed region at both ends, so the bracketing collections are never
  charged to the call. A nesting guard makes the outermost call the one that
  measures, so an inner `gc(reset = TRUE)` cannot silently corrupt an outer
  figure, and the guard is released via `on.exit()` in the caller's own frame,
  so a call that aborts part-way does not leave benchmarking dead for the rest
  of the session. Nothing about the verdict changes when the flag is on.
- Figures that cannot be measured say so instead of guessing. Arrow's memory
  pool has no reset in the installed `arrow` version, so its peak is reported as
  the per-process high-water mark it is, alongside an `arrow_call_exact` flag
  saying whether the figure attributed to this call is exact or merely a lower
  bound; an unreadable pool reports `NA`, never `0`. Process RSS needs the new
  `Suggests`-only `ps` package and reports `NA` without it. `check()` reports
  `rows` as `NA` because there is no cheap, trustworthy row total across every
  dataset at that level. Measuring the R heap peak requires resetting `gc()`'s
  peak counters, a session-wide side effect documented on
  `validation_benchmark()`.

### Fixed

#### Shiny app manifest: R Connect archiveUrl crash

- **R Connect failed to deploy the Shiny app with `Error in if (!grepl("^http",
  archiveUrl)) { : argument is of length zero`.** Posit Connect needs a
  resolvable commit SHA (`RemoteSha`/`GithubSHA1`) to build the archive
  download URL for `manifest.json`'s `Source: "github"` DTAtools entry; without
  one it computes a `NULL` `archiveUrl` and crashes on the `grepl()` guard.
  `v0.18.1` shipped with neither field present, because the manifest-validation
  work added in `0.18.1` itself (`#47`) had them forbidden outright rather than
  verified -- a reaction to those fields going *stale* every previous release
  (`v0.17.3` shipped with a `RemoteRef` still naming the prior tag; `v0.18.0`
  shipped hand-added SHAs pointing at the `v0.17.3` commit), but removing them
  broke every deploy instead of just a stale one.
- `manifest.json`'s DTAtools entry now carries `RemoteSha`/`GithubSHA1` again,
  pinned to the `v0.18.1` release commit.
- `.github/scripts/bump_version.R` gained `--set-release-sha <sha>`, the one
  place that writes those two fields, and its version-bump `write()` now
  CLEARS them whenever `RemoteRef`/`GithubRef` move to a new tag -- an existing
  SHA belongs to the *old* tag and is stale the instant the ref changes, so a
  release-automation failure now degrades to a loud, visible deploy crash
  rather than a silent stale deploy.
- `.github/scripts/check_manifest.R` no longer forbids `RemoteSha`/`GithubSHA1`
  outright. When present, it resolves the field's ref with `git rev-parse` and
  fails if the recorded SHA doesn't match -- a correctness check the old
  "must stay absent" rule could never provide, and would have caught the
  `v0.18.0` incident directly.
- New workflow `.github/workflows/manifest-release-sha.yml`, triggered on
  `release: published`, resolves the tag's commit and pins
  `RemoteSha`/`GithubSHA1` automatically -- replacing the hand-written
  follow-up PR every previous release needed (`#41`, `#43`, `#45`) and which
  was, predictably, forgotten for `v0.18.1`.
- `.github/workflows/r-style.yaml`'s checkout now fetches full history
  (`fetch-depth: 0`) so `check_manifest.R`'s `git rev-parse` calls can actually
  see the release tags.

## [0.18.0] - 2026-08-15

### Fixed

- **`validate_file_stream()` leaked memory permanently, proportional to the
  number of distinct uniqueness keys and group labels.** Both cross-batch
  accumulators used an R environment as a hash set. `assign(key, ...)` and
  `env[[key]]` intern every key in R's global **symbol table**, which has no
  garbage collector, so the memory was never reclaimed — not when the
  accumulator was dropped, not after `gc()`, not for the life of the session.
  Measured at 2,000,000 distinct keys: RSS rose 606 MB and **556 MB of that
  remained after the accumulator was removed and `gc(full = TRUE)` ran twice**,
  i.e. ~278 bytes leaked per distinct key. On a file with a per-row natural key
  this is O(rows) with a large constant, and it is the dominant term in reports
  of a 60 GB input consuming several hundred GB of RAM. Both accumulators now
  use `fastmap::fastmap()`, a C++ hash map that does not touch the symbol
  table; the same 2,000,000 keys now return 402 MB of 486 MB to the process on
  `gc()`. Validation results are unchanged.
- The per-batch duplicate count in the uniqueness accumulator was an R `for`
  loop over every row (~10 µs/row, hours on a large file). It is now vectorised
  over the whole batch and pinned by an oracle test against `duplicated()`
  across batch boundaries.
- `dta_group_stream_update()` accumulated group keys with
  `state$keys <- c(state$keys, key)` inside a per-group loop, which is
  quadratic in the number of groups. The keys are now read back from the map at
  finalise, so the append is gone entirely.
- The Arrow record batch and the pre-coercion data frame stayed live for the
  whole of each batch iteration alongside the coerced frame and the numeric
  cache, multiplying whatever `batch_rows` the caller chose. Both are now
  dropped as soon as they are consumed.
- A rule's violation counter was an R integer, so a rule violated by more than
  `.Machine$integer.max` (~2.1 billion) rows silently counted `NA` rather than
  overflowing loudly — inside the range this path is explicitly built for. It
  is now a double, which counts whole numbers exactly to 2^53. Pre-existing,
  but on the same line as the vectorised rewrite above.

### Changed

- **`max_errors` now defaults to `10000` rather than `NULL`** everywhere a
  retained-error sink is created — `validate_file_stream()`,
  `dta_validate_any_table()` and the internal streaming driver — configurable
  with `options(DTAtools.max_errors = )`. The three per-cell error sinks retain one
  row per bad cell, so the previous unbounded default exhausted memory on a
  large dirty file exactly as holding the data would — the very case the
  streaming path exists to serve. Counting is unaffected: the totals and the
  pass/fail verdict stay exact, and a truncated frame is still flagged.
  Pass `max_errors = NULL` for the previous behaviour. `check()` on a `DTA` and
  on a `DTADataSetTabular` defaults the same way; both previously passed `NULL`
  through explicitly, so the bounded default would never have reached the main
  user-facing path.
- `validate_file_stream()` gains a `use_threads` argument, forwarded to Arrow's
  `Scanner`. Arrow buffers batches ahead of R in its own C++ pool, outside the
  R heap and invisible to `gc()`; single-threaded scanning is the lever when
  resident memory rather than throughput is the binding constraint.
- With `verbose = TRUE`, `validate_file_stream()` now reports Arrow's C++ pool
  high-water mark, which no existing memory measurement in this package could
  see.

### Added

- Two resource budgets, `options(DTAtools.max_unique_keys = )` (default
  50,000,000) and `options(DTAtools.max_groups = )` (default 5,000,000). A scan
  that exceeds one aborts with the classed condition
  `dta_stream_budget_exceeded`, naming the rule and the option to raise. This
  is deliberately an abort and not a rule failure: a resource limit is not a
  data verdict, and reporting a uniqueness constraint as "not applicable"
  would present a clean-looking result for a constraint never actually checked.
- `benchmarks/bench_streaming.R` now measures process RSS, and RSS again after
  two full `gc()`s, alongside the R-heap figure it reported before — a leak is
  visible only in the gap between them. Its fixture gained a dirty-row
  fraction, a unique per-row `SUBJID`, and a `SITE` grouping column, with
  matching uniqueness and group-condition rules. The previous fixture was
  clean and had neither rule, so it exercised none of the three defects above,
  and the R-heap-only measurement could not have seen them regardless.

## [0.17.3] - 2026-08-15

### Added

- `.github/scripts/bump_version.R`, which rewrites every file that records the
  package version — `DESCRIPTION`, `inst/shiny/dta_app/VERSION`, the DTAtools
  entry and the `VERSION` checksum in the app's `manifest.json`, and the badge
  and footer in `docs/index.html` — plus the `CHANGELOG` heading. Run it as
  `Rscript .github/scripts/bump_version.R <version>`, or from the Actions tab
  via the new **Bump version** workflow, which opens a PR against `dev`.
  `--check` reports drift without writing and is what CI runs.

### Changed

- The GitHub Pages tutorial (`docs/index.html`) now uses the Boehringer
  Ingelheim brand palette that the Shiny app and the Word/PDF export already
  share, replacing the stock Bootstrap blue, and shows the real DTAtools logo
  instead of an emoji placeholder. The dark theme uses lifted tints of the
  brand greens; every foreground/background pair passes WCAG AA. (#37)
- `.github/scripts/check_shiny_version_file.R` is replaced by
  `check_version_sync.R`, which checks all six version sites rather than only
  `inst/shiny/dta_app/VERSION`. The two sites it did not cover had both
  silently drifted: `manifest.json` still said `0.17.2` with a stale `VERSION`
  checksum, and `docs/index.html` still said `0.17.1`. All are now resynced.

### Removed

- The "Upgrading from 0.12.x" sections in `README.md` and
  `vignettes/DTAtools.Rmd`, and the inline references to that migration. The
  `force = TRUE` behaviour they described is still documented, on its own
  terms rather than as an upgrade step. The 0.13.0 CHANGELOG entry remains as
  the historical record. (#35)

### Fixed

- `%||%` is now imported from `rlang`. It is used throughout the package but
  only entered base R in 4.4.0, while `DESCRIPTION` declares `R (>= 4.1.0)`,
  so on R 4.1–4.3 operations such as reading a DTA from YAML failed with
  `could not find function "%||%"`.

### Added

- `tests/testthat/test-namespaceImports.R`, asserting `%||%` is bound in the
  package's own imports environment rather than inherited from base R.

## [0.17.2] - 2026-08-15

### Added

- Oracle tests for `dta_count_duplicates()` pinning agreement with
  `sum(duplicated())` for factor, logical, `Date`, and `POSIXct` key columns,
  and a mixed character+integer multi-column key.
- A regression test that `rule_check_range()` recomputes rather than reuses a
  numeric cache whose cached column length no longer matches the frame being
  checked (e.g. a cache built for a full table passed alongside a filtered
  subset of it).
- A test running `rule_check_unique()` with the opt-in Arrow duplicate-count
  path both on and off, asserting identical `valid`/`message` in both cases.
- A test that a `DTARuleGroupCondition` constraint referencing an unknown
  condition name (only reachable by bypassing the constructor) is surfaced as
  a FAILED rule via the narrowly classed `dta_rule_not_applicable` condition,
  both through `rule_check_group_condition()`/`apply_rules()` and through the
  streaming path (`dta_group_stream_finalise()`/`dta_rule_stream_finalise()`).

- **Opt-in Arrow compute path for rule checking**, off by default
  (`options(DTAtools.use_arrow_compute = TRUE)`). The R implementation
  remains the reference behaviour for every rule check; Arrow is only ever
  consulted when a user explicitly opts in, and any Arrow failure falls back
  to the R path rather than aborting validation. The first (and so far only)
  place this is wired up is `check_unique`'s duplicate count, and only for
  tables at or above `getOption("DTAtools.arrow_min_rows", 100000L)` rows
  with no key column stored as a double. Validation **results are unchanged**
  by this option -- it is a performance path, not a behaviour change.
- `set_dta_compute_threads()`: reports or sets the thread count used by
  Arrow's own multi-threaded compute kernels (`arrow::cpu_count()` /
  `arrow::set_cpu_count()`). `DTAtools` does not spawn its own R-level worker
  processes, so this is the only parallelism knob the package exposes.
- Rule-heavy benchmark script `benchmarks/bench_rules.R` (20,000 rows / 4,000
  groups) used to measure the rule-checking changes below.
- `benchmarks/bench_rules.R` gained a `--violation-rate` argument (default
  `0.01`), and its grouped-rule fixture now constructs group-consistent
  values for the columns the grouped rules read, then deliberately corrupts
  only that fraction of groups -- matching how rarely real DTA/DTS transfer
  data actually violates cross-row rules, instead of the previous uniform
  per-row sampling that made 12-22% of groups violate. The console summary
  now prints the actual measured violating-group fraction per grouped rule.

### Changed

- **The Shiny app no longer asks whether to stream a file; it just does the
  right thing.** The "Load large files without reading them into memory"
  checkbox added in 0.17.1 is gone, and the app now calls `load_file()` with
  its own default of `stream = "auto"` -- reading a file into memory below
  `getOption("DTAtools.stream_threshold")` and scanning a larger one in
  batches. The checkbox put a storage-strategy question in front of someone
  who came to validate a file, and the answer is one the size of the file
  already determines. Nothing is lost: `"auto"` still streams the files that
  need it.

- `set_dta_compute_threads()`'s roxygen documentation now describes both
  `options(DTAtools.use_arrow_compute)` and
  `options(DTAtools.arrow_min_rows)` under `@details` -- these were
  previously only documented in this changelog and had no `?`-reachable
  description.
- **Performance: grouped-condition rules (`check_group_condition`) now
  evaluate each condition once per table/batch and reduce per group**,
  instead of copying/filtering the full data frame once for every group.
  Measured on `benchmarks/bench_rules.R` (20,000 rows / 4,000 groups): 9.1x
  faster on the grouped-condition rule alone, and 6.2x faster across the
  full rule suite. Numeric conversions used during rule evaluation are now
  cached once per table/batch and shared with the import-time numeric
  conversion path, instead of being repeated per rule/per group. Uniqueness
  checking (`check_unique`) now keys rows with a hashed key instead of
  `data.frame`-level `duplicated()`. **Validation results are unchanged** --
  these are performance-only changes, verified by the existing rule-checking
  test suite.
- **Performance: grouped-condition rules now do per-group work (building
  group labels, row evidence, and messages) only for groups that actually
  violate a constraint**, instead of for every group in the table/batch.
  Each constraint's truth outcome (`mutually_exclusive`, `requires`) is now
  evaluated as a vector across all groups at once, and only the resulting
  violating group/constraint pairs are turned into messages, in the same
  sorted-group / declared-constraint order as before. Measured on
  `benchmarks/bench_rules.R` (50,000 rows / 20,000 groups): `check_group_condition`
  drops from 31.6s to 5.2s (~6x) on a fixture where ~12-22% of groups violate;
  real data, where violations are rare, benefits more. **Validation results
  are unchanged** -- this is a performance-only change, verified by the
  existing rule-checking test suite plus a new regression test pinning that
  non-violating groups contribute nothing to the reported message.

### Fixed

- `dta_count_duplicates()`'s fast hashed-key path (`dta_unique_key()`, which
  compares `as.character()` renderings) is now restricted to key column types
  provably safe to render as character -- `character`, `factor`, `integer`,
  `logical` -- instead of merely excluding `double`. Any other type (`Date`,
  `POSIXt`, `complex`, `list`, or an unrecognised type) now falls back to
  `duplicated(df[, cols, drop = FALSE])`, matching what was already done for
  `double` columns, since those types can collide on the same rendered string
  the same way doubles can.
- `dta_numeric_cache_get()` now checks that a cached numeric conversion's
  length matches the frame being checked before reusing it, falling back to a
  fresh `dta_as_numeric_strict()` conversion otherwise. Previously a cache
  built for one frame silently recycled against a shorter frame if ever
  reused across a subset -- not reachable via any current caller, but latent.
- `rule_check_group_condition()` no longer allocates the per-group row index
  (`split(seq_len(nrow(df)), gid)`) unconditionally for every grouped rule; it
  is now built lazily and only for the (usually rare) groups that violate a
  `requires` constraint with `then_scope = "all"`, which is the only place it
  is read.
- A `DTARuleGroupCondition` constraint referencing a condition name that does
  not exist (only reachable by bypassing the constructor, which already
  rejects this) previously degraded to silently reporting **no violation**
  in the vectorised constraint evaluation, in both
  `rule_check_group_condition()` and the streaming path
  (`dta_group_stream_finalise()`). Both now abort with the narrowly classed
  `dta_rule_not_applicable` condition, which `apply_rules()` and
  `dta_rule_stream_finalise()` already convert into a FAILED rule rather than
  an aborted run -- silent no-violation is the worst failure mode for a
  validation package, so this is now a loud, attributed failure instead.
- The streaming path's `dta_rule_stream_finalise()` did not catch
  `dta_rule_not_applicable` raised while finalising a grouped rule, unlike
  every other rule kind; a rule failure there would have aborted the whole
  streaming scan instead of being reported as a failed rule.

## [0.17.1] - 2026-08-14

### Added

- **`load_file()` can now keep a file lazy instead of reading it into memory.**
  A new `stream` argument decides how the table is held: `"never"` reads the
  whole file as an Arrow `Table` (the previous, and still the usual, behaviour),
  `"always"` keeps it as an Arrow `Dataset` that `check()` scans in batches, and
  `"auto"` (the default) picks `"always"` only for files above
  `getOption("DTAtools.stream_threshold")`, 512 MB by default. `TRUE`/`FALSE`
  work as aliases for `"always"`/`"never"`, and the session-wide default can be
  set with `options(DTAtools.stream = ...)`.

  This makes a file larger than memory validatable through the ordinary object
  model. Previously the streaming validator was reachable only via
  `validate_file_stream()`, which bypasses the `DTA` object entirely.

  Both paths produce the same verdict and the same error counts. They differ in
  *when* import errors are found: the in-memory path reports them during
  `load_file()`, the streaming path during `check()`. After a streaming load,
  the dataset's `@import_issues` is therefore empty until `check()` has run.

- **`open_file()`**, the lazy counterpart of `read_file()`, opening a file as an
  Arrow `Dataset` using the same name checks and the same spec-driven column
  typing. Implemented for `DTAFileCSV`, `DTAFileTSV` and `DTAFileDelim`; a
  handler without a lazy opener aborts with a message pointing at
  `stream = "never"`.

- **`check()` gained `batch_rows` and `max_errors`**, tuning the batch size and
  the cap on retained per-cell error detail when scanning a streamed table.
  These reach the scanner for the first time -- previously the streaming
  validator's own defaults were unreachable from `check()`. Counts and the
  verdict are unaffected by `max_errors`; only how much failure detail is kept
  is. `batch_rows` defaults to
  `getOption("DTAtools.stream_batch_rows", 131072L)`.

- **Shiny app: a "Load large files without reading them into memory" toggle** on
  the Datasets page, applying to subsequent uploads in that dataset.

- **Standalone HTML validation report.** `write_validation_report()` renders a
  self-contained `.html` file (no external assets) summarizing validation
  results for a `DTA` object: a pass/fail overview per dataset/target, and a
  sortable, filterable table of every validation message with click-to-inspect
  detail, matching the look of the Shiny app's validation-messages tab.
  Repeated identical messages (e.g. the same `required property 'HEIGHT'`
  violation on many rows) are capped at `max_repeats` (default `5`) in the
  default view, with a "show all" toggle in the file itself so no data is
  lost. The Shiny app's validation-messages dock gained a "Report" download
  button alongside the existing CSV/TSV/XLSX exports.

### Changed

- **The Shiny export dialog now defaults to "Word Document" with "Embed YAML
  specification at end of document" ticked**, the combination that produces the
  hand-over document most users want without any extra clicks.

- **The built-in DOCX export was redesigned to a single, congruent house
  style.** The document previously mixed three font families (the template's
  Cambria body style, Calibri headings, and flextable's Arial default) and
  several unrelated blues. All package-emitted text and every table now uses
  one family and the Boehringer Ingelheim brand palette — the same green family
  the Shiny app is themed with — with a single brand-green table header,
  zebra-striped body rows and hairline rules instead of per-table ad-hoc
  colours, sizes and padding. The bundled reference template
  (`inst/extdata/templates/dta_numbered_template.docx`) was re-themed to match,
  so Word's own heading styles render in the brand green rather than black.

- **The supplier is now introduced before the receiver** in both the Word and
  the Markdown export, following the direction the data actually flows.

- **Exported document file names now carry the document version and the export
  time**, between the title and the timestamp
  (`Clinical_Data_Specification-v0.2-2026-08-14_14-07.docx`). The version
  segment is omitted when the DTA has no version set. The Shiny export modal's
  filename preview and the two export branches share one helper, so the preview
  cannot disagree with the file that is downloaded.

- **Signatures now open the DOCX export.** "Approval & Signatures" is the first
  chapter after the top-level heading in `write_dta()`, and comes directly
  after the title in `write_dataset_metadata()`, rather than being buried at
  the end of the "Process Information" chapter. Consequently "Process
  Information" is rendered only when there is genuine process content
  (transmission details, error handling, or authorized-for-corrections
  entries).

- **The Shiny app's "Export PDF" button is now called "Export DTA".** The button
  opens an "Export Document" modal whose formats are Markdown and Word, with
  PDF only an option within the Markdown branch, so the old label named the one
  thing the button does not do directly.

- **Built-in DOCX export puts the dataset column and validation rules tables on
  landscape pages.** The "Column Specifications" table is 8.4 in wide and did
  not fit the ~6.3 in text column of an A4 portrait page, so each dataset's
  table block — the column table together with the validation rules table that
  follows it — is now emitted in its own landscape section. The rest of the
  document (title page, metadata, dataset headings, embedded YAML, signatures
  and footer) stays portrait. This applies to both `write_dta()` and
  `write_dataset_metadata()`. The landscape pages reuse the page size and
  margins of the document itself rather than being forced to A4, and the
  section break is `nextPage`, so no blank filler pages are inserted.

### Removed

- **Filler signature lines and the signatory footnote in the DOCX export.** The
  per-contact "Signature: ____ Date: ____" underlines in the receiver/supplier
  sections, the generic "Approved by: / Signature: ____" fallback shown when no
  signatory was defined, and the "Note: signatories listed above are contacts
  marked as authorized signers" explanation have all been dropped. The single
  approval table is the one place to sign; when no contact is marked
  `signature = TRUE` the chapter is omitted entirely rather than padded with an
  anonymous underline.

### Fixed

- **`n_columnspec_errors` is now always an integer.** In-memory validation
  reported it as a double when the count was zero and an integer otherwise,
  because one branch used a bare `0` where the other used `nrow()`. Every other
  count in the package is an integer, and the streaming path already reported
  one, so `identical()` comparisons between the two paths' results failed on
  storage type alone.

- **Column names are now normalized identically on the eager and lazy read
  paths.** A header with surrounding quotes or whitespace (`" AGE "`) was
  trimmed when the file was read into memory but left as-is when opened as a
  lazy dataset, so the same file could match the column specification on one
  path and fail on the other. The lazy opener supplies cleaned names when the
  dataset is opened, since an Arrow `Dataset` has no `names<-`.

- **Documentation site: the "Large Files" navigation link went to the wrong
  section.** Two sections shared `id="section-4-7"`, so the link resolved to the
  first of them (`group_condition Rule`) and the streaming section could not be
  reached from the sidebar at all.

- **The Shiny export dialog announced itself twice.** The modal's own title bar
  and a heading at the top of its body both read "Export Document", one directly
  above the other. The heading is gone; the dialog title stands alone, as it
  does in every other modal in the app.

- **`group_condition` rules are now described in full in the exported
  documents.** They fell through to the default rule formatter, which printed
  either the author's one-line description or
  `"Rule type 'group_condition' ... no description available"` — the grouping
  columns, the named conditions and the constraints between them never reached
  the document at all. The rules table now spells out which columns rows are
  grouped by, what each named condition means in terms of its columns, and what
  each constraint requires, including the difference between the `any` and
  `all` scopes ("for at least one row in the group" vs "for every row in the
  group"). An author-written description is kept as the leading summary rather
  than replaced.

## [0.17.0] - 2026-08-14

### Changed

- **Group condition rule violation messages are now human-readable.**
  The technical internal format (`"Constraint 'X' failed: ... scope=any; rows=..."`)
  has been replaced with plain-English descriptions:
  - `mutually_exclusive`: `In group [A=1, B=2]: "cond1" and "cond2" must not both occur, but both were found (rows matching "cond1": 1; rows matching "cond2": 3).`
  - `requires`: `In group [A=1]: when "cond1" occurs (rows: 1), "cond2" must also hold, but it does not (no row in the group satisfies "cond2").`
  The group key is now embedded directly in each violation message. Users see what the rule checks, which group failed, and which rows are involved — without needing to know about scopes or constraint IDs.

- **Shiny app inspect view for group condition rules shows all values involved.**
  The inspect modal now displays: (1) a violation breakdown table listing each
  failing group, the constraint, the message, and all involved row numbers; and
  (2) a second table with the actual data values for all offending rows (all
  relevant columns: group-by columns plus all columns referenced in conditions).
  Previously the modal showed at most 10 rows and only `SUBJECT_ID`/`VISIT`.

- **The validation axis formerly called "schema" is now called "columnspec".**
  The name was inherited from the JSON Schema validator that used to evaluate
  it. That validator is gone — the axis is evaluated directly against the
  `DTAColumnSpec` objects a specification declares — so the name now says what
  the axis actually checks. A violation is a *column spec* violation, and the
  other axis is *rules*.

  There is no compatibility shim; the old names are simply gone:

  | was | is |
  | --- | --- |
  | `n_schema_errors` | `n_columnspec_errors` |
  | `schema_valid` | `columnspec_valid` |
  | `schema_errors` | `columnspec_errors` |
  | `schema_version` | `result_version` |
  | `source == "schema"` | `source == "columnspec"` |
  | the `schema` column of an error frame | the `columnspec` column |
  | `apply_schema_rules()` | `apply_rules()` |
  | `get_arrow_schema_type()` | `get_arrow_type()` |

  `as_json_schema()`, `as_json_schema_type()` and `as_json_schema_length()`
  keep their names: they serialise to JSON Schema the standard, and still do.

### Added

- **Gzipped input files are supported and tested.** Arrow already decompressed
  `.gz` transparently on read; what was missing is that a specification
  declaring `data.csv` did not recognise `data.csv.gz` as the file it asked
  for. Compression is a transport detail, not part of the data's identity, so
  `matches_filename()` now accepts the compressed form — for literal filenames
  and for anchored patterns alike. Validation results are identical either way,
  including row numbers under batched streaming. `inst/extdata` ships
  `clinical_data2.csv.gz` as a worked example.

### Fixed

- **A conditional rule no longer waves through a row whose IF clause could not
  be evaluated.** `AGE = "ninety-five"` under `condition: {AGE: {greater: 18}}`
  made the IF mask `NA`, which `sum(na.rm = TRUE)` then discarded — so a row
  whose THEN clause definitively failed was reported as passing. An
  unconvertible value now keeps the row in scope; a *missing* one still means
  the rule does not apply. The materialising path, the streaming path and
  `inspect()`'s row lookup now share one definition of a violation.

- **`inspect()` reports the rows a `group_condition` rule failed on.** The row
  lookup had no branch for that class and returned nothing, so a rule that
  unambiguously failed showed `failing_row_count = 0`.

- **Streamed `n_import_errors` no longer double-counts.** A cell flagged both by
  import typing and by a rule reading the column numerically is one error, not
  two; the streaming path summed the raw per-axis totals and could report more
  import errors than `import_errors` had rows, disagreeing with the
  materialising path on the same input.

- **`fail_fast` now stops on a grouped constraint.** Its decision read
  `state$count`, which a grouped rule never increments, so a file whose first
  rows already broke a `mutually_exclusive` constraint was still scanned to the
  end. Unsupported and not-applicable rules trip it too. Constraints a later
  batch could still rescue — `requires`, and any `all`-scoped side — are
  deliberately left to the end of the scan.

- **A truncated grouped-violation row list says so.** The streaming path caps
  retained row numbers at ten to stay memory-bounded while the materialising
  path keeps them all; both now carry `rows_truncated`, so ten rows can no
  longer be mistaken for all of them.

- **The Shiny app's document export no longer collides between sessions.** The
  export wrote to a path built from the document title and the date, so two
  untitled exports on the same day shared one file — and because the browser
  fetches it on a later request, whichever session wrote last was the one both
  downloads received. Each export now writes to its own `tempfile()`; the name
  the browser saves it under is unchanged.

- **A multi-line description no longer corrupts a Markdown report.** Pipe tables
  are line-based, so a newline inside a cell split the row and the renderer read
  the tail as a fabricated extra row, dropping the text after the last pipe.
  Newlines are now folded to `<br>`.

- **A duplicated column `id` in a specification is rejected.** It was accepted
  silently, after which `colspec()` saw only the first definition while the
  column spec axis evaluated the table column against both.

- `DTAColumnSpecCollection`'s validator no longer computes an error message and
  discards it, which made a bad `@columns` assignment fail with an unrelated
  R-level error instead of the message the code appears to produce.

- **Permitted values a YAML parser turned into numbers now warn.** `values:
  [1.10, 2.00]` written unquoted arrives as `1.1` and `2`; a text column
  compares them as text, so data written `1.10` failed the check for a reason
  nothing in the output explained. The original spelling is gone by the time
  the parser hands the list over and cannot be recovered, so importing such a
  specification now says which column is affected and to quote the values.

- **Template-based Word export now preserves multiline placeholder formatting.**
  User-supplied template variables can now carry line breaks and tabs into the
  generated `.docx` as real Word line/tab elements instead of collapsed
  one-line text. Markdown-like placeholder content is now de-marked on insert
  (for example `##` headings, `**bold**`, and `-` list markers), so dataset
  blocks no longer render with raw markdown syntax in Word templates. Dense
  one-line column/rule bullets are expanded into structured multi-line fields
  (`Description`, `Type`, `Nullable`, `Length`, `Values`) for easier reading in
  custom templates, rendered as nested list items instead of literal markdown
  markers. Nested lists now use depth-specific symbols and stronger indentation
  (top-level `•`, sub-level `◦`, sub-sub-level `▪`) for visual clarity. Rules
  now render as list items without a `Description` label, and
  `group_condition` rules are expanded with an explicit premise-oriented
  breakdown (`Grouped by`, `Conditions`, `Constraints`, `Premise`, `Context`).
  When the referenced `group_condition` rule object is present in the DTA, the
  custom-template output now also includes explicit condition and constraint
  definitions (condition expressions and requires/mutually-exclusive links with
  scopes), so readers can see how the grouped rule works. Count-only lines for
  conditions/constraints are no longer shown. Template metadata placeholders now
  include richer contact/signatory/process details (full contact fields and
  signature lines) instead of names-only contact strings.
  YAML
  placeholders intentionally keep raw YAML content unchanged (including `-`
  list markers), and pure YAML placeholder runs (for example a paragraph
  containing only `{YAML_BLOCK}`) are rendered in a small monospace run style
  (Consolas, 6pt), matching the built-in embedded YAML section appearance.

## [0.16.1] - 2026-08-14

### Security

- **The Shiny app's "Restore previous session" no longer exposes one user's
  work to another.** The autosaved workspace was written to a single fixed path
  in `tempdir()`. `tempdir()` is per R *process*, not per Shiny session, so
  every browser session served by the same worker — the normal arrangement
  under Shiny Server, Posit Connect, or a shared `runApp()` — read and wrote
  the same file. One user's spec, metadata, upload paths and collected table
  contents were offered to the next visitor behind the restore button, and each
  session silently clobbered the other's saved state.

  The slot is now keyed to a 128-bit random id the browser keeps in
  `localStorage`, and the payload carries that id and is rejected on restore if
  it does not match. The id is re-validated server-side as 32 lowercase hex
  characters before it is used to build a path, so a hostile value on the
  websocket cannot steer the write. Recovery after a reload or a crash still
  works, because the id is stable for a browser profile — unlike `session$token`,
  which is minted afresh on every page load and would have made the feature
  unreachable.

- **The Shiny app's custom Word template picker no longer resolves a name
  outside the bundled templates directory.** `get_template_path()` pasted
  `input$export_template_select` straight into a path. A Shiny client is not
  bound by the choices offered in a `selectInput` and can put any string on the
  websocket, so `"../.."` or an absolute path escaped
  `inst/extdata/templates`; the file was then rendered by
  `export_with_template()` and returned to the client as a download. The name
  must now match one of the bundled templates exactly.

## [0.16.0] - 2026-08-14

### Added

- **`validate_file_stream()` validates a delimited file without loading it.**
  The file is opened as a lazy Arrow dataset and scanned in batches, so peak
  memory is governed by the batch size rather than by the size of the file.
  This is what makes a file larger than memory checkable at all: the existing
  path has to hold the whole table as an R data frame before it can validate a
  single row.

  It returns the same validation details the in-memory path returns, so
  `results()`, `messages()` and `inspect()` accept the result unchanged.

  `max_errors` caps how much per-cell error detail is retained. Counting is
  unaffected, so totals and the pass/fail verdict stay exact even when the
  retained detail is truncated — a report says "20 problems, here are 5", never
  "5 problems".

  Nothing in the validation path now scales with the number of rows. Memory is
  bounded by the batch size for the column-spec checks, by the number of
  distinct keys for uniqueness rules, by the number of distinct groups for
  grouped rules, and by `max_errors` for retained error detail.

  **This buys feasibility, not speed.** Measured across a 16-fold increase in
  input, the working set held by the scan stayed flat at ~19 MB while the
  in-memory path's grew from 51 MB to 272 MB — but scanning ran about twice as
  slow, since every batch pays its own dispatch and typing overhead. Use it
  when holding the file is the problem; for a file that fits in memory
  comfortably, `validate_table()` remains the faster choice.

- A `DTADataSetTabular`'s `tables` may now hold a lazy Arrow `Dataset`,
  `arrow_dplyr_query` or `RecordBatchReader` as well as a materialised `Table`.

- **`validate_file_stream(fail_fast = TRUE)` stops at the first problem.**
  Answers "is this file valid?" without paying for a full pass, which on a
  large file that fails early is the difference between seconds and hours.

  The resulting report is explicitly incomplete rather than quietly so. It
  carries a `partial_scan` attribute, lists only rules that actually failed,
  and reports `NA` — not `TRUE` — for any axis that could not be settled. A
  rule that has not failed yet has not passed: a duplicate further into the
  file was simply never read. The overall `ok` verdict is unaffected, since it
  requires all three axes to be `TRUE`.

- **A structural gate, via `validate_file_stream(on_missing_column = "stop")`.**
  A column the specs require but the file lacks is decidable from the header
  alone. Scanning reports that absence once per *row* — faithful to what the
  generated schema meant, but useless at scale, since a 400-million-row file
  restates the same fact 400 million times. `"stop"` reports it once, having
  read nothing.

  The default is `"scan"`, so existing behaviour is unchanged unless you ask
  for the gate.

  A result produced this way carries a `structural_only` attribute. Its
  `rules_valid` and `import_valid` read `TRUE` because those axes were never
  evaluated, not because they passed — the attribute exists so that cannot be
  misread.

- **Columns present in the file but absent from the specs are now reported.**
  Previously invisible: the per-row checks have no way to notice a column no
  spec describes.

- **`check()` validates a lazy table by scanning it.** A dataset held in
  `tables` is no longer converted to a data frame first, so the streaming path
  is reachable from the ordinary workflow rather than only through
  `validate_file_stream()`.

  Cached validation results are keyed differently for lazy tables. A
  materialised table is still identified by hashing its contents; a dataset is
  identified by the files behind it — names, sizes, modification times — plus
  its column names, because hashing the contents would mean serialising the
  whole table to decide whether to skip validating it. The trade: file metadata
  can in principle miss an edit that preserves both size and timestamp. Where
  no identity can be established the table is treated as changed, so the
  failure direction is revalidating unnecessarily rather than skipping a table
  that needed checking.

### Changed

- Column spec validation no longer serialises the table to JSON and runs a JSON
  Schema validator over it. Each column's values are now checked directly
  against the constraints its spec declares. Validation output is unchanged:
  the same keywords (`type`, `maxLength`, `enum`, `const`, `pattern`,
  `required`), the same messages, the same row and column attribution, and the
  same summarised error frame. A golden-oracle test suite recorded against the
  previous implementation reports no differences.

  On a 1,000,000-row table the column spec axis went from being unmeasurably slow at
  that size to 8.7 seconds, and throughput rose from 4.5 MB/s to 17.6 MB/s.
  The axis is still the dominant cost of validation.

### Removed

- **`jsonvalidate` and `tidyr` are no longer dependencies.** `jsonvalidate`
  brought **V8** with it, a heavy system dependency that slowed installation
  and CI everywhere, not just validation. `tidyr` was used only to parse the
  validator's error paths back into row and column numbers, which is no longer
  necessary.

  `as_json_schema()` remains exported and unchanged. Serialising a spec
  collection to JSON Schema for other tools is useful in its own right; it is
  simply no longer how this package validates. It also no longer compiles a
  validator on every call and throws it away.

## [0.15.1] - 2026-08-13

### Fixed

- The `DTARuleGroupCondition()` documentation example could not be parsed, so
  `R CMD check` failed on it. The `requires` constraint was written as
  `list(type = "requires", if = "c1_failed", ...)`, but `if` is a reserved word
  and cannot be an unquoted argument name; it is now `` `if` = ``. The example
  runs. The test suite could not have caught this — examples are executed by
  `R CMD check`, not by `devtools::test()`.

- **Shiny app shows correct version on Posit Connect.** The footer's version
  lookup previously preferred the *installed* package version, which on Connect
  is the server-side library version rather than the deployed app's version. The
  lookup order is now reversed: a nearby `DESCRIPTION` file (the app bundle) is
  checked first, and the installed package is only the fallback. The displayed
  version now matches the running app on Connect and during local source
  development.

### Added

- GitHub Pages tutorial site (`docs/`): a self-contained, five-part static HTML
  tutorial covering installation, the beginner validation workflow, column
  specifications, all four rule types (`col_condition`, `col_range`,
  `col_unique`, `group_condition`), advanced API usage, and a quick-reference
  cheat sheet. Deployed automatically via `.github/workflows/pages.yml`.
- `.github/workflows/pages.yml`: GitHub Actions workflow that deploys `docs/`
  to GitHub Pages on every push to `dev` that touches the folder.
- `.github/copilot-instructions.md`: repository-level instructions for GitHub
  Copilot covering commands, S7 architecture, conventions, and subagent
  workflow.

### Changed

- `README.md` and `vignettes/DTAtools.Rmd`: expanded `group_condition`
  documentation with full prose, constraint-type and scope-value reference
  tables, two annotated YAML examples (`requires` and `mutually_exclusive`),
  and a programmatic `DTARuleGroupCondition()` constructor example.

## [0.15.0] - 2026-08-13

### Added

- New rule type `group_condition` for grouped cross-row validation.
  Rules define `group_by`, named `conditions`, and `constraints` so checks like
  mutually exclusive statuses or implication logic can be enforced within each
  group. Constraint aliases are supported: `not_both` maps to
  `mutually_exclusive`, and `implies` maps to `requires`.
- The Shiny app's *Edit rules* dialog now supports full GUI authoring of
  `group_condition` rules, including grouped condition rows, grouped
  constraints, and round-trip serialization to YAML.

- `dta_template_placeholders()` is exported. It lists the `{PLACEHOLDER}`
  tokens a Word export template may use, and given a `DTA` resolves each one, so
  a template author can discover the set without exporting a document to find
  out or reading it out of the documentation by hand.
- Creation templates accept a **`target:` shorthand**. `target: metadata.title`
  replaces the four-line `effects: / __selection__: / path: / value:` block that
  every option previously needed to say "write my value to this field".
  `effects:` still works, and is still the way to have one choice set several
  fields at once.
- Creation-template values may use **`${today}` and `${version}`**, resolved
  when the DTA is created.
- Creation templates are searched for in more than one place:
  `getOption("DTAtools.template_dir")`, then a project-local `./dta-templates`,
  then the packaged directory. The packaged directory sits inside the installed
  library, which users cannot write to and a reinstall wipes, so it could not
  remain the only place a template was allowed to live.
- A dataset's **file handlers can be edited in the Shiny app**. A third button,
  *Edit files*, sits next to *Edit columns* and *Edit rules* and opens the same
  kind of list/form dialog: add, edit, remove and reorder the expected files
  (name or pattern, type, how many files may match, description). Each entry is
  one upload slot, so adding one adds a slot and removing one removes it.
- `pattern_description` reaches the concrete file classes. `DTAFile` has always
  had the property and the app has always written it into `files:`, but no
  `DTAFileCSV`/`DTAFileTSV`/`DTAFileDelim`/`DTAFileTabular` constructor accepted
  one, so a handler that described its own pattern in words could be written and
  never read back.
- A dataset may declare **more than one file handler in YAML**. `files:` is now
  read as either a single mapping (one handler, unchanged) or a sequence of
  mappings (one per handler). A dataset with no `files:` block at all is read as
  a dataset with no handlers instead of aborting. `dta_file_handlers_from_list()`
  is exported for the conversion.

### Changed

- **Unresolved placeholders in a Word template are now reported whatever their
  case.** Detection and reporting previously used different patterns, so a
  lower- or mixed-case token such as `{customField}` was left untouched *and*
  never warned about, contradicting the documented contract that every
  placeholder without a value is reported. Both now read one shared grammar.
  Note the consequence: braces used as prose in a template, such as `{n}`, will
  now produce a warning. The text is still left exactly as written.
- A creation-template option that omits `default:` inherits the value from
  `base.metadata`, so a template states each value once. Previously the two
  duplicated each other with nothing enforcing agreement, and the option
  silently won whenever they drifted apart.
- The metadata fields a creation template may write are derived from the
  `DTAMetaData` S7 class instead of being mirrored by hand in three places, so a
  new property cannot silently become un-settable from a template.
- The three *Edit files* / *Edit columns* / *Edit rules* buttons are now one
  **Edit** menu. They all act on the same object — this dataset's specification
  — so they read as one entry point instead of three siblings competing with
  *Check this dataset* and the export. Each row names what it changes
  (*Columns*, *Rules*, *Files*, in that order) with a one-line description.
- Removing a file handler in the app also unloads the files that were loaded
  through it, after a confirmation listing them by name. The specification and
  the loaded data are kept in step: a slot that no longer exists can no longer
  hide bound data from the *Loaded files* list.
- Applying edited **Raw YAML** is less destructive. Editing a dataset's `files:`
  block used to discard every file loaded into that dataset; loaded files are
  now kept as long as their own slot is still in the document, and follow it if
  the entries were reordered. A file whose slot was deleted or rewritten is
  unloaded with it, rather than left bound to the dataset under a slot that asks
  for something else. Validation is still cleared whenever files, columns or
  rules changed.
- The `pre-commit` hooks run for the first time. The R hooks could not build
  their environment on R 4.5 (the pinned revision installed a `digest` that no
  longer compiles), so `styler` and `roxygen` had never been applied; the
  source is reformatted accordingly. Hook revisions are updated, `roxygenize`
  declares the dependencies it needs to load the package, and the vendored
  `renv/staging_excluded/` tree is excluded so hooks stop trying to lint other
  packages' sources.
- The `pre-commit` CI job no longer fails when GitHub's cache service is
  unavailable. `pre-commit/action@v2.0.3` bundled its own cache step with no
  error tolerance, so an outage failed the job before a single hook ran. The
  cache is now inlined with `continue-on-error`, and a cache problem only makes
  the run slower.
- The R-specific `pre-commit` hooks (`lorenzwalthert/precommit`) are removed.
  They built a second, isolated ~40-package `renv` library on every run,
  separate from the one CI already installs, and that duplication broke three
  times in a row: a `digest` that will not compile on R 4.5, a cache outage
  with no error tolerance, and finally the two `renv` caches colliding on the
  same runner path. `styler`, `roxygen2`/`NAMESPACE` and a
  dependency-declaration check now run in a new `r-style` workflow against the
  project's own installed library. `pre-commit` keeps only the fast,
  language-agnostic hooks. Note that `styler::style_pkg()` and
  `roxygen2::roxygenise()` are no longer run for you locally — see the Commands
  table in `CLAUDE.md`. CI fails on a diff rather than auto-fixing, so stale
  `man/`/`NAMESPACE` cannot be silently committed on your behalf.

### Fixed

- **A Word template no longer loses its formatting where a placeholder sits.**
  Any placeholder in a paragraph caused the whole paragraph's text to be written
  into its first run with every other run blanked, so
  `Vendor: **{SUPPLIER_NAME}** (confidential)` came back with the bold and the
  trailing run's styling gone. Substitution is now run-local, and falls back to
  joining the paragraph only when a placeholder genuinely straddles a run
  boundary — which Word does routinely, and which is the only case where
  joining is the sole way to match the placeholder at all.
- **A placeholder value containing another placeholder's token is no longer
  re-substituted.** Substitution looped `gsub()` over the variable names,
  mutating the text each pass, so a title such as `"See {DTA_VERSION} below"`
  had the version interpolated into it. Substitution is now a single pass over
  the original text and a value is never rescanned. This also removes the
  mirror-image defect where braces arriving from a value were reported as
  unresolved placeholders the template never contained.
- A creation template's dataset reference is no longer resolved against the
  process working directory. A packaged template asking for `gf_dataset.yaml`
  could silently pick up an unrelated file of that name from wherever the app
  happened to be launched; a bare relative name is now resolved against the
  template's own directory, then the package, and only a genuinely absolute
  path is taken as given.
- A DTA created from the bundled GF template is dated the day it was created,
  and its first version-history entry records the version the user actually
  chose. Both were frozen at the template author's values, so every DTA claimed
  to be dated 2026-07-29 and at version 1.0 regardless.
- `export_with_template()`'s example is no longer wrapped in `\dontrun{}`. It
  writes only to `tempdir()`, so it now runs under `R CMD check` like every
  other example instead of being documentation nobody executes.
- A handler that is not a pattern now rejects any file count other than 1
  whichever way it is declared. The guard only ever looked at
  `number_of_files`, so a `min_number_of_files`/`max_number_of_files` pair went
  unchecked, and declaring only a minimum compared against a zero-length value
  and failed with a message about something else.
- A file handler could not carry more than one file name. `filename` is
  documented as a character vector and `matches_filename()` implements the
  several-names case, but the validator tested `filename == ""` — a length-1
  test that made the condition length 2 and errored — and a YAML `filename:`
  sequence arrived as a list the character property refused. Both now work.
- A specification with more than one file handler could be written but never
  read back. The app already serialised such a dataset as a `files:` sequence,
  while the reader passed the whole sequence where a single handler was
  expected and died inside a base-R coercion, so exporting a two-handler DTA
  produced a document the app itself rejected on load.
- The whitespace hooks no longer rewrite files under `inst/extdata`. In a
  delimited file trailing whitespace is data: `trailing-whitespace` stripped
  the trailing tabs from the one row of `gf_data_small_smirna.tsv` whose last
  columns are legitimately empty, turning a 33-field row into a 27-field one.

## [0.13.0] - 2026-08-12

> **Data that passed validation before may now fail, and that is the point of
> this release.** Several defects caused invalid data to be reported as clean.
> Re-run `check(..., force = TRUE)` on existing datasets: validation artifacts
> written by earlier versions report the new import axis as unknown rather than
> as passing, because they were never checked for it.

### Added

- Validation now has a third axis. Alongside column spec and rule errors, an **import
  error** records a value that cannot be represented in its declared type. The
  value becomes `NA`, the original text is retained, and any import error makes
  validation fail. Surfaced through `validation_status()`, `results()`,
  `messages()` (as `source = "import"`) and `inspect()`, all of which gain
  `n_import_errors`.
- Columns are typed against the specification at import. `as_r_type()` maps a
  declared type to an R type, and `dta_coerce_table_to_specs()` applies it when
  a file is read. Previously the declared type was used only to build the JSON
  schema and never to read a column.
- `check()` validates metadata. A metadata import error now fails the whole DTA
  instead of being recorded while the banner still reported success.
- `metadata_import_errors()` returns a `DTAMetaData` object's import issues.
- `as.data.frame()` method for validation details.
- `labels()` is exported. It was defined but never exported, so in an installed
  package the call fell through to `base::labels.default` and silently returned
  `"1"` — a wrong answer rather than an error. It is registered through the same
  guard the package uses for `names()` and `print()`, so `base::labels` keeps
  working for every other class.
- Unit tests for the bundled Shiny app, which previously had none: its helper
  files are auto-sourced by Shiny at launch and were therefore invisible to the
  test suite.
- `dta_pdf_backend()` reports which DOCX-to-PDF backend will be used, or `NULL`
  when none is available, so a user can check their setup before they need it.
- PDF export tries LibreOffice (`soffice`), then TinyTeX, then pandoc with any
  other PDF engine. LibreOffice is preferred where present because it renders
  the Word document as Word does, preserving table shading, column widths and
  numbered-heading fields; pandoc re-parses to its own AST and reflows the
  layout through LaTeX.
- An end-to-end PDF export test that performs a real conversion and asserts the
  `%PDF` magic bytes, rather than mocking the converter. CI installs TinyTeX on
  all five platforms and fails fast if no backend is present, so that test
  cannot silently start skipping.
- `inst/extdata/clinical_data_error_import.csv`, an example file isolating the
  import-error axis the way the existing fixtures isolate column spec and rule
  errors. It deliberately includes a genuinely blank cell alongside the
  unconvertible ones, because missing and unconvertible are different defects
  and only the latter is an import error.
- `inst/extdata/clinical_data_error_all.csv` now carries import errors too, so
  it exercises all three validation axes rather than two.

### Changed

- Dates in exported documents are ISO 8601 (`YYYY-MM-DD`). They previously used
  `%B`, so the same DTA produced `Januar 15, 2026` on a German machine and
  `January 15, 2026` in CI — two different legal documents from one input.
- `write_dta(format = "pdf")` aborts when no PDF backend is available instead of
  producing a DOCX with a `.pdf` extension.
- The template fallback notice is a warning condition rather than a message, so
  callers can trap it with `tryCatch()` or `options(warn = 2)`.
- `include_yaml = TRUE` warns when it cannot be honoured instead of being
  silently discarded.
- `@values` is normalised to an atomic vector, so a spec collection survives a
  YAML round trip with whole-object equality.
- `check()` on file datasets honours `force`, `persist`, `artifact_dir`, `quiet`
  and `tables`, which it previously accepted and ignored.
- Removed the unused `export_modal_ui()` helper from the Shiny app. The export
  modal has always been built inline in `app.R`; the orphaned builder produced
  module-namespaced ids that no server ever observed.
- `inst/extdata/gf_data_small_smirna.tsv` reduced from 20940 rows to 490,
  taking the installed package from 7.6 MB to under 1 MB and clearing the CRAN
  installed-size NOTE. The rows were selected rather than truncated: every
  distinct value of every column with at most 100 distinct values survives,
  plus a systematic sample. A plain `head` would have dropped the file's single
  `GFSTAT = "NOT DONE"` record, the only carrier of the second value of five
  columns. A test pins what the reduction was chosen to keep.

### Fixed

- **Conditions with more than one operator dropped all but the first.**
  `then: {AGE: {greater: 18, less: 65}}` never evaluated `less`, so `AGE = 999`
  validated as clean.
- **Range rules compared factor level codes.** `factor(c("500","600","700"))`
  against `min: 0, max: 100` passed, because `as.numeric()` yielded `1, 2, 3`.
  Non-numeric text coerced to `NA`, which counted as a pass.
- **Numeric comparisons on character columns used locale collation**, so
  `"9" > 65` was `TRUE` and an underage subject passed an adults-only rule.
- **Conditions written as a YAML sequence returned valid = TRUE**, silently
  passing every row rather than being evaluated.
- **Rule violations were invisible whenever a column spec error existed**, because
  validation returned early. Both axes are always evaluated now.
- **A rule naming a column absent from the table aborted the entire run**
  instead of reporting a rule failure.
- **A date-prefixed phrase was silently converted to a date.**
  `"2026-12-31 at the earliest"` became `2026-12-31`, destroying the
  qualification. The date is kept and the original text is recorded as an
  import error.
- **Metadata dates serialized as bare numbers**, so a written DTA could not be
  read back.
- **Declared `Char` columns lost their text at read.** `"007"` arrived as `7`
  because arrow inferred the type from the data before any package code ran.
- `DTAFileTabular` was registered under the name `DTAFile`, so its methods
  overwrote the base class methods and every load printed `Overwriting method`.
- `DTAFileDelim` never passed its separator to the reader, so tab-delimited
  files parsed into a single column.
- `has_header = FALSE` discarded the first data row and promoted the second to
  the header.
- Two of the three `DTAFileTabular` validator rules could never fire.
- `DTADataSet` accepted `description` and the three `template_*` arguments and
  discarded them.
- Two files sharing a basename collapsed into one validation result, and
  `inspect()` reported the wrong path for them.
- A single `NA` metadata field aborted every export format.
- The compact six-column specification table returned seven columns.
- `as.list()` emitted the literal `"SAS "` for an unset format, so the bundled
  example collection could not survive its own YAML round trip.
- `validation_errors()` returned a list that could not be coerced to a data
  frame.
- The Shiny app ignored import errors when colouring table status, showing a
  failing table as clean.
- **`check()` claimed a table was valid and then failed it.** The console report
  covered the column spec and rule axes but not the import axis, so a table whose
  only defect was an unconvertible value printed
  `Table format, length, pattern, and values are valid` followed by
  `0 of 1 table valid`, with no stated cause. It now names the row, column, raw
  text and declared type.
- `export_column_value_table()` on a column with no `values` failed with a raw
  R error about `names` attribute lengths instead of naming the column.
- The vignette could not be built. It selected `inspect()` columns by a
  hard-coded message id, which the new import axis reordered.
- Declared `htmltools` and `tinytex` in `Suggests`. Both are used by the bundled
  Shiny app but were undeclared, working only because `htmltools` arrives
  transitively with `shiny`. `R CMD check` does not scan `inst/`, so neither was
  flagged.
- **PDF export reported that a backend was available when it was not.** The
  check tested only for pandoc, but pandoc cannot write a PDF on its own — it
  needs a separate PDF engine. With pandoc installed and no engine the guard
  returned `TRUE`, so users bypassed the actionable "install this" error and
  received a raw `pandoc document conversion failed with error 47` instead. The
  one branch that named a fix was unreachable exactly when it was needed.
- PDF export via TinyTeX routes through `tinytex::latexmk()` rather than
  invoking pandoc's LaTeX path directly. Going direct bypasses TinyTeX's
  on-demand package installation, so a bare TinyTeX failed for want of
  `caption.sty`.
- TinyTeX's binary directory is not always on the session `PATH`, which made
  `pdflatex` appear missing even when TinyTeX was installed. It is now resolved
  through `tinytex::tinytex_root()`.
- External tool output containing braces crashed the error formatter, because
  the text was interpolated by cli before being reported.
- The two Shiny test harnesses left behind by a merge are consolidated into
  one. The surviving harness gained the more defensive app-directory lookup
  from the one it replaced: it validates that `app.R` actually exists at the
  resolved path instead of only checking the path string is non-empty.

## [0.12.2] - 2026-08-04

### Added

- Shiny app header now includes quick links for `Report issues` and `About`, so users can directly open the GitHub issue tracker, repository overview, and package documentation from the top bar.

### Changed

- Refined Shiny app brand-bar action styling for better visibility and responsive wrapping on smaller screens.

## [0.12.1] - 2026-07-30

### Added

- `export_with_template()` for filling a user-authored Word (`.docx`) template with values from a `DTA` object. Placeholders use a single-brace, upper-case convention (e.g. `{DTA_TITLE}`, `{SUPPLIER_NAME}`, `{RECEIVER_CONTACTS}`, `{TRANSMISSION_TYPE}`, `{TOTAL_COLUMNS}`) covering agreement metadata, supplier/receiver affiliation and contacts, transmission details, dataset content, and process information. Substitution runs at the WordprocessingML level so special characters (`&`, `<`, `>`) are escaped automatically and placeholders split across runs are still matched; callers can override or add values via `variables`, and template failures fall back to the built-in layout unless `fallback = FALSE`.
- `write_dta()` gains `template` and `template_variables` arguments that route DOCX/PDF output through `export_with_template()` when a template is supplied.
- Shiny app export dialog replacing the two separate export buttons with a single "Export" action that offers Markdown (optionally converted to PDF via Pandoc, with an optional hidden embedded-YAML block), built-in Word, and custom-template Word output. Custom templates are auto-discovered from `inst/extdata/templates`, and the `{DATASETS_SUMMARY}`, `{DATASETS_DETAIL}`, and `{YAML_EMBEDDED}` placeholders are filled from the current `DTA`. Adds `shinyjs` to Suggests.
- Shiny app "Create new from template" workflow on the landing page: a declarative YAML template engine (`inst/shiny/dta_app/R/template_core.R`, templates discovered from `inst/extdata/templates/*.dta-template.yaml`) builds a new `DTA` from a bundled dataset structure plus a two-step options modal, and ships a `biomarker_gf` GF DTS template. Template `base.metadata` and every option `effect` target only canonical `DTAMetaData` fields (`title`, `version`, `date`, `header`, `version_history`, `receiver`, `supplier`, `error_handling`, `authorized_for_corrections`, and `transmission.{type,frequency,notification,date_first_transfer,date_last_transfer,test_upload,blinded_transfer}`), so every generated value is visible and editable in the app metadata editor. A single option can set multiple fields, `boolean` options render as Yes/No, and every non-boolean dropdown offers its suggested values plus a `(leave blank)` entry and a `Custom...` entry that reveals a companion text field for a free-typed value. The bundled `biomarker_gf` template uses generic, vendor-neutral example values.
- `write_dta()` gains `include_yaml` and `yaml_text` arguments that append the machine-readable YAML specification as a final, very small-font monospace section of the built-in DOCX/PDF layout (YAML indentation is preserved). Bundles a numbered Word reference template (`inst/extdata/templates/dta_numbered_template.docx`) that adds a `heading 4` style bound to the template's multilevel heading list, so the built-in writer's headings render as true Word list fields that auto-number (`1` / `1.1` / `1.1.1` / `1.1.1.1`) and renumber if the document is edited.

### Changed

- Built-in Word/PDF export (`write_dta()`) now nests all content under a single numbered `Data Transfer Agreement` chapter, and folds each dataset's specifications into the `Datasets` section instead of emitting flat, unnumbered bold subheadings: `Datasets` → `<dataset>` → `Files` (e.g. `1.4.1.1`) and `Dataset Specifications` (e.g. `1.4.1.2`, with `Column Specifications` and `Validation Rules` beneath it). The `Files` section now states each expected file's match type (exact name vs. regex pattern), format (CSV/TSV/Delimited), expected count, and description.
- Shiny app export dialog: the "Embed YAML" checkbox now also applies to the built-in Word export (previously it only affected custom templates), appending the small-font YAML section, and is relabelled `Embed YAML specification at end of document`.

### Fixed

- `write_dta()` (and the built-in DOCX/PDF writer) no longer aborts with `invalid 'pattern' argument` when the `DTA` metadata has no `title` (for example a `DTA` built from a standalone dataset YAML) or the title contains regex metacharacters. The title section no longer matches the title text as a regex via `officer::cursor_reach()`.
- Shiny app export dialog: Markdown and built-in Word exports no longer fail with `argument is of length zero`. The handlers wrongly tested a non-existent `$ok` field on the `write_dta()` / `export_with_template()` return value; both functions signal failure by erroring, not by returning a status list.
- Shiny app export dialog: the dataset/specs detail block no longer fails with `cannot coerce type 'object' to vector of type 'character'`; column and rule descriptions are now built via the app's list extractors (`dta_column_to_list()`, `dta_rule_to_list()`) instead of coercing raw `S7` objects to character.
- Shiny app export dialog: the `{YAML_EMBEDDED}` placeholder is always filled (blanked when YAML embedding is off) instead of being left as literal text in the exported Word document.
- Shiny app export dialog: exporting now actually starts the browser download instead of only showing `Document exported successfully`. The hidden download button was fired with `shinyjs::click()` (a jQuery-style event that does not invoke a download link's native navigation) inside a `display: none` container (which prevents native download clicks in some browsers). It is now triggered via a custom message handler that calls the element's native `.click()`, and the button is rendered off-screen instead of `display: none`.
- Shiny app export dialog: Markdown-to-PDF export now works without a LaTeX installation. It first tries pandoc with a LaTeX/`wkhtmltopdf` engine (best typography when present) and otherwise prints the rendered HTML to PDF with a headless Chrome/Edge browser (no extra R packages required; honours the `DTATOOLS_CHROME` override). Only if neither route is available does it fall back to delivering the Markdown file with a clear notification, instead of aborting the export with `pandoc document conversion failed` / `pdflatex not found`.
- Shiny app: replaced `shiny::hidden()` (not exported by older `shiny`) with a CSS-hidden container so the app loads on those versions.

## [0.12.0] - 2026-07-28

### Added

- `run_dta_app()` and a bundled Shiny application (`inst/shiny/dta_app`) providing a modern, Boehringer Ingelheim-themed UI for the package: drag-and-drop loading of a DTA YAML, per-dataset file uploads driven by each dataset's `DTAFile` handlers (with filename/pattern and min/max-count guidance), one-click or per-dataset validation via `check()` with green/red status, a clickable messages list backed by `inspect()`, incremental metadata and contacts editing, Word/PDF export via `write_dta()`, a read-only raw-YAML view, and in-session autosave/recovery. Requires the suggested packages `shiny`, `bslib`, and `DT`.

### Fixed

- GitHub Actions CI configuration: pinned S7 dependency to version 0.2.2 to ensure consistent package behavior across local development and GitHub Actions runners
- renv bootstrap files (`renv/activate.R` and `renv.lock`) are now tracked in git to enable proper environment restoration in GitHub Actions CI; `.gitignore` updated to only exclude generated directories (`renv/library`, `renv/staging`, `renv/settings.json`)
- added `remotes` to package Suggests and GitHub Actions workflow setup-r-dependencies to resolve macOS CI failures during S7 installation
- `inspect()` (and the Shiny app's message inspector) no longer errors with `Can't find property <DTAtools::DTARuleColRange>@range` when highlighting the failing rows of a `check_range` rule. The failing-row helper now reads the rule's `min`/`max` properties directly instead of a non-existent `range` property.
- `validate_table()` / `check()` no longer abort with `No method asJSON S3 class: vctrs_unspecified` when a table contains a fully-empty column. Arrow reads such columns as its `null` type (a `vctrs_unspecified` vector in R), which `jsonlite::toJSON()` cannot serialise; they are now coerced to all-`NA` and emitted as JSON `null`, so nullable empty columns validate correctly instead of crashing the whole validation run.

## [0.11.0] - 2026-07-27

### Added

- `max_number_of_files()` and `min_number_of_files()` generics on `DTADataSet`, aggregating counts across all files in the dataset
- comprehensive test coverage for previously untested export APIs (`write_dta()`, `write_dataset_metadata()`, `write_file_specification()`, `export_specs_table()`, `export_column_value_table()`, `write_metadata()`)
- direct unit tests for `validate_table()` / `validate_table_detailed()` behavior on valid input, column spec violations, and rule violations
- package architecture diagram (`img/DTAtools_architecture.svg`, also embedded in `vignettes/`) illustrating the `DTA`/`DTADataSet`/`DTAColumnSpecCollection`/`DTAFile` class hierarchy, referenced from both the vignette and a new `README.md` "Package Architecture" section

### Changed

- reworked the vignette and `README.md` guidance around DTA structure and YAML-first import workflows, clarifying the relationship between metadata and datasets and prioritizing `read_dta_from_yaml()` / `read_dataset_from_yaml()` as the primary entry points
- updated the `R-CMD-check` GitHub Actions workflow so pushes and pull requests targeting `dev` also trigger checks
- brought `README.md` closer to parity with the vignette: expanded the Core Classes / Key Functions reference tables (`DTAFileDelim`, `validation_status()`, `validation_errors()`, `datasets()`, `tables()`, `get_table()`, `labels()`, `specs()`, `colspec()`, `rules()`, `metadata()`, `write_columns_to_yaml()`/`write_columns_to_json()`, `as_json_schema()`), and added sections on inspecting results with `inspect()`/`validation_status()` and on building a full `DTA` object that mixes `DTADataSetTabular` and `DTADataSetFile` datasets
- added the package logo to the vignette

### Removed

- removed the `DTARuleCollection` class; `DTAColumnSpecCollection@rules` (and `rules(x)`) is now a plain list of `DTARule` objects (or `NULL`) instead of a `DTARuleCollection` wrapper object

### Fixed

- resolved all `R CMD check` WARNINGs (`checking Rd \usage sections`, code/documentation mismatches) stemming from S7 methods being documented against the generic dispatcher's `(x, ...)` signature rather than each method's real formals; S7 generics with multiple class-specific methods (`check`, `colspec`, `load_file`, `rules`, `read_file_execution`, `max_number_of_files`, `min_number_of_files`, `metadata`, `files`, `tables`, `columns`, `get_table`, `inspect`, `validation_status`, `validation_errors`, `clear_validation`, `column_preview`, `rule_preview`) now document all class methods on a single shared Rd page per generic
- fixed stale/incorrect constructor argument documentation: `DTAFile`/`DTAFileCSV`/`DTAFileDelim`/`DTAFileTSV` incorrectly documented a `sep` parameter that doesn't exist on their constructors, while omitting the real `min_number_of_files`/`max_number_of_files`/`info`/`pattern_description` parameters; `DTAColumnSpec` (`examples`, `colclass`), `DTAColumnSpecStructure` (`backend`), `DTADataSet`/`DTADataSetFile`/`DTADataSetTabular` (`description`, `template_source`, `template_version`, `template_date`), `DTARule`/`DTARuleColCondition`/`DTARuleColRange`/`DTARuleColUnique` (`description`, and `min`/`max` for `DTARuleColRange`) were also missing `@param` documentation for real constructor arguments
- removed the unused, dead `encoding` constructor parameter from `DTAFileTabular` (accepted but never stored or used)
- fixed malformed `\usage{}` blocks for the `` `[[` `` / `` `[` `` operator methods on `DTA`, and added missing `\alias{}` entries for the operators
- fixed duplicate Rd `\name{}` entries and out-of-tree scratch files leaking into the build (`.Rbuildignore` additions)
- closed test-coverage gaps for DTA/Dataset YAML error paths, `DTAFileDelim` read behavior, `DTAColumnSpecStructureFactory` backend-prefix validation, and rule-engine edge cases (`min`/`max`, comparison operators, missing columns, empty rule lists)

## [0.10.0] - 2026-07-25

### Added

- print method to all instantiable classes
- added `examples` to `DTAColumnSpecs`, which need to be following a pattern if provided and are mutually exclusive from `values`
- introduced `colclass`, which is a placeholder for further addition for automatic preprocessing efforts
- file handling with classes: `DTAFile`, `DTAFileTabular`, `DTAFileCSV`, `DTAFileTSV`, `DTAFileDelim`
- introduced classes `DTARule`, `DTARuleCollection`, `DTARuleColCondition`, `DTARuleColRange`, `DTARuleColUnique` for rules
- introduced classes `DTADataSetTabular` handling tabular data, deriving from `DTADataSet`
- introduced class `DTADataSetFile` for validating file presence, non-emptiness, and readability of non-tabular deliverables, with its own `check()`, `results()`, `messages()`, and `inspect()` methods
- introduced `inspect()` generic for `DTADataSetTabular` and `DTADataSetFile` to drill into a specific validation error by `id`, returning row context, the failing JSON Schema clause, or the rows that violated a rule
- functions to access slots
- S7 validators for all classes
- introduced `DTAColumnSpecStructure` and `DTAColumnSpecStructureSAS` for handling `type`, `format`, `length` of a column spec
- info variables to `DTADataSet` and `DTADataSetTabular`
- example factory functions: `create_example_DTA()`, `create_example_DTAColumnSpec()`, `create_example_DTAColumnSpecCollection()`, `create_example_DTADataSetTabular()`, `create_example_DTAFileCSV()`, `create_example_DTAFileTSV()`, `create_example_DTAMetaData()`, `create_example_DTARuleColCondition()`, `create_example_DTARuleColUnique()`, `create_example_DTARuleColRange()`
- `as.list` methods for `DTAColumnSpecCollection`, `DTAColumnSpec`, and `DTARule` derivatives

### Changed

- renamed functions to snake_case
- renamed DTAFileInfo to DTAFile
- renamed DTAContainer to DTADataSet
- improved GitHub Action workflows
- reworked data backend to use arrow::Table for better performance and memory usage
- completely reworked the package vignette (`vignettes/DTAtools.Rmd`) with a full walkthrough of architecture, column specs, validation, rules, `DTADataSetFile`, file-based workflows, the full `DTA` object, `inspect()`, and exporting — every code chunk verified to run against the installed package
- completely reworked `README.md` to match the vignette: corrected terminology (Data Transmission Agreement/Specification instead of Data Transfer), fixed outdated/broken code examples, updated rule type names (`col_condition`/`col_range`/`col_unique`), and documented `DTADataSetFile` and `inspect()`
- re-prioritized YAML import guidance in the vignette and `README.md`: `read_dta_from_yaml()` and `read_dataset_from_yaml()` are now presented as the primary entry points, with `import_specs_from_yaml()` documented as the third, most manual option; added a `read_dataset_from_yaml()` walkthrough to the Quickstart in both documents
- fixed broken anchor links in `README.md` caused by unsupported Pandoc-style `{#custom-id}` heading syntax
- fixed `load_file()` so it is properly exported from the package namespace (previously only accessible via `DTAtools:::load_file`)
- improved testthat tests
- improved CLI messages
- moved rules to `DTARule` and derivative classes
- renamed getter functions to shorter names
- renamed constructor variables
- DTA-class constructor to handle DTAMetaData
- changed `container` to `datasets` in class DTA
- moved json schema generation to classes
- removed stored `json_schema` as it can be dynamically generated

## [0.9.0] - 2025-09-11

### Added

- Added GitHub Action workflows
- Added Metadata to DTAData

### Changed

- Moved project to GitHub.com
- Modified documentation and examples to adhere to R CMD checks for CRAN

## [0.8.1] - 2025-08-18

### Added

- `DTAColumnSpecCollectionToList` for returning a list object
- tests for new function

### Changed

- `write_specs_to_yaml` exports also rules

## [0.8.0] - 2025-08-18

### Added

- methods: `get_rules`, `metadata`
- better `cli` messages for improved reporing
- `DTARule` class for object-oriented usage of defined rules
- new tests, including tests with the test data sets

### Changed

- Vignette and `README.md` to fit new functions and usability
- simplified evaluation checks
- CLI
- `rules` usage caused by change to `DTARule`

### Removed

- BI specific information
- redundant validation code

### Deprecated

- `validate_table` without using jsonschema

## [0.7.5] - 2025-07-07

### Added

- `specs_from_list`: Simple import from lists. Can be used in combination with `params.yaml` files managed by dso

### Changed

- allowing numeric values
- pattern information - no quoted strings allowed
- required statement is now in the correct location in the jsonschema

### Fixed

- include dplyr functions

## [0.7.4] - 2025-06-26

### Changed

- jsonschema is now part of the `DTAColumnSpecCollection`
- implemented progress bar to signal status of table validation
- better function messages

## [0.7.3] - 2025-06-26

### Fixed

- export functions are now exported into the NAMESPACE

## [0.7.2] - 2025-06-26

### Fixed

- `DTAColumnSpecCollection_to_jsonschema` - fix values when values: ""

## [0.7.1] - 2025-06-26

### Fixed

- `validate_table_with_jsonschema` fix

## [0.7.0] - 2025-06-25

### Changed

- Switch to using `jsonschema` for validating the correctness of the table
- Improving error messages when using `jsonschema`
- introducing the variable length to check the maximum length of a value in a column

## [0.6.0] - 2025-06-13

### Changed

- `import_specs_from_word` has been updated to new value and pattern format, making it easier to read and extract
- `export_specs_table`, similarly to above. Values and pattern will now be printed in a new format

## [0.5.0] - 2025-06-13

### Added

#### Core Classes

- `DTAColumnSpec`: Defines metadata and validation rules for a single column.
- `DTAColumnSpecCollection`: Manages a collection of `DTAColumnSpec` objects with optional metadata and rules.
- `DTAContainer`: Encapsulates validated data tables and their associated column specifications.

#### Import/Export

- YAML and JSON import/export for `DTAColumnSpecCollection`.
- Word document import via `docxtractr` for DTA specifications.
- Word document export of column specs and value tables using `flextable`.

#### Validation

- Column-level validation:
  - Type checking
  - Format length enforcement
  - Nullability enforcement
  - Value list enforcement
  - Regex pattern matching
- Table-level validation:
  - Ensures all required columns are present
  - Applies all column validations
  - Applies rules if defined
- JSON Schema generation and validation support

#### Schema Rule Engine

- Rule types implemented:
  - `check_equal`
  - `check_unequal`
  - `check_range`
  - `check_dependency`
  - `check_mutual_exclusive`
  - `check_unique`
  - `check_allowed_combinations`
- `apply_rules()` to evaluate all rules with CLI feedback

#### Utilities

- `checkFormat`, `checkType`, `checkNullable`, `checkValues`, `checkPattern`, `change_type`, `changeNAs`, `prepareTable`, `validateColumn`
- `validateSchemaRulesFormat()` to validate rule structure before use

#### Output

- `write_table_to_file()` to export validated tables with optional sorting, compression, and metadata
- MD5 checksum and dimension reporting

#### Developer Support

- `testthat` test suite for all validation and rule functions
- Pre-commit hook configuration to enforce test execution before commits

### Notes

- This is the initial release of the `dtatoolsr` package.
- Designed for robust, schema-driven validation of tabular datasets in regulated environments.

## [0.4.0]

- Implemented rule system for validating table format
- Started to implement the use of jsonschema as table validator
- added testthat tests

## [0.3.0]

- Implement function to write word table for DTA
- Improve warnings, errors, and info messages
- Make naming convention consistent
- Update write table function to include md5sum and dimension calculations
- Export tables into word file
- Import ColumnCollection from Word File

## [0.2.0]

- Improved information printouts
- improved naming conventions
- added write_table_to_file function to write valid DTA table
- added methods to extract tables, columns and columncollections

## [0.1.0]

- Initial internal release

[Unreleased]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.32.0...HEAD
[0.32.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.31.0...v0.32.0
[0.31.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.30.0...v0.31.0
[0.30.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.29.0...v0.30.0
[0.29.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.28.0...v0.29.0
[0.28.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.27.0...v0.28.0
[0.27.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.26.0...v0.27.0
[0.26.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.25.0...v0.26.0
[0.25.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.24.0...v0.25.0
[0.24.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.23.0...v0.24.0
[0.23.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.20.1...v0.23.0
[0.20.1]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.18.1...v0.20.1
[0.18.1]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.18.0...v0.18.1
[0.18.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.17.3...v0.18.0
[0.17.3]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.17.2...v0.17.3
[0.17.2]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.17.1...v0.17.2
[0.17.1]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.16.0...v0.17.1
[0.16.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.15.1...v0.16.0
[0.15.1]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.13.0...v0.15.1
[0.13.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.12.2...v0.13.0
[0.12.2]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.12.1...v0.12.2
[0.12.1]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.12.0...v0.12.1
[0.12.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.11.0...v0.12.0
[0.11.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.10.0...v0.11.0
[0.10.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.9.0...v0.10.0
[0.9.0]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/compare/v0.8.1...v0.9.0
[0.8.1]: https://github.com/Boehringer-Ingelheim/DTAtoolsR/releases/tag/v0.8.1
