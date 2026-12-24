#' @keywords internal
#'
#' @section The shape of a working session:
#' A Data Transfer Agreement (DTA) is a written contract about a data
#' delivery; a Data Transfer Specification (DTS) is the machine-readable part
#' of it. This package turns that specification into something a delivery can
#' be checked against, and turns it back into a document that can be signed.
#'
#' A typical session runs in four steps.
#'
#' \describe{
#'   \item{Read the specification}{\code{\link{read_dta_from_yaml}()} builds a
#'     \code{\link{DTA}} from a YAML file; \code{\link{dta_from_list}()} does
#'     the same from an already-parsed list. For a single dataset's columns,
#'     \code{\link{import_specs_from_yaml}()} and
#'     \code{\link{specs_from_list}()} build a
#'     \code{\link{DTAColumnSpecCollection}}.}
#'   \item{Bind the delivered files}{\code{\link{load_file}()} attaches a
#'     delivered file to the dataset that declares it. Its \code{stream}
#'     argument decides whether the file is read into memory or left on disk
#'     and scanned in batches, which is what lets a file larger than memory be
#'     validated at all. \code{\link{load_delivery}()} loads loose files,
#'     \code{.zip} archives and SAS transport libraries in one call.}
#'   \item{Validate}{\code{\link{check}()} evaluates every column
#'     specification and rule and records the verdict on the object. For a
#'     one-off check with no \code{DTA} around it, \code{\link{validate_table}()}
#'     takes a data frame and \code{\link{validate_file_stream}()} takes a path.}
#'   \item{Read the verdict, then report it}{\code{\link{validation_status}()}
#'     for the summary, \code{\link{results}()} and \code{\link{messages}()}
#'     for the detail, \code{\link{inspect}()} for one message at a time, and
#'     \code{\link{write_validation_report}()} for a standalone HTML report.}
#' }
#'
#' @section Producing the document:
#' \code{\link{write_dta}()} exports the agreement as DOCX, PDF or Markdown,
#' and \code{\link{write_dataset_metadata}()} does the same for one dataset.
#' \code{\link{export_with_template}()} fills a Word template the reader
#' authored instead of the built-in layout;
#' \code{\link{dta_template_placeholders}()} lists what such a template may
#' refer to. PDF output needs an external converter (Microsoft Word on Windows,
#' LibreOffice, TinyTeX or pandoc) --
#' \code{\link{dta_pdf_backend}()} reports which one this machine will use.
#'
#' @section Classes:
#' A \code{\link{DTA}} holds \code{\link{DTAMetaData}} and a named list of
#' datasets. A dataset is either a \code{\link{DTADataSetTabular}}, whose files
#' are parsed and validated against a
#' \code{\link{DTAColumnSpecCollection}} of \code{\link{DTAColumnSpec}} objects
#' and a list of \code{\link{DTARule}} objects, a
#' \code{\link{DTADataSetMatrix}}, a tabular dataset laid out as a matrix of row
#' labels and data columns, or a
#' \code{\link{DTADataSetFile}}, whose files are only checked for arrival. A
#' \code{\link{DTAContainer}} names a zip archive or SAS transport file in which
#' files are delivered.
#' Each dataset declares its files through a \code{\link{DTAFile}} handler:
#' \code{\link{DTAFileCSV}}, \code{\link{DTAFileTSV}} or
#' \code{\link{DTAFileDelim}} for delimited text that is read,
#' \code{\link{DTAFileSAS7BDAT}} for a SAS dataset that is read,
#' \code{\link{DTAFileXPT}} for a SAS transport file that is read,
#' \code{\link{DTAFileAny}} for something that is not.
#'
#' @section Authoring and templates:
#' \code{\link{run_dta_app}()} launches a Shiny interface over all of the
#' above. \code{\link{create_template_repo}()} scaffolds a private template
#' repository, and \code{\link{validate_template}()} lints one in CI without
#' starting the app. See \code{vignette("DTAtools")} for a walkthrough and
#' \code{vignette("private-templates")} for the template system.
#'
#' @section Options:
#' \describe{
#'   \item{\code{DTAtools.stream}, \code{DTAtools.stream_threshold}}{The
#'     session default for \code{load_file(stream =)}, and the size in bytes
#'     above which \code{"auto"} keeps a file lazy (512 MB by default).}
#'   \item{\code{DTAtools.stream_block_size}}{Bytes per Arrow read block on a
#'     delimited file, 8 MiB by default, read when a file is opened. It sets
#'     the size of a batch; it does not bound how far Arrow reads ahead of the
#'     check.}
#'   \item{\code{DTAtools.max_errors}}{How many per-cell error rows are held in
#'     memory, 10000 by default. Counts and the verdict are exact whatever it
#'     is set to; see \code{\link{collect_full_errors}()}.}
#'   \item{\code{DTAtools.use_arrow_compute},
#'     \code{DTAtools.arrow_min_rows}}{Opt in to Arrow's compute kernels for
#'     rule evaluation, and the table size below which the R path is used
#'     anyway. See \code{\link{set_dta_compute_threads}()}.}
#'   \item{\code{DTAtools.benchmark}}{Attach runtime and memory metrics to each
#'     validation; see \code{\link{validation_benchmark}()}.}
#'   \item{\code{DTAtools.stream_batch_rows}}{The default of
#'     \code{check(batch_rows =)} for a streamed table, 131072. On a delimited
#'     file the read block usually sets the batch size; see
#'     \code{\link{check}()}.}
#'   \item{\code{DTAtools.progress_seconds}}{Seconds between the progress lines
#'     of a streamed scan that prints them, 30 by default.}
#'   \item{\code{DTAtools.temp_dir}}{An existing directory for the large
#'     temporary copies (the UTF-8 copy of a file in another encoding, the spill
#'     of row errors); \code{tempdir()} otherwise.}
#'   \item{\code{DTAtools.transcode_block_bytes}}{Bytes per pass of the
#'     conversion to UTF-8, 4 MiB by default.}
#'   \item{\code{DTAtools.stream_arrow_numeric},
#'     \code{DTAtools.stream_arrow_numeric_min_rows},
#'     \code{DTAtools.stream_arrow_unique}}{Switches for the Arrow fast paths of
#'     a streamed scan: number parsing (on, for batches of at least 20000 rows)
#'     and \code{col_unique} key tracking (on). See \code{\link{check}()}.}
#'   \item{\code{DTAtools.container_max_members},
#'     \code{DTAtools.container_max_bytes},
#'     \code{DTAtools.container_max_member_bytes},
#'     \code{DTAtools.container_max_ratio}}{Limits on opening a zip archive or
#'     SAS transport file; see \code{\link{load_delivery}()}.}
#'   \item{\code{DTAtools.template_dir}}{Library roots the app searches first
#'     for creation templates.}
#' }
"_PACKAGE"
