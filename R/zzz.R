utils::globalVariables(c(".n", "Name", "Role"))

# What the package remembers during a session, made anew when it is loaded. An
# environment that was built with the package can be written by saveRDS() along
# with any S7 object, when the package was installed with source references: the
# saved file then holds everything the session remembered, and grows with it.
.onLoad <- function(...) {
  S7::S7_on_load()
  for (record in dta_session_records) {
    assign(record, new.env(parent = emptyenv()), envir = topenv())
  }
}

#' @keywords internal
dta_session_records <- c(
  "__DTAtools_converted_copies__", "__DTAtools_file_targets__", "__DTAtools_opened_files__",
  "__DTAtools_specs_hashes__", "__DTAtools_transcode_cache__", "__dta_arrow_cache__",
  ".dta_template_engine_cache", ".export_ctx", "dta_benchmark_env", "dta_check_state",
  "dta_glob_regex_memo"
)

.onUnload <- function(...) {
  S7::S7_on_unload()
}

# enable usage of <S7_object>@name in package code
#' @rawNamespace if (getRversion() < "4.3.0") importFrom("S7", "@")
NULL

# Loads bit64 with the package: a 64-bit integer column is read through its
# methods, and without them its bits would be read as a double.
#' @importFrom bit64 as.integer64
NULL

# Last file in Collate, after every `method<-()`: drops the placeholders S7 1.0.0
# leaves in the namespace for the base generics (`names`, `print`, `labels`, ...).
S7::S7_on_build()
