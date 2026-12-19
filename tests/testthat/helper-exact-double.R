# A double read with a correctly rounded parser (jsonlite, which uses the C
# library's strtod). R's own literals and as.numeric() misround beyond 1e22 and
# below 1e-22 on macOS arm64, which has no extended long double: there the
# literal 1e-300 is 9.99999999999999e-301. A test that means "the number 1e-300"
# takes it from here.
exact_double <- function(text) {
  vapply(jsonlite::parse_json(paste0("[", paste(text, collapse = ","), "]")), as.double, numeric(1))
}
