# A double read with a correctly rounded parser: arrow's cast of a text to
# float64. R's own literals and as.numeric() misround beyond 1e22 and below
# 1e-22 on macOS arm64, which has no extended long double (there the literal
# 1e-300 is 9.99999999999999e-301), and the strtod behind jsonlite misreads
# some texts next to a power of two on Windows. A test that means "the number
# 1e-300" takes it from here; a test that needs a value next to a power of two
# builds it by arithmetic, `(2 - 2^-52) * 2^651`, which no parser touches.
exact_double <- function(text) {
  as.vector(arrow::Array$create(text)$cast(arrow::float64()))
}
