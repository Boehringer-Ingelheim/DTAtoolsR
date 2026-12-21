# A double read with a correctly rounded parser: arrow's cast of a text to
# float64. Other platforms and architectures were not measured; R's parser is
# known to misread some literals on macOS arm64 (the CHANGELOG entry of 0.30.0
# records the largest finite double read as Inf), which is why the tests build
# far-out numbers with exact_double()/qa_exact_double(). The strtod behind
# jsonlite misreads some texts next to a
# power of two on Windows (measured). A test that means "the number 1e-300"
# takes it from here; a test that needs a value next to a power of two builds
# it by arithmetic, `(2 - 2^-52) * 2^651`, which no parser touches.
exact_double <- function(text) {
  as.vector(arrow::Array$create(text)$cast(arrow::float64()))
}
