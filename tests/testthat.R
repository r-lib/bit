if (
  requireNamespace("testthat", quietly = TRUE) &&
    requireNamespace("patrick", quietly = TRUE) &&
    requireNamespace("withr", quietly = TRUE)
) {
  library(testthat)
  library(bit)

  test_check("bit")
}
