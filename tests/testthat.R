if (!requireNamespace("patrick", quietly = TRUE)) {
  cat("Test suite requires patrick (and testthat, withr)\n")
  q("no")
}

library(testthat)
library(bit)

test_check("bit")
