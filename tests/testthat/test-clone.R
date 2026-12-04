test_that("clone() deep-copies atomic vectors, lists, and bit objects", {
  x_int <- 1:5
  y_int <- clone(x_int)
  expect_identical(y_int, x_int)
  expect_false(still.identical(x_int, y_int))

  x_dbl <- c(1.5, 2.5, NA_real_)
  y_dbl <- clone(x_dbl)
  expect_identical(y_dbl, x_dbl)
  expect_false(still.identical(x_dbl, y_dbl))

  x_lgl <- c(TRUE, FALSE, NA)
  y_lgl <- clone(x_lgl)
  expect_identical(y_lgl, x_lgl)
  expect_false(still.identical(x_lgl, y_lgl))

  x_list <- list(a = 1:3, b = "x")
  expect_identical(clone(x_list), x_list)

  b <- as.bit(c(TRUE, FALSE, TRUE))
  b2 <- clone(b)
  expect_identical(b2, b)
  expect_false(still.identical(b, b2))
})
