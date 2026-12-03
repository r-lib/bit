test_that("ff-provided generics and hi predicate work", {
  skip_if_not_installed("ff", "4.0.0")

  h <- ff::hi(1L, 5L, maxindex = 10L)
  expect_true(is.hi(h))
  expect_false(is.hi(1:5))

  x <- c(3L, 1L, 2L, 1L)
  xc <- clone(x)
  expect_identical(keysort(xc), 0L)
  expect_identical(xc, c(1L, 1L, 2L, 3L))

  ic <- seq_along(x)
  expect_identical(keyorder(x, ic), 0L)
  expect_identical(ic, c(2L, 4L, 3L, 1L))

  x_na <- c(1L, 2L, NA_integer_)
  is.sorted(x_na) <- TRUE
  na.count(x_na) <- 1L
  expect_true(is.sorted(x_na))
  expect_identical(na.count(x_na), 1L)
})
