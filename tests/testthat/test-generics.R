patrick::with_parameters_test_that(
  "shellsort(), shellorder(), and shellsortorder() handle empty integer64 (#48):",
  {
    skip_if_not_installed("bit64", "4.8.0")

    empty_vec <- bit64::integer64(0L)
    expect_identical(shellsort(empty_vec, decreasing = decreasing), 0L)
    expect_identical(empty_vec, bit64::integer64(0L))

    keys <- bit64::integer64(0L)
    pos <- integer(0L)
    expect_identical(shellorder(keys, pos, decreasing = decreasing), 0L)
    expect_identical(keys, bit64::integer64(0L))
    expect_identical(pos, integer(0L))

    expect_identical(shellsortorder(keys, pos, decreasing = decreasing), 0L)
    expect_identical(keys, bit64::integer64(0L))
    expect_identical(pos, integer(0L))
  },
  decreasing = c(FALSE, TRUE)
)

patrick::with_parameters_test_that(
  "sorting generics dispatch to bit64 methods:",
  {
    skip_if_not_installed("bit64", "4.0.0")

    x <- bit64::as.integer64(c(3L, 1L, 2L, 1L))
    expected_sorted <- bit64::as.integer64(c(1L, 1L, 2L, 3L))
    xc <- clone(x)
    expect_identical(match.fun(fn)(xc), 0L)
    expect_identical(xc, expected_sorted)
  },
  fn = c("ramsort", "mergesort", "quicksort", "shellsort", "radixsort")
)

patrick::with_parameters_test_that(
  "ordering generics dispatch to bit64 methods:",
  {
    skip_if_not_installed("bit64", "4.0.0")

    x <- bit64::as.integer64(c(3L, 1L, 2L, 1L))
    expected_order <- c(2L, 4L, 3L, 1L)
    ic <- seq_along(x)
    expect_identical(match.fun(fn)(x, ic), 0L)
    expect_identical(ic, expected_order)
  },
  fn = c("ramorder", "mergeorder", "quickorder", "shellorder", "radixorder")
)

patrick::with_parameters_test_that(
  "sortorder generics dispatch to bit64 methods:",
  {
    skip_if_not_installed("bit64", "4.0.0")

    x <- bit64::as.integer64(c(3L, 1L, 2L, 1L))
    expected_sorted <- bit64::as.integer64(c(1L, 1L, 2L, 3L))
    expected_order <- c(2L, 4L, 3L, 1L)
    xc <- clone(x)
    ic <- seq_along(x)
    expect_identical(match.fun(fn)(xc, ic), 0L)
    expect_identical(xc, expected_sorted)
    expect_identical(ic, expected_order)
  },
  fn = c("ramsortorder", "mergesortorder", "quicksortorder", "shellsortorder", "radixsortorder")
)

test_that("metadata generics dispatch to bit64 methods", {
  skip_if_not_installed("bit64", "4.0.0")

  x_na <- bit64::as.integer64(c(1L, 2L, 2L, NA_integer_))
  expect_false(is.sorted(x_na))
  expect_identical(na.count(x_na), 1L)
  expect_identical(nvalid(x_na), 3L)
  expect_identical(nunique(x_na), 3L)
  expect_identical(nties(x_na), 2L)
})

test_that("generics without methods signal no applicable method", {
  x <- 1:3
  expect_error(keysortorder(x, seq_along(x)), "no applicable method")
  expect_error(nunique(x) <- 3L, "no applicable method")
  expect_error(nties(x) <- 0L, "no applicable method")
})
