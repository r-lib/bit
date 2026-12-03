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
