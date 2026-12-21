test_that("get_length() returns underlying C vector length", {
  expect_identical(get_length(integer()), 0L)
  expect_identical(get_length(1:5), 5L)
  expect_identical(get_length(bit(0L)), 0L)
  expect_identical(get_length(bit(64L)), 2L)
  expect_identical(get_length(bitwhich(10L, 1:2)), 2L)
  expect_identical(get_length(bitwhich(10L, TRUE)), 1L)
  expect_identical(get_length(bitwhich(0L)), 0L)
})

test_that("bitwhich_representation() identifies all bitwhich representations", {
  expect_identical(bitwhich_representation(bitwhich(0L)), logical())
  expect_false(bitwhich_representation(bitwhich(10L, FALSE)))
  expect_true(bitwhich_representation(bitwhich(10L, TRUE)))
  expect_identical(bitwhich_representation(bitwhich(10L, 1:2)), 1L)
  expect_identical(bitwhich_representation(bitwhich(10L, -(2:1))), -1L)

  # Empty integer and non-integer inputs (#106)
  expect_identical(bitwhich_representation(integer()), logical())
  expect_identical(bitwhich_representation(logical()), logical())
  expect_error(
    bitwhich_representation(1.0),
    "non-implemented type in bitwhich_representation"
  )
  expect_error(
    bitwhich_representation("a"),
    "non-implemented type in bitwhich_representation"
  )
})

patrick::with_parameters_test_that(
  "still.identical() detects C-level identity for atomic types:",
  {
    alias <- x
    copied <- clone(x)
    expect_true(still.identical(x, alias))
    expect_false(still.identical(x, copied))
    expect_false(still.identical(x, x[1L]))
  },
  .cases = patrick::cases(
    logical = list(x = c(TRUE, FALSE, TRUE)),
    integer = list(x = 1:3),
    double = list(x = c(1, 2, 3)),
    complex = list(x = c(1 + 1i, 2 + 2i, 3 + 3i)),
    character = list(x = c("a", "b", "c")),
    raw = list(x = as.raw(1:3))
  )
)

test_that("still.identical() validates input types", {
  expect_error(still.identical(list(1L), list(1L)), "SEXP is not atomic vector")
  expect_error(still.identical(1L, 1), "vectors don't have identical type")
})

test_that("copy_vector() copies, strips attributes, optionally reverses/negates, and validates", {
  x_int <- factor(c("b", "a", "c"))
  c_int <- copy_vector(x_int)
  expect_identical(c_int, c(2L, 1L, 3L))
  expect_null(attributes(c_int))
  expect_false(still.identical(x_int, c_int))
  expect_identical(copy_vector(c(1L, 2L, 3L), revx = TRUE), c(-3L, -2L, -1L))
  expect_identical(copy_vector(c(NA_integer_, 1L), revx = TRUE), c(-1L, NA_integer_))

  x_dbl <- c(a = 1.5, b = -2.5, c = 3)
  c_dbl <- copy_vector(x_dbl)
  expect_identical(c_dbl, c(1.5, -2.5, 3))
  expect_null(attributes(c_dbl))
  expect_false(still.identical(x_dbl, c_dbl))
  expect_identical(copy_vector(x_dbl, revx = TRUE), c(-3, 2.5, -1.5))

  x_lgl <- c(a = TRUE, b = FALSE)
  c_lgl <- copy_vector(x_lgl)
  expect_identical(c_lgl, c(TRUE, FALSE))
  expect_null(attributes(c_lgl))
  expect_false(still.identical(x_lgl, c_lgl))
  expect_identical(copy_vector(c(TRUE, FALSE), revx = TRUE), c(TRUE, FALSE))
  expect_identical(copy_vector(c(FALSE, FALSE, TRUE), revx = TRUE), c(FALSE, TRUE, TRUE))
  expect_identical(copy_vector(logical(), revx = TRUE), logical())
  rev_lgl_na <- copy_vector(c(FALSE, TRUE, NA), revx = TRUE)
  expect_identical(rev_lgl_na, c(NA, FALSE, TRUE))
  expect_identical(as.integer(rev_lgl_na), c(NA_integer_, 0L, 1L))

  expect_error(copy_vector(list(1L)), "SEXP is not atomic vector")
  expect_error(copy_vector("a"), "non-implemented type in copy_vector")
  expect_error(copy_vector(1 + 1i), "non-implemented type in copy_vector")
  expect_error(copy_vector(as.raw(1L)), "non-implemented type in copy_vector")

  expect_identical(copy_vector(1:3, revx = 1L), c(-3L, -2L, -1L))
  expect_identical(copy_vector(1:3, revx = 0L), 1:3)
  expect_error(copy_vector(1:3, revx = NA), "revx must be scalar FALSE or TRUE")
  expect_error(copy_vector(1:3, revx = logical()), "revx must be scalar FALSE or TRUE")
  expect_error(copy_vector(1:3, revx = c(TRUE, FALSE)), "revx must be scalar FALSE or TRUE")
})

test_that("reverse_vector() reverses supported atomic types and validates inputs", {
  expect_identical(reverse_vector(1:4), 4:1)
  expect_identical(reverse_vector(c(1.5, 2.5, 3.5)), c(3.5, 2.5, 1.5))
  expect_identical(reverse_vector(c(TRUE, FALSE, TRUE)), c(TRUE, FALSE, TRUE))
  expect_identical(reverse_vector(c(TRUE, FALSE)), c(FALSE, TRUE))
  expect_identical(reverse_vector(integer()), integer())

  expect_error(reverse_vector(list(1L)), "SEXP is not atomic vector")
  expect_error(reverse_vector("a"), "non-implemented type in reverse_vector")
  expect_error(reverse_vector(1 + 1i), "non-implemented type in reverse_vector")
  expect_error(reverse_vector(as.raw(1L)), "non-implemented type in reverse_vector")
})

test_that("firstNA() finds first NA across atomic types and validates inputs", {
  expect_identical(firstNA(c(1L, NA_integer_, 3L, NA_integer_)), 2L)
  expect_identical(firstNA(1:3), 0L)
  expect_identical(firstNA(integer()), 0L)

  expect_identical(firstNA(c(1, 2, NA_real_, 4)), 3L)
  expect_identical(firstNA(c(1, 2, 3)), 0L)
  expect_identical(firstNA(c(1, NaN, 2)), 2L)
  expect_identical(firstNA(c(1, NaN, NA_real_)), 2L)
  expect_identical(firstNA(c(1, NA_real_, NaN)), 2L)
  expect_identical(firstNA(c(Inf, -Inf, NaN)), 3L)
  expect_identical(firstNA(c(Inf, -Inf, 0, -0)), 0L)
  expect_identical(firstNA(double()), 0L)

  expect_identical(firstNA(c(FALSE, NA, TRUE)), 2L)
  expect_identical(firstNA(c(FALSE, TRUE)), 0L)

  expect_error(firstNA("a"), "non-implemented type in firstNA")
  expect_error(firstNA(1 + 1i), "non-implemented type in firstNA")
  expect_error(firstNA(as.raw(1L)), "non-implemented type in firstNA")
})
