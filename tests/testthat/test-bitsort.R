bitsort_test_input <- function(num, na) {
  nums <- list(
    empty = integer(),
    desc_0_9 = 9:0,
    asc_0_9 = 0:9,
    desc_neg9_0 = 0:(-9),
    asc_neg9_0 = (-9):0,
    asc_neg4_4 = (-4):4,
    desc_neg4_4 = 4:(-4)
  )
  nas <- list(
    none = integer(),
    one_na = NA_integer_,
    two_na = c(NA_integer_, NA_integer_)
  )
  x <- c(nums[[num]], nas[[na]])
  set.seed(1)
  if (length(x) > 1L) {
    x <- sample(x)
  }
  x
}

bitsort_input_cases <- expand.grid(
  num = c(
    "empty", "desc_0_9", "asc_0_9", "desc_neg9_0",
    "asc_neg9_0", "asc_neg4_4", "desc_neg4_4"
  ),
  na = c("none", "one_na", "two_na"),
  stringsAsFactors = FALSE
)

patrick::with_parameters_test_that(
  "range and duplicate bit functions work:",
  {
    x <- bitsort_test_input(num, na)

    range_result <- suppressWarnings(as.integer(c(range(x, na.rm = TRUE), sum(is.na(x)))))
    expect_identical(range_na(x), range_result)

    range_nozero <- suppressWarnings(as.integer(c(
      range(x[is.na(x) | x != 0L], na.rm = TRUE),
      sum(is.na(x))
    )))
    expect_identical(attr(range_nanozero(x), "range_na"), range_nozero)

    expect_identical(bit_unique(x, na.rm = NA), unique(x, incomparables = FALSE))
    expect_identical(bit_unique(x, na.rm = FALSE), unique(x, incomparables = NA))
    expect_identical(bit_unique(x, na.rm = TRUE), unique(x[!is.na(x)]))

    expect_identical(bit_duplicated(x, na.rm = NA), as.bit(duplicated(x, incomparables = FALSE)))
    expect_identical(bit_duplicated(x, na.rm = FALSE), as.bit(duplicated(x, incomparables = NA)))
    expect_identical(bit_duplicated(x, na.rm = TRUE), as.bit(duplicated(x) | is.na(x)))

    expect_identical(bit_anyDuplicated(x, na.rm = NA), anyDuplicated(x, incomparables = FALSE))
    expect_identical(bit_anyDuplicated(x, na.rm = FALSE), anyDuplicated(x, incomparables = NA))
    expect_identical(
      bit_anyDuplicated(x, na.rm = TRUE),
      max(0L, head(which(is.na(x) | duplicated(x)), 1L))
    )

    expect_identical(bit_sumDuplicated(x, na.rm = NA), sum(duplicated(x, incomparables = FALSE)))
    expect_identical(bit_sumDuplicated(x, na.rm = FALSE), sum(duplicated(x, incomparables = NA)))
    expect_identical(
      bit_sumDuplicated(x, na.rm = TRUE),
      sum(duplicated(x, incomparables = NA)) + sum(is.na(x))
    )
  },
  .cases = bitsort_input_cases
)

patrick::with_parameters_test_that(
  "range_sortna, bit_sort, and bit_sort_unique work:",
  {
    x <- bitsort_test_input(num, na)

    expected <- range_sortna(x, na.last = na.last)
    expected[!is.na(expected)] <- 1L

    actual <- sort.int(x, na.last = na.last, method = "quick")
    r <- range_na(actual)
    r[4L] <- is.unsorted(x, na.rm = TRUE)
    actual[!is.na(actual)] <- 1L
    attr(actual, "range_sortna") <- r
    expect_identical(expected, actual)

    expect_identical(
      bit_sort_unique(x, na.last = na.last, has.dup = TRUE),
      sort.int(unique(x), na.last = na.last, method = "quick")
    )

    y <- unique(x)
    expect_identical(
      bit_sort_unique(y, na.last = na.last, has.dup = FALSE),
      sort.int(y, na.last = na.last, method = "quick")
    )

    expect_identical(
      bit_sort(x, na.last = na.last),
      sort.int(x, na.last = na.last, method = "quick")
    )
  },
  .cases = merge(bitsort_input_cases, data.frame(na.last = c(NA, FALSE, TRUE)), by = NULL)
)

make_napos_sample <- function(s, napos, has.dup, n = 6L) {
  set.seed(s)
  x <- 2L * sample(n, replace = TRUE)
  if (napos == -1L) {
    y <- c(NA_integer_, x)
  } else if (napos == 1L) {
    y <- c(x, NA_integer_)
  } else {
    y <- c(x[1:(n %/% 2L)], NA_integer_, x[(n %/% 2L + 1L):n])
  }
  if (!has.dup) {
    y <- unique(y)
  }
  y
}

patrick::with_parameters_test_that(
  "bit_sort() matches sort() across NA positions:",
  {
    for (s in 1:10) {
      y <- make_napos_sample(s, napos, has.dup)
      expect_identical(
        bit_sort(y, na.last = na.last, has.dup = has.dup),
        sort(y, na.last = na.last),
        info = sprintf("s=%d, y=c(%s)", s, toString(y))
      )
    }
  },
  .cases = expand.grid(
    napos = c(-1L, 0L, 1L),
    has.dup = c(TRUE, FALSE),
    na.last = c(NA, FALSE, TRUE)
  )
)

patrick::with_parameters_test_that(
  "bit_sort_unique() matches sort(unique()) across NA positions:",
  {
    for (s in 1:10) {
      y <- make_napos_sample(s, napos, has.dup)
      expected <- sort(unique(y), decreasing = decreasing, na.last = na.last)
      info <- sprintf("s=%d, y=c(%s)", s, toString(y))
      expect_identical(
        bit_sort_unique(y, decreasing = decreasing, na.last = na.last, has.dup = has.dup),
        expected,
        info = info
      )
      expect_identical(
        bit_sort_unique(
          y,
          decreasing = decreasing,
          na.last = na.last,
          has.dup = has.dup,
          range_na = range_na(y)
        ),
        expected,
        info = info
      )
    }
  },
  .cases = expand.grid(
    napos = c(-1L, 0L, 1L),
    has.dup = c(TRUE, FALSE),
    na.last = c(NA, FALSE, TRUE),
    decreasing = c(FALSE, TRUE)
  )
)

test_that("bit_setops work", {
  x = 1:5
  y = 2:6
  x_na = c(x, NA_integer_)
  y_na = c(y, NA_integer_)

  expect_identical(bit_setdiff(x, y), 1L)
  expect_identical(bit_setdiff(x_na, y), c(1L, NA_integer_))
  expect_identical(bit_setdiff(x, y_na), 1L)
  expect_identical(bit_setdiff(x_na, y_na), 1L)

  expect_identical(bit_symdiff(x, y), c(1L, 6L))
  expect_identical(bit_symdiff(x_na, y), c(1L, NA_integer_, 6L))
  expect_identical(bit_symdiff(x, y_na), c(1L, 6L, NA_integer_))
  expect_identical(bit_symdiff(x_na, y_na), c(1L, 6L))

  expect_identical(bit_intersect(x, y), 2:5)
  expect_identical(bit_intersect(x_na, y), 2:5)
  expect_identical(bit_intersect(x, y_na), 2:5)
  expect_identical(bit_intersect(x_na, y_na), c(2:5, NA_integer_))

  expect_identical(bit_union(x, y), 1:6)
  expect_identical(bit_union(x_na, y), c(1:5, NA_integer_, 6L))
  expect_identical(bit_union(x, y_na), c(1:6, NA_integer_))
  expect_identical(bit_union(x_na, y_na), c(1:5, NA_integer_, 6L))

  expect_false(bit_setequal(x, y))
  expect_false(bit_setequal(x_na, y))
  expect_false(bit_setequal(x, y_na))
  expect_false(bit_setequal(x_na, y_na))
  expect_true(bit_setequal(x, x))
  expect_true(bit_setequal(x_na, x_na))

  expect_identical(bit_rangediff(c(1L, 6L), c(3L, 4L)), c(1:2, 5:6))
  expect_identical(bit_rangediff(c(1L, 6L), c(3L, 4L), revx=TRUE), -(6:1))
  expect_identical(bit_rangediff(c(1L, 6L), c(3L, 4L), revy=TRUE), 1:6)
  expect_identical(bit_rangediff(c(1L, 6L), c(3L, 4L), revx=TRUE, revy=TRUE), -c(6:5, 2:1))
  expect_identical(bit_rangediff(c(6L, 1L), c(3L, 4L), revx=TRUE), -(1:6))
  expect_identical(bit_rangediff(c(6L, 1L), c(3L, 4L), revy=TRUE), 6:1)
  expect_identical(bit_rangediff(c(6L, 1L), c(3L, 4L), revx=TRUE, revy=TRUE), -c(1:2, 5:6))
})

test_that("bitsort works", {
  expect_identical(bitsort(c(2L, 0L, 1L, NA, 2L)), c(0:2, 2L))
  expect_identical(bitsort(c(2L, 0L, 1L, NA, 2L), na.last=TRUE), c(0:2, 2L, NA))
})

patrick::with_parameters_test_that(
  "bit_in() matches %in%:",
  {
    x <- if (x_na) c(1:5, NA_integer_) else 1:5
    y <- if (y_na) c(3:6, NA_integer_) else 3:6
    expect_identical(bit_in(x, y), as.bit(x %in% y))
    expect_identical(bit_in(y, x), as.bit(y %in% x))
  },
  .cases = expand.grid(x_na = c(FALSE, TRUE), y_na = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "range_sortna(decreasing = TRUE) works (#49):",
  {
    inputs <- list(
      empty = integer(),
      single_na = NA_integer_,
      two_nas = c(NA_integer_, NA_integer_),
      scalar = 1L,
      desc = c(2L, 1L, 0L),
      desc_dup = c(2L, 2L, 1L, 0L),
      asc = c(0L, 1L, 2L),
      unsorted = c(0L, 2L, 1L),
      desc_with_na = c(2L, NA_integer_, 1L, 0L),
      asc_with_na = c(0L, NA_integer_, 1L, 2L),
      unsorted_with_nas = c(NA_integer_, 3L, 1L, 2L, NA_integer_),
      desc_dup_with_na = c(3L, 2L, NA_integer_, 2L, 1L)
    )
    x <- inputs[[input]]
    non_na <- x[!is.na(x)]
    res <- range_sortna(x, decreasing = TRUE, na.last = na.last)
    r <- attr(res, "range_sortna")

    if (is.na(na.last)) {
      expected_vals <- non_na
      expected_na <- 0L
    } else if (na.last) {
      expected_vals <- c(non_na, rep(NA_integer_, sum(is.na(x))))
      expected_na <- sum(is.na(x))
    } else {
      expected_vals <- c(rep(NA_integer_, sum(is.na(x))), non_na)
      expected_na <- sum(is.na(x))
    }
    expected_range <- if (length(non_na)) range(non_na) else c(NA_integer_, NA_integer_)
    expected_unsorted <- as.integer(is.unsorted(rev(non_na)))

    expect_identical(as.vector(res), expected_vals)
    expect_identical(r, c(expected_range, expected_na, expected_unsorted))
  },
  .cases = expand.grid(
    input = c(
      "empty", "single_na", "two_nas", "scalar", "desc", "desc_dup",
      "asc", "unsorted", "desc_with_na", "asc_with_na",
      "unsorted_with_nas", "desc_dup_with_na"
    ),
    na.last = c(NA, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
)

test_that("range_sortna() handles factors and validates arguments (#49)", {
  expect_identical(
    attr(range_sortna(factor(c("b", "a")), decreasing = TRUE), "range_sortna"),
    c(1L, 2L, 0L, 0L)
  )

  expect_error(range_sortna("a"), "x must be integer")
  expect_error(range_sortna(1:3, decreasing = NA), "decreasing must be scalar FALSE or TRUE")
  expect_error(range_sortna(1:3, decreasing = logical()), "decreasing must be scalar FALSE or TRUE")
  expect_error(
    range_sortna(1:3, decreasing = c(TRUE, FALSE)),
    "decreasing must be scalar FALSE or TRUE"
  )
  expect_error(range_sortna(1:3, decreasing = "bad"), "decreasing must be scalar FALSE or TRUE")
})
