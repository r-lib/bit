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
  c(nums[[num]], nas[[na]])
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
  "range and duplicate bit functions work",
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
  "range_sortna, bit_sort, and bit_sort_unique work",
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
  withr::local_seed(s)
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
  "bit_sort() matches sort() across NA positions",
  {
    y <- make_napos_sample(s, napos, has.dup)
    expect_identical(
      bit_sort(y, na.last = na.last, has.dup = has.dup),
      sort(y, na.last = na.last)
    )
  },
  .cases = expand.grid(
    s = 1:10,
    napos = c(-1L, 0L, 1L),
    has.dup = c(TRUE, FALSE),
    na.last = c(NA, FALSE, TRUE)
  )
)

patrick::with_parameters_test_that(
  "bit_sort_unique() matches sort(unique()) across NA positions",
  {
    y <- make_napos_sample(s, napos, has.dup)
    expected <- sort(unique(y), decreasing = decreasing, na.last = na.last)
    expect_identical(
      bit_sort_unique(y, decreasing = decreasing, na.last = na.last, has.dup = has.dup),
      expected
    )
    expect_identical(
      bit_sort_unique(
        y,
        decreasing = decreasing,
        na.last = na.last,
        has.dup = has.dup,
        range_na = range_na(y)
      ),
      expected
    )
  },
  .cases = expand.grid(
    s = 1:10,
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
  expect_identical(bit_intersect(1:100, 1:5), 1:5)
  expect_identical(bit_intersect(1:5, 1:100), 1:5)
  expect_identical(
    bit_intersect(c(1:100, NA_integer_), c(2L, 4L, NA_integer_)),
    c(2L, 4L, NA_integer_)
  )
  expect_identical(
    bit_intersect(c(2L, 4L, NA_integer_), c(1:100, NA_integer_)),
    c(2L, 4L, NA_integer_)
  )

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

patrick::with_parameters_test_that(
  "bit_sort_unique() and bit_sort() handle word multiples and empty interior words:",
  {
    x <- c(1L, 32L, hi - 1L, hi, 1L)
    expect_identical(bit_sort_unique(x), c(1L, 32L, hi - 1L, hi))
    expect_identical(bit_sort_unique(x, decreasing = TRUE), c(hi, hi - 1L, 32L, 1L))
    expect_identical(bit_sort(x), sort(x))
  },
  hi = c(64L, 70L)
)

patrick::with_parameters_test_that(
  "bit_rangediff() handles word multiples, full excluded words, and rev flags:",
  {
    y_excl <- c(1L, 33L:64L)
    rx <- if (rx_dir == "asc") c(1L, hi) else c(hi, 1L)
    seq_rx <- seq.int(rx[1L], rx[2L])
    x_vals <- if (revx) rev(-seq_rx) else seq_rx
    y_vals <- if (revy) -y_excl else y_excl
    expect_identical(
      bit_rangediff(rx, y_excl, revx = revx, revy = revy),
      setdiff(x_vals, y_vals)
    )
  },
  .cases = expand.grid(
    hi = c(64L, 70L),
    rx_dir = c("asc", "desc"),
    revx = c(FALSE, TRUE),
    revy = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  )
)

test_that("bit_sort_unique and bit_rangediff exact allocation handle edge cases", {
  expect_identical(bit_rangediff(c(1L, 5L), 1:5), integer())
  expect_identical(bit_rangediff(c(1L, 64L), 1:64), integer())
  expect_identical(bit_rangediff(c(64L, 1L), 1:64, revx = TRUE, revy = TRUE), integer())
  expect_identical(bit_rangediff(c(1L, 10L), rep(100L, 5L)), 1:10)

  x_dup <- c(NA_integer_, rep(1:10, 50L), NA_integer_)
  expect_identical(bit_sort_unique(x_dup, na.last = NA), 1:10)
  expect_identical(bit_sort_unique(x_dup, na.last = TRUE), c(1:10, NA_integer_))
  expect_identical(bit_sort_unique(x_dup, na.last = FALSE), c(NA_integer_, 1:10))
  expect_identical(bit_sort_unique(x_dup, decreasing = TRUE, na.last = TRUE), c(10:1, NA_integer_))
  expect_identical(bit_sort_unique(x_dup, decreasing = TRUE, na.last = FALSE), c(NA_integer_, 10:1))
})

test_that("bitsort works", {
  expect_identical(bitsort(c(2L, 0L, 1L, NA, 2L)), c(0:2, 2L))
  expect_identical(bitsort(c(2L, 0L, 1L, NA, 2L), na.last=TRUE), c(0:2, 2L, NA))
})

patrick::with_parameters_test_that(
  "bit_in() matches %in%",
  {
    x <- if (x_na) c(1:5, NA_integer_) else 1:5
    y <- if (y_na) c(3:6, NA_integer_) else 3:6
    expect_identical(bit_in(x, y), as.bit(x %in% y))
    expect_identical(bit_in(y, x), as.bit(y %in% x))
  },
  .cases = expand.grid(x_na = c(FALSE, TRUE), y_na = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "range_sortna(decreasing = TRUE) works",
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

patrick::with_parameters_test_that(
  "sorting algorithms work on large and edge-case inputs",
  withr::with_seed(42L, {
    fun <- match.fun(fn)
    x_large <- c(NA_integer_, sample.int(25L, 80L, replace = TRUE), NA_integer_)
    expected <- sort.int(x_large, na.last = na.last, method = "quick")
    expect_identical(fun(x_large, na.last = na.last), expected)

    all_na <- c(NA_integer_, NA_integer_)
    exp_na <- if (is.na(na.last)) integer() else all_na
    expect_identical(fun(integer(), na.last = na.last), integer())
    expect_identical(fun(all_na, na.last = na.last), exp_na)
    expect_identical(fun(1:5, na.last = na.last), 1:5)
  }),
  .cases = expand.grid(
    fn = c("quicksort2", "quicksort3", "countsort", "bitsort"),
    na.last = c(NA, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
)

patrick::with_parameters_test_that(
  "bitsort() works across recursion depths and na.last",
  withr::with_seed(42L, {
    x_wide <- c(NA_integer_, rep(sample.int(45L), 3L), NA_integer_)
    exp_wide <- sort.int(x_wide, na.last = na.last, method = "quick")
    expect_identical(bitsort(x_wide, na.last = na.last, depth = depth), exp_wide)
  }),
  .cases = expand.grid(depth = 1:3, na.last = c(NA, FALSE, TRUE))
)

test_that("bit_sort() sorts inputs across range sizes and densities and validates arguments", {
  withr::local_seed(1L)
  expect_error(bit_sort(1:3, decreasing = TRUE), "decreasing=TRUE not implemented")
  expect_identical(bit_sort(1:10), 1:10)

  # Small sparse range
  x_small_sparse <- c(200L, 1L, 100L, 50L, NA_integer_)
  expect_identical(bit_sort(x_small_sparse, na.last = FALSE), c(NA_integer_, 1L, 50L, 100L, 200L))

  # Wide, very sparse range
  x_big_sparse <- c(100000L, 1L, 50000L, 25000L)
  expect_identical(bit_sort(x_big_sparse), c(1L, 25000L, 50000L, 100000L))

  # Wide, moderately dense range
  x_mid <- c(1L, 70000L, sample.int(70000L, 5000L, replace = TRUE))
  expect_identical(bit_sort(x_mid), sort.int(x_mid, method = "quick"))

  # Wide, dense range
  x_dense <- c(1L, 70000L, sample.int(70000L, 20000L, replace = TRUE))
  expect_identical(bit_sort(x_dense), sort.int(x_dense, method = "quick"))
})

patrick::with_parameters_test_that(
  "sparse bit_sort() matches sort() and does not mutate .Random.seed:",
  {
    withr::local_preserve_seed()
    if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      invisible(runif(1L))
    }
    imax <- .Machine$integer.max
    sparse_cases <- list(
      small_sparse = c(200L, 1L, 100L, 50L, 100L, NA_integer_, NA_integer_),
      wide_sparse = c(1000000L, -500000L, 1000000L, 0L, NA_integer_, 42L),
      huge_range = c(imax, -imax, 0L, NA_integer_, 0L, -imax, imax)
    )
    x <- sparse_cases[[case_name]]
    seed_before <- .Random.seed
    res <- bit_sort(x, na.last = na.last)
    expect_identical(.Random.seed, seed_before)
    expect_identical(res, sort(x, na.last = na.last))
  },
  .cases = expand.grid(
    case_name = c("small_sparse", "wide_sparse", "huge_range"),
    na.last = c(NA, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
)

patrick::with_parameters_test_that(
  "bit_sort_unique() handles huge integer ranges",
  {
    x_huge <- c(.Machine$integer.max, 0L, -.Machine$integer.max, 0L, NA_integer_)
    x_in <- if (has.dup) x_huge else unique(x_huge)
    expect_identical(
      bit_sort_unique(x_in, decreasing = decreasing, na.last = na.last, has.dup = has.dup),
      sort(unique(x_in), decreasing = decreasing, na.last = na.last)
    )
  },
  .cases = expand.grid(
    decreasing = c(FALSE, TRUE),
    na.last = c(NA, FALSE, TRUE),
    has.dup = c(TRUE, FALSE)
  )
)

test_that("bit_sort_unique() handles multi-word decreasing results", {
  withr::local_seed(1L)
  x_wide <- sample.int(70L)
  expect_identical(bit_sort_unique(x_wide, decreasing = TRUE), 70:1)
})

patrick::with_parameters_test_that(
  "bit_sort_unique() matches sort(unique()) on sparse and dense inputs",
  {
    inputs <- list(
      very_sparse = c(1L, 100000000L),
      sparse_dup_na = c(100000000L, 1L, 100000000L, 50000L, NA_integer_),
      below_threshold = c(1000L, 1L, 500L, NA_integer_),
      dense_boundary = c(64L, 1L, 32L, 64L, NA_integer_)
    )
    x_in <- inputs[[input]]
    if (!has.dup) {
      x_in <- unique(x_in)
    }
    expected <- sort(unique(x_in), decreasing = decreasing, na.last = na.last)
    expect_identical(
      bit_sort_unique(x_in, decreasing = decreasing, na.last = na.last, has.dup = has.dup),
      expected
    )
    expect_identical(
      bit_sort_unique(
        x_in,
        decreasing = decreasing,
        na.last = na.last,
        has.dup = has.dup,
        range_na = range_na(x_in)
      ),
      expected
    )
  },
  .cases = expand.grid(
    input = c("very_sparse", "sparse_dup_na", "below_threshold", "dense_boundary"),
    decreasing = c(FALSE, TRUE),
    na.last = c(NA, FALSE, TRUE),
    has.dup = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )
)

test_that("bit_in() handles empty, sparse, and long inputs", {
  expect_identical(as.logical(bit_in(integer(), 1:5)), logical())
  expect_identical(as.logical(bit_in(1:3, integer())), rep(FALSE, 3L))
  expect_identical(as.logical(bit_in(c(NA_integer_, NA_integer_), NA_integer_)), c(TRUE, TRUE))
  expect_identical(bit_in(c(1L, 1000L), c(1L, 500L), retFUN = as.logical), c(TRUE, FALSE))

  x_long <- c(NA_integer_, 1:40, 100L)
  t_short <- c(NA_integer_, 5L, 20L, 35L)
  expect_identical(as.logical(bit_in(x_long, t_short)), x_long %in% t_short)
  expect_identical(as.logical(bit_in(x_long, c(5L, 20L, 35L))), x_long %in% c(5L, 20L, 35L))

  # Shorter long x matched against longer table starting with NA
  t_long <- c(NA_integer_, 1:50, 200L)
  expect_identical(as.logical(bit_in(x_long, t_long)), x_long %in% t_long)
  expect_identical(as.logical(bit_in(1:40, 1:50)), (1:40) %in% (1:50))
})

test_that("bit_unique/duplicated/anyDuplicated/sumDuplicated cover duplicates, range_na, sparse", {
  x_dup <- c(2L, 1L, 2L, 3L, 1L, NA_integer_, NA_integer_)
  r_dup <- range_na(x_dup)

  expect_identical(bit_unique(x_dup, na.rm = NA, range_na = r_dup), unique(x_dup))
  expect_identical(bit_unique(x_dup, na.rm = TRUE, range_na = r_dup), c(2L, 1L, 3L))
  expect_identical(
    bit_unique(x_dup, na.rm = FALSE, range_na = r_dup),
    unique(x_dup, incomparables = NA)
  )

  expect_identical(
    as.logical(bit_duplicated(x_dup, na.rm = NA, range_na = r_dup)),
    duplicated(x_dup)
  )
  expect_identical(
    as.logical(bit_duplicated(x_dup, na.rm = TRUE, range_na = r_dup)),
    duplicated(x_dup) | is.na(x_dup)
  )
  expect_identical(
    as.logical(bit_duplicated(x_dup, na.rm = FALSE, range_na = r_dup)),
    duplicated(x_dup, incomparables = NA)
  )

  expect_identical(bit_anyDuplicated(x_dup, na.rm = NA, range_na = r_dup), 3L)
  expect_identical(bit_anyDuplicated(x_dup, na.rm = TRUE, range_na = r_dup), 3L)
  expect_identical(bit_anyDuplicated(x_dup, na.rm = FALSE, range_na = r_dup), 3L)

  expect_identical(bit_sumDuplicated(x_dup, na.rm = NA, range_na = r_dup), 3L)
  expect_identical(bit_sumDuplicated(x_dup, na.rm = TRUE, range_na = r_dup), 4L)
  expect_identical(bit_sumDuplicated(x_dup, na.rm = FALSE, range_na = r_dup), 2L)

  # Sparse values spanning a wide range
  x_sparse <- c(1000L, 1L, 1000L, NA_integer_, NA_integer_)
  expect_identical(bit_unique(x_sparse, na.rm = NA), unique(x_sparse))
  expect_identical(bit_unique(x_sparse, na.rm = TRUE), c(1000L, 1L))
  expect_identical(bit_unique(x_sparse, na.rm = FALSE), unique(x_sparse, incomparables = NA))

  expect_identical(as.logical(bit_duplicated(x_sparse, na.rm = NA)), duplicated(x_sparse))
  expect_identical(
    as.logical(bit_duplicated(x_sparse, na.rm = TRUE)),
    duplicated(x_sparse) | is.na(x_sparse)
  )
  expect_identical(
    as.logical(bit_duplicated(x_sparse, na.rm = FALSE)),
    duplicated(x_sparse, incomparables = NA)
  )

  expect_identical(bit_anyDuplicated(x_sparse, na.rm = NA), 3L)
  expect_identical(bit_anyDuplicated(x_sparse, na.rm = TRUE), 3L)
  expect_identical(bit_anyDuplicated(x_sparse, na.rm = FALSE), 3L)

  expect_identical(bit_sumDuplicated(x_sparse, na.rm = NA), 2L)
  expect_identical(bit_sumDuplicated(x_sparse, na.rm = TRUE), 3L)
  expect_identical(bit_sumDuplicated(x_sparse, na.rm = FALSE), 1L)
})

patrick::with_parameters_test_that(
  "bit_anyDuplicated() sparse fallback handles duplicates and NAs (#110):",
  {
    expect_identical(bit_anyDuplicated(x, na.rm = TRUE), expected_true)
    expect_identical(bit_anyDuplicated(x, na.rm = FALSE), expected_false)
    expect_identical(bit_anyDuplicated(x, na.rm = NA), expected_na)
  },
  .cases = patrick::cases(
    only_dup = list(
      x = c(1L, 1000L, 1L),
      expected_true = 3L,
      expected_false = 3L,
      expected_na = 3L
    ),
    only_one_na = list(
      x = c(1L, 1000L, NA_integer_),
      expected_true = 3L,
      expected_false = 0L,
      expected_na = 0L
    ),
    only_two_nas = list(
      x = c(1L, NA_integer_, 1000L, NA_integer_),
      expected_true = 2L,
      expected_false = 0L,
      expected_na = 4L
    ),
    dup_before_na = list(
      x = c(1L, 1000L, 1L, NA_integer_),
      expected_true = 3L,
      expected_false = 3L,
      expected_na = 3L
    ),
    na_before_dup = list(
      x = c(1L, NA_integer_, 1000L, 1L),
      expected_true = 2L,
      expected_false = 4L,
      expected_na = 4L
    ),
    neither = list(
      x = c(1L, 1000L, 500L),
      expected_true = 0L,
      expected_false = 0L,
      expected_na = 0L
    )
  )
)

test_that("bit setops handle sparse inputs and interior setequal mismatches", {
  # Sparse values spanning a wide range
  expect_identical(bit_union(c(1L, 1000L), c(1L, 500L)), c(1L, 1000L, 500L))
  expect_identical(bit_intersect(c(1L, 1000L), c(1L, 500L)), 1L)
  expect_identical(bit_setdiff(c(1L, 1000L), c(1L, 500L)), 1000L)
  expect_identical(bit_symdiff(c(1L, 1000L), c(1L, 500L)), c(1000L, 500L))
  expect_true(bit_setequal(c(1L, 2000L), c(2000L, 1L)))

  # Same endpoints and NA presence, but different interior elements
  expect_false(bit_setequal(c(1L, 2L, 5L), c(1L, 3L, 5L)))
  expect_false(bit_setequal(c(1L, 2L, 5L, NA_integer_), c(1L, 3L, 5L, NA_integer_)))
})

test_that("bit_rangediff() handles long ranges, reversals, and sparse inputs", {
  y <- c(3L, 4L, 35L, 68L)
  expect_identical(bit_rangediff(c(1L, 70L), y), setdiff(1:70, y))
  expect_identical(bit_rangediff(c(70L, 1L), y), setdiff(70:1, y))
  expect_identical(bit_rangediff(c(1L, 70L), y, revx = TRUE), setdiff(-(70:1), y))
  expect_identical(bit_rangediff(c(1L, 70L), y, revy = TRUE), setdiff(1:70, -y))
  expect_identical(bit_rangediff(c(1L, 70L), y, revx = TRUE, revy = TRUE), setdiff(-(70:1), -y))
  expect_identical(bit_rangediff(c(70L, 1L), y, revx = TRUE), setdiff(-(1:70), y))
  expect_identical(bit_rangediff(c(70L, 1L), y, revy = TRUE), setdiff(70:1, -y))
  expect_identical(bit_rangediff(c(70L, 1L), y, revx = TRUE, revy = TRUE), setdiff(-(1:70), -y))

  # Sparse values spanning a wide range
  expect_identical(bit_rangediff(c(1L, 200L), c(10L, 50L)), setdiff(1:200, c(10L, 50L)))
  expect_identical(bit_rangediff(c(200L, 1L), c(10L, 50L)), setdiff(200:1, c(10L, 50L)))

  imax <- .Machine$integer.max
  expect_error(bit_rangediff(c(-imax, imax), 1L), "range length exceeds")
  expect_error(bit_rangediff(c(NA_integer_, 5L), 1L), "rx must not contain NA")
  expect_error(bit_rangediff(c(1L, NA_integer_), 1L), "rx must not contain NA")
  expect_identical(bit_rangediff(c(imax - 200L, imax), imax), (imax - 200L):(imax - 1L))

  # Sparse fallback drops NAs cleanly (no -NA_INTEGER UB when revy = TRUE) (#124)
  expect_identical(bit_rangediff(c(1L, 1000L), NA_integer_, revy = TRUE), 1:1000)
  expect_identical(
    bit_rangediff(c(1L, 1000L), c(NA_integer_, -5L, -2L, NA_integer_), revy = TRUE),
    setdiff(1:1000, c(2L, 5L))
  )
})

test_that("bit_rangediff() extracts endpoints from ri() objects (#109)", {
  r <- ri(2L, 6L, 10L)
  expect_identical(bit_rangediff(r, c(3L, 4L)), c(2L, 5L, 6L))
  expect_identical(bit_rangediff(ri(2L, 6L), c(3L, 4L)), c(2L, 5L, 6L))
  expect_identical(bit_rangediff(r, c(3L, 4L), revx = TRUE), -(6:2))
  expect_identical(bit_rangediff(r, c(3L, 4L), revy = TRUE), 2:6)
  expect_identical(bit_rangediff(r, c(3L, 4L), revx = TRUE, revy = TRUE), c(-6L, -5L, -2L))

  # Large ri() exercising the sparse fallback path (d < 1/64)
  r_large <- ri(2L, 200L, 500L)
  y_sparse <- c(10L, 50L)
  expect_identical(bit_rangediff(r_large, y_sparse), setdiff(2:200, y_sparse))
  expect_identical(bit_rangediff(ri(2L, 200L), y_sparse), setdiff(2:200, y_sparse))
  expect_identical(bit_rangediff(r_large, y_sparse, revx = TRUE), -(200:2))
  expect_identical(
    bit_rangediff(r_large, y_sparse, revx = TRUE, revy = TRUE),
    setdiff(-(200:2), -y_sparse)
  )
})

patrick::with_parameters_test_that(
  "unary bitsort functions validate non-integer x",
  expect_error(match.fun(fn)(1), "x must be integer"),
  fn = c(
    "range_na", "range_nanozero", "quicksort2", "quicksort3", "countsort", "bitsort",
    "bit_sort", "bit_sort_unique", "bit_unique", "bit_duplicated",
    "bit_anyDuplicated", "bit_sumDuplicated"
  )
)

patrick::with_parameters_test_that(
  "binary bit setops validate non-integer x and y",
  {
    fun <- match.fun(fn)
    expect_error(fun(1, 1L), "x must be integer")
    expect_error(fun(1L, 1), "y must be integer")
  },
  fn = c("bit_union", "bit_intersect", "bit_setdiff", "bit_symdiff", "bit_setequal")
)

test_that("bit_in() and bit_rangediff() validate non-integer arguments", {
  expect_error(bit_in(1, 1L), "x must be integer")
  expect_error(bit_in(1L, 1), "table must be integer")
  expect_error(bit_rangediff(c(1L, 5L), 1), "y must be integer")
})

patrick::with_parameters_test_that(
  "bit setops handle empty and all-NA inputs",
  {
    expect_identical(bit_union(x, y), union(x, y))
    expect_identical(bit_intersect(x, y), intersect(x, y))
    expect_identical(bit_setdiff(x, y), setdiff(x, y))
    expect_identical(bit_symdiff(x, y), symdiff(x, y))
    expect_identical(bit_setequal(x, y), setequal(x, y))
  },
  .cases = patrick::cases(
    both_empty = list(x = integer(), y = integer()),
    x_empty = list(x = integer(), y = 1:3),
    y_empty = list(x = 1:3, y = integer()),
    both_na = list(x = NA_integer_, y = c(NA_integer_, NA_integer_)),
    x_na = list(x = NA_integer_, y = 1:3),
    y_na = list(x = 1:3, y = NA_integer_),
    empty_na = list(x = integer(), y = NA_integer_)
  )
)

patrick::with_parameters_test_that(
  "bit setops handle NA with disjoint non-NA ranges (#76):",
  {
    x <- if (x_na) c(1L, NA_integer_, 2L, 1L) else c(1L, 2L, 1L)
    y <- if (y_na) c(10L, NA_integer_, 11L, 10L) else c(10L, 11L, 10L)

    expect_identical(bit_union(x, y), union(x, y))
    expect_identical(bit_intersect(x, y), intersect(x, y))
    expect_identical(bit_setdiff(x, y), setdiff(x, y))
    expect_identical(bit_symdiff(x, y), symdiff(x, y))
    expect_identical(bit_setequal(x, y), setequal(x, y))
  },
  .cases = expand.grid(x_na = c(FALSE, TRUE), y_na = c(FALSE, TRUE))
)

test_that("bitsort functions reject NA and non-scalar boolean flags (#131)", {
  expect_error(bit_sort(1:3, decreasing = NA), "decreasing must be scalar FALSE or TRUE")
  expect_error(bit_sort(1:3, has.dup = NA), "has.dup must be scalar FALSE or TRUE")
  expect_error(bit_sort_unique(1:3, decreasing = NA), "decreasing must be scalar FALSE or TRUE")
  expect_error(bit_sort_unique(1:3, has.dup = NA), "has.dup must be scalar FALSE or TRUE")
  expect_error(
    bit_sort_unique(1:3, decreasing = logical()),
    "decreasing must be scalar FALSE or TRUE"
  )
  expect_error(bit_rangediff(c(1L, 5L), 2L, revx = NA), "revx must be scalar FALSE or TRUE")
  expect_error(bit_rangediff(c(1L, 5L), 2L, revy = NA), "revy must be scalar FALSE or TRUE")
  expect_error(bit_rangediff(c(1L, 1000L), 2L, revx = NA), "revx must be scalar FALSE or TRUE")
  expect_error(bit_rangediff(c(1L, 1000L), 2L, revy = NA), "revy must be scalar FALSE or TRUE")
})

test_that("countsort() guards against range overflow without signed UB (#125)", {
  expect_error(countsort(c(2147483647L, 0L)), "range too large for countsort", fixed = TRUE)
  expect_error(countsort(c(0L, -2147483647L)), "range too large for countsort", fixed = TRUE)
  expect_error(
    countsort(c(2147483647L, -2147483647L)),
    "range too large for countsort",
    fixed = TRUE
  )
  expect_identical(countsort(c(2147483647L, 2147483646L)), c(2147483646L, 2147483647L))
  expect_identical(countsort(c(-2147483646L, -2147483647L)), c(-2147483647L, -2147483646L))
})

patrick::with_parameters_test_that(
  "range_na bounds are checked in bit unique/duplicated (#108):",
  {
    fun <- match.fun(fn)
    expect_error(
      fun(c(1L, 50000000L), na.rm = na_rm, range_na = c(1L, 10L, 0L)),
      "value out of range_na bounds",
      fixed = TRUE
    )
    expect_error(
      fun(c(-50000000L, 5L), na.rm = na_rm, range_na = c(1L, 10L, 0L)),
      "value out of range_na bounds",
      fixed = TRUE
    )
    expect_error(
      fun(c(1L, .Machine$integer.max), na.rm = na_rm, range_na = c(-10L, 10L, 0L)),
      "value out of range_na bounds",
      fixed = TRUE
    )
  },
  .cases = expand.grid(
    fn = c("bit_unique", "bit_duplicated", "bit_anyDuplicated", "bit_sumDuplicated"),
    na_rm = c(NA, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
)

test_that("range_na bounds are checked in bit_sort_unique and empty range_na (#108)", {
  r_small <- c(1L, 10L, 0L)
  expect_error(
    bit_sort_unique(c(1L, 50000000L), range_na = r_small),
    "value out of range_na bounds",
    fixed = TRUE
  )
  expect_error(
    bit_sort_unique(c(-50000000L, 5L), range_na = r_small),
    "value out of range_na bounds",
    fixed = TRUE
  )
  expect_error(
    bit_sort_unique(c(1L, 50000000L), decreasing = TRUE, range_na = r_small),
    "value out of range_na bounds",
    fixed = TRUE
  )
  expect_error(
    bit_sort_unique(c(-50000000L, 5L), decreasing = TRUE, range_na = r_small),
    "value out of range_na bounds",
    fixed = TRUE
  )
  expect_error(
    bit_sort_unique(c(1L, .Machine$integer.max), range_na = c(-10L, 10L, 0L)),
    "value out of range_na bounds",
    fixed = TRUE
  )
  expect_error(
    bit_duplicated(c(1L, 2L), range_na = c(NA_integer_, NA_integer_, 0L)),
    "value out of range_na bounds",
    fixed = TRUE
  )
})

patrick::with_parameters_test_that(
  "malformed range_na arguments are rejected (#108):",
  {
    fun <- match.fun(fn)
    expect_error(
      fun(1:3, range_na = 1:2),
      "range_na must be an integer vector of length 3",
      fixed = TRUE
    )
    expect_error(
      fun(1:3, range_na = c(1L, 3L, -1L)),
      "range_na[3] must be a non-negative integer",
      fixed = TRUE
    )
    expect_error(
      fun(1:3, range_na = c(1L, 3L, NA_integer_)),
      "range_na[3] must be a non-negative integer",
      fixed = TRUE
    )
    expect_error(
      fun(1:3, range_na = c(NA_integer_, 1L, 0L)),
      "range_na[2] must be NA when range_na[1] is NA",
      fixed = TRUE
    )
    expect_error(
      fun(1:3, range_na = c(1L, NA_integer_, 0L)),
      "range_na[1] must be NA when range_na[2] is NA",
      fixed = TRUE
    )
    expect_error(
      fun(1:3, range_na = c(10L, 1L, 0L)),
      "range_na[1] must be <= range_na[2]",
      fixed = TRUE
    )
  },
  fn = c(
    "bit_sort_unique", "bit_unique", "bit_duplicated", "bit_anyDuplicated", "bit_sumDuplicated"
  )
)

patrick::with_parameters_test_that(
  "deterministic integer sorting functions do not mutate .Random.seed (#132):",
  {
    withr::local_preserve_seed()
    if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      invisible(runif(1L))
    }
    x_dup <- c(NA_integer_, rep(50:1, 3L), NA_integer_)
    x_sparse_dup <- c(NA_integer_, rep(50:1 * 10000L, 3L), NA_integer_)
    x_uniq <- c(NA_integer_, 100:1 * 10000L)
    # Wide moderate-density input (nr > 65536, 0.03125 <= d <= 0.25) with > 32 duplicates
    # so bit_sort() takes the C_R_bit_sort + int_quicksort3 path.
    x_mid <- c(NA_integer_, 1L, 70000L, rep(2000:1, 2L), NA_integer_)

    seed_before <- .Random.seed
    res <- switch(fn,
      quicksort2 = quicksort2(x_dup, na.last = na.last),
      quicksort3 = quicksort3(x_dup, na.last = na.last),
      bitsort = bitsort(x_dup, na.last = na.last),
      bit_sort = bit_sort(x_mid, na.last = na.last),
      bit_sort_unique_dup = bit_sort_unique(x_sparse_dup, na.last = na.last, has.dup = TRUE),
      bit_sort_unique_nodup = bit_sort_unique(x_uniq, na.last = na.last, has.dup = FALSE)
    )
    expected <- switch(fn,
      quicksort2 = sort(x_dup, na.last = na.last),
      quicksort3 = sort(x_dup, na.last = na.last),
      bitsort = sort(x_dup, na.last = na.last),
      bit_sort = sort(x_mid, na.last = na.last),
      bit_sort_unique_dup = sort(unique(x_sparse_dup), na.last = na.last),
      bit_sort_unique_nodup = sort(unique(x_uniq), na.last = na.last)
    )
    expect_identical(.Random.seed, seed_before)
    expect_identical(res, expected)
  },
  .cases = expand.grid(
    fn = c(
      "quicksort2", "quicksort3", "bitsort", "bit_sort",
      "bit_sort_unique_dup", "bit_sort_unique_nodup"
    ),
    na.last = c(NA, FALSE, TRUE),
    stringsAsFactors = FALSE
  )
)

test_that("bit_rangediff() sparse path and absent .Random.seed do not touch RNG (#132)", {
  withr::local_preserve_seed()
  if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    invisible(runif(1L))
  }
  y <- 100:1 * 2L
  seed_before <- .Random.seed
  expect_identical(bit_rangediff(c(1L, 20000L), y), setdiff(1:20000, y))
  expect_identical(.Random.seed, seed_before)

  # Also verify sorting does not leave .Random.seed behind when none existed yet
  rm(".Random.seed", envir = .GlobalEnv)
  expect_identical(quicksort2(100:1), 1:100)
  expect_identical(quicksort3(rep(50:1, 3L)), sort(rep(50:1, 3L)))
  expect_identical(bitsort(rep(50:1, 3L)), sort(rep(50:1, 3L)))
  x_mid <- c(1L, 70000L, rep(2000:1, 2L))
  expect_identical(bit_sort(x_mid), sort(x_mid))
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})
