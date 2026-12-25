# map NAs to position 1
NAtab <- function(x, nbins = max(1L, x, na.rm = TRUE)) {
  force(nbins)
  x <- x + 1L
  x[is.na(x)] <- 1L
  tabulate(x, nbins + 1L)
}

positive_merge_cases <- local({
  xs <- list(
    "3:7" = 3:7,
    "rep(3:7, each=2)" = rep(3:7, each = 2L),
    "c(3,5,7)" = c(3L, 5L, 7L),
    "rep(c(3,5,7), each=2)" = rep(c(3L, 5L, 7L), each = 2L)
  )
  ys <- list(
    "1:9" = 1:9,
    "rep(1:9, each=2)" = rep(1:9, each = 2L),
    "2:8" = 2:8,
    "rep(2:8, each=2)" = rep(2:8, each = 2L),
    "3:7" = 3:7,
    "rep(3:7, each=2)" = rep(3:7, each = 2L),
    "c(3,5,7)" = c(3L, 5L, 7L),
    "rep(c(3,5,7), each=2)" = rep(c(3L, 5L, 7L), each = 2L),
    "4:6" = 4:6,
    "rep(4:6, each=2)" = rep(4:6, each = 2L),
    "5" = 5L,
    "rep(5, 2)" = rep(5L, 2L),
    "rep(5, 3)" = rep(5L, 3L),
    "1" = 1L,
    "rep(1, 2)" = rep(1L, 2L),
    "1:2" = 1:2,
    "rep(1:2, each=2)" = rep(1:2, each = 2L),
    "1:3" = 1:3,
    "rep(1:3, each=2)" = rep(1:3, each = 2L),
    "1:4" = 1:4,
    "rep(1:4, each=2)" = rep(1:4, each = 2L),
    "1:5" = 1:5,
    "rep(1:5, each=2)" = rep(1:5, each = 2L),
    "5:9" = 5:9,
    "rep(5:9, each=2)" = rep(5:9, each = 2L),
    "6:9" = 6:9,
    "rep(6:9, each=2)" = rep(6:9, each = 2L),
    "7:9" = 7:9,
    "rep(7:9, each=2)" = rep(7:9, each = 2L),
    "8:9" = 8:9,
    "rep(8:9, each=2)" = rep(8:9, each = 2L),
    "9" = 9L,
    "rep(9, 2)" = rep(9L, 2L)
  )
  grid <- expand.grid(x_name = names(xs), y_name = names(ys), stringsAsFactors = FALSE)
  grid$x <- unname(xs[grid$x_name])
  grid$y <- unname(ys[grid$y_name])
  grid$.test_name <- paste(grid$x_name, "vs", grid$y_name)
  na_cases <- data.frame(
    .test_name = c(
      "c(NA, 3:7) vs 1:9",
      "3:7 vs c(NA, 1:9)",
      "c(NA, 3:7) vs c(NA, 5:9)",
      "c(NA, NA, 3:7) vs c(NA, 5:9)",
      "c(NA, 3:7) vs c(NA, NA, 5:9)",
      "NA vs 3:7",
      "3:7 vs NA",
      "NA vs c(NA, NA)"
    ),
    stringsAsFactors = FALSE
  )
  na_cases$x <- list(
    c(NA_integer_, 3:7),
    3:7,
    c(NA_integer_, 3:7),
    c(NA_integer_, NA_integer_, 3:7),
    c(NA_integer_, 3:7),
    NA_integer_,
    3:7,
    NA_integer_
  )
  na_cases$y <- list(
    1:9,
    c(NA_integer_, 1:9),
    c(NA_integer_, 5:9),
    c(NA_integer_, 5:9),
    c(NA_integer_, NA_integer_, 5:9),
    3:7,
    NA_integer_,
    c(NA_integer_, NA_integer_)
  )
  rbind(grid[c(".test_name", "x", "y")], na_cases)
})

patrick::with_parameters_test_that(
  "positive merging is OK with NAs:",
  {
    expect_identical(
      merge_union(x, y, method = "all"),
      sort.int(c(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_union(x, y, method = "exact"),
      rep(c(NA, 1:9), pmax(NAtab(x, 9L), NAtab(y, 9L)))
    )
    expect_identical(
      merge_intersect(x, y, method = "exact"),
      rep(c(NA, 1:9), pmin(NAtab(x, 9L), NAtab(y, 9L)))
    )
    expect_identical(
      merge_setdiff(x, y, method = "exact"),
      rep(c(NA, 1:9), pmax(0L, NAtab(x, 9L) - NAtab(y, 9L)))
    )
    expect_identical(
      merge_symdiff(x, y, method = "exact"),
      rep(c(NA, 1:9), abs(NAtab(x, 9L) - NAtab(y, 9L)))
    )
    expect_identical(
      merge_union(x, y),
      sort.int(union(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_intersect(x, y),
      sort.int(intersect(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_setdiff(x, y),
      sort.int(setdiff(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_symdiff(x, y),
      sort.int(union(setdiff(x, y), setdiff(y, x)), na.last = FALSE, method = "quick")
    )
  },
  .cases = positive_merge_cases
)

patrick::with_parameters_test_that(
  "reversed merging is OK (without NAs):",
  {
    withr::with_seed(i, {
      x <- sort.int(sample.int(9L, replace = TRUE), na.last = FALSE, method = "quick")
      y <- sort.int(sample.int(9L, replace = TRUE), na.last = FALSE, method = "quick")
    })
    rx <- if (revx) rev(-x) else x
    ry <- if (revy) rev(-y) else y
    expect_identical(
      merge_union(rx, ry, revx = revx, revy = revy, method = "all"),
      sort.int(c(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_union(rx, ry, revx = revx, revy = revy, method = "exact"),
      rep(c(NA, 1:9), pmax(NAtab(x, 9L), NAtab(y, 9L)))
    )
    expect_identical(
      merge_intersect(rx, ry, revx = revx, revy = revy, method = "exact"),
      rep(c(NA, 1:9), pmin(NAtab(x, 9L), NAtab(y, 9L)))
    )
    expect_identical(
      merge_setdiff(rx, ry, revx = revx, revy = revy, method = "exact"),
      rep(c(NA, 1:9), pmax(0L, NAtab(x, 9L) - NAtab(y, 9L)))
    )
    expect_identical(
      merge_symdiff(rx, ry, revx = revx, revy = revy, method = "exact"),
      rep(c(NA, 1:9), abs(NAtab(x, 9L) - NAtab(y, 9L)))
    )
    expect_identical(
      merge_union(rx, ry, revx = revx, revy = revy),
      sort.int(union(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_intersect(rx, ry, revx = revx, revy = revy),
      sort.int(intersect(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_setdiff(rx, ry, revx = revx, revy = revy),
      sort.int(setdiff(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_symdiff(rx, ry, revx = revx, revy = revy),
      sort.int(union(setdiff(x, y), setdiff(y, x)), na.last = FALSE, method = "quick")
    )
  },
  .cases = expand.grid(i = 1:24, revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "for-looped merging is OK (without NAs):",
  {
    nx <- 9L
    x <- seq_len(nx)
    rx <- if (revx) rev(-x) else x
    rnx <- if (revx) c(-nx, -1L) else c(1L, nx)
    y <- sort.int(
      withr::with_seed(i, sample(nx, replace = TRUE)),
      na.last = FALSE,
      method = "quick"
    )
    ry <- if (revy) rev(-y) else y
    expect_identical(
      merge_rangesect(rnx, ry, revx = revx, revy = revy),
      merge_intersect(rx, ry, revx = revx, revy = revy)
    )
    expect_identical(
      merge_rangediff(rnx, ry, revx = revx, revy = revy),
      merge_setdiff(rx, ry, revx = revx, revy = revy)
    )
    expect_identical(
      merge_rangein(rnx, ry, revx = revx, revy = revy),
      copy_vector(rx, revx = revx) %in% copy_vector(ry, revx = revy)
    )
    expect_identical(
      merge_rangenotin(rnx, ry, revx = revx, revy = revy),
      !(copy_vector(rx, revx = revx) %in% copy_vector(ry, revx = revy))
    )
  },
  .cases = expand.grid(i = 1:12, revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

test_that("merge_rev() reverses and negates supported atomic types and validates input", {
  expect_identical(merge_rev(1:5), -5:-1)
  expect_identical(merge_rev(integer()), integer())
  expect_identical(merge_rev(c(1.5, -2.5, 3)), c(-3, 2.5, -1.5))
  expect_identical(merge_rev(c(FALSE, FALSE, TRUE)), c(FALSE, TRUE, TRUE))
  expect_identical(merge_rev(logical()), logical())
  expect_identical(merge_rev(NA), NA)
  rev_lgl_na <- merge_rev(c(FALSE, TRUE, NA))
  expect_identical(rev_lgl_na, c(NA, FALSE, TRUE))
  expect_identical(as.integer(rev_lgl_na), c(NA_integer_, 0L, 1L))

  expect_error(merge_rev("a"), "non-implemented type in merge_rev")
  expect_error(merge_rev(1 + 1i), "non-implemented type in merge_rev")
  expect_error(merge_rev(as.raw(1L)), "non-implemented type in merge_rev")
})

test_that("symdiff() computes symmetric difference", {
  expect_identical(symdiff(c(1L, 2L, 2L), c(2L, 3L)), c(1L, 3L))
  expect_identical(symdiff(1:3, 1:3), integer())
  expect_identical(symdiff(1:2, 3:4), 1:4)
})

patrick::with_parameters_test_that(
  "unary merge_* duplicate and endpoint functions work:",
  {
    x_in <- if (revx) merge_rev(x) else x
    expect_identical(merge_unique(x_in, revx = revx), unique(x))
    expect_identical(merge_duplicated(x_in, revx = revx), duplicated(x))
    expect_identical(merge_anyDuplicated(x_in, revx = revx), anyDuplicated(x) > 0L)
    expect_identical(merge_sumDuplicated(x_in, revx = revx), sum(duplicated(x)))
    expect_identical(merge_first(x_in, revx = revx), x[1L])
    expect_identical(merge_last(x_in, revx = revx), x[length(x)])
  },
  .cases = patrick::cases(
    unique_fwd = list(x = 1:5, revx = FALSE),
    unique_rev = list(x = 1:5, revx = TRUE),
    dups_fwd = list(x = c(1L, 1L, 2L, 3L, 3L, 3L), revx = FALSE),
    dups_rev = list(x = c(1L, 1L, 2L, 3L, 3L, 3L), revx = TRUE),
    single_fwd = list(x = 7L, revx = FALSE),
    single_rev = list(x = 7L, revx = TRUE)
  )
)

test_that("unary merge_* functions handle empty inputs and ordered factors", {
  expect_identical(merge_first(integer()), NA_integer_)
  expect_identical(merge_first(integer(), revx = TRUE), NA_integer_)
  expect_identical(merge_last(integer()), NA_integer_)
  expect_identical(merge_last(integer(), revx = TRUE), NA_integer_)
  expect_identical(merge_duplicated(integer()), logical())
  expect_false(merge_anyDuplicated(integer()))
  expect_identical(merge_sumDuplicated(integer()), 0L)

  ord <- ordered(c("a", "a", "b", "c"))
  expect_identical(merge_unique(ord), 1:3)
  expect_identical(merge_duplicated(ord), c(FALSE, TRUE, FALSE, FALSE))
  expect_true(merge_anyDuplicated(ord))
  expect_identical(merge_sumDuplicated(ord), 1L)
  expect_identical(merge_first(ord), 1L)
  expect_identical(merge_last(ord), 3L)
})

patrick::with_parameters_test_that(
  "merge_match(), merge_in(), and merge_notin() work across revx/revy:",
  {
    x <- c(1L, 2L, 3L, 3L, 5L, 8L, 9L)
    y <- c(2L, 3L, 3L, 4L, 6L, 7L)
    rx <- if (revx) merge_rev(x) else x
    ry <- if (revy) merge_rev(y) else y

    expect_identical(merge_match(rx, ry, revx = revx, revy = revy), match(x, y))
    expect_identical(
      merge_match(rx, ry, revx = revx, revy = revy, nomatch = 0L),
      match(x, y, nomatch = 0L)
    )
    expect_identical(merge_in(rx, ry, revx = revx, revy = revy), x %in% y)
    expect_identical(merge_notin(rx, ry, revx = revx, revy = revy), !(x %in% y))

    # Empty y leaves all elements of x unmatched
    expect_identical(merge_match(rx, integer(), revx = revx, revy = revy), rep(NA_integer_, 7L))
    expect_identical(merge_in(rx, integer(), revx = revx, revy = revy), rep(FALSE, 7L))
    expect_identical(merge_notin(rx, integer(), revx = revx, revy = revy), rep(TRUE, 7L))

    # Shorter x whose values all precede the tail of y
    x_small <- 1:3
    rx_small <- if (revx) merge_rev(x_small) else x_small
    expect_identical(merge_match(rx_small, ry, revx = revx, revy = revy), match(x_small, y))
    expect_identical(merge_in(rx_small, ry, revx = revx, revy = revy), x_small %in% y)
    expect_identical(merge_notin(rx_small, ry, revx = revx, revy = revy), !(x_small %in% y))
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "merge_firstin/lastin/firstnotin/lastnotin work across revx/revy:",
  {
    rng <- if (revx) c(-7L, -2L) else c(2L, 7L)

    y_mid <- c(1L, 4L, 5L, 9L)
    y_full <- 1:8
    y_low <- c(0L, 1L)
    y_high <- c(8L, 9L)
    y_straddle <- c(1L, 9L)
    y_prefix <- 2:4

    conv <- function(v) if (revy) merge_rev(v) else v

    expect_identical(merge_firstin(rng, conv(y_mid), revx = revx, revy = revy), 4L)
    expect_identical(merge_lastin(rng, conv(y_mid), revx = revx, revy = revy), 5L)
    expect_identical(merge_firstin(rng, conv(y_low), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_lastin(rng, conv(y_low), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_firstin(rng, conv(y_high), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_lastin(rng, conv(y_high), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_firstin(rng, conv(y_straddle), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_lastin(rng, conv(y_straddle), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_firstin(rng, integer(), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_lastin(rng, integer(), revx = revx, revy = revy), NA_integer_)

    expect_identical(merge_firstnotin(rng, conv(y_mid), revx = revx, revy = revy), 2L)
    expect_identical(merge_lastnotin(rng, conv(y_mid), revx = revx, revy = revy), 7L)
    expect_identical(merge_firstnotin(rng, conv(y_prefix), revx = revx, revy = revy), 5L)
    expect_identical(merge_lastnotin(rng, conv(y_prefix), revx = revx, revy = revy), 7L)
    expect_identical(merge_firstnotin(rng, conv(y_full), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_lastnotin(rng, conv(y_full), revx = revx, revy = revy), NA_integer_)
    expect_identical(merge_firstnotin(rng, integer(), revx = revx, revy = revy), 2L)
    expect_identical(merge_lastnotin(rng, integer(), revx = revx, revy = revy), 7L)

    if (!revx) {
      r_obj <- ri(rng[1L], rng[2L], 10L)
      expect_identical(merge_firstin(r_obj, conv(y_mid), revy = revy), 4L)
      expect_identical(merge_lastin(r_obj, conv(y_mid), revy = revy), 5L)
      expect_identical(merge_firstnotin(r_obj, conv(y_mid), revy = revy), 2L)
      expect_identical(merge_lastnotin(r_obj, conv(y_mid), revy = revy), 7L)
    }
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

test_that("merge_* functions handle disjoint ranges and exact symdiff", {
  expect_identical(merge_rangesect(c(2L, 4L), c(5L, 6L)), integer())
  expect_identical(merge_rangediff(c(2L, 4L), c(5L, 6L)), 2:4)
  expect_identical(merge_setdiff(integer(), 1:3), integer())
  expect_identical(merge_intersect(integer(), 1:3), integer())
  expect_identical(merge_symdiff(1:2, 1:4, method = "exact"), 3:4)
  expect_identical(merge_symdiff(1:4, 1:2, method = "exact"), 3:4)

  # Asymmetric intersect (nx >> ny and ny >> nx, exact full match and partial match)
  expect_identical(merge_intersect(1:1000, 1:5), 1:5)
  expect_identical(merge_intersect(1:5, 1:1000), 1:5)
  expect_identical(merge_intersect(1:1000, c(1L, 1L, 5L, 5L), method = "exact"), c(1L, 5L))
  expect_identical(merge_intersect(c(1L, 1L, 5L, 5L), 1:1000, method = "exact"), c(1L, 5L))
  expect_identical(merge_intersect(1:1000, integer()), integer())
  expect_identical(merge_intersect(integer(), 1:1000), integer())
})

patrick::with_parameters_test_that(
  "unary merge_* functions validate x:",
  expect_error(match.fun(fn)(1), "x must be integer"),
  fn = c(
    "merge_duplicated", "merge_anyDuplicated", "merge_sumDuplicated",
    "merge_unique", "merge_first", "merge_last"
  )
)

patrick::with_parameters_test_that(
  "binary merge_* functions validate x and y:",
  {
    fun <- match.fun(fn)
    expect_error(fun(1, 1L), "x must be integer")
    expect_error(fun(1L, 1), "y must be integer")
  },
  fn = c(
    "merge_match", "merge_in", "merge_notin", "merge_union",
    "merge_setdiff", "merge_symdiff", "merge_intersect", "merge_setequal"
  )
)

patrick::with_parameters_test_that(
  "merge_range* and merge_*in functions validate y:",
  expect_error(match.fun(fn)(c(1L, 3L), 1), "y must be integer"),
  fn = c(
    "merge_rangein", "merge_rangenotin", "merge_rangesect", "merge_rangediff",
    "merge_firstin", "merge_lastin", "merge_firstnotin", "merge_lastnotin"
  )
)

patrick::with_parameters_test_that(
  "binary merge_* functions validate and partially match method (#128):",
  {
    fun <- match.fun(fn)
    x <- c(1L, 1L, 2L)
    y <- c(1L, 2L)
    expect_error(fun(1:2, 1:2, method = "bad"), "should be one of")
    # 'should be one of' shows up on R 3.6.0, at least
    expect_error(fun(1:2, 1:2, method = character()), "must be of length 1|should be one of")
    expect_identical(fun(x, y, method = "u"), fun(x, y, method = "unique"))
    expect_identical(fun(x, y, method = "e"), fun(x, y, method = "exact"))
  },
  fn = c("merge_union", "merge_setdiff", "merge_symdiff", "merge_intersect", "merge_setequal")
)

patrick::with_parameters_test_that(
  "merge_setequal() works for unique and exact methods across revx/revy:",
  {
    x <- c(1L, 2L, 2L, 3L)
    y_uniq <- c(1L, 2L, 3L)
    y_diff <- c(1L, 2L, 4L)
    y_diff_eqlen <- c(1L, 2L, 2L, 4L)
    y_short <- c(1L, 2L)

    rx <- if (revx) merge_rev(x) else x
    ry_same <- if (revy) merge_rev(x) else x
    ry_uniq <- if (revy) merge_rev(y_uniq) else y_uniq
    ry_diff <- if (revy) merge_rev(y_diff) else y_diff
    ry_diff_eqlen <- if (revy) merge_rev(y_diff_eqlen) else y_diff_eqlen
    ry_short <- if (revy) merge_rev(y_short) else y_short

    expect_true(merge_setequal(rx, ry_same, revx = revx, revy = revy, method = "unique"))
    expect_true(merge_setequal(rx, ry_uniq, revx = revx, revy = revy, method = "unique"))
    expect_false(merge_setequal(rx, ry_diff, revx = revx, revy = revy, method = "unique"))
    expect_false(merge_setequal(rx, ry_short, revx = revx, revy = revy, method = "unique"))
    expect_true(merge_setequal(integer(), integer(), revx = revx, revy = revy, method = "unique"))
    expect_false(merge_setequal(rx, integer(), revx = revx, revy = revy, method = "unique"))

    expect_true(merge_setequal(rx, ry_same, revx = revx, revy = revy, method = "exact"))
    expect_false(merge_setequal(rx, ry_uniq, revx = revx, revy = revy, method = "exact"))
    expect_false(merge_setequal(rx, ry_diff, revx = revx, revy = revy, method = "exact"))
    expect_false(merge_setequal(rx, ry_diff_eqlen, revx = revx, revy = revy, method = "exact"))
    expect_true(merge_setequal(integer(), integer(), revx = revx, revy = revy, method = "exact"))
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "merge_unique() handles empty inputs:",
  expect_identical(merge_unique(integer(), revx = revx), integer()),
  revx = c(FALSE, TRUE)
)

patrick::with_parameters_test_that(
  "merge_union() handles empty inputs across revx/revy and method:",
  {
    x <- c(1L, 1L, 2L)
    rx <- if (revx) merge_rev(x) else x
    ry <- if (revy) merge_rev(x) else x
    expected <- if (method == "unique") unique(x) else x

    expect_identical(
      merge_union(integer(), ry, revx = revx, revy = revy, method = method),
      expected
    )
    expect_identical(
      merge_union(rx, integer(), revx = revx, revy = revy, method = method),
      expected
    )
    expect_identical(
      merge_union(integer(), integer(), revx = revx, revy = revy, method = method),
      integer()
    )
  },
  .cases = expand.grid(
    revx = c(FALSE, TRUE),
    revy = c(FALSE, TRUE),
    method = c("unique", "exact", "all"),
    stringsAsFactors = FALSE
  )
)

patrick::with_parameters_test_that(
  "merge_symdiff() handles empty inputs across revx/revy and method:",
  {
    x <- c(1L, 1L, 2L)
    rx <- if (revx) merge_rev(x) else x
    ry <- if (revy) merge_rev(x) else x
    expected <- if (method == "unique") unique(x) else x

    expect_identical(
      merge_symdiff(integer(), ry, revx = revx, revy = revy, method = method),
      expected
    )
    expect_identical(
      merge_symdiff(rx, integer(), revx = revx, revy = revy, method = method),
      expected
    )
    expect_identical(
      merge_symdiff(integer(), integer(), revx = revx, revy = revy, method = method),
      integer()
    )
  },
  .cases = expand.grid(
    revx = c(FALSE, TRUE),
    revy = c(FALSE, TRUE),
    method = c("unique", "exact"),
    stringsAsFactors = FALSE
  )
)

patrick::with_parameters_test_that(
  "unary merge_* functions reject NA and non-scalar revx (#131):",
  {
    fun <- match.fun(fn)
    expect_error(fun(1:3, revx = NA), "revx must be scalar FALSE or TRUE")
    expect_error(fun(1:3, revx = logical()), "revx must be scalar FALSE or TRUE")
    expect_error(fun(1:3, revx = c(FALSE, TRUE)), "revx must be scalar FALSE or TRUE")
  },
  fn = c(
    "merge_duplicated", "merge_anyDuplicated", "merge_sumDuplicated",
    "merge_unique", "merge_first", "merge_last"
  )
)

patrick::with_parameters_test_that(
  "binary merge_* functions reject NA revx and revy (#131):",
  {
    fun <- match.fun(fn)
    expect_error(fun(1:3, 2:4, revx = NA), "revx must be scalar FALSE or TRUE")
    expect_error(fun(1:3, 2:4, revy = NA), "revy must be scalar FALSE or TRUE")
  },
  fn = c(
    "merge_match", "merge_in", "merge_notin", "merge_union",
    "merge_setdiff", "merge_symdiff", "merge_intersect", "merge_setequal"
  )
)

patrick::with_parameters_test_that(
  "range merge_* functions reject NA revx and revy (#131):",
  {
    fun <- match.fun(fn)
    expect_error(fun(c(1L, 3L), 2:4, revx = NA), "revx must be scalar FALSE or TRUE")
    expect_error(fun(c(1L, 3L), 2:4, revy = NA), "revy must be scalar FALSE or TRUE")
  },
  fn = c(
    "merge_rangein", "merge_rangenotin", "merge_rangesect", "merge_rangediff",
    "merge_firstin", "merge_lastin", "merge_firstnotin", "merge_lastnotin"
  )
)

patrick::with_parameters_test_that(
  "merge_range* and merge_*in reject reversed and NA ranges (#100):",
  {
    fun <- match.fun(fn)
    expect_error(fun(c(5L, 1L), 1:3), "rx[1] must be <= rx[2]", fixed = TRUE)
    expect_error(fun(c(NA_integer_, 3L), 1:3), "rx must not contain NA", fixed = TRUE)
    expect_error(fun(c(1L, NA_integer_), 1:3), "rx must not contain NA", fixed = TRUE)
  },
  fn = c(
    "merge_rangein", "merge_rangenotin", "merge_rangesect", "merge_rangediff",
    "merge_firstin", "merge_lastin", "merge_firstnotin", "merge_lastnotin"
  )
)

test_that("merge_range* and merge_*in handle INT_MAX bounds and reject invalid ranges (#100)", {
  imax <- .Machine$integer.max
  rx_hi <- c(imax - 1L, imax)
  rx_lo <- c(-imax, -imax + 1L)

  expect_identical(merge_rangein(rx_hi, 1L), c(FALSE, FALSE))
  expect_identical(merge_rangein(rx_hi, imax), c(FALSE, TRUE))
  expect_identical(merge_rangenotin(rx_hi, imax), c(TRUE, FALSE))
  expect_identical(merge_rangesect(rx_hi, imax), imax)
  expect_identical(merge_rangesect(rx_hi, 1L), integer())
  expect_identical(merge_rangediff(rx_hi, 1L), rx_hi)
  expect_identical(merge_rangediff(rx_hi, imax), imax - 1L)
  expect_identical(merge_firstin(rx_hi, imax), imax)
  expect_identical(merge_lastin(rx_hi, imax), imax)
  expect_identical(merge_firstnotin(rx_hi, rx_hi), NA_integer_)
  expect_identical(merge_lastnotin(rx_hi, rx_hi), NA_integer_)

  expect_identical(merge_rangein(rx_lo, imax, revx = TRUE), c(FALSE, TRUE))
  expect_identical(merge_rangediff(rx_lo, imax, revx = TRUE), imax - 1L)
  expect_identical(merge_rangesect(rx_lo, imax, revx = TRUE), imax)
  expect_identical(merge_firstnotin(rx_lo, rx_hi, revx = TRUE), NA_integer_)

  expect_error(merge_rangein(c(-imax, imax), 1L), "range length exceeds INT_MAX", fixed = TRUE)
  expect_error(merge_rangenotin(c(-imax, imax), 1L), "range length exceeds INT_MAX", fixed = TRUE)
  expect_error(merge_rangediff(c(-imax, imax), 1L), "range length exceeds INT_MAX", fixed = TRUE)

  bad_len <- 1L
  class(bad_len) <- "ri"
  bad_type <- c(1, 2)
  class(bad_type) <- "ri"
  expect_error(merge_rangein(bad_len, 1L), "integer range", fixed = TRUE)
  expect_error(merge_rangein(bad_type, 1L), "integer range", fixed = TRUE)
})

test_that("merge_* functions guard against negating NA_INTEGER (#124)", {
  expect_identical(merge_rev(c(NA_integer_, 1L)), c(-1L, NA_integer_))
  expect_identical(merge_unique(c(NA_integer_, 1L), revx = TRUE), c(-1L, NA_integer_))
  expect_identical(merge_first(NA_integer_, revx = TRUE), NA_integer_)
  expect_identical(merge_last(NA_integer_, revx = TRUE), NA_integer_)
  expect_identical(merge_first(c(1L, NA_integer_), revx = TRUE), NA_integer_)
  expect_identical(merge_last(c(NA_integer_, 1L), revx = TRUE), NA_integer_)
  expect_identical(merge_lastin(c(1L, 5L), c(NA_integer_, 1L)), 1L)
  expect_identical(merge_lastin(c(1L, 5L), NA_integer_), NA_integer_)
  expect_identical(merge_lastnotin(c(1L, 5L), c(NA_integer_, 1L)), 5L)
})

patrick::with_parameters_test_that(
  "merge_in(), merge_notin(), and merge_match() handle asymmetric sizes and duplicates:",
  {
    y <- c(
      seq.int(2L, 2000L, by = 2L),
      2000L, 2000L, 2004L, 2008L
    )
    # Hits step=0, step=1, step=2 (immediate return), multi-step gallop,
    # step > (nb - lo) >> 1 near/past end, duplicate queries, and misses
    x <- c(1L, 2L, 4L, 8L, 12L, 500L, 500L, 501L, 1998L, 2000L, 2000L, 2008L, 2010L)
    rx <- if (revx) merge_rev(x) else x
    ry <- if (revy) merge_rev(y) else y

    expect_identical(merge_in(rx, ry, revx = revx, revy = revy), x %in% y)
    expect_identical(merge_notin(rx, ry, revx = revx, revy = revy), !(x %in% y))
    expect_identical(merge_match(rx, ry, revx = revx, revy = revy), match(x, y))
    expect_identical(
      merge_match(rx, ry, revx = revx, revy = revy, nomatch = 0L),
      match(x, y, nomatch = 0L)
    )

    # Empty x and tiny y hitting kb >= nb at step 1 and step 2 (lo >= nb)
    expect_identical(merge_in(integer(), ry, revx = revx, revy = revy), logical())
    expect_identical(merge_notin(integer(), ry, revx = revx, revy = revy), logical())
    expect_identical(merge_match(integer(), ry, revx = revx, revy = revy), integer())
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "merge_in(), merge_notin(), and merge_match() handle tiny y past bounds:",
  {
    y_tiny <- seq_len(y_len)
    x_over <- c(1L, 10L)
    rx_o <- if (revx) merge_rev(x_over) else x_over
    ry_t <- if (revy) merge_rev(y_tiny) else y_tiny
    expect_identical(merge_in(rx_o, ry_t, revx = revx, revy = revy), x_over %in% y_tiny)
    expect_identical(merge_notin(rx_o, ry_t, revx = revx, revy = revy), !(x_over %in% y_tiny))
    expect_identical(merge_match(rx_o, ry_t, revx = revx, revy = revy), match(x_over, y_tiny))
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE), y_len = 1:3)
)

test_that("merge_in(), merge_notin(), and merge_match() handle NAs sorted first", {
  y <- c(NA_integer_, NA_integer_, seq.int(10L, 1000L, by = 10L))
  x <- c(NA_integer_, 5L, 10L, 500L, 1000L, 1001L)
  expect_identical(merge_in(x, y), x %in% y)
  expect_identical(merge_notin(x, y), !(x %in% y))
  expect_identical(merge_match(x, y), match(x, y))

  y_no_na <- seq.int(10L, 1000L, by = 10L)
  expect_identical(merge_in(x, y_no_na), x %in% y_no_na)
  expect_identical(merge_notin(x, y_no_na), !(x %in% y_no_na))
  expect_identical(merge_match(x, y_no_na), match(x, y_no_na))

  x_no_na <- c(10L, 500L, 1000L)
  expect_identical(merge_in(x_no_na, y), x_no_na %in% y)
  expect_identical(merge_notin(x_no_na, y), !(x_no_na %in% y))
  expect_identical(merge_match(x_no_na, y), match(x_no_na, y))
})

patrick::with_parameters_test_that(
  "merge_range*() and merge_*in()/*notin() handle duplicates and wide ranges:",
  {
    y_dup <- c(1L, 2L, 2L, 3L, 5L, 5L, 6L, 7L, 7L, 10L)
    ry <- if (revy) merge_rev(y_dup) else y_dup
    rng <- if (revx) c(-7L, -2L) else c(2L, 7L)

    expect_identical(merge_firstin(rng, ry, revx = revx, revy = revy), 2L)
    expect_identical(merge_lastin(rng, ry, revx = revx, revy = revy), 7L)
    expect_identical(merge_firstnotin(rng, ry, revx = revx, revy = revy), 4L)
    expect_identical(merge_lastnotin(rng, ry, revx = revx, revy = revy), 4L)
    expect_identical(merge_rangesect(rng, ry, revx = revx, revy = revy), c(2L, 3L, 5L, 6L, 7L))
    expect_identical(merge_rangediff(rng, ry, revx = revx, revy = revy), 4L)
    expect_identical(merge_rangein(rng, ry, revx = revx, revy = revy), (2:7) %in% y_dup)
    expect_identical(merge_rangenotin(rng, ry, revx = revx, revy = revy), !((2:7) %in% y_dup))

    # Wide range with tiny y (tests O(log ny + k) allocation in merge_rangesect)
    imax <- .Machine$integer.max
    y_wide <- c(-100L, 0L, 100L, 100L)
    ry_w <- if (revy) merge_rev(y_wide) else y_wide
    rng_w <- c(-imax, imax)
    expect_identical(merge_rangesect(rng_w, ry_w, revx = revx, revy = revy), c(-100L, 0L, 100L))
    expect_identical(merge_firstin(rng_w, ry_w, revx = revx, revy = revy), -100L)
    expect_identical(merge_lastin(rng_w, ry_w, revx = revx, revy = revy), 100L)
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)
