test_that("intisasc is correct", {
  expect_true(intisasc(c(NA_integer_, NA_integer_), "none"))
  expect_true(intisasc(c(NA, 1L), "none"))
  expect_true(intisasc(c(1L, 1L), "none"))
  expect_false(intisasc(c(1L, NA), "none"))
  expect_true(intisasc(c(NA, 1L, NA, 2L, NA), "skip"))
  expect_true(intisasc(c(NA, 1L, NA, 1L, NA), "skip"))
  expect_false(intisasc(c(NA, 2L, NA, 1L, NA), "skip"))
  expect_identical(intisasc(c(1L, NA, 2L), "break"), NA)
  expect_identical(intisasc(c(NA_integer_, 1L), "break"), NA)
  expect_true(intisasc(integer(), "break"))
  expect_true(intisasc(c(1L, 2L), "break"))
  expect_true(intisasc(c(1L, 1L), "break"))
  expect_false(intisasc(c(2L, 1L), "break"))
  expect_true(intisasc(c(1L, 2L)))
  expect_true(intisasc(c(1L, 1L)))
  expect_false(intisasc(c(2L, 1L)))
})

test_that("intisdesc is correct", {
  expect_true(intisdesc(c(NA_integer_, NA_integer_), "none"))
  expect_false(intisdesc(c(NA, 1L), "none"))
  expect_true(intisdesc(c(1L, 1L), "none"))
  expect_true(intisdesc(c(1L, NA), "none"))
  expect_false(intisdesc(c(NA, 1L, NA, 2L, NA), "skip"))
  expect_true(intisdesc(c(NA, 1L, NA, 1L, NA), "skip"))
  expect_true(intisdesc(c(NA, 2L, NA, 1L, NA), "skip"))
  expect_identical(intisdesc(c(1L, NA, 2L), "break"), NA)
  expect_identical(intisdesc(c(NA_integer_, 1L), "break"), NA)
  expect_true(intisdesc(integer(), "break"))
  expect_false(intisdesc(c(1L, 2L), "break"))
  expect_true(intisdesc(c(1L, 1L), "break"))
  expect_true(intisdesc(c(2L, 1L), "break"))
  expect_true(intisdesc(c(NA_integer_, NA_integer_)))
  expect_false(intisdesc(c(NA, 1L)))
  expect_true(intisdesc(c(1L, 1L)))
  expect_true(intisdesc(c(1L, NA)))
})

test_that("intrle is correct", {
  x <- c(rep(1L, 60L), 1:30)
  expect_identical(intrle(x), rle(x))
  expect_null(intrle(c(rep(1L, 60L), 1:31)))
  expect_null(intrle(1:2))
  expect_null(intrle(integer()))
})

test_that("rlepack() handles pack = FALSE, length 1, and empty vectors", {
  p_unpacked <- rlepack(1:20, pack = FALSE)
  expect_s3_class(p_unpacked, "rlepack")
  expect_identical(rleunpack(p_unpacked), 1:20)

  p_one <- rlepack(42L)
  expect_identical(rleunpack(p_one), 42L)
  expect_identical(anyDuplicated(p_one), 0L)

  p_empty <- rlepack(integer())
  expect_identical(rleunpack(p_empty), integer())
  expect_identical(anyDuplicated(p_empty), 0L)

  p_four <- rlepack(1:4)
  expect_s3_class(p_four$dat, "rle")
  expect_identical(p_four$dat, intrle(diff(1:4)))
  expect_identical(rleunpack(p_four), 1:4)
})

patrick::with_parameters_test_that(
  "rlepack() leaves short integer vectors unpacked:",
  {
    x_short <- seq_len(len)
    p_short <- rlepack(x_short)
    expect_identical(p_short$dat, x_short)
    expect_identical(rleunpack(p_short), x_short)
  },
  len = 2:3
)

local({
  imax <- .Machine$integer.max
  rle_edge_cases <- list(
    na_first = c(NA_integer_, 1L, 2L, 3L, 4L),
    na_second = c(1L, NA_integer_, 2L, 3L, 4L),
    na_mid = c(1L, 2L, 3L, NA_integer_, 5L, 6L, 7L),
    all_na = rep(NA_integer_, 10L),
    overflow_start_pos = c(-imax, imax, 0L, 0L, 0L),
    overflow_start_neg = c(imax, -imax, 0L, 0L, 0L),
    overflow_int_min = c(1L, -imax, 0L, 0L, 0L),
    overflow_later = c(0L, 0L, 0L, -imax, imax, 0L, 0L),
    extreme_valid_pos = c(-imax, 0L, imax, imax, imax, imax, imax),
    extreme_valid_neg = c(imax, 0L, -imax, -imax, -imax, -imax, -imax),
    constant = rep(5L, 10L),
    boundary_pack = cumsum(c(0L, rep(1L, 60L), 1:30)),
    boundary_abort = cumsum(c(0L, rep(1L, 60L), 1:31))
  )

  patrick::with_parameters_test_that(
    "rlepack() handles NA, extreme integer diffs, and constant vectors safely:",
    {
      x <- rle_edge_cases[[nm]]
      p <- rlepack(x)
      expect_s3_class(p, "rlepack")
      expect_identical(p$first, x[1L])
      expect_identical(p$last, x[length(x)])
      expect_identical(rleunpack(p), x)
      expect_identical(rleunpack(rev(p)), rev(x))
      expect_identical(rleunpack(unique(p)), unique(x))
      expect_identical(anyDuplicated(p), anyDuplicated(x))
    },
    nm = names(rle_edge_cases)
  )

  test_that("rlepack() chooses packed vs unpacked representation on edge cases", {
    expect_s3_class(rlepack(rle_edge_cases$extreme_valid_pos)$dat, "rle")
    expect_s3_class(rlepack(rle_edge_cases$extreme_valid_neg)$dat, "rle")
    expect_s3_class(rlepack(rle_edge_cases$boundary_pack)$dat, "rle")
    expect_false(inherits(rlepack(rle_edge_cases$boundary_abort)$dat, "rle"))
    expect_false(inherits(rlepack(rle_edge_cases$overflow_start_pos)$dat, "rle"))
    expect_false(inherits(rlepack(rle_edge_cases$na_mid)$dat, "rle"))
  })
})

test_that("rleunpack() handles edge-case rle structures and validates inputs", {
  make_pack <- function(first, values, lengths) {
    dat <- list(lengths = lengths, values = values)
    class(dat) <- "rle"
    out <- list(first = first, dat = dat, last = NA_integer_)
    class(out) <- "rlepack"
    out
  }

  # Zero-length run (including with NA value) is skipped
  expect_identical(
    rleunpack(make_pack(1L, c(NA_integer_, 1L), c(0L, 2L))),
    c(1L, 2L, 3L)
  )

  # NA in first or values propagates NA through remaining elements
  expect_identical(
    rleunpack(make_pack(NA_integer_, c(1L, 2L), c(2L, 1L))),
    rep(NA_integer_, 4L)
  )
  expect_identical(
    rleunpack(make_pack(1L, c(1L, NA_integer_, 2L), c(1L, 2L, 1L))),
    c(1L, 2L, NA_integer_, NA_integer_, NA_integer_)
  )

  # Overflow during cumulative sum warns and fills remaining with NA
  imax <- .Machine$integer.max
  expect_warning(
    res_pos <- rleunpack(make_pack(imax - 1L, c(1L, 1L), c(3L, 1L))),
    "NAs produced by integer overflow",
    fixed = TRUE
  )
  expect_identical(res_pos, c(imax - 1L, imax, NA_integer_, NA_integer_, NA_integer_))

  expect_warning(
    res_neg <- rleunpack(make_pack(-imax + 1L, -1L, 3L)),
    "NAs produced by integer overflow",
    fixed = TRUE
  )
  expect_identical(res_neg, c(-imax + 1L, -imax, NA_integer_, NA_integer_))

  # Error validation
  expect_error(
    rleunpack(make_pack(1L, 1L, c(1L, 2L))),
    "lengths and values must have the same length",
    fixed = TRUE
  )
  expect_error(
    rleunpack(make_pack(1L, 1L, -1L)),
    "lengths must be non-negative",
    fixed = TRUE
  )
  expect_error(
    rleunpack(make_pack(1L, 1L, NA_integer_)),
    "lengths must be non-negative",
    fixed = TRUE
  )
  expect_error(
    rleunpack(make_pack(1L, c(0L, 0L), c(imax, 1L))),
    "unpacked length exceeds maximum integer vector length",
    fixed = TRUE
  )
})

patrick::with_parameters_test_that(
  "rlepack, rleunpack, and rlepack methods for rev, unique, and anyDuplicated work:",
  {
    expect_identical(rleunpack(rlepack(x)), x)
    expect_identical(rleunpack(rev(rlepack(x))), rev(x))
    expect_identical(rleunpack(unique(rlepack(x))), unique(x))
    expect_identical(anyDuplicated(rlepack(x)), anyDuplicated(x))
  },
  .cases = local({
    withr::local_seed(1L)
    patrick::cases(
      descending = list(x = 10:1),
      ascending = list(x = 1:10),
      v_shaped = list(x = c(10:1, 1:10)),
      mountain = list(x = c(1:10, 10:1)),
      ascending_dup_start = list(x = c(1L, 1L, 1:20)),
      ascending_dup_mid = list(x = c(1:20, 20L, 20L, 21:40)),
      descending_dup = list(x = rep(5:1, each = 5L)),
      permutation = list(x = sample.int(100L)),
      uniform_draws = list(x = sample.int(100L, 100L, TRUE)),
      heavy_duplicates = list(x = sample.int(10L, 100L, TRUE)),
      na_start = list(x = rep(c(NA_integer_, 1L), each = 4L)),
      na_middle = list(x = rep(c(1L, NA_integer_, 2L), each = 4L)),
      na_end = list(x = rep(c(1L, NA_integer_), each = 4L)),
      na_end_increasing = list(x = c(1:4, rep(NA_integer_, 4L))),
      all_na = list(x = rep(NA_integer_, 8L)),
      diff_overflow = list(x = rep(c(-2000000000L, 2000000000L), each = 6L))
    )
  })
)
