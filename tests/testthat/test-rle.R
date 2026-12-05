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
      na_start = list(x = c(rep(NA_integer_, 4L), rep(1L, 4L))),
      na_middle = list(x = c(rep(1L, 4L), rep(NA_integer_, 4L), rep(2L, 4L))),
      na_end = list(x = c(rep(1L, 4L), rep(NA_integer_, 4L))),
      na_end_increasing = list(x = c(1:4, rep(NA_integer_, 4L))),
      all_na = list(x = rep(NA_integer_, 8L))
    )
  })
)

test_that("unique.rlepack() handles pre-packed rle objects containing NA", {
  dat_end <- list(lengths = c(3L, 4L), values = c(0L, NA_integer_))
  class(dat_end) <- "rle"
  p_end <- list(first = 1L, dat = dat_end, last = NA_integer_)
  class(p_end) <- "rlepack"
  expect_identical(rleunpack(unique(p_end)), c(1L, NA_integer_))

  dat_all <- list(lengths = 4L, values = NA_integer_)
  class(dat_all) <- "rle"
  p_all <- list(first = NA_integer_, dat = dat_all, last = NA_integer_)
  class(p_all) <- "rlepack"
  expect_identical(rleunpack(unique(p_all)), NA_integer_)
})
