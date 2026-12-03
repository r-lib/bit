test_that("repeat.time() returns proc_time and handles gcFirst, envir, and errors", {
  res <- repeat.time(1L + 1L, gcFirst = FALSE, minSec = 0.001)
  expect_s3_class(res, "proc_time")
  expect_length(res, 5L)
  expect_true(all(res[1:3] >= 0))

  res_gc <- repeat.time(1L + 1L, gcFirst = TRUE, minSec = 0.001)
  expect_s3_class(res_gc, "proc_time")

  e <- new.env(parent = baseenv())
  e$val <- 41L
  res_env <- repeat.time(val + 1L, gcFirst = FALSE, minSec = 0.001, envir = e)
  expect_s3_class(res_env, "proc_time")

  expect_output(
    expect_error(
      repeat.time(stop("boom"), gcFirst = FALSE, minSec = 0.01),
      "boom"
    ),
    "Timing stopped at:"
  )
})
