test_that("setattr(), getsetattr(), setattributes(), and unattr() work on valid inputs", {
  x <- 1:3
  expect_invisible(setattr(x, "foo", 10L))
  expect_identical(attr(x, "foo"), 10L)

  old <- getsetattr(x, "foo", 20L)
  expect_identical(old, 10L)
  expect_identical(attr(x, "foo"), 20L)

  expect_invisible(setattributes(x, list(a = 1L, b = 2L)))
  expect_identical(attr(x, "a"), 1L)
  expect_identical(attr(x, "b"), 2L)

  expect_invisible(setattributes(x, list()))
  expect_invisible(setattributes(x, NULL))

  expect_null(attributes(unattr(x)))
})

test_that("setattr(), getsetattr(), and setattributes() validate attribute names (#129)", {
  x <- 1:3
  msg <- "'which' must be a single non-NA, non-empty character string"

  for (bad_which in list(character(), NA_character_, "", c("a", "b"), 1L, NULL)) {
    expect_error(setattr(x, bad_which, 1L), msg)
    expect_error(getsetattr(x, bad_which, 1L), msg)
  }

  expect_error(setattributes(x, 1L), "'attributes' must be a named list")
  expect_error(setattributes(x, list(1L)), "'attributes' must be a named list")
  expect_error(setattributes(x, list(a = 1L, 2L)), "'attributes' must be a named list")
  # Verify no partial mutation occurred on partially unnamed list
  expect_null(attr(x, "a"))

  bad_na_list <- list(1L)
  names(bad_na_list) <- NA_character_
  expect_error(setattributes(x, bad_na_list), "'attributes' must be a named list")
})
