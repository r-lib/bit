test_that("basic coercion and subscript regression tests for bit pass", {
  expect_identical(unattr(as.bit(c(FALSE, NA, TRUE))[]), c(FALSE, FALSE, TRUE))

  l <- TRUE
  b <- as.bit(l)
  expect_error(b[-c(1, 0, 1, NA)], "only 0's may be mixed with negative subscripts")
  expect_identical(unattr(b[c(2, 1, 0, 1, NA)]), l[c(2, 1, 0, 1, NA)])

  l[0] <- TRUE
  b[0] <- TRUE
  expect_identical(unattr(b[]), l)

  l[2] <- TRUE
  b[2] <- TRUE
  expect_identical(unattr(b[]), ifelse(is.na(l), FALSE, l))

  l[.BITS + 1] <- FALSE
  b[.BITS + 1] <- NA
  expect_identical(unattr(b[]), ifelse(is.na(l), FALSE, l))

  expect_identical(unattr(b[TRUE]), ifelse(is.na(l[TRUE]), FALSE, l[TRUE]))
  expect_identical(unattr(b[FALSE]), ifelse(is.na(l[FALSE]), FALSE, l[FALSE]))
})

test_that("randomized regression tests for bit and bitwhich pass", {
  withr::local_seed(1L)
  pool <- c(FALSE, TRUE)
  for (i in seq_len(50L)) {
    n <- sample(seq_len(2L * .BITS), 1L)
    l <- sample(pool, n, TRUE)
    b <- as.bit(l)
    expect_identical(as.logical(b), l)
    expect_bit_summaries(b, l)

    w <- as.which(l)
    expect_identical(as.which(as.bit(w, n)), w)
    expect_bitwhich_vector(as.bitwhich(b), l)

    l2 <- sample(pool, n, TRUE)
    expect_bool_ops(b, as.bit(l2), l, l2)
    expect_bool_ops(as.bitwhich(l), as.bitwhich(l2), l, l2)

    n2 <- sample(seq_len(n), 1L)
    j <- sample(seq_len(n), n2)
    expect_identical(unattr(b[j]), l[j])

    new_value <- sample(pool, n2, TRUE)
    l[j] <- new_value
    b[j] <- new_value
    expect_identical(unattr(b[]), l)

    if (n %% 2L) {
      new_value <- sample(pool, 1L)
      l[] <- new_value
      b[] <- new_value
    } else {
      l[] <- pool
      b[] <- pool
    }
    expect_identical(as.logical(b), l)
  }
})

patrick::with_parameters_test_that(
  "exhaustive bitwhich combinations match logical operations:",
  {
    logicals <- list(
      all_false = c(FALSE, FALSE, FALSE),
      one_true = c(FALSE, FALSE, TRUE),
      two_true = c(FALSE, TRUE, TRUE),
      all_true = c(TRUE, TRUE, TRUE)
    )
    lx <- logicals[[x]]
    ly <- logicals[[y]]
    bx <- as.bitwhich(lx)
    by <- as.bitwhich(ly)

    expect_identical(as.logical(bx), lx)
    expect_identical(as.logical(bx & by), lx & ly)
    expect_identical(as.logical(bx | by), lx | ly)
    expect_identical(as.logical(xor(bx, by)), xor(lx, ly))
    expect_identical(as.logical(c(bx, by)), c(lx, ly))
  },
  .cases = expand.grid(
    x = c("all_false", "one_true", "two_true", "all_true"),
    y = c("all_false", "one_true", "two_true", "all_true"),
    stringsAsFactors = FALSE
  )
)

test_that("sequential single-bit replacement matches logical", {
  n <- 2L * .BITS
  l <- logical(n)
  b <- bit(n)
  for (i in seq_len(n)) {
    l[i] <- TRUE
    b[i] <- TRUE
    expect_identical(as.logical(b), l)
  }
})

test_that("some old regression tests are also OK for bitwhich", {
  expect_error(TRUE[c(-1, 1)], label="positive mixed with zeros")
  expect_error(as.bit(TRUE)[c(-1, 1)], label="positive mixed with zeros")
  expect_error(as.bitwhich(TRUE)[c(-1, 1)], label="positive mixed with zeros")

  expect_error(TRUE[c(-1, NA)], label="NA mixed with zeros")
  expect_error(as.bit(TRUE)[c(-1, NA)], label="NA mixed with zeros")
  expect_error(as.bitwhich(TRUE)[c(-1, NA)], label="NA mixed with zeros")

  expect_identical(
    as.bit(TRUE)[c(2, 1, 0, 1, NA)],
    TRUE[c(2, 1, 0, 1, NA)],
    ignore_attr="vmode"
  )
  expect_identical(
    as.bitwhich(TRUE)[c(2, 1, 0, 1, NA)],
    TRUE[c(2, 1, 0, 1, NA)],
    ignore_attr="vmode"
  )

  l = FALSE
  l[0L] = TRUE

  b = as.bit(FALSE)
  b[0L] = TRUE
  expect_identical(as.logical(b), l)
  w = as.bitwhich(FALSE)
  w[0L] = TRUE
  expect_identical(as.logical(w), l)

  l = FALSE
  l[2L] = TRUE

  b = as.bit(FALSE)
  b[2L] = TRUE
  expect_identical(as.logical(b), l)
  w = as.bitwhich(FALSE)
  w[2L] = TRUE
  expect_identical(as.logical(w), l)

  l = FALSE
  l[.BITS + 1L] = FALSE
  l[is.na(l)] = FALSE

  b = as.bit(FALSE)
  b[.BITS + 1L] = NA
  expect_identical(as.logical(b), l)
  w = as.bitwhich(FALSE)
  w[.BITS + 1L] = NA
  expect_identical(as.logical(w), l)

  expect_identical(
    as.bit(rep(c(FALSE, TRUE), .BITS))[TRUE],
    rep(c(FALSE, TRUE), .BITS)[TRUE],
    ignore_attr="vmode",
    label="subscripting with scalar TRUE"
  )
  expect_identical(
    as.bitwhich(rep(c(FALSE, TRUE), .BITS))[TRUE],
    rep(c(FALSE, TRUE), .BITS)[TRUE],
    ignore_attr="vmode",
    label="subscripting with scalar TRUE"
  )

  expect_identical(
    as.bit(rep(c(FALSE, TRUE), .BITS))[FALSE],
    rep(c(FALSE, TRUE), .BITS)[FALSE],
    ignore_attr="vmode",
    label="subscripting with scalar FALSE"
  )
  expect_identical(
    as.bitwhich(rep(c(FALSE, TRUE), .BITS))[FALSE],
    rep(c(FALSE, TRUE), .BITS)[FALSE],
    ignore_attr="vmode",
    label="subscripting with scalar FALSE"
  )
})
