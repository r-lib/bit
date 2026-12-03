expect_bit_summaries <- function(l, b) {
  testthat::expect_identical(c(all=all(b), any=any(b)), c(all=all(l), any=any(l)))
  if (any(l)) {
    w <- as.which(l)
    expected <- c(
      min=min(w),
      max=max(w),
      range=range(w),
      sum=sum(l),
      summary=c(`FALSE`=length(l) - sum(l), `TRUE`=sum(l), Min.=min(w), Max.=max(w))
    )
  } else {
    expected <- c(
      min=NA_integer_,
      max=NA_integer_,
      range=c(NA_integer_, NA_integer_),
      sum=sum(l),
      summary=c(`FALSE`=length(l) - sum(l), `TRUE`=sum(l), Min.=NA_integer_, Max.=NA_integer_)
    )
  }
  actual <- c(min=min(b), max=max(b), range=range(b), sum=sum(b), summary=summary(b))
  testthat::expect_identical(actual, expected)
}

expect_bitwhich_vector <- function(l, n) {
  s <- sum(l)
  if (s == 0L) {
    expected <- FALSE
  } else if (s == n) {
    expected <- TRUE
  } else if (s > n %/% 2L) {
    expected <- -rev(which(!l))
  } else {
    expected <- which(l)
  }
  testthat::expect_identical(as.vector(as.bitwhich(as.bit(l))), expected)
}

expect_bool_ops <- function(l, l2, x, x2) {
  testthat::expect_identical(as.logical(!x), !l)
  testthat::expect_identical(as.logical(x & x2), l & l2)
  testthat::expect_identical(as.logical(x | x2), l | l2)
  testthat::expect_identical(as.logical(xor(x, x2)), xor(l, l2))
  testthat::expect_identical(as.logical(x != x2), l != l2)
  testthat::expect_identical(as.logical(x == x2), l == l2)
}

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
  set.seed(1L)
  pool <- c(FALSE, TRUE)
  for (i in seq_len(50L)) {
    n <- sample(seq_len(2L * .BITS), 1L)
    l <- sample(pool, n, TRUE)
    b <- as.bit(l)
    expect_identical(as.logical(b), l)
    expect_bit_summaries(l, b)

    w <- as.which(l)
    expect_identical(as.which(as.bit(w, n)), w)
    expect_bitwhich_vector(l, n)

    l2 <- sample(pool, n, TRUE)
    expect_bool_ops(l, l2, b, as.bit(l2))
    expect_bool_ops(l, l2, as.bitwhich(l), as.bitwhich(l2))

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

test_that("exhaustive bitwhich combinations match logical operations", {
  logicals <- list(
    c(FALSE, FALSE, FALSE),
    c(FALSE, FALSE, TRUE),
    c(FALSE, TRUE, TRUE),
    c(TRUE, TRUE, TRUE)
  )
  bitwhichs <- lapply(logicals, as.bitwhich)

  for (i in seq_along(logicals)) {
    expect_identical(as.logical(bitwhichs[[i]]), logicals[[i]])
    for (j in seq_along(logicals)) {
      expect_identical(as.logical(bitwhichs[[i]] & bitwhichs[[j]]), logicals[[i]] & logicals[[j]])
      expect_identical(as.logical(bitwhichs[[i]] | bitwhichs[[j]]), logicals[[i]] | logicals[[j]])
      expect_identical(
        as.logical(xor(bitwhichs[[i]], bitwhichs[[j]])),
        xor(logicals[[i]], logicals[[j]])
      )
      expect_identical(
        as.logical(c(bitwhichs[[i]], bitwhichs[[j]])),
        c(logicals[[i]], logicals[[j]])
      )
    }
  }
})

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
