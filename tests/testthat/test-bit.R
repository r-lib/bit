test_that("Can create zero length bit objects", {
  expect_identical(bit(), bit(0))
  expect_identical(as.bit(), bit(0))
  expect_identical(as.bit(NULL), bit(0))
  expect_identical(as.bit(logical()), bit(0))
  expect_identical(as.bit(integer()), bit(0))
  expect_error(as.bit(factor()))
})

test_that("length<-.bit does set unused bits to FALSE", {
  b <- !bit(.BITS)
  length(b) <- 7
  b2 <- !bit(7)
  expect_identical(b, b2)
  length(b) <- .BITS
  length(b2) <- .BITS
  expect_identical(b, b2)
  b <- !bit(2 * .BITS)
  length(b) <- 7
  b2 <- !bit(7)
  expect_identical(b, b2)
  length(b) <- 2 * .BITS
  length(b2) <- 2 * .BITS
  expect_identical(b, b2)
})

test_that("length<-.bit does set new bits to FALSE", {
  b <- !bit(1)
  length(b) <- .BITS
  b2 <- bit(.BITS)
  b2[1] <- TRUE
  expect_identical(b, b2)
  b <- !bit(1)
  length(b) <- 2 * .BITS
  b2 <- bit(2 * .BITS)
  b2[1] <- TRUE
  expect_identical(b, b2)
})

test_that("c.bit does set unused bits to FALSE", {
  b <- !bit(.BITS - 1)
  b <- c(b, b)
  b2 <- !bit(2 * .BITS - 2)
  expect_identical(b, b2)
})

test_that("Can create zero length bitwhich objects", {
  expect_identical(bitwhich(), bitwhich(0))
  expect_identical(as.bitwhich(), bitwhich(0))
  expect_identical(as.bitwhich(NULL), bitwhich(0))
  expect_identical(as.bitwhich(logical()), bitwhich(0))
  expect_identical(as.bitwhich(integer()), bitwhich(0))
  expect_error(as.bitwhich(factor()))
})

# nolint start: undesirable_function_linter. structure() seems OK here.
patrick::with_parameters_test_that(
  "bitwhich() creates index-backed objects correctly:",
  {
    # Use double n and poslength to verify integer coercion in attributes.
    n <- 12
    y <- structure(
      expected,
      maxindex = 12L,
      poslength = as.integer(poslength),
      class = c("booltype", "bitwhich")
    )
    expect_identical(bitwhich(n, x), y)
    expect_identical(bitwhich(n, unique(x), has.dup = FALSE), y)
    expect_identical(bitwhich(n, sort(x), is.unsorted = FALSE), y)
    expect_identical(bitwhich(n, sort(unique(x)), is.unsorted = FALSE, has.dup = FALSE), y)
    expect_identical(bitwhich(n, expected, poslength = poslength), y)
  },
  .cases = patrick::cases(
    majority_pos_input = list(
      x = rep(3:10, 2),
      expected = c(-12L, -11L, -2L, -1L),
      poslength = 8
    ),
    minority_neg_input = list(
      x = -rev(rep(3:10, 2)),
      expected = c(1L, 2L, 11L, 12L),
      poslength = 4
    ),
    minority_pos_input = list(
      x = rep(5:6, 2),
      expected = 5:6,
      poslength = 2
    ),
    majority_neg_input = list(
      x = -rev(rep(5:6, 2)),
      expected = -6:-5,
      poslength = 10
    )
  )
)

test_that("bitwhich() creates extreme and zero-length objects correctly", {
  n <- 12
  y_true <- structure(TRUE, maxindex = 12L, poslength = 12L, class = c("booltype", "bitwhich"))
  expect_identical(bitwhich(n, TRUE), y_true)
  expect_identical(bitwhich(n, poslength = n), y_true)
  expect_identical(bitwhich(n, integer(), poslength = n), y_true)

  y_false <- structure(FALSE, maxindex = 12L, poslength = 0L, class = c("booltype", "bitwhich"))
  expect_identical(bitwhich(n), y_false)
  expect_identical(bitwhich(n, FALSE), y_false)
  expect_identical(bitwhich(n, poslength = 0), y_false)
  expect_identical(bitwhich(n, integer(), poslength = 0), y_false)

  y_zero <- structure(logical(0), maxindex = 0L, poslength = 0L, class = c("booltype", "bitwhich"))
  expect_identical(bitwhich(0), y_zero)
  expect_identical(bitwhich(0, poslength = 0), y_zero)
})
# nolint end: undesirable_function_linter.

patrick::with_parameters_test_that(
  "length<-.bitwhich does set new bits according to the rules given in details:",
  {
    length(w) <- new_len
    expect_identical(w, expected)
  },
  .cases = patrick::cases(
    empty = list(w = bitwhich(0), new_len = 2, expected = bitwhich(2, FALSE)),
    all_false = list(w = bitwhich(1, FALSE), new_len = 2, expected = bitwhich(2, FALSE)),
    all_true = list(w = bitwhich(1, TRUE), new_len = 2, expected = bitwhich(2, TRUE)),
    positive = list(w = bitwhich(6, 1:2), new_len = 12, expected = bitwhich(12, 1:2)),
    negative = list(w = bitwhich(6, -(2:1)), new_len = 12, expected = bitwhich(12, -(2:1)))
  )
)

test_that("c() works", {
  l <- b <- w <- list()
  for (k in 1:12) {
    l[[k]] <- rep_len(c(FALSE, TRUE), k)
    b[[k]] <- as.bit(l[[k]])
    w[[k]] <- as.bitwhich(l[[k]])
  }
  l <- do.call(c, l)
  b <- as.logical(do.call(c, b))
  w <- as.logical(do.call(c, w))
  expect_identical(b, l)
  expect_identical(w, l)
})

# nolint start: rep_len_linter. Specifically testing rep().
test_that("rep() works", {
  l <- c(FALSE, TRUE)
  b <- as.bit(l)
  w <- as.bitwhich(l)
  for (k in 1:(3 * .BITS)) {
    expect_identical(as.logical(rep(b, length.out=k)), rep(l, length.out=k))
    expect_identical(as.logical(rep(w, length.out=k)), rep(l, length.out=k))
  }
  for (k in 1:(2 * .BITS)) {
    expect_identical(as.logical(rep(b, k)), rep(l, k))
    expect_identical(as.logical(rep(w, k)), rep(l, k))
  }
})
# nolint end: rep_len_linter.

test_that("NAs are coerced to FALSE", {
  expect_identical(as.logical(as.bit(c(NA, FALSE, TRUE))), c(FALSE, FALSE, TRUE))
  expect_identical(as.logical(as.bitwhich(c(NA, FALSE, TRUE))), c(FALSE, FALSE, TRUE))
})

patrick::with_parameters_test_that(
  "coercions round-trip for 3-bit patterns and their random extensions:",
  {
    l <- c(i, j, k)
    expect_identical(as.logical(as.bit(l)), l)
    expect_identical(as.logical(as.bitwhich(l)), l)
    expect_identical(as.logical(as.bit(as.bit(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bitwhich(l))), l)
    expect_identical(as.logical(as.bit(as.bitwhich(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bit(l))), l)
    set.seed(1)
    n_reps <- if (sum(l) %in% c(0L, 3L)) 1L else 24L
    for (m in seq_len(n_reps)) {
      l <- sample(l, 3L * .BITS, TRUE)
      expect_identical(as.logical(as.bit(l)), l)
      expect_identical(as.logical(as.bitwhich(l)), l)
      expect_identical(as.logical(as.bit(as.bit(l))), l)
      expect_identical(as.logical(as.bitwhich(as.bitwhich(l))), l)
      expect_identical(as.logical(as.bit(as.bitwhich(l))), l)
      expect_identical(as.logical(as.bitwhich(as.bit(l))), l)
    }
  },
  .cases = expand.grid(i = c(FALSE, TRUE), j = c(FALSE, TRUE), k = c(FALSE, TRUE))
)

test_that("coercions work across lengths 0..3*.BITS", {
  set.seed(1)
  for (k in 0:(3 * .BITS)) {
    l <- sample(c(FALSE, TRUE), k, TRUE)
    expect_identical(as.logical(as.bit(l)), l)
    expect_identical(as.logical(as.bit(as.bit(l))), l)
    expect_identical(as.logical(as.bit(as.bitwhich(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bit(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bitwhich(l))), l)
  }
  set.seed(1)
  for (k in 0:(3 * .BITS)) {
    l <- sample(c(NA, FALSE, TRUE), k, TRUE)
    b <- as.bit(l)
    expect_identical(as.bit(as.bit(l)), b)
    expect_identical(as.bit(as.bit(as.bit(l))), b)
    expect_identical(as.bit(as.bit(as.bitwhich(l))), b)
    expect_identical(as.bit(as.bitwhich(as.bit(l))), b)
    expect_identical(as.bit(as.bitwhich(as.bitwhich(l))), b)
  }
  set.seed(1)
  for (k in 0:(3 * .BITS)) {
    i <- sample(-2:2, k, TRUE)
    expect_identical(as.logical(as.bit(i)), as.logical(i))
    expect_identical(as.logical(as.bitwhich(i)), as.logical(i))
    i <- as.double(i)
    expect_identical(as.logical(as.bit(i)), as.logical(i))
    expect_identical(as.logical(as.bitwhich(i)), as.logical(i))
  }
})


bool_op_cases <- local({
  N <- c(1L, .BITS - 1L, .BITS, .BITS + 1L)
  X <- c(rev(-N), N)
  grid <- expand.grid(n = N, x1 = X, x2 = X)
  grid[abs(grid$x1) <= grid$n & abs(grid$x2) <= grid$n, ]
})

patrick::with_parameters_test_that(
  "boolean operations work:",
  {
    fx <- function(x, n) as.integer(sign(x)) * sample(n, abs(x))
    set.seed(1)
    w1 <- bitwhich(n, fx(x1, n))
    w2 <- bitwhich(n, fx(x2, n))
    l1 <- as.logical(w1)
    l2 <- as.logical(w2)
    b1 <- as.bit(l1)
    b2 <- as.bit(l2)

    expect_unary_and_binary <- function(a, b, f) {
      expect_identical(f(!a), !f(a))
      expect_identical(f(a & b), f(a) & f(b))
      expect_identical(f(a | b), f(a) | f(b))
      expect_identical(f(a == b), f(a) == f(b))
      expect_identical(f(a != b), f(a) != f(b))
      expect_identical(f(xor(a, b)), xor(f(a), f(b)))
    }
    expect_binary_typed <- function(a, b, f) {
      expect_identical(a & b, f(a) & f(b))
      expect_identical(a | b, f(a) | f(b))
      expect_identical(a == b, f(a) == f(b))
      expect_identical(a != b, f(a) != f(b))
      expect_identical(xor(a, b), xor(f(a), f(b)))
    }

    expect_unary_and_binary(w1, w2, as.logical)
    expect_unary_and_binary(b1, b2, as.logical)
    expect_binary_typed(b1, w2, as.bit)
    expect_binary_typed(w1, b2, as.bit)
    expect_binary_typed(b1, l2, as.logical)
    expect_binary_typed(l1, b2, as.logical)
    expect_binary_typed(l1, w2, as.logical)
    expect_binary_typed(w1, l2, as.logical)
  },
  .cases = bool_op_cases
)


patrick::with_parameters_test_that(
  "promotion is correct in boolean operations and concatenation:",
  {
    ctors <- list(logical = logical, bit = bit, bitwhich = bitwhich)
    x1 <- ctors[[t1]](n1)
    x2 <- ctors[[t2]](n2)
    expected <- min(booltypes[[t1]], booltypes[[t2]])
    expect_identical(booltype(x1 & x2), expected)
    expect_identical(booltype(x1 | x2), expected)
    expect_identical(booltype(x1 == x2), expected)
    expect_identical(booltype(x1 != x2), expected)
    expect_identical(booltype(xor(x1, x2)), expected)
    if (t1 != "logical") { # c with first argument logical does not dispatch
      expect_identical(booltype(c(x1, x2)), expected)
    }
    expect_identical(booltype(c.booltype(x1, x2)), expected)
  },
  .cases = expand.grid(
    t1 = c("logical", "bit", "bitwhich"),
    t2 = c("logical", "bit", "bitwhich"),
    n1 = c(2L, 4L),
    n2 = c(2L, 4L),
    stringsAsFactors = FALSE
  )
)


subscript_cases <- local({
  N <- c(1L, .BITS - 1L, .BITS, .BITS + 1L)
  X <- c(rev(-N), N)
  grid <- expand.grid(n = N, x = X)
  grid[abs(grid$x) <= grid$n, ]
})

patrick::with_parameters_test_that(
  "subscript operations work:",
  {
    N <- c(1L, .BITS - 1L, .BITS, .BITS + 1L)
    J <- c(rev(-N), 0L, N)
    fx <- function(x, n) as.integer(sign(x)) * sample(n, abs(x), TRUE)
    fi <- function(x, n) as.integer(sign(x)) * sample(0:n, abs(x), FALSE)

    set.seed(1)
    w <- bitwhich(n, fx(x, n))
    l <- as.logical(w)
    b <- as.bit(l)
    I <- lapply(J[abs(J) <= n], fi, n = n)
    I <- c(list(FALSE, TRUE), I, lapply(I, as.which, maxindex = n))
    for (i in I) {
      info <- paste("i =", deparse1(i))
      v <- l[i]
      expect_identical(b[i], v, ignore_attr = "vmode", info = info)
      expect_identical(w[i], v, ignore_attr = "vmode", info = info)
      l2 <- l
      l2[i] <- !v
      b2 <- b
      b2[i] <- !v
      expect_identical(b2, as.bit(l2), info = info)
      w2 <- w
      w2[i] <- !v
      expect_identical(w2, as.bitwhich(l2), info = info)
      if (length(v) > 1L && (length(v) %% 2L) == 0L) {
        v2 <- !v[seq_len(ceiling(length(v) / 2))]
        l2 <- l
        l2[i] <- v2
        b2 <- b
        b2[i] <- v2
        expect_identical(b2, as.bit(l2), info = info)
        w2 <- w
        w2[i] <- v2
        expect_identical(w2, as.bitwhich(l2), info = info)
      }
    }

    rng <- quicksort2(sample(n, 2L, TRUE))
    i <- ri(rng[1L], rng[2L], n)
    i2 <- i[1L]:i[2L]
    v <- l[i2]
    expect_identical(b[i], v, ignore_attr = "vmode")
    expect_identical(w[i], v, ignore_attr = "vmode")
    l2 <- l
    l2[i2] <- !v
    b2 <- b
    b2[i] <- !v
    expect_identical(b2, as.bit(l2))
    w2 <- w
    w2[i] <- !v
    expect_identical(w2, as.bitwhich(l2))
    if (length(v) > 1L && (length(v) %% 2L) == 0L) {
      v2 <- !v[seq_len(ceiling(length(v) / 2))]
      l2 <- l
      l2[i2] <- v2
      b2 <- b
      b2[i] <- v2
      expect_identical(b2, as.bit(l2))
      w2 <- w
      w2[i] <- v2
      expect_identical(w2, as.bitwhich(l2))
    }

    i <- sample(n, 1L)
    v <- l[[i]]
    expect_identical(b[[i]], v, ignore_attr = "vmode")
    expect_identical(w[[i]], v, ignore_attr = "vmode")
    l2 <- l
    l2[[i]] <- !v
    b2 <- b
    b2[[i]] <- !v
    expect_identical(b2, as.bit(l2))
    w2 <- w
    w2[[i]] <- !v
    expect_identical(w2, as.bitwhich(l2))
  },
  .cases = subscript_cases
)


agg_min <- function(x) {
  if (booltype(x) != "logical") return(min(x))
  if (!any(x)) return(NA_integer_)
  which.max(x)
}

agg_max <- function(x) {
  if (booltype(x) != "logical") return(max(x))
  if (!any(x)) return(NA_integer_)
  length(x) - which.max(rev(x)) + 1L
}

agg_range <- function(x) {
  if (booltype(x) == "logical") range.booltype(x) else range(x)
}

agg_summary <- function(x) {
  if (booltype(x) == "logical") summary.booltype(x) else summary(x)
}

aggregation_cases <- local({
  grid <- expand.grid(
    d = c("full_range", "begin_range", "end_range", "begin_scalar", "end_scalar"),
    i = c("id", "not"),
    a = c("logical", "bit", "bitwhich", "which", "ri"),
    stringsAsFactors = FALSE
  )
  grid[!(grid$i == "not" & grid$a %in% c("which", "ri")), ]
})

patrick::with_parameters_test_that(
  "aggregation functions work:",
  {
    D <- list(
      full_range = ri(1, 128, 128),
      begin_range = ri(1, 5, 128),
      end_range = ri(99, 128, 128),
      begin_scalar = ri(1, 1, 128),
      end_scalar = ri(128, 128, 128)
    )
    I <- list(id = function(x) x, not = function(x) !x)
    A <- list(
      logical = as.logical,
      bit = as.bit,
      bitwhich = as.bitwhich,
      which = as.which,
      ri = function(x) x
    )
    S1 <- list(any = any, all = all, sum = sum)
    S2 <- list(min = agg_min, max = agg_max, range = agg_range, summary = agg_summary)
    S3 <- list(
      sum = sum.booltype,
      min = min.booltype,
      max = max.booltype,
      range = range.booltype,
      summary = summary.booltype
    )
    x <- I[[i]](as.logical(D[[d]]))
    y <- I[[i]](A[[a]](D[[d]]))
    expect_same_aggregations(y, x, S1)
    if (a != "which") {
      expect_same_aggregations(y, x, S2)
      expect_same_aggregations(y, x, S3)
    }
  },
  .cases = aggregation_cases
)

test_that("rev() methods work", {
  x = c(FALSE, TRUE)
  expect_identical(rev(as.bit(x)), as.bit(rev(x)))
  expect_identical(rev(as.bitwhich(x)), as.bitwhich(rev(x)))
})

test_that("as.integer method for bit works", {
  expect_identical(as.integer(as.bit(0:1)), 0:1)
})

test_that("sum() works for bits", {
  expect_identical(sum(bit()), 0L)
})

test_that("xor.logical() preserves dimensions and names, and matches base::xor()", {
  m <- matrix(c(TRUE, FALSE, TRUE, NA), nrow = 2L, dimnames = list(c("r1", "r2"), c("c1", "c2")))
  m2 <- matrix(c(FALSE, FALSE, TRUE, TRUE), nrow = 2L)
  expect_identical(xor(m, m), base::xor(m, m))
  expect_identical(xor(m, m2), base::xor(m, m2))
  expect_identical(xor(m, TRUE), base::xor(m, TRUE))
  expect_identical(xor(TRUE, m), base::xor(TRUE, m))

  a <- array(c(TRUE, FALSE), dim = c(2L, 2L, 2L))
  expect_identical(xor(a, a), base::xor(a, a))

  v <- c(a = TRUE, b = FALSE, c = NA)
  expect_identical(xor(v, c(TRUE, TRUE, FALSE)), base::xor(v, c(TRUE, TRUE, FALSE)))

  # Mixed logical + numeric/integer matrices and booltype inputs
  mi <- matrix(c(0L, 2L, 1L, 0L), nrow = 2L)
  expect_identical(xor(m, mi), base::xor(m, mi))
  expect_identical(xor(c(TRUE, FALSE, TRUE, FALSE), mi), base::xor(c(TRUE, FALSE, TRUE, FALSE), mi))
  expect_identical(
    xor(c(TRUE, FALSE, NA), as.bit(c(TRUE, TRUE, FALSE))),
    c(FALSE, TRUE, NA)
  )
  expect_identical(
    xor(c(TRUE, FALSE), as.bitwhich(c(TRUE, TRUE))),
    c(FALSE, TRUE)
  )
})

test_that("xor.default() matches base::xor() silently", {
  m <- matrix(c(0L, 1L, 2L, 0L), nrow = 2L)
  expect_silent(res <- xor(m, m))
  expect_identical(res, base::xor(m, m))
  expect_silent(res_raw <- xor(as.raw(1L), as.raw(3L)))
  expect_identical(res_raw, base::xor(as.raw(1L), as.raw(3L)))
})

test_that("bitwhich() validates arguments and edge cases", {
  expect_error(bitwhich(0L, poslength = 1L), "maxindex=0 given with poslength or x")
  expect_error(bitwhich(0L, TRUE), "maxindex=0 given with poslength or x")
  expect_error(bitwhich(0L, 1L), "maxindex=0 given with poslength or x")

  expect_error(bitwhich(10L, c(TRUE, FALSE)), "logical x should be scalar FALSE or TRUE")
  expect_error(bitwhich(10L, NA), "logical x should be scalar FALSE or TRUE")
  expect_error(bitwhich(10L, TRUE, poslength = 5L), "x == TRUE implies poslength == maxindex")
  expect_error(bitwhich(10L, FALSE, poslength = 5L), "x == FALSE implies poslength == 0")

  expect_error(
    bitwhich(10L, c(1L, NA_integer_)),
    "NA positions not allowed (neither positive nor negative)",
    fixed = TRUE
  )
  expect_error(bitwhich(10L, c(-1L, 1L)), "mixed negative and positive subscripts not allowed")
  expect_error(bitwhich(10L, -11L), "index value outside -maxindex..-1")
  expect_error(bitwhich(10L, 11L), "index value outside 1..maxindex")

  expect_error(bitwhich(10L, c(3L, 2L, 1L), poslength = 3L), "x is not sorted unique")
  expect_error(bitwhich(10L, c(-2L, -1L), poslength = 5L), "wrong poslength")
  expect_error(bitwhich(10L, c(1L, 2L), poslength = 5L), "wrong poslength")

  expect_error(bitwhich(10L, xempty = NA), "xempty must be FALSE or TRUE")
  expect_error(bitwhich(10L, xempty = c(TRUE, FALSE)), "xempty must be FALSE or TRUE")
  expect_error(bitwhich(10L, poslength = 5L), "need x with extreme poslength")

  # Valid edge-case constructions via public accessors
  expect_identical(as.logical(bitwhich(0L)), logical())
  expect_identical(as.logical(bitwhich(0L, FALSE, poslength = 0L)), logical())
  expect_identical(as.logical(bitwhich(4L, xempty = TRUE)), rep(TRUE, 4L))
  expect_identical(as.logical(bitwhich(4L, xempty = FALSE)), rep(FALSE, 4L))
  expect_identical(as.logical(bitwhich(4L, poslength = 4L)), rep(TRUE, 4L))
  expect_identical(as.logical(bitwhich(4L, poslength = 0L)), rep(FALSE, 4L))
  expect_identical(as.logical(bitwhich(4L, TRUE, poslength = 4L)), rep(TRUE, 4L))
  expect_identical(as.logical(bitwhich(4L, FALSE, poslength = 0L)), rep(FALSE, 4L))
  expect_identical(as.logical(bitwhich(4L, c(1L, 3L), poslength = 2L)), c(TRUE, FALSE, TRUE, FALSE))
  expect_identical(
    as.logical(bitwhich(4L, c(1L, 2L, 3L), poslength = 3L)),
    c(TRUE, TRUE, TRUE, FALSE)
  )
  expect_identical(
    as.logical(bitwhich(4L, c(-4L, -2L), poslength = 2L)),
    c(TRUE, FALSE, TRUE, FALSE)
  )
  expect_identical(as.logical(bitwhich(4L, -4L, poslength = 3L)), c(TRUE, TRUE, TRUE, FALSE))
})

test_that("[.bit handles bit/bitwhich subscripts, sparse negatives, and invalid inputs", {
  b <- as.bit(c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_identical(unattr(b[as.bit(c(TRUE, FALSE, TRUE, FALSE, FALSE))]), c(TRUE, TRUE))
  expect_identical(unattr(b[bitwhich(5L, c(1L, 3L))]), c(TRUE, TRUE))
  expect_identical(unattr(b[bitwhich(5L, TRUE)]), as.logical(b))
  expect_identical(unattr(b[bitwhich(5L, FALSE)]), logical())

  expect_error(b[ri(1L, 6L)], "illegal range index 'ri'")

  # Unsorted sparse negative subscript (density < 0.05) triggers sort.int()
  b_long <- bit(100L)
  b_long[c(1L, 50L, 100L)] <- TRUE
  expect_identical(unattr(b_long[c(-1L, -100L)]), as.logical(b_long)[c(-1L, -100L)])

  expect_error(b[c(TRUE, FALSE)], "only scalar TRUE or FALSE allowed")
  expect_error(b["a"], "subscript must be ri or integer")
})

test_that("[<-.bit covers bit/bitwhich/ri/which growth, warnings, and errors", {
  b <- as.bit(c(TRUE, FALSE, TRUE, FALSE, TRUE))
  b[as.bit(c(TRUE, FALSE, FALSE, FALSE, TRUE))] <- FALSE
  expect_identical(as.logical(b), c(FALSE, FALSE, TRUE, FALSE, FALSE))

  b[bitwhich(5L, c(2L, 4L))] <- TRUE
  expect_identical(as.logical(b), c(FALSE, TRUE, TRUE, TRUE, FALSE))

  expect_error(b[c(TRUE, FALSE)] <- TRUE, "logical only scalar TRUE or FALSE allowed")
  expect_error(b[NA] <- TRUE, "logical only scalar TRUE or FALSE allowed")
  expect_error(b[TRUE] <- logical(), "replacement has length zero")
  expect_warning(
    b[TRUE] <- c(TRUE, FALSE),
    "number of items to replace is not a multiple of replacement length"
  )
  expect_identical(as.logical(b), c(TRUE, FALSE, TRUE, FALSE, TRUE))

  # Range index growth and warnings
  b_short <- bit(3L)
  b_short[ri(1L, 5L)] <- TRUE
  expect_identical(as.logical(b_short), rep(TRUE, 5L))
  expect_error(b[ri(1L, 2L)] <- logical(), "replacement has length zero")
  expect_warning(
    b[ri(1L, 3L)] <- c(TRUE, FALSE),
    "number of items to replace is not a multiple of replacement length"
  )

  # which growth, NA/mixed/empty/recycling checks, and invalid subscript type
  b_grow <- bit(3L)
  b_grow[as.which(c(1L, 5L), maxindex = 5L)] <- TRUE
  expect_identical(as.logical(b_grow), c(TRUE, FALSE, FALSE, FALSE, TRUE))

  expect_error(b[c(1L, NA_integer_)] <- TRUE, "NAs are not allowed in subscripted assignments")
  expect_error(b[c(-1L, 1L)] <- TRUE, "only 0's may be mixed with negative subscripts")
  expect_error(b[1:2] <- logical(), "replacement has length zero")
  expect_warning(
    b[1:3] <- c(TRUE, FALSE),
    "number of items to replace is not a multiple of replacement length"
  )
  expect_error(b["a"] <- TRUE, "subscript must be integer")
})

test_that("[<-.bitwhich covers missing/negative/error/warning branches", {
  w <- bitwhich(5L, FALSE)
  w[] <- TRUE
  expect_identical(as.logical(w), rep(TRUE, 5L))

  expect_error(w[bit(5L)] <- TRUE, "please use as.which\\(bit\\)")
  expect_error(w[bitwhich(5L, 1L)] <- TRUE, "please use unclass\\(bitwhich\\)")
  expect_error(w[c(TRUE, FALSE)] <- TRUE, "logical only scalar TRUE or FALSE allowed")
  expect_error(w[NA] <- TRUE, "logical only scalar TRUE or FALSE allowed")
  expect_error(w[TRUE] <- logical(), "replacement has length zero")
  expect_warning(
    w[TRUE] <- c(TRUE, FALSE),
    "number of items to replace is not a multiple of replacement length"
  )
  expect_identical(as.logical(w), c(TRUE, FALSE, TRUE, FALSE, TRUE))

  w_ri <- bitwhich(3L, FALSE)
  w_ri[ri(1L, 5L, 5L)] <- TRUE
  expect_identical(as.logical(w_ri), rep(TRUE, 5L))
  expect_error(w[c(1L, NA_integer_)] <- TRUE, "NAs are not allowed in subscripted assignments")
  expect_error(w[c(-1L, 1L)] <- TRUE, "only 0's may be mixed with negative subscripts")
  expect_error(w[1:2] <- logical(), "replacement has length zero")
  expect_error(w["a"] <- TRUE, "subscript must be integer")

  # Negative subscripts transitioning from all-FALSE and all-TRUE bitwhich
  w_false <- bitwhich(5L, FALSE)
  w_false[-c(1L, 2L)] <- TRUE
  expect_identical(as.logical(w_false), c(FALSE, FALSE, TRUE, TRUE, TRUE))

  w_true <- bitwhich(5L, TRUE)
  w_true[-c(1L, 2L)] <- FALSE
  expect_identical(as.logical(w_true), c(TRUE, TRUE, FALSE, FALSE, FALSE))

  w_true2 <- bitwhich(5L, TRUE)
  w_true2[c(1L, 2L)] <- FALSE
  expect_identical(as.logical(w_true2), c(FALSE, FALSE, TRUE, TRUE, TRUE))
})
