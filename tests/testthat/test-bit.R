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
patrick::with_parameters_test_that(
  "rep(length.out = k) works:",
  {
    l <- c(FALSE, TRUE)
    expect_identical(as.logical(rep(as.bit(l), length.out = k)), rep(l, length.out = k))
    expect_identical(as.logical(rep(as.bitwhich(l), length.out = k)), rep(l, length.out = k))
  },
  k = seq_len(3L * .BITS)
)

patrick::with_parameters_test_that(
  "rep(times = k) works:",
  {
    l <- c(FALSE, TRUE)
    expect_identical(as.logical(rep(as.bit(l), k)), rep(l, k))
    expect_identical(as.logical(rep(as.bitwhich(l), k)), rep(l, k))
  },
  k = seq_len(2L * .BITS)
)
# nolint end: rep_len_linter.

test_that("NAs are coerced to FALSE", {
  expect_identical(as.logical(as.bit(c(NA, FALSE, TRUE))), c(FALSE, FALSE, TRUE))
  expect_identical(as.logical(as.bitwhich(c(NA, FALSE, TRUE))), c(FALSE, FALSE, TRUE))
})

patrick::with_parameters_test_that(
  "coercions round-trip for 3-bit patterns and their random extensions:",
  {
    l <- c(i, j, k)
    if (m > 0L) {
      l <- withr::with_seed(m, sample(l, 3L * .BITS, TRUE))
    }
    expect_identical(as.logical(as.bit(l)), l)
    expect_identical(as.logical(as.bitwhich(l)), l)
    expect_identical(as.logical(as.bit(as.bit(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bitwhich(l))), l)
    expect_identical(as.logical(as.bit(as.bitwhich(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bit(l))), l)
  },
  .cases = subset(
    expand.grid(i = c(FALSE, TRUE), j = c(FALSE, TRUE), k = c(FALSE, TRUE), m = 0:24),
    m <= 1L | (i + j + k) %in% 1:2
  )
)

patrick::with_parameters_test_that(
  "coercions work across lengths 0..3*.BITS:",
  {
    withr::with_seed(k + 1L, {
      l <- sample(c(FALSE, TRUE), k, TRUE)
      l_na <- sample(c(NA, FALSE, TRUE), k, TRUE)
      i <- sample(-2:2, k, TRUE)
    })
    expect_identical(as.logical(as.bit(l)), l)
    expect_identical(as.logical(as.bit(as.bit(l))), l)
    expect_identical(as.logical(as.bit(as.bitwhich(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bit(l))), l)
    expect_identical(as.logical(as.bitwhich(as.bitwhich(l))), l)

    b <- as.bit(l_na)
    expect_identical(as.bit(as.bit(l_na)), b)
    expect_identical(as.bit(as.bit(as.bit(l_na))), b)
    expect_identical(as.bit(as.bit(as.bitwhich(l_na))), b)
    expect_identical(as.bit(as.bitwhich(as.bit(l_na))), b)
    expect_identical(as.bit(as.bitwhich(as.bitwhich(l_na))), b)

    expect_identical(as.logical(as.bit(i)), as.logical(i))
    expect_identical(as.logical(as.bitwhich(i)), as.logical(i))
    d <- as.double(i)
    expect_identical(as.logical(as.bit(d)), as.logical(d))
    expect_identical(as.logical(as.bitwhich(d)), as.logical(d))
  },
  k = 0:(3L * .BITS)
)


bool_op_cases <- local({
  N <- c(1L, .BITS - 1L, .BITS, .BITS + 1L)
  X <- c(rev(-N), N)
  subset(expand.grid(n = N, x1 = X, x2 = X), abs(x1) <= n & abs(x2) <= n)
})

patrick::with_parameters_test_that(
  "boolean operations work:",
  {
    fx <- function(x, n) as.integer(sign(x)) * sample(n, abs(x))
    withr::with_seed(1L, {
      w1 <- bitwhich(n, fx(x1, n))
      w2 <- bitwhich(n, fx(x2, n))
    })
    l1 <- as.logical(w1)
    l2 <- as.logical(w2)
    b1 <- as.bit(l1)
    b2 <- as.bit(l2)

    expect_bool_ops(w1, w2, l1, l2)
    expect_bool_ops(b1, b2, l1, l2)
    expect_binary_bool_ops(b1, w2, as.bit)
    expect_binary_bool_ops(w1, b2, as.bit)
    expect_binary_bool_ops(b1, l2, as.logical)
    expect_binary_bool_ops(l1, b2, as.logical)
    expect_binary_bool_ops(l1, w2, as.logical)
    expect_binary_bool_ops(w1, l2, as.logical)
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


subscript_index_cases <- local({
  N <- c(1L, .BITS - 1L, .BITS, .BITS + 1L)
  X <- c(rev(-N), N)
  J <- c(rev(-N), 0L, N)
  rbind(
    subset(
      expand.grid(
        n = N, x = X, idx_type = c("FALSE", "TRUE"), j = NA_integer_,
        stringsAsFactors = FALSE
      ),
      abs(x) <= n
    ),
    subset(
      expand.grid(
        n = N, x = X, idx_type = c("integer", "which"), j = J,
        stringsAsFactors = FALSE
      ),
      abs(x) <= n & abs(j) <= n
    )
  )
})

patrick::with_parameters_test_that(
  "subscript [ and [<- work for logical, integer, and which indices:",
  {
    withr::with_seed(1L, {
      w <- bitwhich(n, as.integer(sign(x)) * sample(n, abs(x), TRUE))
      i <- switch(
        idx_type,
        "FALSE" = FALSE,
        "TRUE" = TRUE,
        integer = as.integer(sign(j)) * sample(0:n, abs(j), FALSE),
        which = as.which(as.integer(sign(j)) * sample(0:n, abs(j), FALSE), maxindex = n)
      )
    })
    l <- as.logical(w)
    b <- as.bit(l)

    v <- l[i]
    expect_identical(b[i], v, ignore_attr = "vmode")
    expect_identical(w[i], v, ignore_attr = "vmode")
    l2 <- l
    l2[i] <- !v
    b2 <- b
    b2[i] <- !v
    expect_identical(b2, as.bit(l2))
    w2 <- w
    w2[i] <- !v
    expect_identical(w2, as.bitwhich(l2))
    if (length(v) > 1L && (length(v) %% 2L) == 0L) {
      v2 <- !v[seq_len(ceiling(length(v) / 2))]
      l2 <- l
      l2[i] <- v2
      b2 <- b
      b2[i] <- v2
      expect_identical(b2, as.bit(l2))
      w2 <- w
      w2[i] <- v2
      expect_identical(w2, as.bitwhich(l2))
    }
  },
  .cases = subscript_index_cases
)

subscript_cases <- local({
  N <- c(1L, .BITS - 1L, .BITS, .BITS + 1L)
  X <- c(rev(-N), N)
  subset(expand.grid(n = N, x = X), abs(x) <= n)
})

patrick::with_parameters_test_that(
  "subscript operations work for ri and [[:",
  {
    withr::with_seed(1L, {
      w <- bitwhich(n, as.integer(sign(x)) * sample(n, abs(x), TRUE))
      rng <- quicksort2(sample(n, 2L, TRUE))
      i_elem <- sample(n, 1L)
    })
    l <- as.logical(w)
    b <- as.bit(l)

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

    v <- l[[i_elem]]
    expect_identical(b[[i_elem]], v, ignore_attr = "vmode")
    expect_identical(w[[i_elem]], v, ignore_attr = "vmode")
    l2 <- l
    l2[[i_elem]] <- !v
    b2 <- b
    b2[[i_elem]] <- !v
    expect_identical(b2, as.bit(l2))
    w2 <- w
    w2[[i_elem]] <- !v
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
  .cases = subset(
    expand.grid(
      d = c("full_range", "begin_range", "end_range", "begin_scalar", "end_scalar"),
      i = c("id", "not"),
      a = c("logical", "bit", "bitwhich", "which", "ri"),
      stringsAsFactors = FALSE
    ),
    !(i == "not" & a %in% c("which", "ri"))
  )
)

test_that("rev() methods work", {
  x = c(FALSE, TRUE)
  expect_identical(rev(as.bit(x)), as.bit(rev(x)))
  expect_identical(rev(as.bitwhich(x)), as.bitwhich(rev(x)))

  # Word-boundary and multi-word reversal including multiples of .BITS >= 64 (#97)
  b64 <- as.bit(c(rep(FALSE, 63L), TRUE))
  expect_true(as.logical(rev(b64))[1L])
  expect_identical(rev(b64), as.bit(c(TRUE, rep(FALSE, 63L))))
})

patrick::with_parameters_test_that(
  "rev.bit() works across word boundaries and keeps trailing bits clean (#97):",
  {
    l <- withr::with_seed(n + 1L, sample(c(FALSE, TRUE), n, replace = TRUE))
    b <- as.bit(l)
    rb <- rev(b)
    expect_identical(rb, as.bit(rev(l)))
    expect_identical(rev(rb), b)
    if (n > 0L) {
      length(rb) <- n + 5L
      expect_identical(as.logical(rb), c(rev(l), rep(FALSE, 5L)))
    }
  },
  n = c(0L, 1L, 31L, 32L, 33L, 63L, 64L, 65L, 96L, 128L)
)

patrick::with_parameters_test_that(
  "rev.bit() handles single-bit boundary positions (#97):",
  {
    l_one <- logical(n)
    l_one[pos] <- TRUE
    expect_identical(rev(as.bit(l_one)), as.bit(rev(l_one)))
  },
  .cases = rbind(
    data.frame(n = 1L, pos = 1L),
    data.frame(n = 31L, pos = c(1L, 31L)),
    data.frame(n = 32L, pos = c(1L, 32L)),
    data.frame(n = 33L, pos = c(1L, 32L, 33L)),
    data.frame(n = 63L, pos = c(1L, 32L, 33L, 63L)),
    data.frame(n = 64L, pos = c(1L, 32L, 33L, 64L)),
    data.frame(n = 65L, pos = c(1L, 32L, 33L, 64L, 65L)),
    data.frame(n = 96L, pos = c(1L, 32L, 33L, 64L, 96L)),
    data.frame(n = 128L, pos = c(1L, 32L, 33L, 64L, 128L))
  )
)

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

test_that("is.na.bit() is registered and returns all-FALSE bit vectors (#64)", {
  expect_identical(is.na(bit(0L)), bit(0L))
  expect_identical(is.na(bit(6L)), bit(6L))
  expect_identical(is.na(!bit(64L)), bit(64L))
  # Regression: bit 32 set alone has raw int32 value NA_integer_ (-2^31)
  expect_identical(is.na(as.bit(c(rep(FALSE, 31L), TRUE))), bit(32L))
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
  expect_error(bitwhich(10L, -11L), "index value outside -maxindex..-1", fixed = TRUE)
  expect_error(bitwhich(10L, 11L), "index value outside 1..maxindex", fixed = TRUE)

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

  # Zero-only integer positions return all-FALSE bitwhich (#119)
  expect_identical(bitwhich(10L, 0L), bitwhich(10L, FALSE))
  expect_identical(bitwhich(10L, 0), bitwhich(10L, FALSE))
  expect_identical(bitwhich(10L, c(0L, 0L)), bitwhich(10L, FALSE))
  expect_identical(bitwhich(10L, 0L, is.unsorted = FALSE, has.dup = FALSE), bitwhich(10L, FALSE))
  expect_identical(bitwhich(10L, 0L, poslength = 0L), bitwhich(10L, FALSE))
  expect_identical(bitwhich(10L, c(0L, 3L)), bitwhich(10L, 3L))
  expect_identical(bitwhich(10L, c(0L, -3L)), bitwhich(10L, -3L))
  expect_error(
    bitwhich(10L, c(0L, NA_integer_)),
    "NA positions not allowed (neither positive nor negative)",
    fixed = TRUE
  )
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

  expect_error(w[bit(5L)] <- TRUE, "please use as.which(bit)", fixed = TRUE)
  expect_error(w[bitwhich(5L, 1L)] <- TRUE, "please use unclass(bitwhich)", fixed = TRUE)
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

test_that("print(), str(), and as.character() work for bit, bitwhich, ri, physical, virtual", {
  expect_output(print(bit(0L)), "bit length=0")
  expect_output(print(bit(5L)), "bit length=5")
  expect_output(print(bit(20L)), "..", fixed = TRUE)

  expect_silent(print(bitwhich(0L)))
  expect_output(print(bitwhich(5L, FALSE)), "bitwhich: 0/ 5")
  expect_output(print(bitwhich(5L, 1:2)), "bitwhich: 2/ 5")
  expect_output(print(bitwhich(20L, 1:2)), "..", fixed = TRUE)

  expect_output(print(ri(1L, 5L, 10L)), "range index (ri) from 1 to 5 maxindex 10", fixed = TRUE)

  expect_identical(as.character(as.bit(c(FALSE, TRUE, FALSE))), c("0", "1", "0"))
  expect_identical(as.character(as.bitwhich(c(FALSE, TRUE, FALSE))), c("0", "1", "0"))

  expect_output(str(bit(10L)), "bit  [1:10]", fixed = TRUE)
  expect_output(str(bit(100L)), "bit  [1:100]", fixed = TRUE)
  expect_output(str(bit(1L)), "^bit 0$")
  expect_output(str(bit(4L), give.head = FALSE), "^0 0 0 0$")

  expect_output(str(bitwhich(10L, 1:2)), "bitwhich  [1:10]", fixed = TRUE)
  expect_output(str(bitwhich(100L, 1:2)), "bitwhich  [1:100]", fixed = TRUE)
  expect_output(str(bitwhich(1L, TRUE)), "^bitwhich 1$")
  expect_output(str(bitwhich(4L, 1:2), give.head = FALSE), "^1 1 0 0$")

  b <- bit(4L)
  expect_identical(physical(b), list(vmode = "boolean"))
  expect_identical(virtual(b), list(Length = 4L))
  expect_output(print(attr(b, "physical")), "hidden, use physical(x)", fixed = TRUE)
  expect_output(print(attr(b, "virtual")), "hidden, use virtual(x)", fixed = TRUE)

  x <- 1:3
  physical(x) <- list(foo = 1L)
  virtual(x) <- list(bar = 2L)
  expect_identical(physical(x), list(foo = 1L))
  expect_identical(virtual(x), list(bar = 2L))
})

patrick::with_parameters_test_that(
  "print() methods return x invisibly:",
  {
    res <- NULL
    capture.output({
      res <- withVisible(print(x))
    })
    expect_identical(res, list(value = x, visible = FALSE))
  },
  .cases = patrick::cases(
    bit_empty = list(x = bit(0L)),
    bit_short = list(x = bit(5L)),
    bit_long = list(x = bit(20L)),
    bitwhich_empty = list(x = bitwhich(0L)),
    bitwhich_false = list(x = bitwhich(5L, FALSE)),
    bitwhich_short = list(x = bitwhich(5L, 1:2)),
    bitwhich_long = list(x = bitwhich(20L, 1:2)),
    ri = list(x = ri(1L, 5L, 10L)),
    physical = list(x = attr(bit(4L), "physical")),
    virtual = list(x = attr(bit(4L), "virtual"))
  )
)

test_that("booltype(), is.booltype(), as.ri(), maxindex(), and poslength() work across types", {
  expect_identical(booltype(1L), setNames(booltypes[["nobool"]], "integer"))
  expect_identical(booltype(1), setNames(booltypes[["nobool"]], "double"))

  h_mock <- list()
  class(h_mock) <- "hi"
  expect_true(is.hi(h_mock))
  expect_false(is.booltype(h_mock))
  expect_identical(booltype(h_mock), setNames(booltypes[["nobool"]], "list"))

  expect_true(is.booltype(TRUE))
  expect_true(is.booltype(bit(2L)))
  expect_true(is.booltype(bitwhich(2L)))
  expect_true(is.booltype(as.which(c(TRUE, FALSE))))
  expect_true(is.booltype(ri(1L, 2L, 3L)))
  expect_false(is.booltype(1L))
  expect_false(is.booltype(1))

  r <- ri(2L, 4L, 5L)
  expect_identical(as.ri(r), r)
  expect_identical(as.ri(c(FALSE, TRUE, FALSE, TRUE, FALSE)), r)
  expect_identical(as.booltype(c(FALSE, TRUE, FALSE, TRUE), "ri"), ri(2L, 4L, 4L))

  l <- c(FALSE, TRUE, TRUE, FALSE, FALSE)
  b <- as.bit(l)
  w <- as.bitwhich(l)
  wh <- as.which(l)
  expect_identical(maxindex(1:3), NA_integer_)
  expect_identical(poslength(1:3), NA_integer_)
  expect_identical(maxindex(l), 5L)
  expect_identical(poslength(l), 2L)
  expect_identical(maxindex(b), 5L)
  expect_identical(poslength(b), 2L)
  expect_identical(maxindex(w), 5L)
  expect_identical(poslength(w), 2L)
  expect_identical(maxindex(wh), 5L)
  expect_identical(poslength(wh), 2L)
  expect_identical(maxindex(r), 5L)
  expect_identical(poslength(r), 3L)
})

test_that("length<-.bit, length<-.bitwhich, c(), rev(), and rep() cover edge cases", {
  b <- as.bit(c(TRUE, FALSE, TRUE))
  length(b) <- 3L
  expect_identical(as.logical(b), c(TRUE, FALSE, TRUE))

  # length<-.bitwhich shrinking transitions across representations
  w <- bitwhich(10L, 8:9)
  length(w) <- 5L
  expect_identical(w, bitwhich(5L, FALSE))

  w <- bitwhich(10L, 1:3)
  length(w) <- 3L
  expect_identical(w, bitwhich(3L, TRUE))

  w <- bitwhich(10L, 1:4)
  length(w) <- 5L
  expect_identical(as.logical(w), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(bitwhich_representation(w), -1L)

  w <- bitwhich(10L, -(10:9))
  length(w) <- 5L
  expect_identical(w, bitwhich(5L, TRUE))

  w <- bitwhich(10L, -(3:1))
  length(w) <- 3L
  expect_identical(w, bitwhich(3L, FALSE))

  w <- bitwhich(10L, -(4:1))
  length(w) <- 5L
  expect_identical(as.logical(w), c(FALSE, FALSE, FALSE, FALSE, TRUE))
  expect_identical(bitwhich_representation(w), 1L)

  w <- bitwhich(10L, 1:3)
  length(w) <- 0L
  expect_identical(w, bitwhich(0L))

  # Single-argument c.bitwhich() and long c.bit() concatenation
  w1 <- bitwhich(5L, 1:2)
  expect_identical(c(w1), w1)
  expect_identical(as.logical(c(!bit(5L), !bit(70L))), rep(TRUE, 75L))

  # Zero-length c.bit() and c.bitwhich() (#96)
  expect_identical(c(bit(0L)), bit(0L))
  expect_identical(c(bit(0L), bit(0L)), bit(0L))
  expect_identical(c(as.bit(TRUE), bit(0L)), as.bit(TRUE))
  expect_identical(c(bit(0L), as.bit(TRUE)), as.bit(TRUE))
  expect_identical(c(as.bit(TRUE), bit(0L), as.bit(FALSE)), as.bit(c(TRUE, FALSE)))
  expect_identical(c(bitwhich(0L)), bitwhich(0L))
  expect_identical(c(bitwhich(0L), bitwhich(0L)), bitwhich(0L))
  expect_identical(c(bitwhich(0L), bitwhich(3L, 1L), bitwhich(0L)), bitwhich(3L, 1L))

  # Multi-word rev.bit and rev.bitwhich (logical, negative, integer.max)
  l70 <- rep_len(c(TRUE, FALSE, FALSE, TRUE, FALSE), 70L)
  expect_identical(as.logical(rev(as.bit(l70))), rev(l70))
  expect_identical(rev(bitwhich(5L, TRUE)), bitwhich(5L, TRUE))
  expect_identical(rev(bitwhich(5L, FALSE)), bitwhich(5L, FALSE))
  expect_identical(rev(bitwhich(0L)), bitwhich(0L))
  expect_identical(
    as.logical(rev(bitwhich(10L, -(3:1)))),
    rev(as.logical(bitwhich(10L, -(3:1))))
  )
  big_pos <- bitwhich(.Machine$integer.max, 1L)
  expect_identical(rev(big_pos), bitwhich(.Machine$integer.max, .Machine$integer.max))
  big_neg <- bitwhich(.Machine$integer.max, -1L)
  expect_identical(rev(big_neg), bitwhich(.Machine$integer.max, -.Machine$integer.max))

  # rep.bit errors and multi-word recycle
  expect_error(rep(bit(4L), times = c(1L, 2L)), "only scalar times supported")
  # nolint start: rep_len_linter. Specifically testing rep().
  expect_identical(as.logical(rep(as.bit(l70), length.out = 40L)), rep(l70, length.out = 40L))
  expect_identical(as.logical(rep(as.bit(l70[1:40]), times = 2L)), rep(l70[1:40], times = 2L))
  # Recycling zero-length bit/bitwhich to positive length.out (#105)
  expect_identical(rep(bit(0L), length.out = 5L), bit(5L))
  expect_identical(rep(bit(0L), length.out = 64L), bit(64L))
  expect_identical(rep(bit(0L), length.out = 0L), bit(0L))
  expect_identical(rep(bit(0L), times = 3L), bit(0L))
  expect_identical(rep(bitwhich(0L), length.out = 5L), bitwhich(5L, FALSE))
  expect_identical(rep(bitwhich(0L), times = 3L), bitwhich(0L))
  # Recycled bit vectors must leave unused trailing bits FALSE (#112)
  b_rep5 <- rep(as.bit(c(TRUE, TRUE, TRUE)), length.out = 5L)
  expect_identical(b_rep5, as.bit(rep(TRUE, 5L)))
  length(b_rep5) <- 8L
  expect_identical(as.logical(b_rep5), rep(c(TRUE, FALSE), c(5L, 3L)))

  b_rep35 <- rep(as.bit(c(TRUE, TRUE, TRUE)), length.out = 35L)
  expect_identical(b_rep35, as.bit(rep(TRUE, 35L)))
  length(b_rep35) <- 40L
  expect_identical(as.logical(b_rep35), rep(c(TRUE, FALSE), c(35L, 5L)))

  b_rep70 <- rep(!bit(64L), length.out = 70L)
  expect_identical(b_rep70, !bit(70L))
  length(b_rep70) <- 96L
  expect_identical(as.logical(b_rep70), rep(c(TRUE, FALSE), c(70L, 26L)))

  b_rep32 <- rep(as.bit(c(TRUE, FALSE, TRUE)), length.out = 32L)
  expect_identical(b_rep32, as.bit(rep_len(c(TRUE, FALSE, TRUE), 32L)))
  length(b_rep32) <- 40L
  expect_identical(as.logical(b_rep32), c(rep_len(c(TRUE, FALSE, TRUE), 32L), rep(FALSE, 8L)))
  # nolint end: rep_len_linter.
})

patrick::with_parameters_test_that(
  "bit() and length<-.bit reject invalid lengths (#103):",
  {
    expect_error(bit(bad_len), "invalid 'length' argument", fixed = TRUE)
    b_val <- bit(10L)
    expect_error(length(b_val) <- bad_len, "invalid 'length' argument", fixed = TRUE)
  },
  .cases = patrick::cases(
    neg1 = list(bad_len = -1L),
    neg5 = list(bad_len = -5L),
    neg31 = list(bad_len = -31L),
    neg32 = list(bad_len = -32L),
    na = list(bad_len = NA_integer_),
    empty = list(bad_len = integer()),
    len2 = list(bad_len = 1:2)
  )
)

test_that("rep.bit() rejects invalid times and length.out (#103)", {
  expect_error(rep(bit(10L), times = -1L), "invalid 'times' argument", fixed = TRUE)
  expect_error(rep(bit(0L), times = -1L), "invalid 'times' argument", fixed = TRUE)
  expect_error(rep(bit(10L), times = NA_integer_), "invalid 'times' argument", fixed = TRUE)
  expect_error(rep(bit(10L), times = integer()), "invalid 'times' argument", fixed = TRUE)
  # nolint start: rep_len_linter. Specifically testing rep().
  expect_error(rep(bit(10L), length.out = -5L), "invalid 'length.out' argument", fixed = TRUE)
  expect_error(rep(bit(10L), length.out = -1L), "invalid 'length.out' argument", fixed = TRUE)
  expect_error(rep(bit(10L), length.out = 1:2), "invalid 'length.out' argument", fixed = TRUE)
  expect_error(rep(bit(10L), length.out = integer()), "invalid 'length.out' argument", fixed = TRUE)
  # nolint end: rep_len_linter.
})

patrick::with_parameters_test_that(
  "length<-.bitwhich() is a no-op when length is unchanged (#118):",
  {
    w_same <- orig
    length(w_same) <- length(orig)
    expect_identical(w_same, orig)
    length(w_same) <- as.double(length(orig))
    expect_identical(w_same, orig)
  },
  .cases = patrick::cases(
    empty = list(orig = bitwhich(0L)),
    all_false = list(orig = bitwhich(10L, FALSE)),
    all_true = list(orig = bitwhich(10L, TRUE)),
    pos = list(orig = bitwhich(10L, c(2L, 5L))),
    neg = list(orig = bitwhich(10L, -(2:1)))
  )
)

test_that("coercion methods cover bit, bitwhich, which, ri, and error paths", {
  expect_error(as.bit(as.which(1:2)), "unknown maxindex")
  expect_error(as.bit(ri(1L, 3L)), "unknown maxindex")

  expect_identical(as.integer(bit(0L)), integer())
  expect_identical(as.double(as.bit(c(FALSE, TRUE, FALSE))), c(0, 1, 0))

  # as.bit.double() coerces via as.logical() without integer truncation/overflow (#115)
  dbl <- c(0, -0, 0.5, -0.5, 1, -2, 1e12, -1e12, Inf, -Inf, NaN, NA_real_)
  expect_no_warning(b_dbl <- as.bit(dbl))
  expect_identical(
    as.logical(b_dbl),
    rep(c(FALSE, TRUE, FALSE), c(2L, 8L, 2L))
  )
  expect_identical(as.logical(b_dbl), as.logical(as.bitwhich(dbl)))
  expect_identical(as.bit(double()), bit(0L))

  r <- ri(2L, 4L, 5L)
  expect_identical(as.integer(r), c(0L, 1L, 1L, 1L, 0L))
  expect_identical(as.double(r), c(0, 1, 1, 1, 0))
  expect_error(as.logical(ri(1L, 3L)), "unknown maxindex")
  expect_error(as.integer(ri(1L, 3L)), "unknown maxindex")
  expect_error(as.double(ri(1L, 3L)), "unknown maxindex")

  wh <- as.which(c(2L, 4L), maxindex = 5L)
  expect_identical(as.logical(wh), c(FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_error(as.logical(as.which(c(2L, 4L))), "unknown maxindex")
  expect_identical(as.which(wh), wh)
  expect_identical(as.which(NULL), as.which(logical()))
  expect_identical(as.which(c(1, 3), maxindex = 5L), as.which(c(1L, 3L), maxindex = 5L))

  expect_error(as.which(c(1L, NA_integer_), maxindex = 5L), "NA positions not allowed")
  expect_error(as.which(c(-1L, 1L), maxindex = 5L), "mixed negative and positive subscripts")
  expect_error(as.which(-1L), "need maxindex with negative subscripts")
  expect_error(as.which(-6L, maxindex = 5L), "index value outside -maxindex..-1", fixed = TRUE)
  expect_error(as.which(6L, maxindex = 5L), "index value outside 1..maxindex", fixed = TRUE)
  expect_identical(
    as.which(c(1L, 1L, 3L), maxindex = 5L, is.unsorted = FALSE, has.dup = TRUE),
    as.which(c(1L, 3L), maxindex = 5L)
  )

  b <- as.bit(c(FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(as.which(b, range = c(2L, 4L)), as.which(c(2L, 4L), maxindex = 5L))
  expect_error(as.which(b, range = c(0L, 5L)), "illegal range")
  expect_identical(as.which(bit(5L)), as.which(logical(5L)))

  expect_error(as.bitwhich(as.which(1:2)), "need maxindex")
  expect_error(as.bitwhich(ri(1L, 3L)), "must provide maxindex")
  expect_identical(as.logical(as.bitwhich(ri(2L, 4L, 5L))), c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(as.logical(as.bitwhich(ri(1L, 4L, 5L))), c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(as.logical(as.bitwhich(ri(2L, 5L, 5L))), c(FALSE, TRUE, TRUE, TRUE, TRUE))

  expect_error(as.bitwhich(c(TRUE, FALSE), poslength = 5L), "poslength > maxindex")
  expect_identical(
    as.logical(as.bitwhich(b, range = c(2L, 4L))),
    c(FALSE, TRUE, FALSE, TRUE, FALSE)
  )
  expect_error(as.bitwhich(b, range = c(0L, 5L)), "illegal range")
  expect_error(as.bitwhich(b, poslength = 10L), "poslength > maxindex")
})

patrick::with_parameters_test_that(
  "bitwhich coercions round-trip across representations:",
  {
    w <- as.bitwhich(l)
    expect_identical(as.integer(w), as.integer(l))
    expect_identical(as.double(w), as.double(l))
    expect_identical(as.logical(as.which(w)), l)
    expect_identical(as.bitwhich(as.which(w)), w)
  },
  .cases = patrick::cases(
    empty = list(l = logical()),
    all_false = list(l = c(FALSE, FALSE)),
    all_true = list(l = c(TRUE, TRUE)),
    sparse_pos = list(l = c(TRUE, FALSE, FALSE, FALSE)),
    sparse_neg = list(l = c(TRUE, TRUE, TRUE, FALSE))
  )
)

test_that("is.na(), zero-length boolean ops, and non-multiple recycling warnings work", {
  expect_identical(is.na(bitwhich(6L, TRUE)), bitwhich(6L, FALSE))
  expect_identical(!bit(0L), bit(0L))
  expect_identical(!bitwhich(0L), bitwhich(0L))

  b0 <- bit(0L)
  b3 <- as.bit(c(TRUE, FALSE, TRUE))
  b2 <- as.bit(c(TRUE, FALSE))
  expect_identical(b0 & b3, b0)
  expect_identical(b0 | b3, b0)
  expect_identical(b0 == b3, b0)
  expect_identical(b0 != b3, b0)

  w0 <- bitwhich(0L)
  w3 <- as.bitwhich(c(TRUE, FALSE, TRUE))
  expect_identical(w0 & w3, w0)
  expect_identical(w0 | w3, w0)
  expect_identical(w0 == w3, w0)
  expect_identical(w0 != w3, w0)

  msg <- "longer object length is not a multiple of shorter object length"
  expect_warning(res <- b2 & b3, msg)
  expect_identical(as.logical(res), c(TRUE, FALSE, TRUE))
  expect_warning(res <- b3 & b2, msg)
  expect_identical(as.logical(res), c(TRUE, FALSE, TRUE))
  expect_warning(res <- b2 | b3, msg)
  expect_identical(as.logical(res), c(TRUE, FALSE, TRUE))
  expect_warning(res <- b3 | b2, msg)
  expect_identical(as.logical(res), c(TRUE, FALSE, TRUE))
  expect_warning(res <- b2 == b3, msg)
  expect_identical(as.logical(res), c(TRUE, TRUE, TRUE))
  expect_warning(res <- b3 == b2, msg)
  expect_identical(as.logical(res), c(TRUE, TRUE, TRUE))
  expect_warning(res <- b2 != b3, msg)
  expect_identical(as.logical(res), c(FALSE, FALSE, FALSE))
  expect_warning(res <- b3 != b2, msg)
  expect_identical(as.logical(res), c(FALSE, FALSE, FALSE))
  expect_warning(res <- xor(b2, b3), msg)
  expect_identical(as.logical(res), c(FALSE, FALSE, FALSE))

  w2 <- as.bitwhich(c(TRUE, FALSE))
  expect_warning(res <- w2 & w3, msg)
  expect_identical(as.logical(res), c(TRUE, FALSE, TRUE))
  expect_warning(res <- xor(w3, w2), msg)
  expect_identical(as.logical(res), c(FALSE, FALSE, FALSE))

  # Higher-order booltypes (which / ri) coerce to bitwhich in binary ops
  wh1 <- as.which(c(TRUE, FALSE, TRUE))
  wh2 <- as.which(c(FALSE, TRUE, TRUE))
  expect_identical(wh1 & wh2, as.bitwhich(c(FALSE, FALSE, TRUE)))
  expect_identical(wh1 | wh2, as.bitwhich(c(TRUE, TRUE, TRUE)))
  expect_identical(wh1 == wh2, as.bitwhich(c(FALSE, FALSE, TRUE)))
  expect_identical(wh1 != wh2, as.bitwhich(c(TRUE, TRUE, FALSE)))
  expect_identical(xor(wh1, wh2), as.bitwhich(c(TRUE, TRUE, FALSE)))
  expect_identical(w3 & ri(2L, 3L, 3L), as.bitwhich(c(FALSE, FALSE, TRUE)))
})

test_that("summaries handle range arguments, anyNA, which, nobool, and multi-word bit", {
  b100 <- bit(100L)
  b100[45L] <- TRUE
  expect_false(all(b100))
  expect_true(any(b100))
  expect_identical(min(b100), 45L)
  expect_identical(max(b100), 45L)
  b100_all <- !bit(100L)
  b100_all[45L] <- FALSE
  expect_false(all(b100_all))

  # Valid range arguments on bit
  b <- as.bit(c(FALSE, TRUE, TRUE, FALSE, FALSE))
  expect_true(all(b, range = c(2L, 3L)))
  expect_true(any(b, range = c(1L, 2L)))
  expect_identical(sum(b, range = c(2L, 4L)), 2L)
  expect_identical(min(b, range = c(2L, 4L)), 2L)
  expect_identical(max(b, range = c(2L, 4L)), 3L)
  expect_identical(range(b, range = c(2L, 4L)), c(2L, 3L))
  expect_identical(
    summary(b, range = c(2L, 4L)),
    c(`FALSE` = 1L, `TRUE` = 2L, Min. = 2L, Max. = 3L)
  )

  # which summaries with and without range
  wh <- as.which(c(FALSE, TRUE, FALSE, TRUE, FALSE))
  expect_false(all(wh))
  expect_true(any(wh))
  expect_false(anyNA(wh))
  expect_identical(sum(wh), 2L)
  expect_identical(min(wh), 2L)
  expect_identical(max(wh), 4L)
  expect_identical(range(wh), c(2L, 4L))
  expect_identical(summary(wh), c(`FALSE` = 3L, `TRUE` = 2L, Min. = 2L, Max. = 4L))
  expect_false(all(wh, range = c(2L, 3L)))
  expect_true(any(wh, range = c(2L, 3L)))
  expect_identical(sum(wh, range = c(2L, 4L)), 2L)
  expect_identical(min(wh, range = c(3L, 5L)), 4L)
  expect_identical(max(wh, range = c(1L, 3L)), 2L)
  expect_identical(range(wh, range = c(2L, 4L)), c(2L, 4L))

  # anyNA across booltypes and summary.booltype on which
  r <- ri(2L, 4L, 5L)
  expect_false(anyNA(b))
  expect_false(anyNA(as.bitwhich(b)))
  expect_false(anyNA(r))
  expect_identical(
    summary.booltype(wh),
    c(`FALSE` = 3L, `TRUE` = 2L, Min. = 2L, Max. = 4L)
  )
})

patrick::with_parameters_test_that(
  "which summaries match bit across empty, single, and multi-element inputs:",
  {
    w <- as.which(l)
    b <- as.bit(l)
    expect_identical(all(w), all(b))
    expect_identical(any(w), any(b))
    expect_identical(anyNA(w), anyNA(b))
    expect_identical(sum(w), sum(b))
    expect_identical(min(w), min(b))
    expect_identical(max(w), max(b))
    expect_identical(range(w), range(b))
    expect_identical(summary(w), summary(b))
  },
  .test_name = c("empty", "single_false", "single_true", "all_false", "all_true", "sparse"),
  l = list(
    logical(),
    FALSE,
    TRUE,
    rep(FALSE, 10L),
    rep(TRUE, 10L),
    c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE)
  )
)

patrick::with_parameters_test_that(
  "which range summaries match bit across disjoint, partial, full, and ri() ranges:",
  {
    l <- c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE)
    w <- as.which(l)
    b <- as.bit(l)
    rng <- if (use_ri) ri(range_lower, range_upper, 10L) else c(range_lower, range_upper)
    expect_identical(all(w, range = rng), all(b, range = rng))
    expect_identical(any(w, range = rng), any(b, range = rng))
    expect_identical(sum(w, range = rng), sum(b, range = rng))
    expect_identical(min(w, range = rng), min(b, range = rng))
    expect_identical(max(w, range = rng), max(b, range = rng))
    expect_identical(range(w, range = rng), range(b, range = rng))
    expect_identical(summary(w, range = rng), summary(b, range = rng))
  },
  .cases = data.frame(
    range_lower = c(1L, 1L, 2L, 3L, 5L, 5L, 9L, 2L),
    range_upper = c(1L, 10L, 2L, 4L, 6L, 8L, 10L, 8L),
    use_ri = c(rep(FALSE, 7L), TRUE)
  )
)

patrick::with_parameters_test_that(
  "which summaries reject illegal range:",
  {
    w <- as.which(c(FALSE, TRUE, FALSE, FALSE, TRUE, TRUE, FALSE, TRUE, FALSE, FALSE))
    fun <- match.fun(fn)
    expect_error(fun(w, range = c(0L, 5L)), "illegal range", fixed = TRUE)
    expect_error(fun(w, range = c(1L, 11L)), "illegal range", fixed = TRUE)
    expect_error(fun(w, range = c(4L, 3L)), "illegal range", fixed = TRUE)
    expect_error(fun(w, range = c(NA_integer_, 5L)), "illegal range", fixed = TRUE)
    expect_error(fun(w, range = c(1L, NA_integer_)), "illegal range", fixed = TRUE)
  },
  fn = c("all", "any", "sum", "min", "max", "range", "summary")
)

test_that("which summaries handle NA maxindex and huge sparse ranges", {
  w_na <- as.which(c(2L, 5L))
  expect_identical(sum(w_na, range = c(1L, 100L)), 2L)
  expect_identical(range(w_na, range = c(1L, 100L)), c(2L, 5L))
  expect_identical(
    summary(w_na),
    c(`FALSE` = NA_integer_, `TRUE` = 2L, Min. = 2L, Max. = 5L)
  )
  expect_error(sum(w_na, range = c(5L, 2L)), "illegal range", fixed = TRUE)

  # Very large sparse maxindex works without materializing dense bit(1e8)
  w_huge <- as.which(c(5L, 100L, 50000000L), maxindex = 100000000L)
  expect_false(all(w_huge))
  expect_true(any(w_huge))
  expect_false(anyNA(w_huge))
  expect_identical(sum(w_huge), 3L)
  expect_identical(min(w_huge), 5L)
  expect_identical(max(w_huge), 50000000L)
  expect_identical(range(w_huge), c(5L, 50000000L))
  expect_identical(
    summary(w_huge),
    c(`FALSE` = 99999997L, `TRUE` = 3L, Min. = 5L, Max. = 50000000L)
  )
  expect_identical(sum(w_huge, range = c(10L, 1000L)), 1L)
  expect_identical(range(w_huge, range = c(10L, 60000000L)), c(100L, 50000000L))
  expect_identical(
    summary(w_huge, range = c(10L, 1000L)),
    c(`FALSE` = 990L, `TRUE` = 1L, Min. = 100L, Max. = 100L)
  )
})

patrick::with_parameters_test_that(
  "bit summaries reject illegal range:",
  {
    b <- as.bit(c(FALSE, TRUE, TRUE, FALSE, FALSE))
    expect_error(match.fun(fn)(b, range = c(0L, 5L)), "illegal range")
  },
  fn = c("all", "any", "sum", "min", "max", "range", "summary")
)

patrick::with_parameters_test_that(
  "bitwhich summaries handle range across representations (#134):",
  {
    w <- as.bitwhich(l)
    b <- as.bit(l)
    sub_l <- l[rng[1L]:rng[2L]]
    expect_identical(all(w, range = rng), all(sub_l))
    expect_identical(any(w, range = rng), any(sub_l))
    expect_identical(sum(w, range = rng), sum(sub_l))
    expect_identical(min(w, range = rng), min(b, range = rng))
    expect_identical(max(w, range = rng), max(b, range = rng))
    expect_identical(range(w, range = rng), range(b, range = rng))
    expect_identical(summary(w, range = rng), summary(b, range = rng))
    expect_identical(summary(w), summary(b))
    # Also verify double range and ri() range
    rng_dbl <- as.double(rng)
    expect_identical(min(w, range = rng_dbl), min(b, range = rng_dbl))
    expect_identical(max(w, range = rng_dbl), max(b, range = rng_dbl))
    expect_identical(range(w, range = rng_dbl), range(b, range = rng_dbl))
    expect_identical(summary(w, range = rng_dbl), summary(b, range = rng_dbl))
    rng_ri <- ri(rng[1L], rng[2L], length(l))
    expect_identical(min(w, range = rng_ri), min(b, range = rng_ri))
    expect_identical(max(w, range = rng_ri), max(b, range = rng_ri))
    expect_identical(range(w, range = rng_ri), range(b, range = rng_ri))
    expect_identical(summary(w, range = rng_ri), summary(b, range = rng_ri))
  },
  .cases = patrick::cases(
    all_false = list(l = rep(FALSE, 5L), rng = c(2L, 4L)),
    all_true = list(l = rep(TRUE, 5L), rng = c(2L, 4L)),
    all_true_single = list(l = rep(TRUE, 10L), rng = c(5L, 5L)),
    sparse_pos_hit = list(l = c(FALSE, TRUE, FALSE, FALSE, FALSE), rng = c(2L, 4L)),
    sparse_pos_miss = list(l = c(TRUE, FALSE, FALSE, FALSE, TRUE), rng = c(2L, 4L)),
    sparse_pos_multi = list(l = c(TRUE, FALSE, TRUE, FALSE), rng = c(1L, 2L)),
    sparse_neg_hit = list(l = c(TRUE, TRUE, TRUE, FALSE, TRUE), rng = c(2L, 4L)),
    sparse_neg_miss = list(l = c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE), rng = c(3L, 5L))
  )
)

test_that("bitwhich min/max/range/summary handle empty bitwhich (#134)", {
  w0 <- bitwhich(0L)
  b0 <- bit(0L)
  expect_identical(min(w0), min(b0))
  expect_identical(max(w0), max(b0))
  expect_identical(range(w0), range(b0))
  expect_identical(summary(w0), summary(b0))
})

patrick::with_parameters_test_that(
  "anyNA.booltype() returns FALSE across booltype inputs:",
  expect_false(anyNA.booltype(obj)),
  .cases = patrick::cases(
    integer = list(obj = 0:1),
    logical = list(obj = c(FALSE, TRUE)),
    bit = list(obj = as.bit(c(FALSE, TRUE, TRUE, FALSE, FALSE))),
    bitwhich = list(obj = as.bitwhich(c(FALSE, TRUE, TRUE, FALSE, FALSE))),
    which = list(obj = as.which(c(FALSE, TRUE, FALSE, TRUE, FALSE))),
    ri = list(obj = ri(2L, 4L, 5L))
  )
)

patrick::with_parameters_test_that(
  "*.booltype() summaries handle nobool and logical inputs:",
  {
    expect_false(all.booltype(obj))
    expect_true(any.booltype(obj))
    expect_identical(sum.booltype(obj), 1L)
    expect_identical(min.booltype(obj), 2L)
    expect_identical(max.booltype(obj), 2L)
    expect_identical(range.booltype(obj), c(2L, 2L))
    expect_identical(
      summary.booltype(obj),
      c(`FALSE` = 2L, `TRUE` = 1L, Min. = 2L, Max. = 2L)
    )
  },
  .cases = patrick::cases(
    integer = list(obj = c(0L, 1L, 0L)),
    logical = list(obj = c(FALSE, TRUE, FALSE))
  )
)

patrick::with_parameters_test_that(
  "ri range summaries match bit across overlap shapes and range types (#139):",
  {
    r <- ri(3L, 7L, 10L)
    b <- as.bit(r)
    rng <- switch(kind,
      int = c(range_lower, range_upper),
      dbl = as.double(c(range_lower, range_upper)),
      ri = ri(range_lower, range_upper, 10L)
    )
    expect_identical(all(r, range = rng), all(b, range = rng))
    expect_identical(any(r, range = rng), any(b, range = rng))
    expect_identical(sum(r, range = rng), sum(b, range = rng))
    expect_identical(min(r, range = rng), min(b, range = rng))
    expect_identical(max(r, range = rng), max(b, range = rng))
    expect_identical(range(r, range = rng), range(b, range = rng))
    expect_identical(summary(r, range = rng), summary(b, range = rng))

    expect_identical(all.booltype(r, range = rng), all(b, range = rng))
    expect_identical(any.booltype(r, range = rng), any(b, range = rng))
    expect_identical(sum.booltype(r, range = rng), sum(b, range = rng))
    expect_identical(min.booltype(r, range = rng), min(b, range = rng))
    expect_identical(max.booltype(r, range = rng), max(b, range = rng))
    expect_identical(range.booltype(r, range = rng), range(b, range = rng))
    expect_identical(summary.booltype(r, range = rng), summary(b, range = rng))
  },
  .cases = data.frame(
    range_lower = c(1L, 8L, 1L, 7L, 1L, 5L, 4L, 3L, 1L, 4L, 5L),
    range_upper = c(2L, 10L, 3L, 10L, 5L, 10L, 6L, 7L, 10L, 6L, 8L),
    kind = c(rep("int", 9L), "dbl", "ri"),
    stringsAsFactors = FALSE
  )
)

patrick::with_parameters_test_that(
  "ri summaries reject illegal range (#139):",
  {
    r <- ri(3L, 7L, 10L)
    fun <- match.fun(fn)
    expect_error(fun(r, range = c(0L, 5L)), "illegal range", fixed = TRUE)
    expect_error(fun(r, range = c(1L, 11L)), "illegal range", fixed = TRUE)
    expect_error(fun(r, range = c(5L, 2L)), "illegal range", fixed = TRUE)
    expect_error(fun(r, range = c(NA_integer_, 5L)), "illegal range", fixed = TRUE)
    expect_error(fun(r, range = c(1L, NA_integer_)), "illegal range", fixed = TRUE)
  },
  fn = c("all", "any", "sum", "min", "max", "range", "summary")
)

test_that("ri summaries handle range with NA maxindex and large ranges (#139)", {
  r_na <- ri(3L, 7L)
  expect_false(all(r_na))
  expect_identical(all(ri(1L, 5L)), NA)
  expect_true(all(r_na, range = c(4L, 6L)))
  expect_false(all(r_na, range = c(1L, 10L)))
  expect_identical(sum(r_na, range = c(5L, 10L)), 3L)
  expect_identical(sum(r_na, range = c(8L, 10L)), 0L)
  expect_identical(min(r_na, range = c(5L, 10L)), 5L)
  expect_identical(min(r_na, range = c(8L, 10L)), NA_integer_)
  expect_identical(max(r_na, range = c(1L, 5L)), 5L)
  expect_identical(max(r_na, range = c(8L, 10L)), NA_integer_)
  expect_identical(range(r_na, range = c(5L, 10L)), c(5L, 7L))
  expect_identical(range(r_na, range = c(8L, 10L)), c(NA_integer_, NA_integer_))
  expect_identical(
    summary(r_na),
    c(`FALSE` = NA_integer_, `TRUE` = 5L, Min. = 3L, Max. = 7L)
  )
  expect_identical(
    summary(r_na, range = c(1L, 10L)),
    c(`FALSE` = 5L, `TRUE` = 5L, Min. = 3L, Max. = 7L)
  )
  expect_identical(
    summary(r_na, range = c(8L, 10L)),
    c(`FALSE` = 3L, `TRUE` = 0L, Min. = NA_integer_, Max. = NA_integer_)
  )
  expect_error(sum(r_na, range = c(5L, 2L)), "illegal range", fixed = TRUE)

  # Large range near .Machine$integer.max does not overflow or allocate
  imax <- .Machine$integer.max
  r_big <- ri(10L, imax - 5L, imax)
  expect_identical(sum(r_big, range = c(1L, imax)), imax - 14L)
  expect_identical(
    summary(r_big, range = c(1L, imax)),
    c(`FALSE` = 14L, `TRUE` = imax - 14L, Min. = 10L, Max. = imax - 5L)
  )
})

test_that("any.ri() checks overlap with range and returns TRUE when maxindex is NA (#113)", {
  expect_true(any(ri(3L, 7L, 10L)))
  expect_true(any(ri(1L, 5L)))

  r <- ri(3L, 7L, 10L)
  expect_false(any(r, range = c(1L, 2L)))
  expect_false(any(r, range = c(8L, 10L)))
  expect_true(any(r, range = c(1L, 3L)))
  expect_true(any(r, range = c(7L, 10L)))
  expect_true(any(r, range = c(1L, 5L)))
  expect_true(any(r, range = c(5L, 10L)))
  expect_true(any(r, range = c(4L, 6L)))
  expect_true(any(r, range = c(1L, 10L)))
  expect_true(any(r, range = c(3L, 7L)))
  expect_true(any(r, range = ri(5L, 10L, 10L)))
  expect_false(any(r, range = ri(8L, 10L, 10L)))

  r_na <- ri(3L, 7L)
  expect_true(any(r_na, range = c(5L, 10L)))
  expect_false(any(r_na, range = c(8L, 10L)))
})

test_that("[[, [[<-, [, in.bitwhich, ri(), and long bit indexing work", {
  # [[.bit and [[<-.bit validation & growth
  b <- as.bit(c(TRUE, FALSE, TRUE))
  expect_error(b[[1:2]], "subscript length not 1")
  expect_error(b[["a"]], "subscript must be positive integer")
  expect_error(b[[0L]], "subscript must be positive integer")
  expect_error(b[[4L]], "subscript must be positive integer")
  expect_error(b[[NA_integer_]], "subscript must be positive integer")

  expect_error(b[[1:2]] <- TRUE, "subscript length not 1")
  expect_error(b[[1L]] <- c(TRUE, FALSE), "value length not 1")
  expect_error(b[["a"]] <- TRUE, "subscript must be positive integer")
  expect_error(b[[0L]] <- TRUE, "subscript must be positive integer")
  b[[5L]] <- TRUE
  expect_identical(as.logical(b), c(TRUE, FALSE, TRUE, FALSE, TRUE))

  # in.bitwhich() across representations and unsorted inputs
  expect_identical(in.bitwhich(c(0L, 1L, 5L, 6L), bitwhich(5L, TRUE)), c(FALSE, TRUE, TRUE, FALSE))
  expect_identical(in.bitwhich(c(1L, 2L), bitwhich(5L, FALSE)), c(FALSE, FALSE))
  expect_identical(in.bitwhich(c(1L, 2L), bitwhich(0L)), c(FALSE, FALSE))
  expect_identical(in.bitwhich(c(5L, 2L, 1L), c(1L, 2L)), c(FALSE, TRUE, TRUE))
  expect_identical(in.bitwhich(c(5L, 2L, 1L), c(-2L, -1L)), c(TRUE, FALSE, FALSE))
  expect_false(in.bitwhich(1L, integer()))
  expect_identical(in.bitwhich(1:3, integer()), c(FALSE, FALSE, FALSE))
  expect_identical(in.bitwhich(integer(), integer()), logical())

  # Unsorted x and NA/OOB masking across bitwhich representations (#116)
  expect_identical(in.bitwhich(c(3L, 1L), bitwhich(5L, c(1L, 3L))), c(TRUE, TRUE))
  expect_identical(
    in.bitwhich(c(1L, NA_integer_, 3L), bitwhich(5L, c(1L, 3L))),
    c(TRUE, FALSE, TRUE)
  )
  expect_true(in.bitwhich(1L, c(3L, 1L)))
  expect_identical(
    in.bitwhich(c(NA_integer_, 0L, 100L), bitwhich(5L, -3L)),
    c(FALSE, FALSE, FALSE)
  )


  # [[.bitwhich and [[<-.bitwhich
  w <- bitwhich(5L, c(1L, 3L))
  expect_error(w[[1:2]], "subscript length not 1")
  expect_error(w[["a"]], "subscript must be positive integer")
  expect_error(w[[0L]], "subscript must be positive integer")
  expect_error(w[[6L]], "subscript must be positive integer")

  expect_error(w[[1:2]] <- TRUE, "subscript length not 1")
  expect_error(w[[1L]] <- c(TRUE, FALSE), "value length not 1")
  expect_warning(
    expect_error(w[["a"]] <- TRUE, "subscript must be positive integer"),
    "increasing length of bitwhich"
  )
  expect_error(w[[0L]] <- TRUE, "subscript must be positive integer")

  w[[1L]] <- NA
  expect_identical(as.logical(w), c(FALSE, FALSE, TRUE, FALSE, FALSE))
  w[[3L]] <- TRUE
  expect_identical(as.logical(w), c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_warning(w[[7L]] <- TRUE, "increasing length of bitwhich")
  expect_identical(as.logical(w), c(FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, TRUE))

  wf <- bitwhich(4L, FALSE)
  wf[[2L]] <- FALSE
  expect_identical(wf, bitwhich(4L, FALSE))
  expect_warning(wf[[6L]] <- FALSE, "increasing length of bitwhich")
  expect_identical(wf, bitwhich(6L, FALSE))

  w0 <- bitwhich(0L)
  expect_warning(w0[[3L]] <- TRUE, "increasing length of bitwhich")
  expect_length(w0, 3L)
  expect_identical(sum(w0), 1L)
  expect_identical(as.logical(as.bit(w0)), c(FALSE, FALSE, TRUE))
  w0b <- bitwhich(0L)
  expect_warning(w0b[[3L]] <- FALSE, "increasing length of bitwhich")
  expect_identical(w0b, bitwhich(3L, FALSE))
  expect_identical(as.logical(as.bit(w0b)), c(FALSE, FALSE, FALSE))

  # [.bitwhich edge cases and errors
  w2 <- bitwhich(5L, c(1L, 3L))
  expect_identical(unattr(w2[]), c(TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_error(w2[bit(5L)], "please use as.which(bit)", fixed = TRUE)
  expect_error(w2[bitwhich(5L, 1L)], "please use unclass(bitwhich)", fixed = TRUE)
  expect_error(w2[c(TRUE, FALSE)], "only scalar TRUE or FALSE allowed")
  expect_error(w2[ri(1L, 6L, 6L)], "illegal range index 'ri'")
  expect_error(w2["a"], "subscript must be integer")

  # ri() constructors and validation
  expect_identical(ri(c(2L, 5L), maxindex = 10L), ri(2L, 5L, 10L))
  expect_error(ri(1L), "range must have exactly three elements")
  expect_error(ri(0L, 5L), "range must at least select one element")
  expect_error(
    ri(5L, 2L),
    "lower bound must be smaller or equal than upper bound"
  )
  expect_error(ri(1L, 6L, 5L), "lower and upper bound must be smaller or equal to maxindex")

  # Long bit vectors spanning multiple words
  b_big <- bit(99L)
  b_big[ri(1L, 99L)] <- c(TRUE, FALSE, NA)
  expect_identical(as.logical(b_big), rep_len(c(TRUE, FALSE, FALSE), 99L))
  b_big[ri(1L, 99L)] <- NA
  expect_identical(as.logical(b_big), rep(FALSE, 99L))
  b_big[ri(1L, 99L)] <- TRUE
  b_big[ri(1L, 99L)] <- FALSE
  expect_identical(as.logical(b_big), rep(FALSE, 99L))

  l_big <- rep_len(c(TRUE, FALSE, TRUE, FALSE, FALSE), 100L)
  b_big <- as.bit(l_big)
  expect_identical(unattr(b_big[-1L]), l_big[-1L])

  b_big[-1L] <- rep_len(c(TRUE, FALSE, NA), 99L)
  l_big[-1L] <- rep_len(c(TRUE, FALSE, FALSE), 99L)
  expect_identical(as.logical(b_big), l_big)

  b_big[c(-2L, -99L)] <- c(TRUE, FALSE)
  l_big[c(-2L, -99L)] <- c(TRUE, FALSE)
  expect_identical(as.logical(b_big), l_big)

  b_big[c(-1L, -100L)] <- c(FALSE, TRUE)
  l_big[c(-1L, -100L)] <- c(FALSE, TRUE)
  expect_identical(as.logical(b_big), l_big)

  b_big[-1L] <- c(TRUE, FALSE, NA)
  l_big[-1L] <- rep_len(c(TRUE, FALSE, FALSE), 99L)
  expect_identical(as.logical(b_big), l_big)

  b_big[c(-99L, -98L)] <- c(TRUE, FALSE)
  l_big[c(-99L, -98L)] <- c(TRUE, FALSE)
  expect_identical(as.logical(b_big), l_big)

  b_big[-1L] <- FALSE
  l_big[-1L] <- FALSE
  expect_identical(as.logical(b_big), l_big)

  b_big[-1L] <- TRUE
  l_big[-1L] <- TRUE
  expect_identical(as.logical(b_big), l_big)
})

patrick::with_parameters_test_that(
  "in.bitwhich() matches match() across bitwhich representations (#116):",
  {
    x_sorted <- c(NA_integer_, -2L, 0L, 1L, 3L, 5L, 6L)
    x_unsorted <- c(6L, 3L, NA_integer_, 1L, 0L, -2L, 5L, 3L)
    ref_pos <- which(as.logical(bw))
    expect_identical(in.bitwhich(x_sorted, bw), !is.na(match(x_sorted, ref_pos)))
    expect_identical(in.bitwhich(x_unsorted, bw), !is.na(match(x_unsorted, ref_pos)))
    expect_identical(in.bitwhich(integer(), bw), logical())
  },
  .cases = patrick::cases(
    pos = list(bw = bitwhich(5L, c(1L, 3L))),
    neg = list(bw = bitwhich(5L, -3L)),
    all_true = list(bw = bitwhich(5L, TRUE)),
    all_false = list(bw = bitwhich(5L, FALSE)),
    empty = list(bw = bitwhich(0L))
  )
)

patrick::with_parameters_test_that(
  "any.bit() respects range bounds when TRUE bits sit outside range (#86):",
  {
    l <- rep(FALSE, n)
    l[true_pos] <- TRUE
    b <- as.bit(l)
    expect_identical(any(b, range = range), any(l[range[1L]:range[2L]]))
  },
  .cases = patrick::cases(
    single_word_before = list(n = 10L, true_pos = 1L, range = c(2L, 8L)),
    single_word_after = list(n = 10L, true_pos = 9L, range = c(2L, 8L)),
    single_word_both_outside = list(n = 10L, true_pos = c(1L, 10L), range = c(2L, 8L)),
    single_word_inside = list(n = 10L, true_pos = 5L, range = c(2L, 8L)),
    multi_word_after_tail = list(n = 80L, true_pos = 75L, range = c(5L, 70L)),
    multi_word_before_and_after = list(n = 80L, true_pos = c(2L, 75L), range = c(5L, 70L)),
    multi_word_inside_tail = list(n = 80L, true_pos = 68L, range = c(5L, 70L))
  )
)

test_that("[[<-.bitwhich preserves maxindex and poslength on extension (#102)", {
  # Extending all-FALSE bitwhich with TRUE must preserve grown maxindex
  xf <- bitwhich(5L, FALSE)
  expect_warning(xf[[1000L]] <- TRUE, "increasing length of bitwhich")
  expect_length(xf, 1000L)
  expect_identical(maxindex(xf), 1000L)
  expect_identical(sum(xf), 1L)
  bf <- as.bit(xf)
  expect_length(bf, 1000L)
  expect_identical(as.integer(as.which(bf)), 1000L)

  # Extending all-TRUE bitwhich with FALSE must use max(n, i) - 1L
  xt <- bitwhich(5L, TRUE)
  expect_warning(xt[[10L]] <- FALSE, "increasing length of bitwhich")
  expect_length(xt, 10L)
  expect_identical(maxindex(xt), 10L)
  expect_identical(sum(xt), 9L)
  expect_identical(as.logical(as.bit(xt)), c(rep(TRUE, 9L), FALSE))

  # Extending empty bitwhich with FALSE and TRUE (FALSE wins tie on empty bitwhich)
  x0f <- bitwhich(0L)
  expect_warning(x0f[[5L]] <- FALSE, "increasing length of bitwhich")
  expect_identical(x0f, bitwhich(5L, FALSE))
  expect_identical(as.logical(as.bit(x0f)), rep(FALSE, 5L))

  x0f1 <- bitwhich(0L)
  expect_warning(x0f1[[1L]] <- FALSE, "increasing length of bitwhich")
  expect_identical(x0f1, bitwhich(1L, FALSE))
  expect_false(as.logical(as.bit(x0f1)))

  x0t <- bitwhich(0L)
  expect_warning(x0t[[100L]] <- TRUE, "increasing length of bitwhich")
  expect_length(x0t, 100L)
  expect_identical(as.integer(as.which(as.bit(x0t))), 100L)
})

patrick::with_parameters_test_that(
  "as.bitwhich.bit() matches as.which() across range= (#107):",
  {
    b10 <- as.bit(rep(TRUE, 10L))
    expect_identical(as.bitwhich(b10, range = rng), as.bitwhich(as.which(b10, range = rng)))
  },
  .cases = patrick::cases(
    r1_8 = list(rng = c(1L, 8L)),
    r1_6 = list(rng = c(1L, 6L)),
    r3_10 = list(rng = c(3L, 10L)),
    r2_8 = list(rng = c(2L, 8L)),
    r1_5 = list(rng = c(1L, 5L))
  )
)

test_that("as.bitwhich.bit() handles range= and validates poslength= (#107)", {
  b10 <- as.bit(rep(TRUE, 10L))
  b10_hole <- as.bit(c(TRUE, TRUE, FALSE, rep(TRUE, 7L)))
  expect_identical(
    as.bitwhich(b10_hole, range = c(2L, 8L)),
    as.bitwhich(as.which(b10_hole, range = c(2L, 8L)))
  )

  b80 <- !bit(80L)
  b80[c(10L, 40L, 65L)] <- FALSE
  expect_identical(
    as.bitwhich(b80, range = c(5L, 70L)),
    as.bitwhich(as.which(b80, range = c(5L, 70L)))
  )

  expect_error(as.bitwhich(b10, range = c(6L, 2L)), "illegal range")
  expect_error(as.bitwhich(b10, range = c(NA_integer_, 6L)), "illegal range")

  expect_error(as.bitwhich(as.bit(rep(TRUE, 10000L)), poslength = 1L), "wrong poslength")
  expect_error(as.bitwhich(as.bit(rep(FALSE, 10000L)), poslength = 9999L), "wrong poslength")
  expect_error(as.bitwhich(as.bit(c(TRUE, FALSE, FALSE, FALSE)), poslength = 2L), "wrong poslength")
  expect_error(as.bitwhich(b10, range = c(1L, 8L), poslength = 9L), "wrong poslength")
  expect_error(as.bitwhich(b10, poslength = -1L), "wrong poslength")
  expect_error(as.bitwhich(b10, poslength = NA_integer_), "wrong poslength")
})

test_that("as.which.bit() does not overflow at INT_MAX (#127)", {
  skip_if(.Machine$sizeof.pointer < 8L)
  n <- .Machine$integer.max
  b <- bit(n)
  b[n] <- TRUE
  expect_identical(
    as.which(b, range = c(n - 2L, n)),
    as.which(n, maxindex = n)
  )
  b[n - 33L] <- TRUE
  expect_identical(
    as.which(b, range = c(n - 35L, n)),
    as.which(c(n - 33L, n), maxindex = n)
  )
})

patrick::with_parameters_test_that(
  "*.bit summaries and as.which.bit() reject reversed and NA ranges (#130):",
  {
    b <- as.bit(rep(TRUE, 10L))
    fun <- match.fun(fn)
    expect_error(fun(b, range = c(5L, 2L)), "illegal range")
    expect_error(fun(b, range = c(NA_integer_, 5L)), "illegal range")
    expect_error(fun(b, range = c(1L, NA_integer_)), "illegal range")
    expect_error(fun(b, range = c(NA_integer_, NA_integer_)), "illegal range")
    expect_error(fun(b, range = 5L), "illegal range")
  },
  fn = c("all", "any", "sum", "min", "max", "range", "summary", "as.which")
)

test_that("*.bit summaries and as.which.bit() still work on empty bit(0) with default range", {
  b0 <- bit(0L)
  expect_true(all(b0))
  expect_false(any(b0))
  expect_identical(sum(b0), 0L)
  expect_identical(min(b0), NA_integer_)
  expect_identical(max(b0), NA_integer_)
  expect_identical(range(b0), c(NA_integer_, NA_integer_))
  expect_identical(
    summary(b0),
    c(`FALSE` = 0L, `TRUE` = 0L, Min. = NA_integer_, Max. = NA_integer_)
  )
  expect_identical(as.integer(as.which(b0)), integer())
})

patrick::with_parameters_test_that(
  "length<-.bit clears trailing bits cleanly across word boundaries (#126):",
  {
    b <- !bit(old_n)
    length(b) <- new_n
    length(b) <- old_n
    expect_identical(as.logical(b), rep(c(TRUE, FALSE), c(new_n, old_n - new_n)))
  },
  .cases = rbind(
    data.frame(old_n = 32L, new_n = c(1L, 30L, 31L)),
    data.frame(old_n = 64L, new_n = c(1L, 30L, 31L, 63L))
  )
)

test_that("length<-.bit clears sign bit and avoids INT_MAX overflow (#126)", {
  b_sign <- bit(32L)
  b_sign[32L] <- TRUE
  length(b_sign) <- 31L
  length(b_sign) <- 32L
  expect_false(b_sign[[32L]])

  skip_on_cran()
  skip_if(.Machine$sizeof.pointer < 8L)
  b <- bit(.Machine$integer.max)
  b[.Machine$integer.max - 1L] <- TRUE
  b[.Machine$integer.max] <- TRUE
  expect_no_warning(length(b) <- .Machine$integer.max - 1L)
  expect_length(b, .Machine$integer.max - 1L)
  expect_true(b[[.Machine$integer.max - 1L]])
  length(b) <- .Machine$integer.max
  expect_false(b[[.Machine$integer.max]])
})

test_that("[.bit validates logical NA and non-scalar logical subscripts (#123)", {
  b <- as.bit(c(TRUE, FALSE, TRUE, FALSE, TRUE))
  w <- as.bitwhich(b)

  # Consistent with [.bitwhich and Extract docs: only scalar TRUE/FALSE or length-0 allowed
  expect_error(b[NA], "only scalar TRUE or FALSE allowed", fixed = TRUE)
  expect_error(w[NA], "only scalar TRUE or FALSE allowed", fixed = TRUE)
  expect_error(b[c(FALSE, FALSE)], "only scalar TRUE or FALSE allowed", fixed = TRUE)
  expect_error(w[c(FALSE, FALSE)], "only scalar TRUE or FALSE allowed", fixed = TRUE)
  expect_error(b[c(FALSE, NA)], "only scalar TRUE or FALSE allowed", fixed = TRUE)
  expect_error(b[c(TRUE, TRUE)], "only scalar TRUE or FALSE allowed", fixed = TRUE)

  # Valid scalar logical and empty subscripts still work cleanly
  expect_identical(unattr(b[TRUE]), as.logical(b))
  expect_identical(unattr(b[FALSE]), logical())
  expect_identical(unattr(b[logical()]), logical())
  expect_identical(unattr(b[bit(0L)]), logical())
  expect_identical(unattr(b[bitwhich(0L)]), logical())
  expect_identical(attr(b[FALSE], "vmode"), "boolean")
  expect_identical(attr(b[logical()], "vmode"), "boolean")

  # Integer NA subscripts remain distinct and return NA logicals
  expect_identical(unattr(b[NA_integer_]), NA)
  expect_identical(unattr(b[c(1L, NA_integer_, 3L)]), c(TRUE, NA, TRUE))
})

test_that("[<-.bit handles out-of-range negative indices (#104)", {
  # Exact repro: all negative indices out of range with recycled replacement
  x <- bit(100000L)
  x[-(200001:300000)] <- c(TRUE, FALSE)
  expect_identical(sum(x), 50000L)
  expect_identical(as.logical(x[1:6]), c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE))

  # Mix of in-range and out-of-range negative indices
  x2 <- bit(6L)
  l2 <- logical(6L)
  x2[c(-20L, -10L, -2L, -5L)] <- c(TRUE, FALSE)
  l2[c(-20L, -10L, -2L, -5L)] <- c(TRUE, FALSE)
  expect_identical(as.logical(x2), l2)

  # Out-of-range negative index with non-multiple replacement warns like base logical
  x3 <- bit(5L)
  expect_warning(
    x3[-10L] <- c(TRUE, FALSE),
    "number of items to replace is not a multiple of replacement length",
    fixed = TRUE
  )
  expect_identical(as.logical(x3), c(TRUE, FALSE, TRUE, FALSE, TRUE))

  # Empty bit with out-of-range negative index
  x0 <- bit(0L)
  x0[-10L] <- c(TRUE, FALSE)
  expect_identical(x0, bit(0L))
})

test_that("setting a bit with [ respects copy-on-modify", {
  x <- bit(5L)
  y <- x
  x[1L] <- TRUE
  expect_identical(as.logical(y), rep(FALSE, 5L))
  expect_identical(as.logical(x), c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("setting a bit with functional [ respects copy-on-modify", {
  x <- bit(5L)
  z <- `[<-`(x, 2:3, TRUE)
  expect_identical(as.logical(x), rep(FALSE, 5L))
  expect_identical(as.logical(z), c(FALSE, TRUE, TRUE, FALSE, FALSE))

  # Other classes of subscripting: logical, ri(), negative
  x_lgl <- bit(5L)
  z_lgl <- `[<-`(x_lgl, TRUE, TRUE)
  expect_identical(as.logical(x_lgl), rep(FALSE, 5L))
  expect_identical(as.logical(z_lgl), rep(TRUE, 5L))

  x_ri <- bit(5L)
  z_ri <- `[<-`(x_ri, ri(2L, 4L), TRUE)
  expect_identical(as.logical(x_ri), rep(FALSE, 5L))
  expect_identical(as.logical(z_ri), c(FALSE, TRUE, TRUE, TRUE, FALSE))

  x_neg <- bit(5L)
  z_neg <- `[<-`(x_neg, -2L, TRUE)
  expect_identical(as.logical(x_neg), rep(FALSE, 5L))
  expect_identical(as.logical(z_neg), c(TRUE, FALSE, TRUE, TRUE, TRUE))
})

test_that("setting a bit with [[ respects copy-on-modify", {
  x <- bit(5L)
  y <- x
  x[[1L]] <- TRUE
  expect_identical(as.logical(y), rep(FALSE, 5L))
  expect_identical(as.logical(x), c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("setting a bit with functional [[ respects copy-on-modify", {
  x <- bit(5L)
  z <- `[[<-`(x, 1L, TRUE)
  expect_identical(as.logical(x), rep(FALSE, 5L))
  expect_identical(as.logical(z), c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("[<-.bitwhich updates maxindex, ignores OOB neg indices, and validates (#101)", {
  # Indices past position 2 must grow maxindex and round-trip safely via as.bit()
  x <- bitwhich(10L, FALSE)
  x[c(1L, 2L, 1000L)] <- TRUE
  expect_length(x, 1000L)
  expect_identical(maxindex(x), 1000L)
  expect_identical(sum(x), 3L)
  b <- as.bit(x)
  expect_length(b, 1000L)
  expect_identical(as.integer(as.which(b)), c(1L, 2L, 1000L))

  # Multi-element replacement extending length must preserve grown maxindex
  x2 <- bitwhich(5L, FALSE)
  x2[1000:1001] <- c(TRUE, FALSE)
  expect_length(x2, 1001L)
  expect_identical(maxindex(x2), 1001L)
  expect_identical(sum(x2), 1L)
  b2 <- as.bit(x2)
  expect_length(b2, 1001L)
  expect_identical(as.integer(as.which(b2)), 1000L)

  # Out-of-bounds negative subscripts must not extend length
  x3 <- bitwhich(5L, FALSE)
  x3[-10L] <- TRUE
  expect_identical(x3, bitwhich(5L, TRUE))

  x4 <- bitwhich(5L, c(1L, 3L))
  x4[c(-10L, -2L)] <- TRUE
  expect_identical(as.logical(x4), c(TRUE, FALSE, TRUE, TRUE, TRUE))
  expect_length(x4, 5L)

  x5 <- bitwhich(5L, FALSE)
  expect_error(x5[-10L] <- logical(), "replacement has length zero", fixed = TRUE)

  x0 <- bitwhich(0L)
  x0[-10L] <- TRUE
  expect_identical(x0, bitwhich(0L))

  # bitwhich_integer_fixed() bounds and NA checks
  expect_error(
    bitwhich(10L, c(1L, 2L, 50L), poslength = 3L),
    "index value outside 1..maxindex",
    fixed = TRUE
  )
  expect_error(
    bitwhich(10L, c(-50L, -2L), poslength = 8L),
    "index value outside -maxindex..-1",
    fixed = TRUE
  )
  expect_error(
    bitwhich(10L, c(1L, NA_integer_), poslength = 2L),
    "NA positions not allowed",
    fixed = TRUE
  )
  expect_error(
    bitwhich(10L, c(0L, 2L), poslength = 2L),
    "index value outside 1..maxindex",
    fixed = TRUE
  )
  expect_error(
    bitwhich(10L, c(-2L, 1L), poslength = 8L),
    "index value outside -maxindex..-1",
    fixed = TRUE
  )
})

test_that("as.which() and as.bitwhich() handle sparse and dense multi-word bit vectors", {
  l_sparse <- rep(FALSE, 128L)
  l_sparse[c(1L, 32L, 97L, 128L)] <- TRUE
  b_sparse <- as.bit(l_sparse)
  expect_identical(as.integer(as.which(b_sparse)), which(l_sparse))
  expect_identical(as.logical(as.bitwhich(b_sparse)), l_sparse)

  l_dense <- !l_sparse
  expect_identical(as.logical(as.bitwhich(as.bit(l_dense))), l_dense)
})

patrick::with_parameters_test_that(
  "as.which() on bit matches across word boundaries and empty words:",
  {
    l_sparse <- rep(FALSE, 128L)
    l_sparse[c(1L, 32L, 97L, 128L)] <- TRUE
    b_sparse <- as.bit(l_sparse)
    exp_w <- which(l_sparse)
    rng <- c(range_lower, range_upper)
    exp_w <- exp_w[exp_w >= rng[1L] & exp_w <= rng[2L]]
    expect_identical(as.integer(as.which(b_sparse, range = rng)), exp_w)
  },
  .cases = data.frame(
    range_lower = c(1L, 33L, 5L, 30L, 1L),
    range_upper = c(32L, 64L, 20L, 100L, 128L)
  )
)

patrick::with_parameters_test_that(
  "as.bitwhich() on dense bit matches across word boundaries and full words:",
  {
    l_dense <- rep(TRUE, 128L)
    l_dense[c(1L, 32L, 97L, 128L)] <- FALSE
    b_dense <- as.bit(l_dense)
    rng <- c(range_lower, range_upper)
    expect_identical(
      as.bitwhich(b_dense, range = rng),
      as.bitwhich(as.which(b_dense, range = rng))
    )
  },
  .cases = data.frame(
    range_lower = c(1L, 33L, 5L, 30L, 2L),
    range_upper = c(32L, 64L, 20L, 100L, 127L)
  )
)

patrick::with_parameters_test_that(
  "as.bit() on integer handles non-1 values, extremes, 0, and NA:",
  {
    int_pat <- c(0L, 1L, -1L, 2L, -2L, NA_integer_, .Machine$integer.max, -.Machine$integer.max)
    x_int <- rep_len(int_pat, n)
    expected <- !is.na(x_int) & x_int != 0L
    expect_identical(as.logical(as.bit(x_int)), expected)
  },
  n = c(10L, 32L, 64L, 100L, 130L)
)

patrick::with_parameters_test_that(
  "subassigning ri() ranges on bit preserves surrounding bits:",
  {
    ranges <- list(
      r1_10 = c(1L, 10L),
      r5_20 = c(5L, 20L),
      r1_32 = c(1L, 32L),
      r30_35 = c(30L, 35L),
      r32_65 = c(32L, 65L),
      r1_96 = c(1L, 96L),
      r5_120 = c(5L, 120L),
      r1_128 = c(1L, 128L)
    )
    rng <- ranges[[rng_name]]
    lgl_pat <- c(TRUE, FALSE, NA, TRUE, FALSE, FALSE, NA)
    vals <- rep_len(lgl_pat, rng[2L] - rng[1L] + 1L)
    b <- bit(128L)
    if (init_val) b[] <- TRUE
    l <- rep(init_val, 128L)
    b[ri(rng[1L], rng[2L], 128L)] <- vals
    l[rng[1L]:rng[2L]] <- !is.na(vals) & vals
    expect_identical(as.logical(b), l)
  },
  .cases = expand.grid(
    init_val = c(FALSE, TRUE),
    rng_name = c("r1_10", "r5_20", "r1_32", "r30_35", "r32_65", "r1_96", "r5_120", "r1_128"),
    stringsAsFactors = FALSE
  )
)

test_that("scalar subassignment handles 0-length bit vectors", {
  b0 <- bit(0L)
  b0[] <- TRUE
  expect_identical(as.logical(b0), logical())
  b0[] <- FALSE
  expect_identical(as.logical(b0), logical())
})

patrick::with_parameters_test_that(
  "scalar range subassignment on bit handles word boundaries:",
  {
    l <- rep(FALSE, 128L)
    b <- bit(128L)
    b[ri(range_lower, range_upper, 128L)] <- TRUE
    l[range_lower:range_upper] <- TRUE
    expect_identical(as.logical(b), l)

    b[ri(range_lower, range_upper, 128L)] <- FALSE
    l[range_lower:range_upper] <- FALSE
    expect_identical(as.logical(b), l)

    b[] <- TRUE
    l[] <- TRUE
    b[ri(range_lower, range_upper, 128L)] <- NA
    l[range_lower:range_upper] <- FALSE
    expect_identical(as.logical(b), l)
  },
  .cases = data.frame(
    range_lower = c(1L, 32L, 5L, 1L, 33L, 1L, 30L, 32L, 1L, 5L, 1L),
    range_upper = c(1L, 32L, 20L, 32L, 64L, 64L, 35L, 65L, 96L, 120L, 128L)
  )
)

patrick::with_parameters_test_that(
  "negative-index scalar subassignment on bit handles word boundaries:",
  {
    idx <- switch(
      idx_kind,
      neg1 = -1L,
      neg2_1 = c(-2L, -1L),
      neg1_35 = c(-1L, -35L),
      neg_n = -n,
      neg_n_1 = -(n - 1L)
    )
    idx_valid <- idx[abs(idx) <= n]
    l <- rep(FALSE, n)
    b <- bit(n)
    b[idx_valid] <- TRUE
    l[idx_valid] <- TRUE
    expect_identical(as.logical(b), l)

    b[idx_valid] <- FALSE
    l[idx_valid] <- FALSE
    expect_identical(as.logical(b), l)

    b[] <- TRUE
    l[] <- TRUE
    b[idx_valid] <- NA
    l[idx_valid] <- FALSE
    expect_identical(as.logical(b), l)
  },
  .cases = expand.grid(
    n = c(32L, 40L, 64L, 96L, 100L),
    idx_kind = c("neg1", "neg2_1", "neg1_35", "neg_n", "neg_n_1"),
    stringsAsFactors = FALSE
  )
)

local({
  bw_patterns <- list(
    all_false = rep(FALSE, 10L),
    all_true = rep(TRUE, 10L),
    sparse_pos = c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE),
    sparse_neg = c(TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE)
  )
  bw_ranges <- list(
    r1_10 = c(1L, 10L),
    r2_3 = c(2L, 3L),
    r4_6 = c(4L, 6L),
    r2_7 = c(2L, 7L),
    r1_1 = c(1L, 1L),
    r2_2 = c(2L, 2L),
    ri_2_7 = ri(2L, 7L, 10L)
  )

  patrick::with_parameters_test_that(
    "all(), any(), and sum() on bitwhich match logical across ranges:",
    {
      l <- bw_patterns[[pat]]
      rng <- bw_ranges[[rng_name]]
      bw <- as.bitwhich(l)
      sub_l <- l[rng[[1L]]:rng[[2L]]]
      expect_identical(all(bw, range = rng), all(sub_l))
      expect_identical(any(bw, range = rng), any(sub_l))
      expect_identical(sum(bw, range = rng), sum(sub_l))
    },
    .cases = expand.grid(
      pat = names(bw_patterns),
      rng_name = names(bw_ranges),
      stringsAsFactors = FALSE
    )
  )

  test_that("all(), any(), and sum() on bitwhich handle large ranges and validate bounds", {
    n_big <- 10000000L
    bw_pos <- bitwhich(n_big, c(5L, 100L, 1000000L))
    bw_neg <- bitwhich(n_big, -c(5L, 100L, 1000000L))
    expect_identical(sum(bw_pos, range = c(1L, n_big)), 3L)
    expect_identical(sum(bw_pos, range = c(10L, 999999L)), 1L)
    expect_false(all(bw_pos, range = c(1L, n_big)))
    expect_true(any(bw_pos, range = c(1L, n_big)))
    expect_false(any(bw_pos, range = c(101L, 999999L)))

    expect_identical(sum(bw_neg, range = c(1L, n_big)), n_big - 3L)
    expect_true(all(bw_neg, range = c(101L, 999999L)))
    expect_false(all(bw_neg, range = c(1L, n_big)))
    expect_true(any(bw_neg, range = c(1L, n_big)))
    expect_false(any(bw_neg, range = c(5L, 5L)))

    expect_error(sum(bitwhich(0L), range = c(1L, 1L)), "illegal range", fixed = TRUE)
  })

  patrick::with_parameters_test_that(
    "bitwhich summaries reject illegal range:",
    {
      fun <- match.fun(fn)
      bw <- as.bitwhich(bw_patterns[[pat]])
      expect_error(fun(bw, range = c(0L, 5L)), "illegal range", fixed = TRUE)
      expect_error(fun(bw, range = c(1L, 11L)), "illegal range", fixed = TRUE)
      expect_error(fun(bw, range = c(5L, 1L)), "illegal range", fixed = TRUE)
      expect_error(fun(bw, range = c(NA_integer_, 5L)), "illegal range", fixed = TRUE)
      expect_error(fun(bw, range = c(1L, NA_integer_)), "illegal range", fixed = TRUE)
    },
    .cases = expand.grid(
      fn = c("all", "any", "sum", "min", "max", "range", "summary"),
      pat = names(bw_patterns),
      stringsAsFactors = FALSE
    )
  )
})

local({
  bw_reps <- list(
    empty = bitwhich(0L),
    all_false = bitwhich(5L, FALSE),
    all_true = bitwhich(5L, TRUE),
    pos = bitwhich(5L, c(1L, 2L)),
    pos_tail = bitwhich(5L, c(4L, 5L)),
    neg = bitwhich(5L, c(-4L, -1L)),
    neg_head = bitwhich(5L, c(-2L, -1L)),
    neg_tail = bitwhich(5L, c(-5L, -4L))
  )

  patrick::with_parameters_test_that(
    "rep(..., times=) on bitwhich matches logical:",
    {
      w <- bw_reps[[r]]
      expect_identical(rep(w, times = tm), as.bitwhich(rep(as.logical(w), times = tm)))
    },
    .cases = expand.grid(r = names(bw_reps), tm = c(0L, 1L, 2L, 3L), stringsAsFactors = FALSE)
  )

  # nolint start: rep_len_linter. Specifically testing rep.bitwhich().
  patrick::with_parameters_test_that(
    "rep(..., length.out=) on bitwhich matches logical:",
    {
      w <- bw_reps[[r]]
      l <- as.logical(w)
      expect_identical(
        rep(w, length.out = lo),
        as.bitwhich(if (length(l)) rep(l, length.out = lo) else logical(lo))
      )
    },
    .cases = expand.grid(
      r = names(bw_reps),
      lo = c(0L, 1L, 2L, 3L, 5L, 7L, 13L),
      stringsAsFactors = FALSE
    )
  )
  # nolint end: rep_len_linter.

  patrick::with_parameters_test_that(
    "rep(..., each=) on bitwhich matches bit:",
    {
      w <- bw_reps[[r]]
      expect_identical(rep(w, each = 2L), as.bitwhich(rep(as.bit(w), each = 2L)))
    },
    r = names(bw_reps)
  )

  test_that("rep() on bitwhich handles empty, large, and invalid arguments", {
    # nolint start: rep_len_linter. Specifically testing rep.bitwhich().
    expect_identical(rep(bitwhich(0L), length.out = 5L), bitwhich(5L, FALSE))
    expect_identical(rep(bitwhich(0L), times = 3L), bitwhich(0L))
    expect_identical(rep(bitwhich(0L), length.out = 0L), bitwhich(0L))
    expect_identical(rep(bw_reps$pos, times = 2L, length.out = 3L), bitwhich(3L, -3L))
    expect_identical(rep(bitwhich(1e7L, TRUE), 10L), bitwhich(1e8L, TRUE))
    expect_identical(
      rep(bitwhich(1e7L, 5L), 2L),
      bitwhich(2e7L, c(5L, 10000005L), poslength = 2L)
    )
    expect_identical(
      rep(bitwhich(1e7L, -5L), 2L),
      bitwhich(2e7L, c(-10000005L, -5L), poslength = 19999998L)
    )
    expect_error(rep(bw_reps$pos, times = c(1L, 2L)), "only scalar times supported", fixed = TRUE)
    expect_error(rep(bw_reps$pos, times = -1L), "invalid 'times' argument", fixed = TRUE)
    expect_error(rep(bw_reps$pos, times = NA_integer_), "invalid 'times' argument", fixed = TRUE)
    expect_error(rep(bw_reps$pos, length.out = -1L), "invalid 'length.out' argument", fixed = TRUE)
    expect_error(rep(bw_reps$pos, length.out = 1:2), "invalid 'length.out' argument", fixed = TRUE)
    expect_error(
      rep(bitwhich(1e9L, 1L), times = 3L),
      "replicated bitwhich length exceeds integer max",
      fixed = TRUE
    )
    # nolint end: rep_len_linter.
  })
})

local({
  bw_reps <- list(
    empty = bitwhich(0L),
    all_false = bitwhich(5L, FALSE),
    all_true = bitwhich(5L, TRUE),
    pos = bitwhich(5L, c(1L, 2L)),
    pos_tail = bitwhich(5L, c(4L, 5L)),
    neg = bitwhich(5L, c(-4L, -1L)),
    neg_head = bitwhich(5L, c(-2L, -1L)),
    neg_tail = bitwhich(5L, c(-5L, -4L))
  )

  patrick::with_parameters_test_that(
    "c() on bitwhich matches logical across all pairwise representations:",
    {
      w1 <- bw_reps[[r1]]
      w2 <- bw_reps[[r2]]
      expect_identical(c(w1, w2), as.bitwhich(c(as.logical(w1), as.logical(w2))))
    },
    .cases = expand.grid(r1 = names(bw_reps), r2 = names(bw_reps), stringsAsFactors = FALSE)
  )

  test_that("c() on bitwhich handles single, named, multi-element, large, and overflowing inputs", {
    expect_identical(c(bw_reps$pos), bw_reps$pos)
    expect_identical(
      c(a = bitwhich(5L, 1L), b = bitwhich(5L, 2L)),
      bitwhich(10L, c(1L, 7L), poslength = 2L)
    )
    expect_identical(
      c(bw_reps$empty, bw_reps$pos, bw_reps$all_true, bw_reps$neg, bw_reps$all_false),
      as.bitwhich(c(
        as.logical(bw_reps$pos), as.logical(bw_reps$all_true),
        as.logical(bw_reps$neg), as.logical(bw_reps$all_false)
      ))
    )
    expect_identical(
      c(bitwhich(10L, TRUE), bitwhich(2L, FALSE)),
      as.bitwhich(rep(c(TRUE, FALSE), c(10L, 2L)))
    )
    expect_identical(
      c(bitwhich(2L, FALSE), bitwhich(10L, TRUE)),
      as.bitwhich(rep(c(FALSE, TRUE), c(2L, 10L)))
    )
    expect_identical(
      c(bitwhich(5e7L, 5L), bitwhich(5e7L, 5L)),
      bitwhich(1e8L, c(5L, 50000005L), poslength = 2L)
    )
    expect_error(
      c(bitwhich(.Machine$integer.max, 1L), bitwhich(1L, TRUE)),
      "concatenated bitwhich length exceeds integer max",
      fixed = TRUE
    )
  })
})

local({
  bw_reps <- list(
    empty = bitwhich(0L),
    all_false = bitwhich(5L, FALSE),
    all_true = bitwhich(5L, TRUE),
    pos = bitwhich(5L, c(1L, 2L)),
    pos_tail = bitwhich(5L, c(4L, 5L)),
    neg = bitwhich(5L, c(-4L, -1L)),
    neg_head = bitwhich(5L, c(-2L, -1L)),
    neg_tail = bitwhich(5L, c(-5L, -4L))
  )
  bw_subscripts <- list(
    empty = integer(),
    zeros = c(0L, 0L),
    all_na = c(NA_integer_, NA_integer_),
    zero_na = c(0L, NA_integer_),
    pos_sorted = c(1L, 3L, 5L),
    pos_unsorted_dup = c(5L, 2L, 2L, 1L, 0L),
    pos_na_oob = c(6L, 3L, NA_integer_, 1L, 0L, 10L),
    which_sub = as.which(c(2L, 4L), maxindex = 5L),
    neg_sorted = c(-4L, -1L),
    neg_unsorted_dup = c(-1L, -4L, -1L, 0L),
    neg_oob_partial = c(-10L, -3L, -1L),
    neg_oob_all = c(-10L, -8L),
    neg_all = -(5:1),
    neg_all_pos_excl = c(-2L, -1L),
    neg_all_neg_excl = c(-4L, -1L),
    lgl_t = TRUE,
    lgl_f = FALSE
  )

  patrick::with_parameters_test_that(
    "bitwhich indexing matches bit across representations and subscript shapes:",
    {
      w <- bw_reps[[r]]
      idx <- bw_subscripts[[sub]]
      expect_identical(w[idx], as.bit(w)[idx])
    },
    .cases = expand.grid(r = names(bw_reps), sub = names(bw_subscripts), stringsAsFactors = FALSE)
  )

  patrick::with_parameters_test_that(
    "mixed-sign indexing errors on bitwhich match bit:",
    {
      w <- bw_reps[[r]]
      expect_error(
        w[c(-1L, 1L)],
        "only 0's may be mixed with negative subscripts",
        fixed = TRUE
      )
      expect_error(
        w[c(-1L, NA_integer_)],
        "only 0's may be mixed with negative subscripts",
        fixed = TRUE
      )
    },
    r = names(bw_reps)
  )

  test_that("bitwhich indexing handles large sparse vectors", {
    big_pos <- bitwhich(1e8L, c(5L, 100L))
    big_neg <- bitwhich(1e8L, c(-100L, -5L))
    expect_identical(
      unattr(big_pos[c(1L, 5L, 100L, NA_integer_, 2e8L)]),
      c(FALSE, TRUE, TRUE, NA, NA)
    )
    expect_identical(
      unattr(big_neg[c(100L, 5L, 1L, NA_integer_, 2e8L)]),
      c(FALSE, FALSE, TRUE, NA, NA)
    )
  })
})

patrick::with_parameters_test_that(
  "as.ri() raises a clear error on empty or all-FALSE inputs (#138):",
  {
    expect_error(
      as.ri(x),
      "cannot coerce to ri from object with no TRUE elements",
      fixed = TRUE
    )
    expect_error(
      as.booltype(x, "ri"),
      "cannot coerce to ri from object with no TRUE elements",
      fixed = TRUE
    )
  },
  .cases = patrick::cases(
    bit_false = list(x = bit(10L)),
    bit_empty = list(x = bit(0L)),
    logical_false = list(x = logical(10L)),
    logical_empty = list(x = logical()),
    logical_na_false = list(x = c(NA, FALSE, NA)),
    bitwhich_false = list(x = bitwhich(10L, FALSE)),
    bitwhich_empty = list(x = bitwhich(0L)),
    which_empty_known = list(x = as.which(logical(10L))),
    which_empty_na = list(x = as.which(integer())),
    integer_zero = list(x = integer(5L)),
    double_zero = list(x = double(5L)),
    null_input = list(x = NULL)
  )
)

test_that("ri() rejects NA bounds clearly (#138)", {
  expect_error(ri(NA_integer_, 5L), "lower and upper bound must not be NA", fixed = TRUE)
  expect_error(ri(1L, NA_integer_), "lower and upper bound must not be NA", fixed = TRUE)
  expect_error(
    ri(NA_integer_, NA_integer_, 10L),
    "lower and upper bound must not be NA",
    fixed = TRUE
  )
  expect_error(
    ri(c(NA_integer_, 5L), maxindex = 10L),
    "lower and upper bound must not be NA",
    fixed = TRUE
  )
  expect_error(
    ri(c(1L, NA_integer_), maxindex = 10L),
    "lower and upper bound must not be NA",
    fixed = TRUE
  )
})
