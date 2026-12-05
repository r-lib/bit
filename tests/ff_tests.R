# ff tests that require being highly intentional about load/attach order, e.g. #3

library(bit)

skip_or_fail <- function(msg) {
  if (nzchar(Sys.getenv("R_COVR"))) {
    stop(msg)
  }
  cat(msg, "\n", sep = "")
  q("no")
}

if (isNamespaceLoaded("ff")) {
  skip_or_fail("ff must be unloaded initially for this test to WAI")
}
expected_chunk <- list("1:1" = ri(1L, 1L, 1L))
stopifnot(identical(chunk(1), expected_chunk))

if (!requireNamespace("ff", quietly = TRUE)) {
  skip_or_fail("ff failed to load")
}
stopifnot(identical(chunk(1), expected_chunk))

# nolint next: undesirable_function_linter, unused_import_linter. It is used, by chunk().
if (!require("ff")) {
  skip_or_fail("ff failed to attach")
}
stopifnot(identical(chunk(1), expected_chunk))

if (utils::packageVersion("ff") < "4.0.0") {
  skip_or_fail("ff >= 4.0.0 required for ff-provided generic tests")
}

h <- ff::hi(1L, 5L, maxindex = 10L)
nobool_list <- setNames(booltypes[["nobool"]], "list")
stopifnot(exprs = {
  is.hi(h)
  !is.hi(1:5)
  !is.booltype(h)
  identical(booltype(h), nobool_list)
  identical(booltype(ff::as.hi(as.bit(c(FALSE, TRUE, TRUE)))), nobool_list)
})

x <- c(3L, 1L, 2L, 1L)
xc <- clone(x)
stopifnot(exprs = {
  identical(keysort(xc), 0L)
  identical(xc, c(1L, 1L, 2L, 3L))
})

ic <- seq_along(x)
stopifnot(exprs = {
  identical(keyorder(x, ic), 0L)
  identical(ic, c(2L, 4L, 3L, 1L))
})

x_na <- c(1L, 2L, NA_integer_)
is.sorted(x_na) <- TRUE
na.count(x_na) <- 1L
stopifnot(exprs = {
  is.sorted(x_na)
  identical(na.count(x_na), 1L)
})

# Exercise R_bit_as_hi() via ff::as.hi.bit() across all word/RLE branches:
# helper verifying as.hi() round-trips through as.integer()
check_as_hi <- function(x, range = NULL, vw = NULL) {
  b <- as.bit(x)
  hi_b <- ff::as.hi(b, range = range, vw = vw)
  idx <- which(x)
  if (!is.null(range)) {
    idx <- idx[idx >= range[1L] & idx <= range[2L]]
  }
  stopifnot(identical(as.integer(hi_b), idx))
  if (is.null(vw)) {
    return(invisible(hi_b))
  }
  if (length(idx) == 0L) {
    stopifnot(
      identical(hi_b$x$first, NA_integer_),
      identical(hi_b$x$last, NA_integer_)
    )
    return(invisible(hi_b))
  }
  stopifnot(
    identical(hi_b$x$first, idx[1L] + vw[1L]),
    identical(hi_b$x$last, idx[length(idx)] + vw[1L])
  )
  invisible(hi_b)
}

# All-FALSE (single-word and multi-word)
check_as_hi(rep(FALSE, 10L))
all_false <- rep(FALSE, 100L)
check_as_hi(all_false)

# Single TRUE in word 0, middle word, and final word; and 2 TRUEs with n < 3
check_as_hi(replace(all_false, 2L, TRUE))
check_as_hi(replace(all_false, 40L, TRUE))
check_as_hi(replace(all_false, 98L, TRUE))
check_as_hi(c(FALSE, TRUE, FALSE))
check_as_hi(c(TRUE, TRUE))

# Second TRUE found in word 0, middle word, and final word (with RLE success)
x_rle <- all_false
x_rle[c(1L, 3L, 5L, 7L, 40L, 45L, 50L, 70L, 72L, 74L)] <- TRUE
h_rle <- check_as_hi(x_rle)
stopifnot(inherits(h_rle$x$dat, "rle"))
# First TRUE in word 0, second TRUE in middle word (word 1)
x_mid2 <- all_false
x_mid2[c(5L, 40L, 75L)] <- TRUE
check_as_hi(x_mid2)
# First two TRUEs in middle word (word 1)
x_mid_both <- all_false
x_mid_both[c(35L, 37L, 39L, 70L)] <- TRUE
check_as_hi(x_mid_both)

# RLE abort (alternating diffs 1, 2, 1, 2, ...) in each word section:
alternate_pos <- function(from, to) {
  pos <- integer()
  p <- from
  step_size <- 1L
  while (p <= to) {
    pos <- c(pos, p)
    p <- p + step_size
    step_size <- 3L - step_size
  }
  pos
}
# Abort in final word (single-word range)
x_ab_end <- rep(FALSE, 32L)
x_ab_end[alternate_pos(1L, 32L)] <- TRUE
h_ab_end <- check_as_hi(x_ab_end)
stopifnot(!inherits(h_ab_end$x$dat, "rle"))
# Abort in first word of multi-word range
x_ab_first <- rep(FALSE, 36L)
x_ab_first[alternate_pos(1L, 36L)] <- TRUE
h_ab_first <- check_as_hi(x_ab_first)
stopifnot(!inherits(h_ab_first$x$dat, "rle"))
# Abort in middle word (word 1 of 3-word range starting near end of word 0)
x_ab_mid <- rep(FALSE, 70L)
x_ab_mid[c(25L, 26L, alternate_pos(33L, 64L))] <- TRUE
h_ab_mid <- check_as_hi(x_ab_mid, range = c(25L, 70L))
stopifnot(!inherits(h_ab_mid$x$dat, "rle"))

# Non-zero offset via vw (both RLE-encoded and RLE-aborted)
check_as_hi(x_rle, vw = c(10L, 100L, 0L))
check_as_hi(x_ab_end, vw = c(5L, 32L, 0L))
# Reach INT_MAX via vw offset in bit_which_positive() (#127)
check_as_hi(c(TRUE, TRUE), vw = c(.Machine$integer.max - 2L, 2L, 0L))

# All-FALSE with non-zero vw offset keeps first/last as NA_integer_ (#111)
check_as_hi(rep(FALSE, 10L), vw = c(5L, 10L, 20L))

# Negative offset on all-FALSE must not underflow NA_INTEGER (#111)
h_neg_off <- getNamespace("bit")$R_bit_as_hi(bit(10L), c(1L, 10L), -1L)
stopifnot(
  identical(h_neg_off$first, NA_integer_),
  identical(h_neg_off$last, NA_integer_),
  identical(h_neg_off$len, 0L)
)
