test_that("bbatch() balances batch sizes and validates arguments", {
  expect_identical(bbatch(100, 24), list(b = 20L, nb = 5L, rb = 0L))
  expect_identical(bbatch(100, 25), list(b = 25L, nb = 4L, rb = 0L))
  expect_identical(bbatch(10, 3), list(b = 3L, nb = 3L, rb = 1L))
  expect_identical(bbatch(0, 5), list(b = 1L, nb = 0L, rb = 0L))
  expect_identical(bbatch(3, 10), list(b = 3L, nb = 1L, rb = 0L))
  expect_identical(
    bbatch(c(0, 5, 10, 100), c(4, 10, 3, 24)),
    list(b = c(1L, 5L, 3L, 20L), nb = c(0L, 1L, 3L, 5L), rb = c(0L, 0L, 1L, 0L))
  )

  expect_error(bbatch(10, 0), "B too small")
  expect_error(bbatch(-1, 5), "N too small")
})

test_that("repfromto() and repfromto<-() recycle slices and preserve attributes", {
  expect_identical(repfromto(integer(), 1, 3), rep(NA, 3L))
  expect_identical(repfromto(0:9, 2, 5), 1:4)
  expect_identical(repfromto(0:9, 12, 15), 1:4)
  expect_identical(repfromto(0:9, 11, 20), 0:9)
  expect_identical(repfromto(0:9, 8, 13), c(7:9, 0:2))
  expect_identical(repfromto(0:9, 8, 25), c(7:9, 0:9, 0:4))

  f <- factor(c("a", "b", "c"))
  expect_identical(repfromto(f, 2, 5), factor(c("b", "c", "a", "b"), levels = c("a", "b", "c")))
  named_x <- c(a = 1L, b = 2L, c = 3L)
  expect_null(names(repfromto(named_x, 1, 5)))

  x <- 1:5
  repfromto(x, 2, 4) <- c(20L, 30L, 40L)
  expect_identical(x, c(1L, 20L, 30L, 40L, 5L))
})

test_that("chunks() creates range index chunks with by, length.out, along.with, and overlap", {
  expect_identical(
    chunks(1, 10, by = 3, method = "seq"),
    list("1:3" = ri(1, 3), "4:6" = ri(4, 6), "7:9" = ri(7, 9), "10:10" = ri(10, 10))
  )
  expect_identical(
    chunks(1, 10, by = 4, method = "bbatch"),
    list("1:4" = ri(1, 4), "5:8" = ri(5, 8), "9:10" = ri(9, 10))
  )
  expect_identical(
    chunks(1, 10, by = 4, overlap = 1L, method = "seq"),
    list("1:4" = ri(1, 4), "4:8" = ri(4, 8), "8:10" = ri(8, 10))
  )
  expect_identical(
    chunks(1, 5, by = 10),
    list("1:5" = ri(1, 5))
  )
  expect_identical(
    chunks(1, 10, length.out = 2),
    list("1:5" = ri(1, 5), "6:10" = ri(6, 10))
  )
  expect_identical(
    chunks(1, 3, length.out = 10),
    list("1:1" = ri(1, 1), "2:2" = ri(2, 2), "3:3" = ri(3, 3))
  )
  expect_identical(
    chunks(along.with = 1:6, by = 3),
    list("1:3" = ri(1, 3), "4:6" = ri(4, 6))
  )
  expect_identical(
    chunks(from = 2, to = 5, along.with = 1:10, by = 2),
    list("2:3" = ri(2, 3), "4:5" = ri(4, 5))
  )
})

test_that("chunks() handles to = .Machine$integer.max without overflow (#121)", {
  imax <- .Machine$integer.max

  expect_no_warning(ch_bb <- chunks(1L, imax, by = 1e8))
  expect_identical(ch_bb[[1L]][[1L]], 1L)
  expect_identical(ch_bb[[length(ch_bb)]][[2L]], imax)
  starts_bb <- vapply(ch_bb, `[[`, integer(1L), 1L, USE.NAMES = FALSE)
  ends_bb <- vapply(ch_bb, `[[`, integer(1L), 2L, USE.NAMES = FALSE)
  expect_identical(starts_bb[-1L], ends_bb[-length(ends_bb)] + 1L)

  expect_no_warning(ch_seq <- chunks(1L, imax, by = 1e8, method = "seq"))
  expect_length(ch_seq, 22L)
  expect_identical(ch_seq[[1L]], ri(1L, 100000000L))
  expect_identical(ch_seq[[22L]], ri(2100000001L, imax))

  expect_no_warning(
    ch_ov <- chunks(1L, imax, by = 1e8, overlap = 10, method = "seq", maxindex = imax)
  )
  expect_length(ch_ov, 22L)
  expect_identical(ch_ov[[1L]], ri(1L, 100000000L, imax))
  expect_identical(ch_ov[[2L]], ri(99999991L, 200000000L, imax))
  expect_identical(ch_ov[[22L]], ri(2099999991L, imax, imax))
  expect_identical(names(ch_ov)[22L], paste(2099999991L, imax, sep = ":"))

  expect_no_warning(ch_tail <- chunks(imax - 5L, imax, by = 2L, method = "seq", maxindex = imax))
  expect_identical(
    ch_tail,
    setNames(
      list(
        ri(imax - 5L, imax - 4L, imax),
        ri(imax - 3L, imax - 2L, imax),
        ri(imax - 1L, imax, imax)
      ),
      paste(c(imax - 5L, imax - 3L, imax - 1L), c(imax - 4L, imax - 2L, imax), sep = ":")
    )
  )
})

test_that("chunks() validates arguments", {
  expect_error(chunks(from = 1:2, along.with = 1:5, by = 2), "'from' must be scalar")
  expect_error(chunks(to = 1:2, along.with = 1:5, by = 2), "'to' must be scalar")
  expect_error(chunks(from = 1:2, to = 5, by = 2), "'from' must be scalar")
  expect_error(chunks(from = 1, to = 1:2, by = 2), "'to' must be scalar")
  expect_error(chunks(from = 5, to = 2, by = 1), "to < from")
  expect_error(chunks(from = 1, to = 5), "need either 'by' or 'length.out'", fixed = TRUE)
  expect_error(
    chunks(from = 1, to = 5, length.out = 1:2),
    "'length.out' must be scalar",
    fixed = TRUE
  )
  expect_error(chunks(from = 1, to = 5, by = 0), "'by' must be > 0")
  expect_error(chunks(from = 1, to = 5, by = 1:2), "'by' must be scalar")
})

test_that("chunk() handles NULL, empty, types, BATCHBYTES, and RECORDBYTES", {
  expect_identical(
    chunk(from = 1, to = 6, by = 3),
    list("1:3" = ri(1, 3), "4:6" = ri(4, 6))
  )
  expect_identical(chunk(integer()), list())
  expect_identical(chunk(raw(10L), BATCHBYTES = 4L), chunks(1, 10, by = 4, maxindex = 10))
  expect_identical(chunk(character(4L), length.out = 2), chunks(1, 4, length.out = 2, maxindex = 4))
  expect_identical(chunk(logical(4L), by = 2), chunks(1, 4, by = 2, maxindex = 4))
  expect_identical(chunk(double(4L), BATCHBYTES = 16L), chunks(1, 4, by = 2, maxindex = 4))
  expect_identical(chunk(complex(4L), BATCHBYTES = 32L), chunks(1, 4, by = 2, maxindex = 4))

  expect_warning(
    res <- chunk(double(3L), BATCHBYTES = 4L),
    "single record does not fit into BATCHBYTES"
  )
  expect_identical(res, list("1:1" = ri(1, 1, 3), "2:2" = ri(2, 2, 3), "3:3" = ri(3, 3, 3)))

  expect_error(
    chunk(integer(3L), RECORDBYTES = 0L),
    "RECORDBYTES not above zero"
  )
  expect_error(
    chunk(list(1L, 2L)),
    "RECORDBYTES not above zero"
  )
})

test_that("vecseq() handles recycling, single-arg, descending, and concat/eval modes", {
  expect_identical(vecseq(1L, c(3L, 4L)), c(1:3, 1:4))
  expect_identical(vecseq(c(1L, 3L), 4L), c(1:4, 3:4))
  expect_identical(vecseq(c(3L, 4L)), c(1:3, 1:4))
  expect_identical(vecseq(c(4L, 2L), c(1L, 2L)), c(4:1, 2L))

  expect_identical(
    vecseq(c(1L, 11L), c(3L, 12L), concat = TRUE, eval = FALSE),
    quote(c(1:3, 11:12))
  )
  expect_identical(
    vecseq(c(1L, 11L), c(3L, 12L), concat = FALSE, eval = TRUE),
    list(1:3, 11:12)
  )
  expect_identical(
    vecseq(c(1L, 11L), c(3L, 12L), concat = FALSE, eval = FALSE),
    list(quote(1:3), quote(11:12))
  )
})

test_that("vecseq() handles explicit y = NULL, empty, NA, INT_MAX, and overflowing lengths", {
  expect_identical(vecseq(c(3L, 4L), y = NULL), c(1:3, 1:4))
  expect_identical(vecseq(integer()), integer())
  expect_identical(vecseq(integer(), 1:3), integer())
  expect_identical(vecseq(1:3, integer()), integer())

  int_max <- .Machine$integer.max
  expect_identical(vecseq(int_max - 1L, int_max), c(int_max - 1L, int_max))
  expect_identical(vecseq(-int_max + 1L, -int_max), c(-int_max + 1L, -int_max))

  expect_error(vecseq(c(1L, NA_integer_), c(2L, 3L)), "NA/NaN argument", fixed = TRUE)
  expect_error(vecseq(c(1L, 2L), c(NA_integer_, 3L)), "NA/NaN argument", fixed = TRUE)
  expect_error(vecseq(c(1L, NA_integer_), y = NULL), "NA/NaN argument", fixed = TRUE)
  expect_error(
    vecseq(c(-int_max, 1L), c(int_max, 3L)),
    "result would be too long a vector",
    fixed = TRUE
  )
  expect_error(
    vecseq(c(1L, 1L), c(int_max, 2L)),
    "result would be too long a vector",
    fixed = TRUE
  )
})
