# map NAs to position 1
NAtab <- function(x, nbins = max(1L, x, na.rm = TRUE)) {
  force(nbins)
  x <- x + 1L
  x[is.na(x)] <- 1L
  tabulate(x, nbins + 1L)
}

positive_merge_cases <- local({
  xs <- list(
    "3:7" = 3:7,
    "rep(3:7, each=2)" = rep(3:7, each = 2L),
    "c(3,5,7)" = c(3L, 5L, 7L),
    "rep(c(3,5,7), each=2)" = rep(c(3L, 5L, 7L), each = 2L)
  )
  ys <- list(
    "1:9" = 1:9,
    "rep(1:9, each=2)" = rep(1:9, each = 2L),
    "2:8" = 2:8,
    "rep(2:8, each=2)" = rep(2:8, each = 2L),
    "3:7" = 3:7,
    "rep(3:7, each=2)" = rep(3:7, each = 2L),
    "c(3,5,7)" = c(3L, 5L, 7L),
    "rep(c(3,5,7), each=2)" = rep(c(3L, 5L, 7L), each = 2L),
    "4:6" = 4:6,
    "rep(4:6, each=2)" = rep(4:6, each = 2L),
    "5" = 5L,
    "rep(5, 2)" = rep(5L, 2L),
    "rep(5, 3)" = rep(5L, 3L),
    "1" = 1L,
    "rep(1, 2)" = rep(1L, 2L),
    "1:2" = 1:2,
    "rep(1:2, each=2)" = rep(1:2, each = 2L),
    "1:3" = 1:3,
    "rep(1:3, each=2)" = rep(1:3, each = 2L),
    "1:4" = 1:4,
    "rep(1:4, each=2)" = rep(1:4, each = 2L),
    "1:5" = 1:5,
    "rep(1:5, each=2)" = rep(1:5, each = 2L),
    "5:9" = 5:9,
    "rep(5:9, each=2)" = rep(5:9, each = 2L),
    "6:9" = 6:9,
    "rep(6:9, each=2)" = rep(6:9, each = 2L),
    "7:9" = 7:9,
    "rep(7:9, each=2)" = rep(7:9, each = 2L),
    "8:9" = 8:9,
    "rep(8:9, each=2)" = rep(8:9, each = 2L),
    "9" = 9L,
    "rep(9, 2)" = rep(9L, 2L)
  )
  grid <- expand.grid(x_name = names(xs), y_name = names(ys), stringsAsFactors = FALSE)
  grid$x <- unname(xs[grid$x_name])
  grid$y <- unname(ys[grid$y_name])
  grid$.test_name <- paste(grid$x_name, "vs", grid$y_name)
  grid[c(".test_name", "x", "y")]
})

patrick::with_parameters_test_that(
  "positive merging is OK with NAs:",
  {
    expect_identical(
      merge_union(x, y, method = "all"),
      sort.int(c(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_union(x, y, method = "exact"),
      rep(c(NA, 1:9), pmax(NAtab(x, 9L), NAtab(y, 9L)))
    )
    expect_identical(
      merge_intersect(x, y, method = "exact"),
      rep(c(NA, 1:9), pmin(NAtab(x, 9L), NAtab(y, 9L)))
    )
    expect_identical(
      merge_setdiff(x, y, method = "exact"),
      rep(c(NA, 1:9), pmax(0L, NAtab(x, 9L) - NAtab(y, 9L)))
    )
    expect_identical(
      merge_symdiff(x, y, method = "exact"),
      rep(c(NA, 1:9), abs(NAtab(x, 9L) - NAtab(y, 9L)))
    )
    expect_identical(
      merge_union(x, y),
      sort.int(union(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_intersect(x, y),
      sort.int(intersect(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_setdiff(x, y),
      sort.int(setdiff(x, y), na.last = FALSE, method = "quick")
    )
    expect_identical(
      merge_symdiff(x, y),
      sort.int(union(setdiff(x, y), setdiff(y, x)), na.last = FALSE, method = "quick")
    )
  },
  .cases = positive_merge_cases
)

patrick::with_parameters_test_that(
  "reversed merging is OK (without NAs):",
  {
    set.seed(1)
    for (i in 1:24) {
      x <- sort.int(sample(9L, replace = TRUE), na.last = FALSE, method = "quick")
      y <- sort.int(sample(9L, replace = TRUE), na.last = FALSE, method = "quick")
      rx <- if (revx) rev(-x) else x
      ry <- if (revy) rev(-y) else y
      info <- sprintf("i=%d, x=c(%s), y=c(%s)", i, toString(x), toString(y))
      expect_identical(
        merge_union(rx, ry, revx = revx, revy = revy, method = "all"),
        sort.int(c(x, y), na.last = FALSE, method = "quick"),
        info = info
      )
      expect_identical(
        merge_union(rx, ry, revx = revx, revy = revy, method = "exact"),
        rep(c(NA, 1:9), pmax(NAtab(x, 9L), NAtab(y, 9L))),
        info = info
      )
      expect_identical(
        merge_intersect(rx, ry, revx = revx, revy = revy, method = "exact"),
        rep(c(NA, 1:9), pmin(NAtab(x, 9L), NAtab(y, 9L))),
        info = info
      )
      expect_identical(
        merge_setdiff(rx, ry, revx = revx, revy = revy, method = "exact"),
        rep(c(NA, 1:9), pmax(0L, NAtab(x, 9L) - NAtab(y, 9L))),
        info = info
      )
      expect_identical(
        merge_symdiff(rx, ry, revx = revx, revy = revy, method = "exact"),
        rep(c(NA, 1:9), abs(NAtab(x, 9L) - NAtab(y, 9L))),
        info = info
      )
      expect_identical(
        merge_union(rx, ry, revx = revx, revy = revy),
        sort.int(union(x, y), na.last = FALSE, method = "quick"),
        info = info
      )
      expect_identical(
        merge_intersect(rx, ry, revx = revx, revy = revy),
        sort.int(intersect(x, y), na.last = FALSE, method = "quick"),
        info = info
      )
      expect_identical(
        merge_setdiff(rx, ry, revx = revx, revy = revy),
        sort.int(setdiff(x, y), na.last = FALSE, method = "quick"),
        info = info
      )
      expect_identical(
        merge_symdiff(rx, ry, revx = revx, revy = revy),
        sort.int(union(setdiff(x, y), setdiff(y, x)), na.last = FALSE, method = "quick"),
        info = info
      )
    }
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)

patrick::with_parameters_test_that(
  "for-looped merging is OK (without NAs):",
  {
    nx <- 9L
    x <- seq_len(nx)
    rx <- if (revx) rev(-x) else x
    rnx <- if (revx) c(-nx, -1L) else c(1L, nx)
    set.seed(1)
    for (i in 1:12) {
      y <- sort.int(sample(nx, replace = TRUE), na.last = FALSE, method = "quick")
      ry <- if (revy) rev(-y) else y
      info <- sprintf("i=%d, y=c(%s)", i, toString(y))
      expect_identical(
        merge_rangesect(rnx, ry, revx = revx, revy = revy),
        merge_intersect(rx, ry, revx = revx, revy = revy),
        info = info
      )
      expect_identical(
        merge_rangediff(rnx, ry, revx = revx, revy = revy),
        merge_setdiff(rx, ry, revx = revx, revy = revy),
        info = info
      )
      expect_identical(
        merge_rangein(rnx, ry, revx = revx, revy = revy),
        copy_vector(rx, revx = revx) %in% copy_vector(ry, revx = revy),
        info = info
      )
      expect_identical(
        merge_rangenotin(rnx, ry, revx = revx, revy = revy),
        !(copy_vector(rx, revx = revx) %in% copy_vector(ry, revx = revy)),
        info = info
      )
    }
  },
  .cases = expand.grid(revx = c(FALSE, TRUE), revy = c(FALSE, TRUE))
)
