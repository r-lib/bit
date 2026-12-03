# ff tests that require being highly intentional about load/attach order, e.g. #3

library(bit)

if (isNamespaceLoaded("ff")) {
  cat("ff must be unloaded initially for this test to WAI\n")
  q("n")
}
chunk(1)

if (!requireNamespace("ff")) {
  cat("ff failed to load\n")
  q("n")
}
chunk(1)

# nolint next: undesirable_function_linter, unused_import_linter. It is used, by chunk().
if (!require("ff")) {
  cat("ff failed to attach\n")
  q("n")
}
chunk(1)

if (utils::packageVersion("ff") < "4.0.0") {
  cat("ff >= 4.0.0 required for ff-provided generic tests\n")
  q("n")
}

h <- ff::hi(1L, 5L, maxindex = 10L)
stopifnot(exprs = {
  is.hi(h)
  !is.hi(1:5)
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
  is.sorted(x_na),
  identical(na.count(x_na), 1L)
})
