# testthat::pass() was introduced in testthat 3.3.0 (which requires R >= 4.1.0).
pass <- if (exists("pass", asNamespace("testthat"), inherits = FALSE)) {
  getExportedValue("testthat", "pass")
} else {
  function() {
    testthat::succeed()
    invisible()
  }
}

# deparse1() was introduced in R 4.0.0.
if (!exists("deparse1", "package:base")) {
  deparse1 <- function(expr, collapse = " ", width.cutoff = 500L, ...) {
    # nolint next: paste_linter. Backport of deparse1() for R < 4.0.0.
    paste(deparse(expr, width.cutoff = width.cutoff, ...), collapse = collapse)
  }
}

expect_same_aggregations <- function(object, expected, funs) {
  act_lab <- deparse1(substitute(object))
  exp_lab <- deparse1(substitute(expected))
  failures <- character()
  for (nm in names(funs)) {
    act_val <- funs[[nm]](object)
    exp_val <- funs[[nm]](expected)
    if (!identical(act_val, exp_val)) {
      failures <- c(
        failures,
        sprintf(
          "%s(%s) != %s(%s):\n  Actual:   %s\n  Expected: %s",
          nm, act_lab, nm, exp_lab,
          deparse1(act_val, width.cutoff = 80L),
          deparse1(exp_val, width.cutoff = 80L)
        )
      )
    }
  }
  if (length(failures)) {
    testthat::fail(paste(
      c(
        sprintf(
          "Expected %s (%s) to match %s aggregations:",
          act_lab, booltype(object), exp_lab
        ),
        failures
      ),
      collapse = "\n"
    ))
  } else {
    pass()
  }
  invisible(object)
}
