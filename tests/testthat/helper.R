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

expect_bit_summaries <- function(object, expected) {
  act_lab <- deparse1(substitute(object))
  act_lgl <- c(all = all(object), any = any(object))
  exp_lgl <- c(all = all(expected), any = any(expected))
  if (any(expected)) {
    w <- as.which(expected)
    exp_num <- c(
      min = min(w),
      max = max(w),
      range = range(w),
      sum = sum(expected),
      summary = c(
        `FALSE` = length(expected) - sum(expected),
        `TRUE` = sum(expected),
        Min. = min(w),
        Max. = max(w)
      )
    )
  } else {
    exp_num <- c(
      min = NA_integer_,
      max = NA_integer_,
      range = c(NA_integer_, NA_integer_),
      sum = sum(expected),
      summary = c(
        `FALSE` = length(expected) - sum(expected),
        `TRUE` = sum(expected),
        Min. = NA_integer_,
        Max. = NA_integer_
      )
    )
  }
  act_num <- c(
    min = min(object),
    max = max(object),
    range = range(object),
    sum = sum(object),
    summary = summary(object)
  )

  failures <- character()
  if (!identical(act_lgl, exp_lgl)) {
    failures <- c(
      failures,
      sprintf(
        "all/any mismatch:\n  Actual:   %s\n  Expected: %s",
        deparse1(act_lgl, width.cutoff = 80L),
        deparse1(exp_lgl, width.cutoff = 80L)
      )
    )
  }
  if (!identical(act_num, exp_num)) {
    failures <- c(
      failures,
      sprintf(
        "min/max/range/sum/summary mismatch:\n  Actual:   %s\n  Expected: %s",
        deparse1(act_num, width.cutoff = 80L),
        deparse1(exp_num, width.cutoff = 80L)
      )
    )
  }
  if (length(failures)) {
    testthat::fail(paste(
      c(sprintf("Expected %s summaries to match logical reference:", act_lab), failures),
      collapse = "\n"
    ))
  } else {
    pass()
  }
  invisible(object)
}

expect_bitwhich_vector <- function(object, expected) {
  act_lab <- deparse1(substitute(object))
  n <- length(expected)
  s <- sum(expected)
  if (s == 0L) {
    exp_vec <- FALSE
  } else if (s == n) {
    exp_vec <- TRUE
  } else if (s > n %/% 2L) {
    exp_vec <- -rev(which(!expected))
  } else {
    exp_vec <- which(expected)
  }
  act_vec <- as.vector(object)
  if (identical(act_vec, exp_vec)) {
    pass()
  } else {
    testthat::fail(sprintf(
      "Expected as.vector(%s) to match compact bitwhich storage.\n  Actual:   %s\n  Expected: %s",
      act_lab,
      deparse1(act_vec, width.cutoff = 80L),
      deparse1(exp_vec, width.cutoff = 80L)
    ))
  }
  invisible(object)
}

expect_bool_ops <- function(x, x2, l, l2) {
  act_lab <- deparse1(substitute(x))
  act_lab2 <- deparse1(substitute(x2))
  checks <- list(
    "!" = list(act = as.logical(!x), exp = !l),
    "&" = list(act = as.logical(x & x2), exp = l & l2),
    "|" = list(act = as.logical(x | x2), exp = l | l2),
    xor = list(act = as.logical(xor(x, x2)), exp = xor(l, l2)),
    "!=" = list(act = as.logical(x != x2), exp = l != l2),
    "==" = list(act = as.logical(x == x2), exp = l == l2)
  )
  failures <- character()
  for (op in names(checks)) {
    if (!identical(checks[[op]]$act, checks[[op]]$exp)) {
      failures <- c(
        failures,
        sprintf(
          "op '%s' mismatch:\n  Actual:   %s\n  Expected: %s",
          op,
          deparse1(checks[[op]]$act, width.cutoff = 80L),
          deparse1(checks[[op]]$exp, width.cutoff = 80L)
        )
      )
    }
  }
  if (length(failures)) {
    testthat::fail(paste(
      c(
        sprintf(
          "Expected boolean ops on (%s, %s) to match logical reference:",
          act_lab, act_lab2
        ),
        failures
      ),
      collapse = "\n"
    ))
  } else {
    pass()
  }
  invisible(x)
}

expect_binary_bool_ops <- function(x, x2, coerce) {
  act_lab <- deparse1(substitute(x))
  act_lab2 <- deparse1(substitute(x2))
  coerce_lab <- deparse1(substitute(coerce))
  cx <- coerce(x)
  cx2 <- coerce(x2)
  checks <- list(
    "&" = list(act = x & x2, exp = cx & cx2),
    "|" = list(act = x | x2, exp = cx | cx2),
    "==" = list(act = x == x2, exp = cx == cx2),
    "!=" = list(act = x != x2, exp = cx != cx2),
    xor = list(act = xor(x, x2), exp = xor(cx, cx2))
  )
  failures <- character()
  for (op in names(checks)) {
    if (!identical(checks[[op]]$act, checks[[op]]$exp)) {
      failures <- c(
        failures,
        sprintf(
          "op '%s' mismatch:\n  Actual:   %s\n  Expected: %s",
          op,
          deparse1(checks[[op]]$act, width.cutoff = 80L),
          deparse1(checks[[op]]$exp, width.cutoff = 80L)
        )
      )
    }
  }
  if (length(failures)) {
    testthat::fail(paste(
      c(
        sprintf(
          "Expected binary boolean ops on (%s, %s) to match %s-coerced operands:",
          act_lab, act_lab2, coerce_lab
        ),
        failures
      ),
      collapse = "\n"
    ))
  } else {
    pass()
  }
  invisible(x)
}
