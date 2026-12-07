# Minimal testthat / patrick / withr masks for R before testthat 3 / patrick support
# so that sourcing tests/testthat/test-*.R works (cf. bit64/.devcontainer/r-360/.Rprofile).

testthat_shim_env <- new.env()
patrick_shim_env <- new.env()
withr_shim_env <- new.env()

with(testthat_shim_env, {

test_that <- function(desc, code) {
  cat(sprintf("\nTEST: %s\n  ", desc))
  tryCatch(
    eval(substitute(code), envir = new.env(parent = parent.frame())),
    skip = identity
  )
  cat("\n")
}

skip_if <- function(cond, info) {
  if (!cond) return(invisible())
  e <- simpleError(paste("Skipping:", info))
  class(e) <- c("skip", class(e))
  stop(e)
}

skip_if_not_installed <- function(pkg, minimum_version = NULL) {
  skip_if(!requireNamespace(pkg, quietly = TRUE), paste(pkg, "is not installed"))
  if (!is.null(minimum_version)) {
    skip_if(
      utils::packageVersion(pkg) < minimum_version,
      sprintf("%s >= %s required", pkg, minimum_version)
    )
  }
}

skip_if_not <- function(cond, info) skip_if(!cond, info)

skip_unless_r <- function(spec) {
  msg <- paste("R version requirement not satisfied:", spec)
  spec <- unlist(strsplit(trimws(spec), "\\s+"))
  skip_if_not(eval(parse(text = sprintf("getRversion() %s '%s'", spec[1L], spec[2L]))), msg)
}

expect_identical <- function(x, y, tolerance = NULL, ignore_attr = NULL, info = character(), ...) {
  if (!is.null(ignore_attr)) {
    attributes(x) <- attributes(x)[!names(attributes(x)) %in% ignore_attr]
    attributes(y) <- attributes(y)[!names(attributes(y)) %in% ignore_attr]
  }
  if (is.null(tolerance)) {
    if (!identical(x, y)) {
      cat("all.equal(x, y, tolerance=0) result:\n")
      writeLines(paste0("  ", all.equal(x, y, tolerance = 0)))
      cat("----\nx:\n")
      print(x)
      cat("----\ny:\n")
      print(y)
      stop("x and y are not identical.", if (length(info)) "\n", info)
    }
  } else if (!isTRUE(all.equal(x, y, tolerance = tolerance))) {
    stop("x and y are not identical (within tolerance)", if (length(info)) "\n", info)
  }
  cat(".")
  invisible(x)
}

expect_true <- function(x, ...) expect_identical(x, TRUE, ...)
expect_false <- function(x, ...) expect_identical(x, FALSE, ...)
expect_null <- function(x, ...) expect_identical(x, NULL, ...)
expect_setequal <- function(x, y) expect_true(setequal(x, y))
expect_named <- function(x, y) expect_identical(names(x), y)
expect_type <- function(x, tp) expect_identical(typeof(x), tp)
expect_s3_class <- function(x, kls, ...) { stopifnot(inherits(x, kls)); cat(".") }
expect_length <- function(x, l) expect_identical(length(x), l)

expect_shape <- function(x, ..., nrow = NULL, ncol = NULL, dim = NULL) {
  true_dim <- dim(x)
  if (!is.null(dim)) return(expect_identical(true_dim, dim))
  if (!is.null(ncol)) return(expect_identical(true_dim[2L], ncol))
  if (!is.null(nrow)) return(expect_identical(true_dim[1L], nrow))
}

expect_warning <- function(object, regexp = NULL, ...) {
  warnings <- character()
  e <- environment()
  val <- withCallingHandlers(
    object,
    warning = function(w) {
      e$warnings <- c(e$warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (!length(warnings)) {
    stop("FAILURE: expect_warning() failed (no warning caught).")
  }
  if (!is.null(regexp) && !any(grepl(regexp, warnings, ...))) {
    stop(sprintf(
      "FAILURE: expect_warning() regex mismatch.\n  Expected: %s\n  Actual: %s",
      regexp, toString(warnings)
    ))
  }
  cat(".")
  invisible(val)
}

expect_no_warning <- function(object, ...) {
  val <- tryCatch(
    object,
    warning = function(w) {
      stop(sprintf("FAILURE: expect_no_warning() failed. Caught warning: %s", conditionMessage(w)))
    }
  )
  cat(".")
  invisible(val)
}

expect_error <- function(expr, msg = NULL, ...) {
  val <- tryCatch(expr, error = identity)
  if (!inherits(val, "error")) {
    stop("FAILURE: expect_error() failed (no error caught).")
  }
  if (!is.null(msg) && !grepl(msg, conditionMessage(val), ...)) {
    stop(sprintf(
      "FAILURE: expect_error() regex mismatch.\n  Expected: %s\n  Actual: %s",
      msg, conditionMessage(val)
    ))
  }
  cat(".")
  invisible(val)
}

expect_no_error <- function(expr) {
  val <- tryCatch(expr, error = identity)
  stopifnot(!inherits(val, "error"))
  cat(".")
  invisible(val)
}

expect_silent <- function(object) {
  val <- NULL
  out <- capture.output(
    withCallingHandlers(
      val <- object,
      warning = function(w) {
        stop(sprintf("FAILURE: expect_silent() caught warning: %s", conditionMessage(w)))
      },
      message = function(m) {
        stop(sprintf("FAILURE: expect_silent() caught message: %s", conditionMessage(m)))
      }
    )
  )
  if (length(out)) {
    stop(sprintf("FAILURE: expect_silent() produced output:\n%s", paste(out, collapse = "\n")))
  }
  cat(".")
  invisible(val)
}

expect_output <- function(expr, str = NULL, ...) {
  val <- NULL
  act <- paste(capture.output(val <- expr), collapse = "\n")
  if (!is.null(str) && !grepl(str, act, ...)) {
    stop(sprintf(
      "FAILURE: expect_output() mismatch.\n  Expected: %s\n  Actual: %s",
      str, act
    ))
  }
  cat(".")
  invisible(val)
}

expect_match <- function(x, pattern, ..., all = TRUE) {
  agg <- if (all) base::all else any
  stopifnot(agg(grepl(pattern, x, ...)))
  cat(".")
  invisible(x)
}

expect_no_match <- function(x, pattern, ...) {
  stopifnot(!any(grepl(pattern, x, ...)))
  cat(".")
  invisible(x)
}

pass <- function() invisible()
fail <- function(message) stop(message)

})

with(patrick_shim_env, {

cases <- function(...) {
  all_cases <- list(...)
  cols <- unique(unlist(lapply(all_cases, names), use.names = FALSE))
  df_cols <- lapply(cols, function(col) {
    I(lapply(all_cases, function(cs) cs[[col]]))
  })
  names(df_cols) <- cols
  if (!is.null(names(all_cases))) {
    df_cols <- c(list(.test_name = names(all_cases)), df_cols)
  }
  structure(df_cols, class = "data.frame", row.names = seq_along(all_cases))
}

# Handles both .cases data.frame and ... vector arguments
with_parameters_test_that <- function(desc, code, .cases = NULL, .interpret_glue = TRUE, ...) {
  cat(sprintf("\nPARAM TEST: %s\n", desc))
  code_expr <- substitute(code)
  if (is.null(.cases)) {
    .cases <- list(...)
    for (ii in seq_along(.cases)) {
      if (is.list(.cases[[ii]])) .cases[[ii]] <- I(.cases[[ii]])
    }
    .cases <- data.frame(.cases, stringsAsFactors = FALSE)
  }
  for (i in seq_len(nrow(.cases))) {
    case_env <- new.env(parent = parent.frame())
    for (var_name in names(.cases)) {
      assign(var_name, .cases[[var_name]][[i]], envir = case_env)
    }
    tryCatch(
      {
        eval(code_expr, envir = case_env)
        cat(".")
      },
      skip = function(s) {
        cat(sprintf("\nSKIPPED at case %d: %s\n", i, conditionMessage(s)))
      },
      error = function(e) {
        cat(sprintf("\nFAILED at case %d: %s\n", i, conditionMessage(e)))
        stop(e)
      }
    )
  }
  cat("\n")
}

})

with(withr_shim_env, {

with_options <- function(new_opts, code) {
  old_opts <- options(new_opts)
  on.exit(options(old_opts))
  force(code)
}

local_options <- function(new_opts) {
  old_opts <- options(new_opts)
  do.call(on.exit, list(substitute(options(x), list(x = old_opts)), add = TRUE), envir = parent.frame())
  invisible()
}

with_seed <- function(seed, expr) {
  if (exists(".Random.seed", envir = .GlobalEnv)) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
    cleanup <- substitute(assign(".Random.seed", val, envir = .GlobalEnv), list(val = old_seed))
  } else {
    cleanup <- quote(rm(".Random.seed", envir = .GlobalEnv))
  }
  set.seed(seed)
  do.call(on.exit, list(cleanup, add = TRUE))
  expr
}

local_seed <- function(seed) {
  if (exists(".Random.seed", envir = .GlobalEnv)) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv)
    cleanup <- substitute(assign(".Random.seed", val, envir = .GlobalEnv), list(val = old_seed))
  } else {
    cleanup <- quote(rm(".Random.seed", envir = .GlobalEnv))
  }
  set.seed(seed)
  do.call(on.exit, list(cleanup, add = TRUE), envir = parent.frame())
  invisible()
}

defer <- on.exit

})

attach(withr_shim_env)
attach(testthat_shim_env)
attach(patrick_shim_env)
rm(withr_shim_env, testthat_shim_env, patrick_shim_env)
