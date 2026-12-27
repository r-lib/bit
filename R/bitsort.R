# Fast methods for integers leveraging bit vectors
# (c) 2016-2017 Jens Oehlschlägel
# License: GPL-2 | GPL-3
# Provided 'as is', use at your own risk

#' Get range and number of NAs
#'
#' @param x an integer vector
#'
#' @return an integer vector with three elements:
#'   1. min integer
#'   2. max integer
#'   3. number of NAs
#'
#' @seealso [range_nanozero()] and [range_sortna()]
#'
#' @examples
#' range_na(c(0L, 1L, 2L, NA))
#' @export
range_na <- function(x) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  .Call(C_R_range_na, x)
}

#' Remove zeros and get range and number of NAs
#'
#' @param x an integer vector
#'
#' @return an integer vector without zeros and with an attribute [range_na()]  with three
#'   elements:
#'   1. min integer
#'   2. max integer
#'   3. number of NAs
#' @seealso [range_na()] and [range_sortna()]
#'
#' @examples
#' range_nanozero(c(0L, 1L, 2L, NA))
#' @export
range_nanozero <- function(x) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  .Call(C_R_range_nanozero, x)
}

#' Prepare for sorting and get range, number of NAs and unsortedness
#'
#' In one pass over the vector `NA`s are treated according to parameter
#' `na.last` exactly like [sort()] does, the [range()],
#' number of `NA`s and unsortedness is determined.
#'
#' @param x an integer vector
#' @inheritParams bit_sort_unique
#'
#' @return an integer vector with `NA`s treated and a `range_sortna` attribute with
#'   four elements:
#'
#'   1. min integer
#'   2. max integer
#'   3. number of NAs in the returned vector (`0L` when `na.last = NA`)
#'   4. 0 for sorted vector and 1 for [is.unsorted()]
#'
#' @seealso [range_na()] and [range_nanozero()]
#'
#' @examples
#' range_sortna(c(0L, 1L, NA, 2L))
#' range_sortna(c(2L, NA, 1L, 0L))
#' range_sortna(c(0L, 1L, NA, 2L), na.last=TRUE)
#' range_sortna(c(2L, NA, 1L, 0L), na.last=TRUE)
#' range_sortna(c(0L, 1L, NA, 2L), na.last=FALSE)
#' range_sortna(c(2L, NA, 1L, 0L), na.last=FALSE)
#' range_sortna(c(0L, 1L, NA, 2L), decreasing = TRUE)
#' range_sortna(c(2L, NA, 1L, 0L), decreasing = TRUE)
#' @export
range_sortna <- function(x, decreasing = FALSE, na.last=NA) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  decreasing <- check_scalar_bool(decreasing, "decreasing")
  .Call(C_R_range_sortna, x, decreasing, as.logical(na.last))
}


with_preserved_seed <- function(expr) {
  old_seed <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (is.null(old_seed)) {
    on.exit(
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
        rm(".Random.seed", envir = globalenv())
      },
      add = TRUE
    )
  } else {
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  }
  expr
}


#' Low-level sorting: binary quicksort
#'
#' In one pass over the vector `NA`s are handled according to parameter
#' `na.last` by [range_sortna()], then, if the vector is unsorted,
#' binary quicksort is invoked.
#'
#' @param x an integer vector
#' @inheritParams bit_sort
#'
#' @return a sorted vector
#'
#' @examples
#' quicksort2(c(2L, 0L, 1L, NA, 2L))
#' quicksort2(c(2L, 0L, 1L, NA, 2L), na.last=TRUE)
#' quicksort2(c(2L, 0L, 1L, NA, 2L), na.last=FALSE)
#' @export
quicksort2 <- function(x, na.last=NA) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(x)
  x <- range_sortna(x, na.last=na.last)
  range_sortna <- getsetattr(x, "range_sortna", NULL)
  if (is.na(range_sortna[1]))  # no numbers to sort
    return(rep(NA_integer_, range_sortna[3]))
  if (range_sortna[4])  # is.unsorted
    with_preserved_seed(.Call(C_R_int_quicksort2, x, range_sortna, as.logical(na.last)))
  else
    x
}

#' Low-level sorting: threeway quicksort
#'
#' In one pass over the vector `NA`s are handled according to parameter
#' `na.last` by [range_sortna()], then, if the vector is unsorted,
#' threeway quicksort is invoked.
#'
#' @param x an integer vector
#' @inheritParams bit_sort
#'
#' @return a sorted vector
#'
#' @examples
#' quicksort3(c(2L, 0L, 1L, NA, 2L))
#' quicksort3(c(2L, 0L, 1L, NA, 2L), na.last=TRUE)
#' quicksort3(c(2L, 0L, 1L, NA, 2L), na.last=FALSE)
#' @export
quicksort3 <- function(x, na.last=NA) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(x)
  x <- range_sortna(x, na.last=na.last)
  range_sortna <- getsetattr(x, "range_sortna", NULL)
  if (is.na(range_sortna[1]))  # no numbers to sort
    return(rep(NA_integer_, range_sortna[3]))
  if (range_sortna[4])  # is.unsorted
    with_preserved_seed(.Call(C_R_int_quicksort3, x, range_sortna, as.logical(na.last)))
  else
    x
}


#' Low-level sorting: counting sort
#'
#' In one pass over the vector `NA`s are handled according to parameter
#' `na.last` by [range_sortna()], then, if the vector is unsorted,
#' counting sort is invoked.
#'
#' @param x an integer vector
#' @inheritParams bit_sort
#'
#' @return a sorted vector
#'
#' @examples
#' countsort(c(2L, 0L, 1L, NA, 2L))
#' countsort(c(2L, 0L, 1L, NA, 2L), na.last=TRUE)
#' countsort(c(2L, 0L, 1L, NA, 2L), na.last=FALSE)
#' @export
countsort <- function(x, na.last=NA) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(x)
  x <- range_sortna(x, na.last=na.last)
  range_sortna <- getsetattr(x, "range_sortna", NULL)
  if (is.na(range_sortna[1]))  # no numbers to sort
    return(rep(NA_integer_, range_sortna[3]))
  if (range_sortna[4])  # is.unsorted
    .Call(C_R_int_countsort, x, range_sortna, as.logical(na.last))
  else
    x
}

#' Low-level sorting: bit sort
#'
#' In one pass over the vector `NA`s are handled according to parameter
#' `na.last` by [range_sortna()], then, if the vector is unsorted,
#' bit sort is invoked.
#'
#' @param x an integer vector
#' @param depth an integer scalar giving the number of bit-passes before switching to
#'   quicksort
#' @inheritParams bit_sort
#'
#' @return a sorted vector
#'
#' @examples
#' bitsort(c(2L, 0L, 1L, NA, 2L))
#' bitsort(c(2L, 0L, 1L, NA, 2L), na.last=TRUE)
#' bitsort(c(2L, 0L, 1L, NA, 2L), na.last=FALSE)
#' @export
bitsort <- function(x, na.last=NA, depth=1) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(x)
  x <- range_sortna(x, na.last=na.last)
  range_sortna <- getsetattr(x, "range_sortna", NULL)
  if (is.na(range_sortna[1]))  # no numbers to sort
    return(rep(NA_integer_, range_sortna[3]))
  if (!range_sortna[4])  # already sorted
    return(x)
  n <- as.double(range_sortna[2]) - as.double(range_sortna[1]) + 1
  tmp <- bit(n)
  with_preserved_seed(
    .Call(C_R_bit_sort, tmp=tmp, x, range_sortna, as.logical(na.last), depth=as.integer(depth))
  )
}


#' bit sort
#'
#' fast sorting of integers
#'
#' determines the range of the integers and checks the density: depending on range
#' size and density, dispatches to counting sort ([countsort()]), bit sort
#' ([bitsort()], sorting first occurrences of each integer in a bit vector and
#' merging duplicates), or three-way quicksort ([quicksort3()]).
#'
#' @param x an integer vector
#' @param decreasing  (currently only `FALSE` is supported)
#' @param na.last `NA` removes NAs, `FALSE` puts NAs at the beginning,
#'   `TRUE` puts NAs at the end
#' @param has.dup TRUE (the default) assumes that `x` might have
#'   duplicates, set to `FALSE` if duplicates are impossible
#'
#' @return a sorted vector
#' @seealso [sort()], [ramsort()],
#'   [bit_sort_unique()]
#'
#' @examples
#' bit_sort(c(2L, 1L, NA, NA, 1L, 2L))
#' bit_sort(c(2L, 1L, NA, NA, 1L, 2L), na.last=FALSE)
#' bit_sort(c(2L, 1L, NA, NA, 1L, 2L), na.last=TRUE)
#'
#' \dontrun{
#' x <- sample(1e7, replace=TRUE)
#' system.time(bit_sort(x))
#' system.time(sort(x))
#' }
#' @export
bit_sort <- function(x, decreasing = FALSE, na.last=NA, has.dup = TRUE) {
  decreasing <- check_scalar_bool(decreasing, "decreasing")
  has.dup <- check_scalar_bool(has.dup, "has.dup")
  if (decreasing)
    stop("decreasing=TRUE not implemented")
  if (!has.dup)
    return(bit_sort_unique(x, decreasing = decreasing, na.last=na.last, has.dup=FALSE))
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(x)
  x <- range_sortna(x, decreasing = decreasing, na.last=na.last)
  range_sortna <- getsetattr(x, "range_sortna", NULL)
  if (is.na(range_sortna[1]))  # no numbers to sort
    return(rep(NA_integer_, range_sortna[3]))
  if (!range_sortna[4])  # already sorted
    return(x)
  nr <- as.double(range_sortna[2]) - as.double(range_sortna[1]) + 1
  d <- length(x) / nr
  if (nr <= 65536) {
    if (d < 0.5)
      ret <- sort.int(x, decreasing = decreasing, na.last = as.logical(na.last), method = "radix")
    else
      ret <- .Call(C_R_int_countsort, x, range_sortna, as.logical(na.last))
  } else {
    # nolint next: unnecessary_nesting_linter. Good parallelism.
    if (d < 0.03125 || nr > .Machine$integer.max) {
      ret <- sort.int(x, decreasing = decreasing, na.last = as.logical(na.last), method = "radix")
    } else if (d <= 0.25) {
      tmp <- bit(nr)
      ret <- with_preserved_seed(
        .Call(C_R_bit_sort, tmp=tmp, x, range_sortna, as.logical(na.last), depth=1L)
      )
    } else {
      ret <- .Call(C_R_int_countsort, x, range_sortna, as.logical(na.last))
    }
  }
  ret
}

validate_range_na <- function(range_na) {
  range_na <- as.integer(range_na)
  if (length(range_na) != 3L)
    stop("range_na must be an integer vector of length 3")
  na <- is.na(range_na)
  if (na[3L] || range_na[3L] < 0L)
    stop("range_na[3] must be a non-negative integer")
  if (na[1L] && !na[2L])
    stop("range_na[2] must be NA when range_na[1] is NA")
  if (!na[1L] && na[2L])
    stop("range_na[1] must be NA when range_na[2] is NA")
  if (!na[1L] && range_na[1L] > range_na[2L])
    stop("range_na[1] must be <= range_na[2]")
  range_na
}


#' bit sort unique
#'
#' fast combination of [sort()] and [unique()] for integers
#'
#' determines the range of the integers and, if the range fits in `.Machine$integer.max`,
#' creates the result using a bit vector; otherwise falls back to [quicksort3()] and
#' [merge_unique()] (or [quicksort2()] when `has.dup = FALSE`).
#'
#' @param x an integer vector
#' @param decreasing `FALSE` (ascending) or `TRUE` (descending)
#' @param na.last `NA` removes NAs, `FALSE` puts NAs at the beginning, `TRUE` puts NAs at
#'   the end
#' @param has.dup TRUE (the default) assumes that `x` might have duplicates, set to
#'   `FALSE` if duplicates are impossible
#' @param range_na `NULL` calls [range_na()], optionally the result of [range_na()] can be
#'   given here to avoid calling it again
#'
#' @return a sorted unique integer vector
#' @seealso [sort()], [unique()],
#'   [bit_sort()], [bit_unique()]
#'
#' @examples
#' bit_sort_unique(c(2L, 1L, NA, NA, 1L, 2L))
#' bit_sort_unique(c(2L, 1L, NA, NA, 1L, 2L), na.last=FALSE)
#' bit_sort_unique(c(2L, 1L, NA, NA, 1L, 2L), na.last=TRUE)
#' bit_sort_unique(c(2L, 1L, NA, NA, 1L, 2L), decreasing = TRUE)
#' bit_sort_unique(c(2L, 1L, NA, NA, 1L, 2L), decreasing = TRUE, na.last=FALSE)
#' bit_sort_unique(c(2L, 1L, NA, NA, 1L, 2L), decreasing = TRUE, na.last=TRUE)
#'
#' \dontrun{
#' x <- sample(1e7, replace=TRUE)
#' system.time(bit_sort_unique(x))
#' system.time(sort(unique(x)))
#' x <- sample(1e7)
#' system.time(bit_sort_unique(x))
#' system.time(sort(x))
#' }
#' @export
bit_sort_unique <- function(x, decreasing = FALSE, na.last=NA, has.dup=TRUE, range_na=NULL) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  decreasing <- check_scalar_bool(decreasing, "decreasing")
  has.dup <- check_scalar_bool(has.dup, "has.dup")
  if (is.null(range_na))
    range_na <- range_na(x)
  else
    range_na <- validate_range_na(range_na)
  if (is.na(range_na[1])) {
    if (is.na(na.last) || range_na[3] == 0L)
      return(integer())
    else
      return(NA_integer_)
  }
  nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- length(x) / nr
  if (nr > .Machine$integer.max || d < 1 / 64) {
    if (has.dup) {
      ret <- quicksort3(x, na.last = xor(na.last, decreasing))
      ret <- merge_unique(ret)
    } else {
      ret <- quicksort2(x, na.last = xor(na.last, decreasing))
    }
    if (decreasing)
      reverse_vector(ret)
    else
      ret
  } else {
    .Call(C_R_bit_sort_unique,
      tmp=bit(nr), x, range_na,
      as.logical(na.last),
      decreasing
    )
  }
}


#' bit %in%
#'
#' fast [`%in%`][base::match] for integers
#'
#' determines the range of the integers and checks if the density justifies use
#' of a bit vector; if yes, maps `x` or `table` -- whatever is smaller
#' -- into a bit vector and searches the other of `table` or `x` in
#' the bit vector; if no, falls back to [`%in%`][base::match]
#'
#' @param x an integer vector of values to be looked-up
#' @param table an integer vector used as lookup-table
#' @param retFUN a function that coerces [bit()] and [logical()] vectors
#'
#' @return a boolean vector coerced to `retFUN`
#' @seealso [`%in%`][base::match]
#' @examples
#' bit_in(1:2, 2:3)
#' bit_in(1:2, 2:3, retFUN=as.logical)
#' @export
bit_in <- function(x, table, retFUN=as.bit) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!(is.integer(table) || is.factor(table)))
    stop("table must be integer (or factor)")
  nx <- length(x)
  nt <- length(table)
  reverse <- nx < nt
  if (reverse) {
    range_na <- range_na(x)
  } else {
    range_na <- range_na(table)
  }
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- (nx + nt) / nr
  if (nr == 0L || nr > .Machine$integer.max || d < 1 / 64) {
    ret <- !is.na(match(x, table))
  } else if (reverse) {
    ret <- .Call(C_R_bit_table_in, tmp=bit(nr), x, table, range_na, ret=bit(length(x)))
  } else {
    ret <- .Call(C_R_bit_in_table, tmp=bit(nr), x, table, range_na, ret=bit(length(x)))
  }
  retFUN(ret)
}

#' bit unique and duplicated
#'
#' Fast versions of [unique()], [duplicated()] ,
#' [anyDuplicated()] and `sum(duplicated(x))` for integers.
#'
#' determines the range of the integers and checks if the density justifies use
#' of a bit vector; if yes, uses a bit vector for finding duplicates; if no,
#' falls back to [unique()], [duplicated()], [anyDuplicated()] and `sum(duplicated(x))`
#'
#' @name bit_unidup
#' @param x an integer vector
#' @param na.rm `NA` treats NAs like other integers, `TRUE` treats
#'   _all_ NAs as duplicates, `FALSE` treats _no_ NAs as
#'   duplicates
#' @inheritParams bit_in
#' @inheritParams bit_sort_unique
#'
#' @return
#'   - `bit_unique` returns a vector of unique integers,
#'   - `bit_duplicated` returns a boolean vector coerced to `retFUN`,
#'   - `bit_anyDuplicated` returns the position of the first duplicate (or zero if no
#'      duplicates)
#'   - `bit_sumDuplicated` returns the number of duplicated values (as.integer)
#' @seealso [bit_sort_unique()]
#'
#' @examples
#' bit_unique(c(2L, 1L, NA, NA, 1L, 2L))
#' bit_unique(c(2L, 1L, NA, NA, 1L, 2L), na.rm=FALSE)
#' bit_unique(c(2L, 1L, NA, NA, 1L, 2L), na.rm=TRUE)
#'
#' bit_duplicated(c(2L, 1L, NA, NA, 1L, 2L))
#' bit_duplicated(c(2L, 1L, NA, NA, 1L, 2L), na.rm=FALSE)
#' bit_duplicated(c(2L, 1L, NA, NA, 1L, 2L), na.rm=TRUE)
#'
#' bit_anyDuplicated(c(2L, 1L, NA, NA, 1L, 2L))
#' bit_anyDuplicated(c(2L, 1L, NA, NA, 1L, 2L), na.rm=FALSE)
#' bit_anyDuplicated(c(2L, 1L, NA, NA, 1L, 2L), na.rm=TRUE)
#'
#' bit_sumDuplicated(c(2L, 1L, NA, NA, 1L, 2L))
#' bit_sumDuplicated(c(2L, 1L, NA, NA, 1L, 2L), na.rm=FALSE)
#' bit_sumDuplicated(c(2L, 1L, NA, NA, 1L, 2L), na.rm=TRUE)
NULL

#' @describeIn bit_unidup extracts unique elements
#' @export
bit_unique <- function(x, na.rm = NA, range_na=NULL) {
  na.rm <- as.logical(na.rm)
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(x)
  if (is.null(range_na))
    range_na <- range_na(x)
  else
    range_na <- validate_range_na(range_na)
  if (is.na(range_na[1])) {
    if (is.na(na.rm)) {
      return(NA_integer_)
    } else if (na.rm) {
      return(integer())
    } else {
      return(rep(NA_integer_, range_na[3]))
    }
  }
  nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- length(x) / nr
  if (nr > .Machine$integer.max || d < 1 / 64) {
    if (is.na(na.rm)) {
      unique(x, incomparables = FALSE)
    } else if (na.rm) {
      x <- unique(x, incomparables = FALSE)
      x <- x[!is.na(x)]
      x
    } else {
      unique(x, incomparables = NA)
    }
  } else {
    .Call(C_R_bit_unique, tmp=bit(nr), x, range_na, na.rm)
  }
}

#' @describeIn bit_unidup determines duplicate elements
#' @export
bit_duplicated <- function(x, na.rm = NA, range_na=NULL, retFUN=as.bit) {
  na.rm <- as.logical(na.rm)
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(retFUN(NULL))
  if (is.null(range_na))
    range_na <- range_na(x)
  else
    range_na <- validate_range_na(range_na)
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- length(x) / nr
  if (nr > .Machine$integer.max || d < 1 / 64) {
    if (is.na(na.rm)) {
      ret <- duplicated(x, incomparables = FALSE)
    } else if (na.rm) {
      ret <- duplicated(x, incomparables = FALSE) | is.na(x)
    } else {
      ret <- duplicated(x, incomparables = NA)
    }
  } else {
    ret <-
      .Call(C_R_bit_duplicated, tmp=bit(nr), x, range_na, ret=bit(length(x)), as.logical(na.rm))
  }
  retFUN(ret)
}

#' @describeIn bit_unidup checks for existence of duplicate elements
#' @export
bit_anyDuplicated <- function(x, na.rm = NA, range_na=NULL) {
  na.rm <- as.logical(na.rm)
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(0L)
  if (is.null(range_na))
    range_na <- range_na(x)
  else
    range_na <- validate_range_na(range_na)
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- length(x) / nr
  if (nr > .Machine$integer.max || d < 1 / 64) {
    if (is.na(na.rm)) {
      anyDuplicated(x, incomparables = FALSE)
    } else if (na.rm) {
      a <- anyDuplicated(x, incomparables = NA)
      b <- firstNA(x)
      if (a > 0L && b > 0L) min(a, b) else max(a, b)
    } else {
      anyDuplicated(x, incomparables = NA)
    }
  } else {
    .Call(C_R_bit_anyDuplicated, bit(nr), x, range_na=range_na, as.logical(na.rm))
  }
}

#' @describeIn bit_unidup counts duplicate elements
#' @export
bit_sumDuplicated <- function(x, na.rm = NA, range_na=NULL) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!length(x))
    return(0L)
  if (is.null(range_na))
    range_na <- range_na(x)
  else
    range_na <- validate_range_na(range_na)
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- length(x) / nr
  if (nr > .Machine$integer.max || d < 1 / 64) {
    if (is.na(na.rm)) {
      sum(duplicated(x, incomparables = FALSE))
    } else if (na.rm) {
      sum(duplicated(x, incomparables = NA)) + sum(is.na(x))
    } else {
      sum(duplicated(x, incomparables = NA))
    }
  } else {
    .Call(C_R_bit_sumDuplicated, bit(nr), x, range_na=range_na, as.logical(na.rm))
  }
}




#' bit set operations
#'
#' Fast versions of [base::union()], [base::intersect()],
#' [base::setdiff()], symmetric difference and [base::setequal()]
#' for integers.
#'
#' determines the range of the integers and checks if the density justifies use
#' of a bit vector; if yes, uses a bit vector for the set operation; if no,
#' falls back to [base::union()], [base::intersect()],
#' [base::setdiff()], `union(setdiff(x, y), setdiff(y, x))` and [base::setequal()]
#'
#' @name bit_setops
#' @param x an integer vector
#' @param y an integer vector
#'
#' @return an integer vector for `bit_union`, `bit_intersect`, `bit_setdiff`, and
#'   `bit_symdiff`; a logical scalar for `bit_setequal`
#' @seealso [bit_in()], [bit_rangediff()]
#'
#' @examples
#' bit_union(1:2, 2:3)
#' bit_intersect(1:2, 2:3)
#' bit_setdiff(1:2, 2:3)
#' bit_symdiff(1:2, 2:3)
#' bit_setequal(1:2, 2:3)
#' bit_setequal(1:2, 2:1)
NULL

#' @describeIn bit_setops union
#' @export
bit_union <- function(x, y) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!(is.integer(y) || is.factor(y)))
    stop("y must be integer (or factor)")
  nx <- length(x)
  ny <- length(y)
  rx <- range_na(x)
  ry <- range_na(y)
  range_na <- c(min(rx[1], ry[1]), max(rx[2], ry[2]), rx[3] + ry[3])
  if (!is.na(range_na[1]) && max(rx[1], ry[1]) > min(rx[2], ry[2])) {
    if (rx[3] > 0L && ry[3] > 0L)
      return(c(bit_unique(x, range_na=rx), bit_unique(y, na.rm=TRUE, range_na=ry)))
    else
      return(c(bit_unique(x, range_na=rx), bit_unique(y, range_na=ry)))
  }
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- (nx + ny) / nr
  if (nr == 0L || nr > .Machine$integer.max || d < 1 / 64) {
    ret <- union(x, y)
  } else {
    ret <- .Call(C_R_bit_union, tmp=bit(nr), x, y, range_na)
  }
  ret
}

#' @describeIn bit_setops intersection
#' @export
bit_intersect <- function(x, y) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!(is.integer(y) || is.factor(y)))
    stop("y must be integer (or factor)")
  nx <- length(x)
  ny <- length(y)
  rx <- range_na(x)
  ry <- range_na(y)
  range_na <- c(max(rx[1], ry[1]), min(rx[2], ry[2]), rx[3] + ry[3])
  if (!is.na(range_na[1]) && range_na[1] > range_na[2])
    return(if (rx[3] > 0L && ry[3] > 0L) NA_integer_ else integer())
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- (nx + ny) / nr
  if (nr == 0L || nr > .Machine$integer.max || d < 1 / 64) {
    ret <- intersect(x, y)
  } else {
    ret <- .Call(C_R_bit_intersect, tmp=bit(nr), x, y, range_na)
  }
  ret
}

#' @describeIn bit_setops asymmetric difference
#' @export
bit_setdiff <- function(x, y) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!(is.integer(y) || is.factor(y)))
    stop("y must be integer (or factor)")
  nx <- length(x)
  ny <- length(y)
  range_na <- range_na(x)
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- (nx + ny) / nr
  if (nr == 0L || nr > .Machine$integer.max || d < 1 / 64) {
    ret <- setdiff(x, y)
  } else {
    ret <- .Call(C_R_bit_setdiff, tmp=bit(nr), x, y, range_na)
  }
  ret
}

#' @describeIn bit_setops symmetric difference
#' @export
bit_symdiff <- function(x, y) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!(is.integer(y) || is.factor(y)))
    stop("y must be integer (or factor)")
  nx <- length(x)
  ny <- length(y)
  rx <- range_na(x)
  ry <- range_na(y)
  range_na <- c(min(rx[1], ry[1]), max(rx[2], ry[2]), rx[3] + ry[3])
  if (!is.na(range_na[1]) && max(rx[1], ry[1]) > min(rx[2], ry[2])) {
    if (rx[3] > 0L && ry[3] > 0L)
      return(c(bit_unique(x, na.rm=TRUE, range_na=rx), bit_unique(y, na.rm=TRUE, range_na=ry)))
    else
      return(c(bit_unique(x, range_na=rx), bit_unique(y, range_na=ry)))
  }
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- (nx + ny) / nr
  if (nr == 0L || nr > .Machine$integer.max || d < 1 / 64) {
    ret <- union(setdiff(x, y), setdiff(y, x))
  } else {
    ret <- .Call(C_R_bit_symdiff, bit(nr), bit(nr), x, y, range_na, rx[3] > 0, ry[3] > 0)
  }
  ret
}

#' @describeIn bit_setops equality
#' @export
bit_setequal <- function(x, y) {
  if (!(is.integer(x) || is.factor(x)))
    stop("x must be integer (or factor)")
  if (!(is.integer(y) || is.factor(y)))
    stop("y must be integer (or factor)")
  nx <- length(x)
  ny <- length(y)
  rx <- range_na(x)
  ry <- range_na(y)
  rx[3] <- as.logical(rx[3])  # map NA count to 0/1
  ry[3] <- as.logical(ry[3])  # map NA count to 0/1
  if (!identical(rx, ry))
    return(FALSE)
  range_na <- rx
  if (is.na(range_na[1]))
    nr <- 0L  # no numbers, no temp bit vector
  else
    nr <- as.double(range_na[2]) - as.double(range_na[1]) + 1
  d <- (nx + ny) / nr
  if (nr == 0L || nr > .Machine$integer.max || d < 1 / 256) {
    ret <- setequal(x, y)
  } else {
    ret <- .Call(C_R_bit_setequal, bit(nr), bit(nr), x, y, range_na)
  }
  ret
}


#' bit range difference
#'
#' Fast version of `setdiff(rx[1]:rx[2], y)`.
#'
#' determines the span of `rx` and checks if the density `length(y) / span` justifies use
#' of a bit vector; if yes, uses a bit vector for the set operation; if no,
#' falls back to a quicksort and [merge_rangediff()]
#'
#' @param y an integer vector of elements to exclude
#' @param revx `FALSE` as is, `TRUE` to reverse the direction and sign of `rx`
#' @param revy `FALSE` as is, `TRUE` to reverse the direction and sign of `y`
#' @inheritParams merge_rev
#'
#' @return an integer vector
#' @seealso [bit_setdiff()], [merge_rangediff()]
#'
#' @examples
#' bit_rangediff(c(1L, 6L), c(3L, 4L))
#' bit_rangediff(c(6L, 1L), c(3L, 4L))
#' bit_rangediff(c(6L, 1L), c(3L, 4L), revx=TRUE)
#' bit_rangediff(c(6L, 1L), c(3L, 4L), revx=TRUE, revy=TRUE)
#' @export
bit_rangediff <- function(rx, y, revx=FALSE, revy=FALSE) {
  if (!is.integer(y))
    stop("y must be integer")
  revx <- check_scalar_bool(revx, "revx")
  revy <- check_scalar_bool(revy, "revy")
  if (is.ri(rx)) {
    rx <- unclass(rx)[1:2]
  } else {
    stopifnot(length(rx) == 2L)
  }
  rx <- as.integer(rx)
  if (is.na(rx[1L]) || is.na(rx[2L]))
    stop("rx must not contain NA")
  if (rx[1] > rx[2])
    ox <- as.double(rev(rx))
  else
    ox <- as.double(rx)
  n <- ox[2] - ox[1] + 1L
  if (n > .Machine$integer.max)
    stop("range length exceeds .Machine$integer.max")
  d <- length(y) / n
  if (d < 1 / 64) {
    ox <- as.integer(ox)
    y <- quicksort2(y, na.last=NA)
    ret <- merge_rangediff(ox, y, revx=revx, revy=revy)
    if (rx[1] > rx[2])
      ret <- rev(ret)
    ret
  } else {
    .Call(C_R_bit_rangediff, tmp=bit(n), rx, y, revx, revy)
  }
}
