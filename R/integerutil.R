# Integer utilities
# (c) 2016-2017 Jens Oehlschlägel
# License: GPL-2 | GPL-3
# Provided 'as is', use at your own risk

#' Get C length of a vector
#'
#' Gets C length of a vector ignoring any length-methods dispatched by classes
#'
#' Queries the vector length using C-macro `LENGTH`, this can be substantially faster than
#'   `length(unclass(x))`
#'
#' @param x a vector
#' @return integer scalar
#' @examples
#' length(bit(12))
#' get_length(bit(12))
#' @export
get_length <- function(x) {
  .Call(C_R_get_length, x)
}


#' Test for C-level identity of two atomic vectors
#'
#' @param x an atomic vector
#' @param y an atomic vector
#' @return logical scalar
#' @examples
#' x <- 1:2
#' y <- x
#' z <- copy_vector(x)
#' still.identical(y, x)
#' still.identical(z, x)
#' @export
still.identical <- function(x, y) {
  .Call(C_R_still_identical, x = x, y = y)
}

#' Copy atomic R vector
#'
#' Creates a true copy of the underlying C-vector -- dropping all attributes -- and
#'   optionally reverses the order and negates the signs of the elements.
#'
#' This can be substantially faster than `duplicate(as.vector(unclass(x)))`
#'
#' @param x an atomic vector of type `logical`, `integer`, or `double`
#' @param revx default `FALSE`, set to `TRUE` to reverse the elements in `x` and negate
#'   their signs (see [merge_rev()])
#' @return copied R vector (without attributes)
#' @seealso [clone()], [still.identical()],  [reverse_vector()]
#' @examples
#' x <- factor(letters)
#' y <- x
#' z <- copy_vector(x)
#' still.identical(x, y)
#' still.identical(x, z)
#' str(x)
#' str(y)
#' str(z)
#' @export
copy_vector <- function(x, revx=FALSE) {
  revx <- check_scalar_bool(revx, "revx")
  .Call(C_R_copy_vector, x, revx)
}


#' Reverse atomic vector
#'
#' Returns a reversed copy -- dropping all attributes.
#'
#' This is substantially faster than [rev()]
#'
#' @param x an atomic vector of type `logical`, `integer`, or `double`
#' @return a reversed vector (without attributes)
#' @seealso [rev()], [copy_vector()]
#' @examples
#' x <- factor(letters)
#' rev(x)
#' reverse_vector(x)
#' \dontrun{
#' x <- 1:1e7
#' system.time(rev(x))
#' system.time(reverse_vector(x))
#' }
#' @export
reverse_vector <- function(x) {
  .Call(C_R_reverse_vector, x)
}

#' Position of first NA
#'
#' Returns the 1-based position of the first `NA` in `x`, or `0L` if there are no `NA`s.
#'
#' This is substantially faster than `which.max(is.na(x))` and returns `0L` (rather than
#'   `1L`) when `x` contains no `NA`s.
#'
#' @param x an atomic vector of type `logical`, `integer`, or `double`
#' @return an integer scalar: the 1-based index of the first `NA`, or `0L` if none is found
#' @seealso [which.max()], [is.na()], [anyNA()], [anyDuplicated()], [bit_anyDuplicated()]
#' @examples
#' x <- c(FALSE, NA, TRUE)
#' firstNA(x)
#' firstNA(c(FALSE, TRUE))
#' \dontrun{
#' x <- 1:1e7
#' system.time(which.max(is.na(x)))
#' system.time(firstNA(x))
#' }
#' @export
firstNA <- function(x) {
  .Call(C_R_firstNA, x)
}

check_scalar_bool <- function(x, name) {
  if (is.logical(x) && length(x) == 1L && !is.na(x))
    return(x)
  x <- as.logical(x)
  if (length(x) != 1L || is.na(x))
    stop(sprintf("%s must be scalar FALSE or TRUE", name))
  x
}
