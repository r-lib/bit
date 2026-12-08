# attribute utilities for ff and bit
# (c) 2010 Jens Oehlschlägel
# License: GPL-2 | GPL-3
# Provided 'as is', use at your own risk
# Created: 2007-08-24
# Last changed: 2007-10-25

# WARNING: these functions are called for the side-effect of changing their arguments
# this can save RAM and avoid unnecessary copying
# but it can easily have unexpected effects
# Only use them if you know what you do - and even then think twice

#' Attribute setting by reference
#'
#' Function `setattr` sets a single attribute, `getsetattr` sets a single
#' attribute and returns a copy of its previous value, and `setattributes`
#' sets a list of attributes.
#'
#' The attributes of `x` are changed in place without copying `x`. Function
#' `setattributes` only changes the named attributes; it does not delete
#' unnamed attributes like [attributes()] does. `getsetattr` copies the old
#' attribute via [copy_vector()], so the previous attribute value must be of
#' type `logical`, `integer`, or `double`.
#'
#' @param x an R object
#' @param which name of the attribute
#' @param value value of the attribute, use NULL to remove this attribute
#' @param attributes a named list of attribute values
#' @return `setattr` and `setattributes` return `invisible()` to remind you
#' that they are called for their side-effect of changing their input object in
#' place. `getsetattr` returns a copy of the previous attribute value.
#' @author Jens Oehlschlägel
#' @seealso [attr()], [unattr()]
#' @references Writing R Extensions -- System and foreign language interfaces
#' -- Handling R objects in C -- Attributes
#' @keywords attributes
#' @examples
#'
#'   x <- as.single(runif(10))
#'   attr(x, "Csingle")
#'
#'   f <- function(x) attr(x, "Csingle") <- NULL
#'   g <- function(x) setattr(x, "Csingle", NULL)
#'
#'   f(x)
#'   x
#'   g(x)
#'   x
#'
#'  \dontrun{
#'
#'   # restart R
#'   library(bit)
#'
#'   mysingle <- function(length = 0) {
#'     ret <- double(length)
#'     setattr(ret, "Csingle", TRUE)
#'     ret
#'   }
#'
#'   # show that mysingle gives exactly the same result as single
#'   identical(single(10), mysingle(10))
#'
#'   # look at the speedup and memory-savings of mysingle compared to single
#'   gc(reset = TRUE)
#'   system.time(mysingle(1e7))
#'   gc()
#'   gc(reset = TRUE)
#'   system.time(single(1e7))
#'   gc()
#'
#'   # look at the memory usage with large vectors
#'   x <- single(1e8)
#'   x <- mysingle(1e8)
#'
#'   # e.g. performance with factors
#'   x <- rep(factor(letters), length.out=1e7)
#'   x[1:10]
#'   # look how fast one can do this
#'   system.time(setattr(x, "levels", rev(letters)))
#'   x[1:10]
#'   # look at the performance loss in time caused by the non-needed copying
#'   system.time(levels(x) <- letters)
#'   x[1:10]
#'
#'
#'   # restart R
#'   library(bit)
#'
#'   simplefactor <- function(n) {
#'     factor(rep(1:2, length.out=n))
#'   }
#'
#'   mysimplefactor <- function(n) {
#'     ret <- rep(1:2, length.out=n)
#'     setattr(ret, "levels", as.character(1:2))
#'     setattr(ret, "class", "factor")
#'     ret
#'   }
#'
#'   identical(simplefactor(10), mysimplefactor(10))
#'
#'   gc(reset = TRUE)
#'   system.time(x <- mysimplefactor(1e7))
#'   gc()
#'   system.time(setattr(x, "levels", c("a", "b")))
#'   gc()
#'   x[1:4]
#'   rm(x)
#'   gc()
#'
#'   gc(reset = TRUE)
#'   system.time(x <- simplefactor(1e7))
#'   gc()
#'   system.time(levels(x) <- c("x", "y"))
#'   gc()
#'   x[1:4]
#'   rm(x)
#'   gc()
#'
#' }
#'
#'
#' @export
getsetattr <- function(x, which, value) {
  check_attr_name(which)
  ret <- copy_vector(attr(x, which))
  .Call(C_R_bit_set_attr, x, which, value)
  ret
}

#' @rdname getsetattr
#' @export
setattr <- function(x, which, value) {
  check_attr_name(which)
  .Call(C_R_bit_set_attr, x, which, value)
  invisible()
}

#' @rdname getsetattr
#' @export
setattributes <- function(x, attributes) {
  if (is.null(attributes))
    return(invisible())
  if (!is.list(attributes))
    stop("'attributes' must be a named list")
  if (!length(attributes))
    return(invisible())
  nam <- names(attributes)
  if (is.null(nam) || anyNA(nam) || !all(nzchar(nam)))
    stop("'attributes' must be a named list with non-empty, non-NA names")
  for (i in seq_along(attributes)) {
    .Call(C_R_bit_set_attr, x, nam[[i]], attributes[[i]])
  }
  invisible()
}

check_attr_name <- function(which) {
  if (!is.character(which) || length(which) != 1L || is.na(which) || !nzchar(which))
    stop("'which' must be a single non-NA, non-empty character string")
}

#' Attribute removal
#'
#' Returns object with attributes removed
#'
#' attribute removal copies the object as usual
#'
#' @param x any R object
#' @return a similar object with attributes removed
#' @author Jens Oehlschlägel
#' @seealso [attributes()], [setattributes()],
#' [unclass()]
#' @keywords attribute
#' @examples
#'
#'   bit(2)[]
#'   unattr(bit(2)[])
#'
#' @export

unattr <- function(x) {
  attributes(x) <- NULL
  x
}
