# Functions for boolean vectors
# (c) 2008-2017 Jens Oehlschlägel
# License: GPL-2 | GPL-3
# Provided 'as is', use at your own risk

#' Bit word size
#'
#' Number of bits stored per integer word in [bit()] vectors
#' (\code{`r deparse(.BITS)`}), matching `BITS` in `src/bit.c`.
#'
#' @author Jens Oehlschlägel
#' @seealso [bit()]
#' @keywords classes logic
#' @export
.BITS <- 32L

#' Create empty bit vector
#'
#' Bit vectors are a boolean type without `NA` that requires by factor 32 less
#'   RAM than [logical()].
#' For details on usage see `vignette("bit-usage")` and for details on
#'   performance see `vignette("bit-performance")`.
#'
#' @param length length in bits
#' @return `bit` returns a vector of integer sufficiently long to store 'length' bits
#' @seealso  [booltype()], [bitwhich()], [logical()]
#' @keywords classes logic
#' @examples
#' bit(12)
#' !bit(12)
#' str(bit(128))
#' @export
bit <- function(length=0L) {
  length <- as.integer(length)
  if (length(length) != 1L || is.na(length) || length < 0L)
    stop("invalid 'length' argument")
  if (length %% .BITS)
    n <- length %/% .BITS + 1L
  else
    n <- length %/% .BITS
  x <- integer(n)
  #physical(x) <- list(vmode="boolean")
  #virtual(x)  <- list(Length=length)
  #class(x) <- "bit"
  # tuning
  p <- list()
  v <- list()
  attributes(p) <- list(vmode="boolean", class="physical")
  attributes(v) <- list(Length=length, class="virtual")
  setattributes(x, list(physical=p, virtual=v, class=c("booltype", "bit")))
  x
}



#' Print method for bit
#'
#' @param x a bit vector
#' @param ... passed to print
#' @return `x`, invisibly
#' @examples
#' print(bit(120))
#' @export
print.bit <- function(x, ...) {
  n <- length(x)
  cat("bit length=", n, " occupying only ", length(unclass(x)), " int32\n", sep="")
  if (n > 16) {
    y <- c(x[1:8], "..", x[(n - 7L):n])
    names(y) <- c(1:8, "", (n - 7L):n)
    print(y, quote=FALSE, ...)
  } else if (n) {
    y <- c(x[])
    names(y) <- 1:n
    print(y, quote=FALSE, ...)
  }
  invisible(x)
}

#' Coerce bit to character
#'
#' @param x a [bit()] vector
#' @param ... ignored
#' @return a character vector of zeroes and ones
#' @examples
#' as.character(bit(12))
#' @export
as.character.bit <- function(x, ...) {
  c("0", "1")[1 + as.logical(x)]
}


#' Str method for bit
#'
#' To actually view the internal structure use `str(unclass(bit))`
#'
#' @inheritParams utils::str
#' @return [invisible()]
#' @importFrom utils strOptions
#' @examples
#' str(bit(120))
#' @export
str.bit <- function(
  object,
  vec.len  = strO$vec.len,
  give.head = TRUE,
  give.length = give.head,
  ...
) {
  strO <- strOptions()
  vec.len <- 8 * vec.len
  n <- length(object)
  if (n > vec.len)
    object <- as.bit(object[seq_len(vec.len)])
  if (give.head) {
    cat("bit ")
    if (give.length && n > 1L) cat(sprintf(" [1:%d] ", n))
  }
  cat(paste(as.character(object), collapse=" "))
  cat("\n")
  invisible()
}


#' Coerce bitwhich to character
#'
#' @param x a [bitwhich()] vector
#' @param ... ignored
#' @return a character vector of zeroes and ones
#' @examples
#' as.character(bitwhich(12))
#' @export
as.character.bitwhich <- function(x, ...) c("0", "1")[1 + as.logical(x)]


#' Str method for bitwhich
#'
#' To actually view the internal structure use `str(unclass(bitwhich))`
#'
#' @inheritParams utils::str
#' @return [invisible()]
#' @examples
#' str(bitwhich(120))
#' @export
str.bitwhich <- function(
  object,
  vec.len  = strO$vec.len,
  give.head = TRUE,
  give.length = give.head,
  ...
) {
  strO <- strOptions()
  vec.len <- 8 * vec.len
  n <- length(object)
  if (n > vec.len)
    object <- as.bitwhich(object[seq_len(vec.len)])
  if (give.head) {
    cat("bitwhich ")
    if (give.length && n > 1L) cat(sprintf(" [1:%d] ", n))
  }
  cat(paste(as.character(object), collapse = " "))
  cat("\n")
  invisible()
}



#' Create bitwhich vector (skewed boolean)
#'
#' A bitwhich object represents a boolean filter like a [bit()] object (NAs are not
#'   allowed) but uses a sparse representation suitable for very skewed (asymmetric)
#'   selections. Three extreme cases are represented with logical values, no length via
#'   `logical()`, all `TRUE` with `TRUE` and all `FALSE` with `FALSE`. All other
#'   selections are represented with positive or negative integers, whatever is shorter.
#' This needs less RAM compared to [logical()] (and often less than [bit()] or
#'   [`which()`][as.which]). Logical operations are fast if the selection is asymmetric
#'   (only few or almost all selected).
#'
#' @param maxindex length of the vector
#' @param x Information about which positions are `FALSE` or `TRUE`: either `logical()` or
#'   `TRUE` or `FALSE` or an integer vector of positive or of negative subscripts.
#' @param xempty what to assume about parameter `x` if `x=integer(0)`, typically `TRUE`
#'   or `FALSE`.
#' @param poslength tuning: `poslength` is calculated automatically, you can give
#'   `poslength` explicitly, in this case it must be correct and `x` must be sorted and
#'   not have duplicates.
#' @param is.unsorted tuning: FALSE implies that `x` is already sorted and sorting
#'   is skipped
#' @param has.dup tuning: FALSE implies that `x` has no duplicates
#' @return an object of class 'bitwhich' carrying two attributes
#'    - maxindex: see above
#'    - poslength: see above
#' @seealso [bitwhich_representation()],  [as.bitwhich()], [bit()]
#' @examples
#' bitwhich()
#' bitwhich(12)
#' bitwhich(12, x=TRUE)
#' bitwhich(12, x=3)
#' bitwhich(12, x=-3)
#' bitwhich(12, x=integer())
#' bitwhich(12, x=integer(), xempty=TRUE)
#' @export
bitwhich <- function(
  maxindex=0L,
  x=NULL,
  xempty=FALSE,
  poslength=NULL,
  is.unsorted=TRUE,
  has.dup=TRUE
) {
  maxindex <- as.integer(maxindex)
  if (maxindex == 0L) {
    if ((!is.null(poslength) && poslength) || (length(x) && (!is.logical(x) || x[[1]])))
      stop("maxindex=0 given with poslength or x")
    return(make_bitwhich(logical(), maxindex, 0L))
  }
  stopifnot(maxindex > 0L)

  if (length(x)) {
    if (is.logical(x)) {
      return(bitwhich_logical(x, poslength, maxindex))
    }
    x <- as.integer(x)
    if (is.null(poslength)) {
      return(bitwhich_integer_auto(x, maxindex, is.unsorted = is.unsorted, has.dup = has.dup))
    }
    return(bitwhich_integer_fixed(x, poslength, maxindex))
  }

  bitwhich_empty(xempty, poslength, maxindex)
}

bitwhich_empty <- function(xempty, poslength, maxindex) {
  if (is.null(poslength)) {
    if (!is.logical(xempty) || length(xempty) != 1L || is.na(xempty))
      stop("xempty must be FALSE or TRUE")
    poslength <- if (xempty) maxindex else 0L
    ret <- copy_vector(xempty)
  } else {
    poslength <- as.integer(poslength)
    if (poslength == 0L)
      ret <- copy_vector(FALSE)
    else if (poslength == maxindex)
      ret <- copy_vector(TRUE)
    else
      stop("need x with extreme poslength")
  }
  make_bitwhich(ret, maxindex, poslength)
}

make_bitwhich <- function(ret, maxindex, poslength) {
  setattributes(ret,
    list(maxindex = maxindex, poslength = poslength, class = c("booltype", "bitwhich"))
  )
  ret
}

bitwhich_logical <- function(x, poslength, maxindex) {
  if (length(x) != 1L || is.na(x)) {
    stop("logical x should be scalar FALSE or TRUE")
  }
  if (x) {
    if (is.null(poslength))
      poslength <- maxindex
    else if (poslength != maxindex)
      stop("x == TRUE implies poslength == maxindex")
    ret <- copy_vector(TRUE)
  } else {
    if (is.null(poslength))
      poslength <- 0L
    else if (poslength != 0L)
      stop("x == FALSE implies poslength == 0")
    ret <- copy_vector(FALSE)
  }
  make_bitwhich(ret, maxindex, poslength)
}

bitwhich_integer_auto <- function(x, maxindex, is.unsorted, has.dup) {
  ret <- range_nanozero(x)
  r <- getsetattr(ret, "range_na", NULL)
  if (r[3L] > 0L)
    stop("NA positions not allowed (neither positive nor negative)")
  if (!length(ret))
    return(make_bitwhich(copy_vector(FALSE), maxindex, 0L))
  if (r[1L] < 0L) {
    if (r[2L] > 0L)
      stop("mixed negative and positive subscripts not allowed")
    if (-r[1L] > maxindex)
      stop("index value outside -maxindex..-1")
  } else if (r[2L] > maxindex) {
    stop("index value outside 1..maxindex")
  }
  if (is.unsorted)
    ret <- bit_sort_unique(ret, na.last=NA, range_na=r)
  else if (has.dup)
    ret <- bit_unique(ret, na.rm = FALSE, range_na=r)
  if (ret[1L] < 0L) {
    poslength <- maxindex - length(ret)
    if (poslength) {
      if (poslength <= maxindex %/% 2L)
        ret <- merge_rangediff(c(1L, maxindex), ret, revx=FALSE, revy=TRUE)
    } else {
      ret <- copy_vector(FALSE)
    }
  } else {
    poslength <- length(ret)
    if (poslength < maxindex) {
      if (poslength > maxindex %/% 2L)
        ret <- merge_rangediff(c(1L, maxindex), ret, revx=TRUE, revy=TRUE)
    } else {
      ret <- copy_vector(TRUE)
    }
  }
  make_bitwhich(ret, maxindex, poslength)
}

bitwhich_integer_fixed <- function(x, poslength, maxindex) {
  poslength <- as.integer(poslength)
  if (poslength == 0L) {
    ret <- copy_vector(FALSE)
  } else if (poslength == maxindex) {
    ret <- copy_vector(TRUE)
  } else {
    r <- range_na(x)
    if (r[3L] > 0L)
      stop("NA positions not allowed (neither positive nor negative)")
    nx <- length(x)
    if (nx > 1L && x[1L] >= x[2L])
      stop("x is not sorted unique")
    if (r[1L] < 0L) {
      if (r[2L] >= 0L || r[1L] < -maxindex)
        stop("index value outside -maxindex..-1")
      if (poslength != maxindex - nx)
        stop("wrong poslength")
      if (poslength <= maxindex %/% 2L)
        ret <- merge_rangediff(c(1L, maxindex), x, revx=FALSE, revy=TRUE)
      else
        ret <- copy_vector(x)
    } else {
      if (r[1L] < 1L || r[2L] > maxindex)
        stop("index value outside 1..maxindex")
      if (poslength != nx)
        stop("wrong poslength")
      if (poslength > maxindex %/% 2L)
        ret <- merge_rangediff(c(1L, maxindex), x, revx=TRUE, revy=TRUE)
      else
        ret <- copy_vector(x)
    }
  }
  make_bitwhich(ret, maxindex, poslength)
}

#' Diagnose representation of bitwhich
#'
#' @param x a [bitwhich()] object
#' @return one of `logical(0)`, `FALSE`, `TRUE`, `-1L`, or `1L`
#' @examples
#' bitwhich_representation(bitwhich())
#' bitwhich_representation(bitwhich(12, FALSE))
#' bitwhich_representation(bitwhich(12, TRUE))
#' bitwhich_representation(bitwhich(12, -3))
#' bitwhich_representation(bitwhich(12, 3))
#' @export
bitwhich_representation <- function(x) .Call(C_R_bitwhich_representation, x)

#' Print method for bitwhich
#'
#' @param x a [bitwhich()] object
#' @param ... passed to [print()]
#' @return `x`, invisibly
#' @examples
#' print(bitwhich(120, c(1, 3, 120)))
#' @export
print.bitwhich <- function(x, ...) {
  n <- length(x)
  cat(sprintf(
    "bitwhich: %d/ %d occupying only % d int32 in %s representation\n",
    sum(x), n, length(unclass(x)), bitwhich_representation(x)
  ))
  if (n > 16) {
    y <- c(x[1:8], "..", x[(n - 7L):n])
    names(y) <- c(1:8, "", (n - 7L):n)
    print(y, quote=FALSE, ...)
  } else if (n) {
    y <- c(x[])
    names(y) <- 1:n
    print(y, quote=FALSE, ...)
  }
  invisible(x)
}


#' Boolean types
#'
#' The [base::ordered()] factor `booltypes` ranks the boolean types.
#'
#' There are currently six boolean types, `booltypes` is an [base::ordered()] vector with the
#'   following ordinal [levels()]:
#'
#'  - nobool: non-boolean type
#'  - [logical()]: for representing any boolean data including `NA`
#'  - [bit()]: for representing dense boolean data
#'  - [bitwhich()]: for representing sparse (skewed) boolean data
#'  - [`which`][as.which]: for representing sparse boolean data with few `TRUE`
#   - [`hi`][ff::hi]: hybrid-indexing, implemented in package [`ff`][ff::ff]
#'  - [ri()]: range-indexing, for representing sparse boolean data with a single range of
#'    `TRUE`
#'
#' `booltypes` has a [names()] attribute such that elements can be selected by name.
#'
#' @note do not rely on the internal integer codes of these levels, we might add-in
#'   [`hi`][ff::hi] later
#' @seealso [booltype()], [is.booltype()], [as.booltype()]
#' @export
booltypes <- c("nobool", "logical", "bit", "bitwhich", "which", "ri")
booltypes <- ordered(booltypes, levels=booltypes)
names(booltypes) <- booltypes


#' Diagnosing boolean types
#'
#' Specific methods for `booltype` are required, where non-unary methods can combine
#'   multiple boolean types, particularly boolean binary operators.
#'
#' Function `booltype` returns the boolean type of its argument.
#' There are currently six boolean types, `booltypes` is an [base::ordered()] vector with the
#'   following ordinal [levels()]:
#'
#'  - nobool: non-boolean type
#'  - [logical()]: for representing any boolean data including `NA`
#'  - [bit()]: for representing dense boolean data
#'  - [bitwhich()]: for representing sparse (skewed) boolean data
#'  - [`which`][as.which]: for representing sparse boolean data with few `TRUE`
#   - [`hi`][ff::hi]: hybrid-indexing, implemented in package [`ff`][ff::ff]
#'  - [ri()]: range-indexing, for representing sparse boolean data with a single range of
#'    `TRUE`
#'
#' @param x an R object
#'
#' @return one scalar element of [booltypes()] in case of 'nobool' it carries a name
#'   attribute with the data type.
#' @note do not rely on the internal integer codes of these levels, we might add-in
#'   [`hi`][ff::hi] later
#' @seealso [booltypes()], [is.booltype()], [as.booltype()]
#'
#' @examples
#' unname(booltypes)
#' str(booltypes)
#' sapply(
#'   list(double(), integer(), logical(), bit(), bitwhich(), as.which(), ri(1, 2, 3)),
#'   booltype
#' )
#' @export
booltype <- function(x) {
  if (is.ri(x))
    booltypes[["ri"]]
  else if (is.which(x))
    booltypes[["which"]]
  else if (is.bitwhich(x))
    booltypes[["bitwhich"]]
  else if (is.bit(x))
    booltypes[["bit"]]
  else if (is.logical(x))
    booltypes[["logical"]]
  else { # nolint: brace_linter.
    ret <- booltypes[["nobool"]]
    names(ret) <- typeof(x)
    ret
  }
}

#' Testing for boolean types
#'
#' All [booltypes()] including  [logical()] except 'nobool' types are considered
#'   'is.booltype'.
#'
#' @param x an R object
#'
#' @return logical scalar
#' @seealso [booltypes()], [booltype()], [as.booltype()]
#'
#' @examples
#' sapply(
#'   list(double(), integer(), logical(), bit(), bitwhich(), as.which(), ri(1, 2, 3)),
#'   is.booltype
#' )
#' @export
is.booltype <- function(x) {
  inherits(x, "booltype") || is.logical(x)
}

#' @describeIn is.booltype tests for [bit()]
#' @export
is.bit <- function(x) inherits(x, "bit")

#' @describeIn is.booltype tests for [bitwhich()]
#' @export
is.bitwhich <- function(x) inherits(x, "bitwhich")

#' @describeIn is.booltype tests for [`which()`][as.which]
#' @export
is.which <- function(x) inherits(x, "which")

#' @describeIn is.booltype tests for [`hi`][ff::hi]
#' @export
is.hi <- function(x) inherits(x, "hi")

#' @describeIn is.booltype tests for [ri()]
#' @export
is.ri <- function(x) inherits(x, "ri")


#' @describeIn as.booltype default method for as.booltype
#' @export
as.booltype.default <- function(x, booltype="logical", ...) {
  bt <- match.arg(as.character(booltype), as.character(booltypes))
  f = switch(bt,
    logical="as.logical",
    bit="as.bit",
    bitwhich="as.bitwhich",
    which="as.which",
    ri="as.ri"
  )
  do.call(f, c(list(x, ...)))
}


#' @describeIn as.ri method to coerce [ri()] to [ri()]
#' @export
as.ri.ri <- function(x, ...) x

#' @describeIn as.ri default method to coerce to [ri()]
#' @export
as.ri.default <- function(x, ...) {
  r <- range.booltype(x)
  if (is.na(r[[1L]]))
    stop("cannot coerce to ri from object with no TRUE elements")
  n <- maxindex(x)
  ri(r[[1L]], r[[2L]], n)
}

#' @describeIn maxindex default method for `maxindex`
#' @export
maxindex.default <- function(x, ...) {
  attr(x, "maxindex") %||% NA_integer_
}

#' @describeIn maxindex default method for `poslength`
#' @export
poslength.default <- function(x, ...) {
  attr(x, "poslength") %||% NA_integer_
}

#' @describeIn maxindex `maxindex` method for class [logical()]
#' @export
maxindex.logical <- function(x, ...) length(x)

#' @describeIn maxindex `poslength` method for class [logical()]
#' @export
poslength.logical <- function(x, ...) sum(x)

#' @describeIn maxindex `maxindex` method for class [bit()]
#' @export
maxindex.bit <- function(x, ...) length(x)

#' @describeIn maxindex `poslength` method for class [bit()]
#' @export
poslength.bit <- function(x, ...) sum(x, ...)

#' @describeIn maxindex `maxindex` method for class [bitwhich()]
#' @export
maxindex.bitwhich <- function(x, ...) length(x, ...)

#' @describeIn maxindex `poslength` method for class [bitwhich()]
#' @export
poslength.bitwhich <- function(x, ...) sum(x, ...)

#' @describeIn maxindex `maxindex` method for class [`which()`][as.which]
#' @export
maxindex.which <- function(x, ...) attr(x, "maxindex")

#' @describeIn maxindex `poslength` method for class [`which()`][as.which]
#' @export
poslength.which <- function(x, ...) length(x)

#' @describeIn maxindex `maxindex` method for class [ri()]
#' @export
maxindex.ri <- function(x, ...) x[[3L]]

#' @describeIn maxindex `poslength` method for class [ri()]
#' @export
poslength.ri <- function(x, ...) x[[2L]] - x[[1L]] + 1L

#' Getting and setting length of bit, bitwhich and ri objects
#'
#' Query the number of bits in a [bit()] vector or change the number
#'   of bits in a bit vector.
#' Query the number of bits in a [bitwhich()] vector or change the number of bits in a bitwhich
#'   vector.
#'
#' NOTE that the length does NOT reflect the number of selected (`TRUE`)
#' bits, it reflects the sum of both, `TRUE` and `FALSE` bits.
#' Increasing the length of a [bit()] object will set new bits to
#' `FALSE`.  The behaviour of increasing the length of a
#' [bitwhich()] object is different and depends on the content of the
#' object:
#'  - TRUE -- all included, new bits are set to `TRUE`
#'  - positive integers -- some included, new bits are set to `FALSE`
#'  - negative integers -- some excluded, new bits are set to `TRUE`
#'  - FALSE -- all excluded, new bits are set to `FALSE`
#'
#' Decreasing the length of bit or bitwhich removes any previous information
#' about the status of bits above the new length.
#'
#' @name length.bit
#' @param x a [bit()], [bitwhich()] or [ri()]
#' object
#' @param value the new number of bits
#' @return the length of `x`, or (for `length<-`) `x` with the new length
#' @author Jens Oehlschlägel
#' @seealso [length()], [`sum()`][sum.bit],
#' [poslength()], [maxindex()]
#' @keywords classes logic
#' @examples
#'
#'   stopifnot(length(ri(1, 1, 32)) == 32)
#'
#'   x <- as.bit(ri(32, 32, 32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 1)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 0)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 0)
#'
#'   x <- as.bit(ri(1, 1, 32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 1)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 1)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 1)
#'
#'   x <- as.bitwhich(bit(32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 0)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 0)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 0)
#'
#'   x <- as.bitwhich(!bit(32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 32)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 16)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 32)
#'
#'   x <- as.bitwhich(ri(32, 32, 32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 1)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 0)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 0)
#'
#'   x <- as.bitwhich(ri(2, 32, 32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 31)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 15)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 31)
#'
#'   x <- as.bitwhich(ri(1, 1, 32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 1)
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 1)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 1)
#'
#'   x <- as.bitwhich(ri(1, 31, 32))
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 31)
#'   message("NOTE the change from 'some excluded' to 'all included' here")
#'   length(x) <- 16
#'   stopifnot(length(x) == 16)
#'   stopifnot(sum(x) == 16)
#'   length(x) <- 32
#'   stopifnot(length(x) == 32)
#'   stopifnot(sum(x) == 32)
#'
#' @export
length.bit <- function(x) virtual_attr(x, "Length")

#' @rdname length.bit
#' @export
`length<-.bit` <- function(x, value) {
  value <- as.integer(value)
  if (length(value) != 1L || is.na(value) || value < 0L)
    stop("invalid 'length' argument")
  vattr <- attr(x, "virtual")
  oldvalue <- attr(vattr, "Length")
  if (value == oldvalue)
    return(x)
  pattr <- attr(x, "physical")
  cl <- oldClass(x)
  oldn <- get_length(x)
  dn <- value %% .BITS
  if (dn) {
    n <- value %/% .BITS + 1L
  } else {
    n <- value %/% .BITS
  }
  if (oldn < n) {
    ret <- integer(n)
    ret[seq_len(oldn)] <- x
  } else if (n < oldn) {
    ret <- unclass(x)[seq_len(n)]
  } else {
    ret <- copy_vector(x)
  }
  if (dn && value < oldvalue) {
    .Call(C_R_bit_mask_tail, ret, dn)
  }
  attr(vattr, "Length") <- value
  setattributes(ret, list(physical = pattr, virtual = vattr, class = cl))
  ret
}

#' @rdname length.bit
#' @export
length.bitwhich <- function(x) attr(x, "maxindex")

#' @rdname length.bit
#' @export
`length<-.bitwhich` <- function(x, value) {
  value <- as.integer(value)
  if (value == length(x))
    return(x)
  a <- attributes(x)
  if (value) {
    if (is.integer(x)) {
      oldClass(x) <- NULL
      if (x[1] > 0) {
        ret <- x[x <= value]
        l <- length(ret)
        if (l == 0)
          ret <- copy_vector(FALSE)
        else if (l == value)
          ret <- copy_vector(TRUE)
        else if (l > value %/% 2L)
          ret <- merge_rangediff(c(-value, -1L), ret, revy=TRUE)
      } else {
        ret <- x[x >= -value]
        l <- length(ret)
        if (l == 0)
          ret <- copy_vector(TRUE)
        else if (l == value)
          ret <- copy_vector(FALSE)
        else if (value - l <= value %/% 2L)
          ret <- merge_rangediff(c(1L, value), ret, revy=TRUE)
        l <- value - l
      }
    } else if (length(x) && x) {
      ret <- bitwhich(value, x=TRUE, poslength=value)
      l <- value
    } else {
      ret <- bitwhich(value, x=FALSE, poslength=0L)
      l <- 0L
    }
  } else {
    ret <- bitwhich()
    l <- 0L
  }
  a$maxindex <- value
  a$poslength <- l
  setattributes(ret, a)
  ret
}



#' Concatenating booltype vectors
#'
#' Creating new boolean vectors by concatenating boolean vectors
#'
#' @param ... [booltype()] vectors
#' @return a vector with the lowest input [booltype()], clamped between [logical()] and
#'   [bitwhich()] (never `which` or `ri`)
#' @author Jens Oehlschlägel
#' @seealso [c()], [bit()], [bitwhich()], [`which`][as.which]
#' @keywords classes logic
#' @examples
#'  c(bit(4), !bit(4))
#'  c(bit(4), !bitwhich(4))
#'  c(bitwhich(4), !bit(4))
#'  c(ri(1, 2, 4), !bit(4))
#'  c(bit(4), !logical(4))
#'  message("logical in first argument does not dispatch: c(logical(4), bit(4))")
#'  c.booltype(logical(4), !bit(4))
#'
#' @export c.booltype
#' @export
c.booltype <- function(...) {
  l <- list(...)
  bt <- vapply(l, booltype, integer(1L))
  bt <- max(as.integer(booltypes[["logical"]]), min(bt, as.integer(booltypes[["bitwhich"]])))
  bt <- levels(booltypes)[[bt]]
  f <- list(logical=as.logical, bit=as.bit, bitwhich=as.bitwhich, which=as.which)[[bt]]
  l <- lapply(l, f)
  do.call(switch(bt, logical=c, bit=c.bit, bitwhich=c.bitwhich),  l)
}

#' @rdname c.booltype
#' @export
c.bit <- function(...) {
  l <- list(...)
  nold <- lengths(l)
  nnew <- sum(nold)
  ncum <- cumsum(nold)
  offsets <- c(0L, ncum[-length(ncum)])
  x <- bit(nnew)
  for (i in which(nold > 0L)) {
    b <- as.bit(l[[i]])
    .Call(C_R_bit_shiftcopy, bsource_=b, btarget_=x, otarget_=offsets[i], n_=nold[i])
  }
  x
}

#' @rdname c.booltype
#' @export
c.bitwhich <- function(...) {
  if (...length() == 1L)
    return(as.bitwhich(...elt(1L)))

  l <- lapply(unname(list(...)), as.bitwhich)
  lens <- lengths(l)
  total_len_dbl <- sum(as.double(lens))
  if (total_len_dbl > .Machine$integer.max)
    stop("concatenated bitwhich length exceeds integer max")
  total_len <- as.integer(total_len_dbl)
  if (total_len == 0L)
    return(bitwhich(0L))

  pos_counts <- vapply(l, attr, integer(1L), "poslength", exact = TRUE)
  total_pos <- sum(pos_counts)
  if (total_pos == 0L)
    return(bitwhich(total_len, FALSE, poslength = 0L))
  if (total_pos == total_len)
    return(bitwhich(total_len, TRUE, poslength = total_len))

  offsets <- cumsum(c(0L, lens[-length(lens)]))
  idx <- c_bitwhich_indices(l, lens, pos_counts, offsets, positive = total_pos <= total_len %/% 2L)
  make_bitwhich(idx, total_len, total_pos)
}

c_bitwhich_indices <- function(l, lens, pos_counts, offsets, positive) {
  if (positive) {
    active <- which(pos_counts > 0L)
    idx_sign <- 1L
  } else {
    active <- rev(which(pos_counts < lens))
    idx_sign <- -1L
  }
  unlist(lapply(active, function(src) {
    n <- lens[src]
    off <- offsets[src]
    w <- l[[src]]
    w_rep <- bitwhich_representation(w)
    if (identical(w_rep, positive)) {
      if (positive) seq.int(off + 1L, off + n) else seq.int(-(off + n), -(off + 1L))
    } else if (identical(w_rep, idx_sign)) {
      copy_vector(w) + idx_sign * off
    } else {
      merge_rangediff(c(1L, n), w, revx = !positive, revy = TRUE) + idx_sign * off
    }
  }))
}


#' Reversing bit and bitwhich vectors
#'
#' Creating new bit or bitwhich by reversing such vectors
#'
#' @name rev.booltype
#' @param x bit or bitwhich object
#' @return An object of class 'bit' or 'bitwhich'
#' @author Jens Oehlschlägel
#' @seealso [rev()], [bit()] , [bitwhich()]
#' @keywords classes logic
#' @examples
#'
#'  rev(as.bit(c(FALSE, TRUE)))
#'  rev(as.bitwhich(c(FALSE, TRUE)))
NULL

#' @rdname rev.booltype
#' @export
rev.bit <- function(x) {
  if (length(x)) {
    x <- .Call(C_R_bit_reverse, x, bit(length(x)))
  }
  x
}

#' @rdname rev.booltype
#' @export
rev.bitwhich <- function(x) {
  n <- length(x)
  if (is.logical(x)) {
    ret <- bitwhich(n, copy_vector(x), poslength=sum(x))
  } else {
    y <- bitwhich_representation(x)
    if (n < .Machine$integer.max) {
      if (y[1] < 0)
        ret <- bitwhich(n, -(n + 1L) - reverse_vector(x), poslength=sum(x))
      else
        ret <- bitwhich(n, (n + 1L) - reverse_vector(x), poslength=sum(x))
    } else {
      # nolint next: unnecessary_nesting_linter. Good parallelism.
      if (y[1] < 0)
        ret <- bitwhich(n, -n - reverse_vector(x) - 1L, poslength=sum(x))
      else
        ret <- bitwhich(n, n - reverse_vector(x) + 1L, poslength=sum(x))
    }
  }
  ret
}


#' Replicating bit and bitwhich vectors
#'
#' Creating new bit or bitwhich by recycling such vectors
#'
#' @name rep.booltype
#' @param x bit or bitwhich object
#' @param times number of replications
#' @param length.out final length of replicated vector (dominates times)
#' @param ... not used
#' @return An object of class 'bit' or 'bitwhich'
#' @author Jens Oehlschlägel
#' @seealso [rep()], [bit()] , [bitwhich()]
#' @keywords classes logic
#' @examples
#'
#'  rep(as.bit(c(FALSE, TRUE)), 2)
#'  rep(as.bit(c(FALSE, TRUE)), length.out=7)
#'  rep(as.bitwhich(c(FALSE, TRUE)), 2)
#'  rep(as.bitwhich(c(FALSE, TRUE)), length.out=1)
NULL

#' @rdname rep.booltype
#' @export
rep.bit <- function(x, times = 1L, length.out = NA, ...) {
  if (length(times) > 1L)
    stop("only scalar times supported")
  if (length(length.out) != 1L)
    stop("invalid 'length.out' argument")
  if (is.na(length.out)) {
    times <- as.integer(times)
    if (length(times) != 1L || is.na(times) || times < 0L)
      stop("invalid 'times' argument")
    length.out <- length(x) * times
  } else {
    length.out <- as.integer(length.out)
    if (is.na(length.out) || length.out < 0L)
      stop("invalid 'length.out' argument")
  }
  ret <- bit(length.out)
  .Call(C_R_bit_recycle, ret, x)
}

#' @rdname rep.booltype
#' @export
rep.bitwhich <- function(x, times = 1L, length.out = NA, ...) {
  if (length(times) > 1L)
    stop("only scalar times supported")
  if (length(length.out) != 1L)
    stop("invalid 'length.out' argument")
  nx <- length(x)
  if (is.na(length.out)) {
    times <- as.integer(times)
    if (length(times) != 1L || is.na(times) || times < 0L)
      stop("invalid 'times' argument")
    out_len_dbl <- as.double(nx) * as.double(times)
    if (out_len_dbl > .Machine$integer.max)
      stop("replicated bitwhich length exceeds integer max")
    out_len <- as.integer(out_len_dbl)
  } else {
    out_len <- as.integer(length.out)
    if (is.na(out_len) || out_len < 0L)
      stop("invalid 'length.out' argument")
  }
  if (out_len == 0L)
    return(bitwhich(0L))
  if (nx == 0L)
    return(bitwhich(out_len, FALSE, poslength = 0L))

  rep_x <- bitwhich_representation(x)
  if (is.logical(rep_x))
    return(bitwhich(out_len, rep_x))

  rep_bitwhich_indices(x, nx, out_len, rep_x > 0L)
}

rep_bitwhich_indices <- function(x, nx, out_len, positive) {
  n_full <- out_len %/% nx
  rem <- out_len %% nx
  u <- copy_vector(x)
  nu <- length(u)
  if (rem == 0L) {
    u_tail <- integer()
  } else if (positive) {
    u_tail <- u[u <= rem]
  } else {
    u_tail <- u[u >= -rem]
  }
  n_idx <- n_full * nu + length(u_tail)
  out_pos <- if (positive) n_idx else out_len - n_idx
  if (out_pos == 0L)
    return(bitwhich(out_len, FALSE, poslength = 0L))
  if (out_pos == out_len)
    return(bitwhich(out_len, TRUE, poslength = out_len))

  if (n_full == 0L) {
    idx <- u_tail
  } else {
    if (n_full == 1L) {
      full_idx <- u
    } else {
      offsets <- (if (positive) seq.int(0L, n_full - 1L) else seq.int(1L - n_full, 0L)) * nx
      full_idx <- rep(u, times = n_full) + rep(offsets, each = nu)
    }
    if (length(u_tail)) {
      tail_idx <- u_tail + (if (positive) n_full else -n_full) * nx
      idx <- if (positive) c(full_idx, tail_idx) else c(tail_idx, full_idx)
    } else {
      idx <- full_idx
    }
  }
  out_positive <- out_pos <= out_len %/% 2L
  if (out_positive != positive)
    idx <- merge_rangediff(c(1L, out_len), idx, revx = !out_positive, revy = TRUE)
  make_bitwhich(idx, out_len, out_pos)
}

#' @describeIn as.bit method to coerce to [bit()] (zero length) from [`NULL`][NULL]
#' @export
as.bit.NULL <- function(x, ...) bit(0L)

#' @describeIn as.bit method to coerce to [bit()] from [bit()]
#' @export
as.bit.bit <- function(x, ...) x

#' @describeIn as.bit method to coerce to [bit()] from [logical()]
#' @export
as.bit.logical <- function(x, ...) {
  n <- length(x)
  b <- bit(n)
  if (!n) return(b)
  .Call(C_R_bit_set_logical, b, x, c(1L, n))
}

#' @describeIn as.bit method to coerce to [bit()] from
#'   [integer()] (`0L` and `NA` become `FALSE`,
#'   everything else becomes `TRUE`)
#' @examples as.bit(c(0L, 1L, 2L, -2L, NA))
#' @export
as.bit.integer <- function(x, ...) {
  n <- length(x)
  b <- bit(n)
  if (!n) return(b)
  .Call(C_R_bit_set_integer, b, x, c(1L, n))
}

#' @describeIn as.bit method to coerce to [bit()] from
#'   [double()] (`0` and `NA` become `FALSE`, everything
#'   else becomes `TRUE`)
#' @examples as.bit(c(0, 1, 2, -2, NA))
#' @export
as.bit.double <- function(x, ...) as.bit.logical(as.logical(x), ...)

#' @describeIn as.bit method to coerce to [bit()] from [bitwhich()]
#' @export
as.bit.bitwhich <- function(x, ...) {
  if (length(x)) {
    b <- bit(length(x))
    if (is.logical(x)) {
      if (unclass(x))
        !b
      else
        b
    } else {
      .Call(C_R_bit_replace, b, x, TRUE)
    }
  } else {
    bit()
  }
}

#' @describeIn as.bit method to coerce to [bit()] from [`which()`][as.which]
#' @export
as.bit.which <- function(x, length=attr(x, "maxindex"), ...) {
  if (is.na(length))
    stop("cannot coerce to bit from which object with unknown maxindex")
  b <- bit(length)
  .Call(C_R_bit_replace, b, x, TRUE)
}

#' @describeIn as.bit method to coerce to [bit()] from [ri()]
#' @export
as.bit.ri <- function(x, ...) {
  if (is.na(x[3]))
    stop("cannot coerce to bit from ri object with unknown maxindex")
  b <- bit(x[3])
  .Call(C_R_bit_set_logical, b, TRUE, x)
}



#' Coercion from bit, bitwhich, which and ri to logical, integer, double
#'
#' Coercion from bit is quite fast because we use a double loop that fixes each
#' word in a processor register.
#'
#' @name CoercionToStandard
#' @param x an object of class [bit()], [bitwhich()] or
#' [ri()]
#' @param length length of the boolean vector (required for `as.logical.which`)
#' @param ... ignored
#' @return [as.logical()] returns a vector of `FALSE, TRUE`,
#' [as.integer()] and [as.double()] return a vector of
#' `0,1`.
#' @author Jens Oehlschlägel
#' @seealso [as.booltype()], [as.bit()],
#'   [as.bitwhich()] , [as.which()], [as.ri()], [ff::as.hi()],  [ff::as.ff()]
#' @keywords classes logic
#' @examples
#'
#'   x <- ri(2, 5, 10)
#'   y <- as.logical(x)
#'   y
#'   stopifnot(identical(y, as.logical(as.bit(x))))
#'   stopifnot(identical(y, as.logical(as.bitwhich(x))))
#'
#'   y <- as.integer(x)
#'   y
#'   stopifnot(identical(y, as.integer(as.logical(x))))
#'   stopifnot(identical(y, as.integer(as.bit(x))))
#'   stopifnot(identical(y, as.integer(as.bitwhich(x))))
#'
#'   y <- as.double(x)
#'   y
#'   stopifnot(identical(y, as.double(as.logical(x))))
#'   stopifnot(identical(y, as.double(as.bit(x))))
#'   stopifnot(identical(y, as.double(as.bitwhich(x))))
NULL

#' @rdname CoercionToStandard
#' @export
as.logical.bit <- function(x, ...) {
  n <- length(x)
  l <- logical(n)
  if (!n) return(l)
  .Call(C_R_bit_get_logical, x, l, c(1L, n))
}

#' @rdname CoercionToStandard
#' @export
as.integer.bit <- function(x, ...) {
  n <- length(x)
  i <- integer(n)
  if (!n) return(i)
  .Call(C_R_bit_get_integer, x, i, c(1L, n))
}

#' @rdname CoercionToStandard
#' @export
as.double.bit <- function(x, ...) as.double(as.integer.bit(x, ...))

#' @rdname CoercionToStandard
#' @export
as.integer.bitwhich <- function(x, ...) {
  n <- length(x)
  if (is.logical(x)) {
    if (sum(x) == n)
      rep(1L, n)
    else
      rep(0L, n)
  } else {
    ret <- integer(n)
    ret[x] <- 1L
    ret
  }
}

#' @rdname CoercionToStandard
#' @export
as.double.bitwhich <- function(x, ...) {
  n <- length(x)
  if (is.logical(x)) {
    if (sum(x) == n)
      rep(1, n)
    else
      rep(0, n)
  } else {
    ret <- double(n)
    ret[x] <- 1
    ret
  }
}


#' @rdname CoercionToStandard
#' @export
as.logical.bitwhich <- function(x, ...) {
  n <- length(x)
  p <- sum(x)
  if (p == 0) {
    rep(FALSE, length(x))
  } else if (p == n) {
    rep(TRUE, length(x))
  } else {
    ret <- logical(length(x))
    ret[x] <- TRUE
    ret
  }
}

#' @rdname CoercionToStandard
#' @export
as.logical.ri <- function(x, ...) {
  if (is.na(x[3]))
    stop("cannot coerce to logical from ri object with unknown maxindex")
  ret <- logical(x[3])
  ret[x[1]:x[2]] <- TRUE
  ret
}

#' @rdname CoercionToStandard
#' @export
as.integer.ri <- function(x, ...) {
  if (is.na(x[3]))
    stop("cannot coerce to integer from ri object with unknown maxindex")
  ret <- integer(x[3])
  ret[x[1]:x[2]] <- 1L
  ret
}

#' @rdname CoercionToStandard
#' @export
as.double.ri <- function(x, ...) {
  if (is.na(x[3]))
    stop("cannot coerce to integer from ri object with unknown maxindex")
  ret <- double(x[3])
  ret[x[1]:x[2]] <- 1
  ret
}


#' @rdname CoercionToStandard
#' @export
as.logical.which <- function(x, length=attr(x, "maxindex"), ...) {
  if (is.na(length))
    stop("cannot coerce to logical from which object with unknown maxindex")
  l <- logical(length)
  l[x] <- TRUE
  l
}


#' @describeIn as.which method to coerce to `which` from
#'   `which`
#' @export
as.which.which <- function(x, maxindex=NA_integer_, ...) x

#' @describeIn as.which method to coerce to zero length `which` from
#'   [`NULL`][NULL]
#' @export
as.which.NULL <- function(x, ...) {
  out = integer()
  attr(out, "maxindex") = 0L
  class(out) = c("booltype", "which")
  out
}

#' @describeIn as.which method to coerce to `which` from [numeric()]
#' @export
as.which.numeric <- function(x, maxindex=NA_integer_, ...) {
  as.which(as.integer(x), maxindex=maxindex, ...)
}

#' @describeIn as.which method to coerce to `which` from [integer()]
#' @export
as.which.integer <- function(x, maxindex=NA_integer_, is.unsorted=TRUE, has.dup=TRUE, ...) {
  ret <- range_nanozero(as.integer(x))
  r <- getsetattr(ret, "range_na", NULL)
  if (length(ret)) {
    if (r[3] > 0L)
      stop("NA positions not allowed (neither positive nor negative)")
    if (r[1] < 0L) {
      if (r[2] > 0L)
        stop("mixed negative and positive subscripts not allowed")
      if (is.na(maxindex))
        stop("need maxindex with negative subscripts")
      else if (-r[1] > maxindex)
        stop("index value outside -maxindex..-1")
    } else if (!is.na(maxindex) && r[2] > maxindex) {
      stop("index value outside 1..maxindex")
    }
    if (is.unsorted)
      ret <- bit_sort_unique(ret, na.last=NA, range_na=r, has.dup=has.dup)
    else if (has.dup)
      ret <- bit_unique(ret, na.rm = FALSE, range_na=r)
    if (r[1] < 0L)
      ret <- merge_rangediff(c(1L, maxindex), ret, revx=FALSE, revy=TRUE)
  }
  setattributes(ret, list(maxindex = maxindex, class = c("booltype", "which")))
  ret
}

#' @describeIn as.which method to coerce to `which` from [logical()]
#' @export
as.which.logical <- function(x, ...) {
  ret <- which(x)
  setattributes(ret, list(maxindex = as.integer(length(x)), class = c("booltype", "which")))
  ret
}

#' @describeIn as.which method to coerce to `which` from [ri()]
#' @export
as.which.ri <- function(x, ...) {
  ret <- x[1]:x[2]
  setattributes(ret, list(maxindex = as.integer(x[3]), class = c("booltype", "which")))
  ret
}

#' @describeIn as.which method to coerce to `which` from [bit()]
#' @export
as.which.bit <- function(x, range=NULL, ...) {
  maxindex <- length(x)
  if (is.null(range)) {
    s <- sum(x)
    range <- c(1L, maxindex)
  } else {
    range <- bit_range(range, maxindex)
    s <- sum(x, range=range)
  }
  n <- range[2] - range[1] + 1L
  if (s == 0L) {
    ret <- integer()
  } else if (s == n) {
    #ret <- as.integer(seq.int(from=range[1], to=range[2], by=1))
    ret <- merge_rangediff(range, integer())
  } else {
    ret <- .Call(C_R_bit_which, x, s, range, negative=FALSE)
  }
  setattributes(ret, list(maxindex = as.integer(maxindex), class = c("booltype", "which")))
  ret
}

#' @describeIn as.which method to coerce to `which` from [bitwhich()]
#' @export
as.which.bitwhich <- function(x, ...) {
  maxindex <- length(x)
  if (is.logical(x)) {
    if (maxindex && unclass(x))
      ret <- seq_len(maxindex)
    else
      ret <- integer()
  } else if (unclass(x)[[1]] < 0) {
    ret <- merge_rangediff(c(1L, maxindex), x, revx=FALSE, revy=TRUE)
  } else {
    ret <- copy_vector(x)
  }
  setattributes(ret, list(maxindex = as.integer(maxindex), class = c("booltype", "which")))
  ret
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] (zero length) from
#'   [`NULL`][NULL]
#' @export
as.bitwhich.NULL <- function(x, ...) {
  bitwhich()
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from [bitwhich()]
#' @export
as.bitwhich.bitwhich <- function(x, ...) {
  x
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from [`which()`][as.which]
#' @export
as.bitwhich.which <- function(x, maxindex=attr(x, "maxindex"), ...) {
  if (is.na(maxindex))
    stop("need maxindex")
  if (maxindex == 0) return(bitwhich())
  poslength <- length(x)
  if (poslength == 0)
    bitwhich(maxindex, FALSE, poslength)
  else if (poslength == maxindex)
    bitwhich(maxindex, TRUE, poslength)
  else if (poslength > maxindex %/% 2L) {
    y = merge_rangediff(c(1L, maxindex), x, revx=TRUE, revy=TRUE)
    bitwhich(maxindex, y, poslength=poslength)
  } else {
    bitwhich(maxindex, x, poslength=poslength)
  }
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from [ri()]
#' @export
as.bitwhich.ri <- function(x, ...) {
  maxindex <- length(x)
  if (is.na(maxindex))
    stop("you must provide maxindex with ri() in as.bitwhich.ri()")
  # ri selects at least one element,
  # hence maxindex>0 and poslength>0
  poslength <- sum(x)
  if (poslength == maxindex)
    bitwhich(maxindex, TRUE, poslength=poslength)
  else if (poslength > maxindex %/% 2L) {
    if (x[1] > 1L) b <- (-x[1] + 1L):(-1) else b <- integer()
    if (x[2] < maxindex) a <- (-maxindex):(-x[2] - 1L) else a <- integer()
    bitwhich(maxindex, c(a, b), poslength=poslength)
  } else {
    bitwhich(maxindex, x[1]:x[2], poslength=poslength)
  }
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from
#'   [integer()] (`0` and `NA` become `FALSE`, everything
#'   else becomes `TRUE`)
#' @examples as.bitwhich(c(0L, 1L, 2L, -2L, NA))
#' @export
as.bitwhich.integer <- function(x, poslength=NULL, ...) {
  as.bitwhich(as.logical(x), poslength=poslength, ...)
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from
#'   [double()] (`0` and `NA` become `FALSE`, everything
#'   else becomes `TRUE`)
#' @examples as.bitwhich(c(0, 1, 2, -2, NA))
#' @export
as.bitwhich.double <- as.bitwhich.integer

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from [logical()]
#' @export
as.bitwhich.logical <- function(x, poslength=NULL, ...) {
  maxindex <- length(x)
  if (maxindex == 0) return(bitwhich())
  if (is.null(poslength))
    poslength <- sum(x, na.rm=TRUE)
  else if (poslength > maxindex)
    stop("poslength > maxindex")
  if (poslength == 0)
    bitwhich(maxindex, FALSE, poslength=poslength)
  else if (poslength == maxindex)
    bitwhich(maxindex, TRUE, poslength=poslength)
  else if (poslength > maxindex %/% 2L)
    as.bitwhich(as.bit(x), poslength=poslength)
  else
    bitwhich(maxindex, which(x), poslength=poslength)
}

#' @describeIn as.bitwhich method to coerce to [bitwhich()] from [bit()]
#' @export
as.bitwhich.bit <- function(x, range=NULL, poslength=NULL, ...) {
  maxindex <- length(x)
  if (!maxindex) return(bitwhich())
  range <- bit_range(range, maxindex)
  range_len <- range[2L] - range[1L] + 1L
  if (is.null(poslength)) {
    poslength <- sum(x, range=range, na.rm=TRUE)
  } else if (is.na(poslength) || poslength < 0L) {
    stop("wrong poslength")
  } else if (poslength > maxindex) {
    stop("poslength > maxindex")
  }
  if (poslength == 0L) {
    bitwhich(maxindex, FALSE, poslength=poslength)
  } else if (poslength == maxindex) {
    bitwhich(maxindex, TRUE, poslength=poslength)
  } else if (poslength > maxindex %/% 2L) {
    neg <- .Call(C_R_bit_which, x, range_len - poslength, range=range, negative=TRUE)
    if (range[2L] < maxindex) {
      neg <- c((-maxindex):(-range[2L] - 1L), neg)
    }
    if (range[1L] > 1L) {
      neg <- c(neg, (-range[1L] + 1L):(-1L))
    }
    bitwhich(maxindex, neg, poslength=poslength)
  } else {
    bitwhich(maxindex,
      .Call(C_R_bit_which, x, poslength, range=range, negative=FALSE),
      poslength=poslength
    )
  }
}


#' Test for NA in bit and bitwhich
#'
#' @name is.na.bit
#' @param x a [bit()] or  [bitwhich()] vector
#'
#' @return vector of same type with all elements `FALSE`
#' @seealso [is.na()]
#'
#' @examples
#' is.na(bit(6))
#' is.na(bitwhich(6))
#' @export
is.na.bit <- function(x) bit(length(x))

#' @describeIn is.na.bit method for [is.na()] from [bitwhich()]
#' @export
is.na.bitwhich <- function(x) bitwhich(length(x))


#' @describeIn xor default method for `xor()`
#' @export
xor.default <- function(x, y) {
  base::xor(x, y)
}

#' @describeIn xor [logical()] method for `xor()`
#' @export
xor.logical <- function(x, y) {
  if (is.logical(y) && !is.object(y))
    x != y
  else
    base::xor(x, y)
}

#' @describeIn xor [bit()] method for [`!`][base::Logic]
#' @export
`!.bit` <- function(x) {
  if (length(x)) {
    ret <- copy_vector(x)
    setattributes(ret, attributes(x))
    .Call(C_R_bit_not, ret)
  } else {
    x
  }
}

#' @describeIn xor [bit()] method for [`&`][base::Logic]
#' @export
`&.bit` <- function(e1, e2) {
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bit())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  e1 <- as.bit(e1)
  e2 <- as.bit(e2)
  ret <- bit(n[1])
  .Call(C_R_bit_and, e1, e2, ret)
}

#' @describeIn xor [bit()] method for [`|`][base::Logic]
#' @export
`|.bit` <- function(e1, e2) {
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bit())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  e1 <- as.bit(e1)
  e2 <- as.bit(e2)
  ret <- bit(n[1])
  .Call(C_R_bit_or, e1, e2, ret)
}

#' @describeIn xor [bit()] method for [` == `][base::Comparison]
#' @export
`==.bit` <- function(e1, e2) {
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bit())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  e1 <- as.bit(e1)
  e2 <- as.bit(e2)
  ret <- bit(n[1])
  .Call(C_R_bit_equal, e1, e2, ret)
}

#' @describeIn xor [bit()] method for [` != `][base::Comparison]
#' @export
`!=.bit` <- function(e1, e2) {
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bit())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  e1 <- as.bit(e1)
  e2 <- as.bit(e2)
  ret <- bit(n[1])
  .Call(C_R_bit_xor, e1, e2, ret)
}

#' @describeIn xor [bit()] method for `xor()`
#' @export
xor.bit <- function(x, y) {
  n <- c(length(x), length(y))
  if (any(n == 0L))
    return(bit())
  if (n[1] != n[2])
    stop("length(x) != length()")
  x <- as.bit(x)
  y <- as.bit(y)
  ret <- bit(n[1])
  .Call(C_R_bit_xor, x, y, ret)
}


#' @describeIn xor [bitwhich()] method for [`!`][base::Logic]
#' @export
`!.bitwhich` <- function(x) {
  n <- length(x)
  p <- sum(x)
  if (is.logical(x)) {
    if (n == 0)
      bitwhich()
    else if (p == n) {
      bitwhich(maxindex=n, FALSE, poslength=0L)
    } else {
      bitwhich(maxindex=n, TRUE, poslength=n)
    }
  } else {
    bitwhich(maxindex=n,
      copy_vector(x, revx=TRUE),
      poslength=n - p,
      is.unsorted = FALSE,
      has.dup=FALSE
    )
  }
}

#' @describeIn xor [bitwhich()] method for [`&`][base::Logic]
#' @export
`&.bitwhich` <- function(e1, e2) {
  e1 <- as.bitwhich(e1)
  e2 <- as.bitwhich(e2)
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bitwhich())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  p <- c(sum(e1), sum(e2))
  if (p[1] == 0 || p[2] == 0)
    return(bitwhich(n[1], FALSE, 0L))
  if (p[1] == n[1])
    return(e2)
  if (p[2] == n[2])
    return(e1)
  #negative <- p>(n %/% 2L)
  negative <- c(unclass(e1)[1] < 0, unclass(e2)[1] < 0)
  if (negative[1]) {
    if (negative[2]) {
      ret <- merge_union(e1, e2, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    } else {
      ret <- merge_setdiff(e2, e1, revy=TRUE, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    }
  } else {
    # nolint next: unnecessary_nesting_linter. Good parallelism.
    if (negative[2]) {
      ret <- merge_setdiff(e1, e2, revy=TRUE, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    } else {
      ret <- merge_intersect(e1, e2, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    }
  }
}


#' @describeIn xor [bitwhich()] method for [`|`][base::Logic]
#' @export
`|.bitwhich` <- function(e1, e2) {
  e1 <- as.bitwhich(e1)
  e2 <- as.bitwhich(e2)
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bitwhich())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  p <- c(sum(e1), sum(e2))
  if (p[1] == n[1] || p[2] == n[2])
    return(bitwhich(n[1], TRUE, n[1]))
  if (p[1] == 0)
    return(e2)
  if (p[2] == 0)
    return(e1)
  #negative <- p>(n %/% 2L)
  negative <- c(unclass(e1)[1] < 0, unclass(e2)[1] < 0)
  if (negative[1]) {
    if (negative[2]) {
      ret <- merge_intersect(e1, e2, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    } else {
      ret <- merge_setdiff(e1, e2, revy=TRUE, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    }
  } else {
    # nolint next: unnecessary_nesting_linter. Good parallelism.
    if (negative[2]) {
      ret <- merge_setdiff(e2, e1, revy=TRUE, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    } else {
      ret <- merge_union(e1, e2, method="exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    }
  }
}

#' @describeIn xor [bitwhich()] method for [` == `][base::Comparison]
#' @export
`==.bitwhich` <- function(e1, e2) {
  e1 <- as.bitwhich(e1)
  e2 <- as.bitwhich(e2)
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bitwhich())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  p <- c(sum(e1), sum(e2))
  if (p[1] == 0)
    return(!e2)
  if (p[1] == n[1])
    return(e2)
  if (p[2] == 0)
    return(!e1)
  if (p[2] == n[2])
    return(e1)
  #negative <- p>(n %/% 2L)
  negative <- c(unclass(e1)[1] < 0, unclass(e2)[1] < 0)
  if (negative[1]) {
    if (negative[2]) {
      ret <- merge_symdiff(e1, e2, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    } else {
      ret <- merge_symdiff(e1, e2, revx=TRUE, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    }
  } else {
    # nolint next: unnecessary_nesting_linter. Good parallelism.
    if (negative[2]) {
      ret <- merge_symdiff(e1, e2, revy=TRUE, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    } else {
      ret <- merge_symdiff(e1, e2, revx=TRUE, revy=TRUE, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    }
  }
}

#' @describeIn xor [bitwhich()] method for [` != `][base::Comparison]
#' @export
`!=.bitwhich` <- function(e1, e2) {
  e1 <- as.bitwhich(e1)
  e2 <- as.bitwhich(e2)
  n <- c(length(e1), length(e2))
  if (any(n == 0L))
    return(bitwhich())
  if (n[1] != n[2])
    stop("length(e1) != length(e2)")
  p <- c(sum(e1), sum(e2))
  if (p[1] == 0)
    return(e2)
  if (p[1] == n[1])
    return(!e2)
  if (p[2] == 0)
    return(e1)
  if (p[2] == n[2])
    return(!e1)
  #negative <- p>(n %/% 2L)
  negative <- c(unclass(e1)[1] < 0, unclass(e2)[1] < 0)
  if (negative[1]) {
    if (negative[2]) {
      ret <- merge_symdiff(e1, e2, revx=TRUE, revy=TRUE, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    } else {
      ret <- merge_symdiff(e1, e2, revy=TRUE, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    }
  } else {
    # nolint next: unnecessary_nesting_linter. Good parallelism.
    if (negative[2]) {
      ret <- merge_symdiff(e1, e2, revx=TRUE, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=n[1] - length(ret))
    } else {
      ret <- merge_symdiff(e1, e2, method = "exact")
      bitwhich(maxindex=n[1], ret, poslength=length(ret))
    }
  }
}

#' @describeIn xor [bitwhich()] method for `xor()`
#' @export
xor.bitwhich <- function(x, y) x != y

booltype_binop <- function(e1, e2, op_lgl, op_bit, op_bw) {
  if (inherits(e1, "bit") && inherits(e2, "bit")) {
    fn <- op_bit
  } else if (inherits(e1, "bitwhich") && inherits(e2, "bitwhich")) {
    fn <- op_bw
  } else {
    # align booltype between logical and bitwhich
    b1 <- booltype(e1)
    b2 <- booltype(e2)
    b <- min(max(booltypes[["logical"]], min(b1, b2)), booltypes[["bitwhich"]])
    e1 <- as.booltype(e1, b)
    e2 <- as.booltype(e2, b)
    fn <- switch(as.character(b),
      logical = op_lgl,
      bit = op_bit,
      bitwhich = op_bw
    )
  }
  # align length
  n1 <- length(e1)
  n2 <- length(e2)
  if (n1 != n2 && n1 && n2) {
    if (n1 < n2) {
      if (n2 %% n1)
        warning("longer object length is not a multiple of shorter object length")
      e1 <- rep_len(e1, n2)
    } else {
      if (n1 %% n2)
        warning("longer object length is not a multiple of shorter object length")
      e2 <- rep_len(e2, n1)
    }
  }
  fn(e1, e2)
}

#' @describeIn xor [booltype()] method for [`&`][base::Logic]
#' @export &.booltype
#' @export
`&.booltype` <- function(e1, e2) {
  booltype_binop(e1, e2, `&`, `&.bit`, `&.bitwhich`)
}

#' @describeIn xor [booltype()] method for [`|`][base::Logic]
#' @export |.booltype
#' @export
`|.booltype` <- function(e1, e2) {
  booltype_binop(e1, e2, `|`, `|.bit`, `|.bitwhich`)
}

#' @describeIn xor [booltype()] method for [` == `][base::Comparison]
#' @export ==.booltype
#' @export
`==.booltype` <- function(e1, e2) {
  booltype_binop(e1, e2, `==`, `==.bit`, `==.bitwhich`)
}

#' @describeIn xor [booltype()] method for [` != `][base::Comparison]
#' @export !=.booltype
#' @export
`!=.booltype` <- function(e1, e2) {
  booltype_binop(e1, e2, `!=`, `!=.bit`, `!=.bitwhich`)
}

#' @describeIn xor [booltype()] method for `xor()`
#' @export xor.booltype
#' @export
xor.booltype <- function(x, y) {
  booltype_binop(x, y, `!=`, `!=.bit`, `!=.bitwhich`)
}



#' Summaries of boolean vectors
#'
#' Fast aggregation functions for [booltype()] vectors, namely [all()], [any()],
#'   [anyNA()], [min()], [max()], [range()], [sum()] and [summary()].
# TODO(#139): simplify once summary.bitwhich() (#134), summary.which(), and *.ri() support range=
#' Most boolean summaries (except `anyNA`, because the generic does not allow it) have an
#'   optional `range` argument to restrict the range of evaluation for `bit`, `bitwhich`,
#'   and `which` objects; note that `summary.bitwhich` and `summary.which` ignore `range`,
#'   and `sum.ri`, `min.ri`, `max.ri`, `range.ri`, and `summary.ri` do not accept `range`.
#' Note that the boolean summaries have meaning and return values differing from logical
#'   aggregation functions: they treat `NA` as `FALSE`, `min`, `max` and `range` give the
#'   minimum and maximum positions of `TRUE`, `summary` returns counts of `FALSE`,  `TRUE`
#'   and the `range`.
#' Note that you can force the boolean interpretation by calling the booltype method
#'   explicitly on any [`booltypes`][booltypes] input, e.g. `min.booltype()`, see the
#'   examples.
#'
#' Summaries of [bit()] vectors are quite fast because we use a double loop that fixes
#'   each word in a processor register.  Furthermore we break out of looping as soon
#'   as possible. Summaries of [bitwhich()] vectors are even faster, if the selection is
#'   very skewed.
#'
#' @name Summaries
#' @param x an object of class `bit`, `bitwhich`, `which`, `ri`, or `booltype` (or any
#'   vector when calling `*.booltype()` directly)
#' @param object an object of class `bit`, `bitwhich`, `which`, `ri`, or `booltype`
#' @param range a [ri()] or an integer vector of length == 2 giving a
#' range restriction for chunked processing
#' @param recursive formally required but not used
#' @param ... formally required but not used
#' @return
#'  - `all`, `any`, and `anyNA` return a logical scalar (`anyNA` is always `FALSE` for
#'    `bit`, `bitwhich`, `which`, and `ri`);
#'  - `sum` returns an integer count of `TRUE` elements;
#'  - `min` and `max` return the integer position of the first or last `TRUE` element (or
#'    `NA_integer_` if none);
#'  - `range` returns a two-element integer vector `c(min, max)` (or
#'    `c(NA_integer_, NA_integer_)` if none);
#'  - `summary` returns a named four-element integer vector with elements `FALSE`, `TRUE`,
#'    `Min.`, and `Max.`.
#' @author Jens Oehlschlägel
#' @seealso [length()]
#' @keywords classes logic
#' @examples
#'
#'   l <- c(NA, FALSE, TRUE)
#'   b <- as.bit(l)
#'
#'   all(l)
#'   all(b)
#'   all(b, range=c(3, 3))
#'   all.booltype(l, range=c(3, 3))
#'
#'   min(l)
#'   min(b)
#'
#'   sum(l)
#'   sum(b)
#'
#'   summary(l)
#'   summary(b)
#'   summary.booltype(l)
NULL

bit_range <- function(range, maxindex) {
  if (is.null(range)) {
    return(c(1L, maxindex))
  }
  range <- as.integer(range[1:2])
  if (
    anyNA(range) || range[1L] < 1L || range[1L] > range[2L] ||
      (!is.na(maxindex) && range[2L] > maxindex)
  ) {
    stop("illegal range")
  }
  range
}

#' @rdname Summaries
#' @export
all.bit <- function(x, range=NULL, ...) {
  range <- bit_range(range, length(x))
  .Call(C_R_bit_all, x, range)
}

#' @rdname Summaries
#' @export
any.bit <- function(x, range=NULL, ...) {
  range <- bit_range(range, length(x))
  .Call(C_R_bit_any, x, range)
}

#' @rdname Summaries
#' @export
anyNA.bit <- function(x, recursive = FALSE) FALSE

#' @rdname Summaries
#' @export
sum.bit <- function(x, range=NULL, ...) {
  n <- length(x)
  if (n == 0L) return(0L)
  range <- bit_range(range, n)
  .Call(C_R_bit_sum, x, range)
}

#' @rdname Summaries
#' @export
min.bit <- function(x, range=NULL, ...) {
  range <- bit_range(range, length(x))
  .Call(C_R_bit_min, x, range)
}

#' @rdname Summaries
#' @export
max.bit <- function(x, range=NULL, ...) {
  range <- bit_range(range, length(x))
  .Call(C_R_bit_max, x, range)
}

#' @rdname Summaries
#' @export
range.bit <- function(x, range=NULL, ...) {
  range <- bit_range(range, length(x))
  ret <- integer(2)
  ret[1] <- .Call(C_R_bit_min, x, range)
  if (is.na(ret[1]))
    ret[2] <- NA_integer_
  else
    ret[2] <- .Call(C_R_bit_max, x, range)
  ret
}

#' @rdname Summaries
#' @export
summary.bit <- function(object, range=NULL, ...) {
  n <- length(object)
  if (is.null(range)) {
    s <- sum(object)
    r <- range(object)
    range <- c(1L, n)
  } else {
    range <- bit_range(range, n)
    s <- sum(object, range=range)
    r <- range(object, range=range)
  }
  c(`FALSE`=range[2] - range[1] + 1L - s, `TRUE`=s, Min.=r[1], Max.=r[2])
}

#' @rdname Summaries
#' @export
all.bitwhich <- function(x, range=NULL, ...) {
  if (is.null(range)) return(attr(x, "poslength") == attr(x, "maxindex"))
  y <- bitwhich_representation(x)
  range <- bit_range(range, attr(x, "maxindex"))
  if (is.logical(y)) {
    if (y)
      TRUE
    else
      FALSE
  } else if (y < 0) {
    .Call(C_R_merge_rangesum, range, x, TRUE) == 0L
  } else {
    .Call(C_R_merge_rangesum, range, x, FALSE) == (range[2L] - range[1L] + 1L)
  }
}

#' @rdname Summaries
#' @export
any.bitwhich <- function(x, range=NULL, ...) {
  if (is.null(range)) return(attr(x, "poslength") > 0L)
  y <- bitwhich_representation(x)
  range <- bit_range(range, attr(x, "maxindex"))
  if (is.logical(y)) {
    if (y)
      TRUE
    else
      FALSE
  } else if (y < 0) {
    .Call(C_R_merge_rangesum, range, x, TRUE) < (range[2L] - range[1L] + 1L)
  } else {
    .Call(C_R_merge_rangesum, range, x, FALSE) > 0L
  }
}

#' @rdname Summaries
#' @export
anyNA.bitwhich <- function(x, recursive = FALSE) FALSE

#' @rdname Summaries
#' @export
sum.bitwhich <- function(x, range=NULL, ...) {
  if (is.null(range)) return(attr(x, "poslength"))
  y <- bitwhich_representation(x)
  range <- bit_range(range, attr(x, "maxindex"))
  if (is.logical(y)) {
    if (y)
      range[2L] - range[1L] + 1L
    else
      0L
  } else if (y < 0) {
    (range[2L] - range[1L] + 1L) - .Call(C_R_merge_rangesum, range, x, TRUE)
  } else {
    .Call(C_R_merge_rangesum, range, x, FALSE)
  }
}

#' @rdname Summaries
#' @export
min.bitwhich <- function(x, range=NULL, ...) {
  if (!is.null(range))
    range <- bit_range(range, attr(x, "maxindex"))
  y <- bitwhich_representation(x)
  if (is.logical(y)) {
    if (!length(y) || !y)
      return(NA_integer_)
    return(range[1L] %||% 1L)
  }
  if (y < 0L)
    return(merge_firstnotin(range %||% c(1L, length(x)), x, revy=TRUE))
  if (is.null(range))
    return(merge_first(x))
  merge_firstin(range, x)
}

#' @rdname Summaries
#' @export
max.bitwhich <- function(x, range=NULL, ...) {
  if (!is.null(range))
    range <- bit_range(range, attr(x, "maxindex"))
  y <- bitwhich_representation(x)
  if (is.logical(y)) {
    if (!length(y) || !y)
      return(NA_integer_)
    return(range[2L] %||% length(x))
  }
  if (y < 0L)
    return(merge_lastnotin(range %||% c(1L, length(x)), x, revy=TRUE))
  if (is.null(range))
    return(merge_last(x))
  merge_lastin(range, x)
}

#' @rdname Summaries
#' @export
range.bitwhich <- function(x, range=NULL, ...) {
  c(min(x, range=range, ...), max(x, range=range, ...))
}

#' @rdname Summaries
#' @export
summary.bitwhich <- function(object, range=NULL, ...) {
  if (is.null(range)) {
    n <- attr(object, "maxindex")
  } else {
    range <- bit_range(range, attr(object, "maxindex"))
    n <- range[2L] - range[1L] + 1L
  }
  p <- sum(object, range=range)
  r <- range(object, range=range)
  c(`FALSE`=n - p, `TRUE`=p, Min.=r[1L], Max.=r[2L])
}

#' @rdname Summaries
#' @export
all.which <- function(x, range=NULL, ...) {
  if (is.null(range)) return(length(x) == attr(x, "maxindex"))
  range <- bit_range(range, attr(x, "maxindex"))
  .Call(C_R_merge_rangesum, range, x, FALSE) == (range[2L] - range[1L] + 1L)
}

#' @rdname Summaries
#' @export
any.which <- function(x, range=NULL, ...) {
  if (is.null(range)) return(length(x) > 0L)
  range <- bit_range(range, attr(x, "maxindex"))
  .Call(C_R_merge_rangesum, range, x, FALSE) > 0L
}

#' @rdname Summaries
#' @export
anyNA.which <- function(x, recursive = FALSE) FALSE

#' @rdname Summaries
#' @export
sum.which <- function(x, range=NULL, ...) {
  if (is.null(range)) return(length(x))
  range <- bit_range(range, attr(x, "maxindex"))
  .Call(C_R_merge_rangesum, range, x, FALSE)
}

#' @rdname Summaries
#' @export
min.which <- function(x, range=NULL, ...) {
  if (is.null(range)) return(merge_first(x))
  range <- bit_range(range, attr(x, "maxindex"))
  merge_firstin(range, x)
}

#' @rdname Summaries
#' @export
max.which <- function(x, range=NULL, ...) {
  if (is.null(range)) return(merge_last(x))
  range <- bit_range(range, attr(x, "maxindex"))
  merge_lastin(range, x)
}

#' @rdname Summaries
#' @export
range.which <- function(x, range=NULL, ...) {
  c(min(x, range=range, ...), max(x, range=range, ...))
}

#' @rdname Summaries
#' @export
summary.which <- function(object, range=NULL, ...) {
  if (is.null(range)) {
    n <- as.integer(attr(object, "maxindex"))
  } else {
    range <- bit_range(range, attr(object, "maxindex"))
    n <- range[2L] - range[1L] + 1L
  }
  p <- sum(object, range=range)
  r <- range(object, range=range)
  c(`FALSE`=n - p, `TRUE`=p, Min.=r[1L], Max.=r[2L])
}

#' @rdname Summaries
#' @export all.booltype
#' @export
all.booltype <- function(x, range=NULL, ...) {
  switch(as.character(booltype(x)),
    nobool=all.bit(as.bit(x), range=range, ...),
    logical=all.bit(as.bit(x), range=range, ...),
    bit=all.bit(x, range=range, ...),
    bitwhich=all.bitwhich(x, range=range, ...),
    which=all.which(x, range=range, ...),
    ri=all.ri(x, range=range, ...)
  )
}

#' @rdname Summaries
#' @export any.booltype
#' @export
any.booltype <- function(x, range=NULL, ...) {
  switch(as.character(booltype(x)),
    nobool=any.bit(as.bit(x), range=range, ...),
    logical=any.bit(as.bit(x), range=range, ...),
    bit=any.bit(x, range=range, ...),
    bitwhich=any.bitwhich(x, range=range, ...),
    which=any.which(x, range=range, ...),
    ri=any.ri(x, range=range, ...)
  )
}

#' @rdname Summaries
#' @export anyNA.booltype
#' @export
anyNA.booltype <- function(x, ...) {
  switch(as.character(booltype(x)),
    nobool=anyNA.bit(as.bit(x), ...),
    logical=anyNA.bit(as.bit(x), ...),
    bit=anyNA.bit(x, ...),
    bitwhich=anyNA.bitwhich(x, ...),
    which=anyNA.which(x, ...),
    ri=anyNA.ri(x, ...)
  )
}


#' @rdname Summaries
#' @export sum.booltype
#' @export
sum.booltype <- function(x, range=NULL, ...) {
  switch(as.character(booltype(x)),
    nobool=sum.bit(as.bit(x), range=range, ...),
    logical=sum.bit(as.bit(x), range=range, ...),
    bit=sum.bit(x, range=range, ...),
    bitwhich=sum.bitwhich(x, range=range, ...),
    which=sum.which(x, range=range, ...),
    ri=sum.ri(x, range=range, ...)
  )
}

#' @rdname Summaries
#' @export min.booltype
#' @export
min.booltype <- function(x, range=NULL, ...) {
  switch(as.character(booltype(x)),
    nobool=min.bit(as.bit(x), range=range, ...),
    logical=min.bit(as.bit(x), range=range, ...),
    bit=min.bit(x, range=range, ...),
    bitwhich=min.bitwhich(x, range=range, ...),
    which=min.which(x, range=range, ...),
    ri=min.ri(x, range=range, ...)
  )
}

#' @rdname Summaries
#' @export max.booltype
#' @export
max.booltype <- function(x, range=NULL, ...) {
  switch(as.character(booltype(x)),
    nobool=max.bit(as.bit(x), range=range, ...),
    logical=max.bit(as.bit(x), range=range, ...),
    bit=max.bit(x, range=range, ...),
    bitwhich=max.bitwhich(x, range=range, ...),
    which=max.which(x, range=range, ...),
    ri=max.ri(x, range=range, ...)
  )
}

#' @rdname Summaries
#' @export range.booltype
#' @export
range.booltype <- function(x, range=NULL, ...) {
  switch(as.character(booltype(x)),
    nobool=range.bit(as.bit(x), range=range, ...),
    logical=range.bit(as.bit(x), range=range, ...),
    bit=range.bit(x, range=range, ...),
    bitwhich=range.bitwhich(x, range=range, ...),
    which=range.which(x, range=range, ...),
    ri=range.ri(x, range=range, ...)
  )
}

#' @rdname Summaries
#' @export summary.booltype
#' @export
summary.booltype <- function(object, range=NULL, ...) {
  switch(as.character(booltype(object)),
    nobool=summary.bit(as.bit(object), range=range, ...),
    logical=summary.bit(as.bit(object), range=range, ...),
    bit=summary.bit(object, range=range, ...),
    bitwhich=summary.bitwhich(object, range=range, ...),
    which=summary.which(object, range=range, ...),
    ri=summary.ri(object, range=range, ...)
  )
}


#' Extract or replace part of a boolean vector
#'
#' Operators acting on [bit()] or [bitwhich()] objects to extract or replace parts.
#'
#' The typical usecase for '[' and '[<-' is subscripting with positive integers,
#' negative integers are allowed but slower,
#' as logical subscripts only scalars are allowed.
#' For [bit()] objects, the subscript can also be a [bit()] or [bitwhich()] object (for
#' [bitwhich()] objects, convert with [as.which()] or `unclass()` instead).
#' Also [ri()] can be used as subscript.
#'
#' Extracting from [bit()] and [bitwhich()] is faster than from [logical()] if positive
#'   integer subscripts are used. Negative subscripts are handled directly after sorting
#'   (for [bit()]) or via set operations (for [bitwhich()]).
#'
#' @name Extract
#' @param x a [bit()] or [bitwhich()] object
#' @param i preferably a positive integer subscript or a [ri()], see text
#' @param value new logical or integer values
#' @return The extractors `[[` and `[` return a logical scalar or
#' vector.  The replacement functions return an object of `class(x)`.
#' @author Jens Oehlschlägel
#' @seealso [bit()], [`Extract`][base::Extract]
#' @keywords classes logic
#' @examples
#'
#'   x <- as.bit(c(FALSE, NA, TRUE))
#'   x[] <- c(FALSE, NA, TRUE)
#'   x[1:2]
#'   x[-3]
#'   x[ri(1, 2)]
#'   x[as.bitwhich(c(TRUE, TRUE, FALSE))]
#'   x[[1]]
#'   x[] <- TRUE
#'   x[1:2] <- FALSE
#'   x[[1]] <- TRUE
#'
NULL

#' @rdname Extract
#' @export
`[[.bit` <- function(x, i) {
  if (length(i) != 1L)
    stop("subscript length not 1")
  if (!is.numeric(i))
    stop("subscript must be positive integer (or double) within length")
  i <- as.integer(i)
  if (is.na(i) || i < 1L || i > length(x))
    stop("subscript must be positive integer (or double) within length")
  ret <- .Call(C_R_bit_extract, x, i)
  setattr(ret, "vmode", "boolean")
  ret
}

#' @rdname Extract
#' @export
`[[<-.bit` <- function(x, i, value) {
  if (length(i) != 1L)
    stop("subscript length not 1")
  if (length(value) != 1)
    stop("value length not 1")
  if (!is.numeric(i))
    stop("subscript must be positive integer (or double) within length")
  i <- as.integer(i)
  if (is.na(i) || i < 1L)
    stop("subscript must be positive integer (or double)")
  if ((mi <- max(i)) > length(x))
    length(x) <- mi
  value <- as.logical(value)
  .Call(C_R_bit_replace, x, i, value)
}

#' @rdname Extract
#' @export
`[.bit` <- function(x, i) {
  nx <- length(x)
  if (missing(i)) {
    ret <- logical(nx)
    .Call(C_R_bit_get_logical, x, ret, range=c(1L, nx))
  } else {
    if (inherits(i, "bit")) {
      i <- as.bitwhich(i)
    }
    if (inherits(i, "bitwhich")) {
      i <- unclass(i)
    }
    if (is.numeric(i)) {
      ret <- extract_bit_by_index(x, i, nx)
    } else if (is.logical(i)) {
      ret <- extract_bit_by_filter(x, i, nx)
    } else {
      stop("subscript must be ri or integer (or double) or  TRUE (or missing) or FALSE")
    }
  }
  setattr(ret, "vmode", "boolean")
  ret
}

extract_bit_by_index <- function(x, i, nx) {
  if (inherits(i, "ri")) {
    if (i[1L] < 1L || i[2L] > nx)
      stop("illegal range index 'ri'")
    ret <- logical(i[2] - i[1] + 1L)
    .Call(C_R_bit_get_logical, x, ret, range=i)
    return(ret)
  }

  i <- as.integer(i)
  r <- range_na(i)
  if (!is.na(r[1L]) && r[1L] < 0L) {
    # check for positive or NA mixed with negative
    if (r[2L] > 0L || r[3L] > 0L)
      stop("only 0's may be mixed with negative subscripts")
    isasc <- intisasc(i, na.method = "none") # NAs checked already, early terminate on FALSE
    if (!isasc) {
      if ((length(i) / (r[2L] - r[1L])) < 0.05)
        i <- sort.int(i, method="quick")
      else
        i <- bit_sort_unique(i)
    }
  } # is positive (or empty/all-NA), hence no sorting
  .Call(C_R_bit_extract, x, i)
}

extract_bit_by_filter <- function(x, i, nx) {
  if (length(i) == 0L) {
    return(logical())
  }
  if (length(i) != 1L || is.na(i)) {
    stop("only scalar TRUE or FALSE allowed")
  }
  if (!i) {
    return(logical())
  }
  ret <- logical(nx)
  .Call(C_R_bit_get_logical, x, ret, range=c(1L, nx))
  ret
}

#' @rdname Extract
#' @export
`[<-.bit` <- function(x, i, value) {
  nx <- length(x)
  value <- as.logical(value)
  nv <- length(value)
  if (missing(i))
    i <- TRUE
  if (inherits(i, "bit")) {
    i <- as.bitwhich(i)
  }
  if (inherits(i, "bitwhich")) {
    i <- unclass(i)
  }
  if (is.logical(i)) {
    return(replace_bit_by_filter(x, i, value, nx, nv))
  }
  if (is.numeric(i)) {
    return(replace_bit_by_index(x, i, value, nx, nv))
  }
  stop("subscript must be integer (or double) or ri or bitwhich or TRUE or FALSE or missing")
}

replace_bit_by_filter <- function(x, i, value, nx, nv) {
  if (length(i) != 1L || is.na(i))
    stop("logical only scalar TRUE or FALSE allowed")
  if (!i)
    return(x)
  if (nv == 0L)
    stop("replacement has length zero")
  if (nx %% nv)
    warning("number of items to replace is not a multiple of replacement length")
  .Call(C_R_bit_set_logical, x, value, range=c(1L, nx))
}

replace_bit_by_index <- function(x, i, value, nx, nv) {
  if (inherits(i, "ri")) {
    if (i[1] < 1L)
      stop("illegal range index 'ri'") # nocov
    if (i[2] > nx)
      length(x) <- i[2]
    ni <- i[2] - i[1] + 1L
    if (nv == 0L)
      stop("replacement has length zero")
    if (ni %% nv)
      warning("number of items to replace is not a multiple of replacement length")
    return(.Call(C_R_bit_set_logical, x, value, range=i))
  }
  if (inherits(i, "which")) {
    ni <- length(i)
    if (ni && i[ni] > nx)
      length(x) <- i[ni]
  } else {
    i <- range_nanozero(as.integer(i))
    r <- getsetattr(i, "range_na", NULL)
    ni <- length(i)
    if (ni) {
      if (r[3] > 0L)
        stop("NAs are not allowed in subscripted assignments")
      if (r[1] > 0L) {
        if (r[2] > nx)
          length(x) <- r[2]
      } else {
        if (r[2] > 0L)
          stop("only 0's may be mixed with negative subscripts")
        # R_bit_replace expects sorted i if i is negative
        i <- bit_sort_unique(i, range_na = r)
        i <- i[i >= -nx]
        if (!length(i)) {
          if (!nx)
            return(x)
          return(replace_bit_by_filter(x, i=TRUE, value, nx, nv))
        }
        ni <- nx - length(i)
      }
    }
  }
  if (nv != ni) {
    if (nv == 0L)
      stop("replacement has length zero")
    if (ni %% nv)
      warning("number of items to replace is not a multiple of replacement length")
  }
  .Call(C_R_bit_replace, x, i, value)
}


#' Check existence of integers in table
#'
#' If the table is sorted, this can be much faster than [`%in%`][base::match]
#'
#' @param x a vector of integer
#' @param table a [bitwhich()] object or a vector of integer
#' @param is.unsorted logical telling the function whether the table is (un)sorted. With
#'   the default `NULL` `FALSE` is assumed for [bitwhich()] tables, otherwise `TRUE`
#'
#' @return logical vector
#' @seealso [`%in%`][base::match]
#'
#' @examples
#' x <- bitwhich(100)
#' x[3] <- TRUE
#' in.bitwhich(c(NA, 2, 3), x)
#' @export
in.bitwhich <- function(x, table, is.unsorted=NULL) {
  x <- as.integer(x)
  is_bw <- is.bitwhich(table)
  if (is.logical(table)) {
    if (length(table) && table) {
      !is.na(x) & 1L <= x & x <= length(table)
    } else {
      rep(FALSE, length(x))
    }
  } else if (length(table) == 0L) {
    rep(FALSE, length(x))
  } else {
    y <- bitwhich_representation(table)
    if (is.null(is.unsorted)) {
      is.unsorted <- !is_bw
    }
    use_match <- is.unsorted || (length(x) > 1L && !intisasc(x, na.method = "none"))
    if (use_match) {
      tbl <- if (is_bw) unclass(table) else table
      ret <- if (y[1L] > 0L) !is.na(match(x, tbl)) else is.na(match(-x, tbl))
    } else if (y[1L] > 0L) {
      ret <- merge_in(x, table)
    } else {
      ret <- merge_notin(x, table, revy=TRUE)
    }
    if (is_bw && y[1L] < 0L) {
      ret <- ret & !is.na(x) & 1L <= x & x <= length(table)
    }
    ret
  }
}


#' @rdname Extract
#' @export
`[[.bitwhich` <- function(x, i) {
  if (length(i) != 1L)
    stop("subscript length not 1")
  if (!is.numeric(i))
    stop("subscript must be positive integer (or double) within length")
  i <- as.integer(i)
  if (is.na(i) || i < 1L || i > length(x))
    stop("subscript must be positive integer (or double) within length")
  y <- bitwhich_representation(x)
  if (is.logical(y))
    ret <- as.vector(x)
  else
    ret <- in.bitwhich(i, x)
  setattr(ret, "vmode", "boolean")
  ret
}

#' @rdname Extract
#' @export
`[[<-.bitwhich` <- function(x, i, value) {
  if (length(i) != 1L)
    stop("subscript length not 1")
  if (length(value) != 1L)
    stop("value length not 1")
  value <- as.logical(value)
  if (is.na(value))
    value <- FALSE
  n <- length(x)
  if (i > n)
    warning("increasing length of bitwhich, which has non-standard semantics")
  if (!is.numeric(i))
    stop("subscript must be positive integer (or double) within length")
  i <- as.integer(i)
  if (is.na(i) || i < 1L || i > .Machine$integer.max)
    stop("subscript must be positive integer (or double)")
  y <- bitwhich_representation(x)
  if (is.logical(y)) {
    if (length(y)) {
      if (value == y) {
        if (i > n)
          length(x) <- i
        return(x)
      } else if (value) {
        ret <- bitwhich(max(n, i), i, poslength=1L)
      } else {
        new_n <- max(n, i)
        ret <- bitwhich(new_n, -i, poslength=new_n - 1L)
      }
    } else if (value) {
      ret <- bitwhich(i, i, poslength=1L)
    } else {
      ret <- bitwhich(i, FALSE)
    }
  } else {
    if (i > n) {
      n <- i
      length(x) <- i
    }
    oldvalue <- in.bitwhich(i, x)
    if (value == oldvalue)
      return(x)
    if (value == (y > 0)) {
      ret <-
        bitwhich(n, merge_union(x, y * i, method = "all"), poslength=attr(x, "poslength") + y)
    } else {
      ret <-
        bitwhich(n, merge_setdiff(x, y * i, method = "exact"), poslength=attr(x, "poslength") - y)
    }
  }
  a <- attributes(x)
  a$maxindex <- attr(ret, "maxindex")
  a$poslength <- attr(ret, "poslength")
  setattributes(ret, a)
  ret
}


#' @rdname Extract
#' @export
`[.bitwhich` <- function(x, i) {
  nx <- length(x)
  if (missing(i)) {
    ret <- as.logical(x)
  } else {
    if (inherits(i, "bit"))
      stop("please use as.which(bit) for subscripting with bit")
    if (inherits(i, "bitwhich"))
      stop("please use unclass(bitwhich) or as.which(bitwhich) to clarify what you want")
    if (length(i) == 0) {
      ret <- logical()
    } else if (is.logical(i)) {
      if (length(i) != 1L || is.na(i))
        stop("only scalar TRUE or FALSE allowed")
      if (i) {
        ret <- as.logical(x)
      } else {
        ret <- logical()
      }
    } else if (is.numeric(i)) {
      if (inherits(i, "ri")) {
        if (i[1] < 1L || i[2] > nx)
          stop("illegal range index 'ri'")
        if (is.logical(x)) {
          ret <- rep(copy_vector(x), i[2] - i[1] + 1L)
        } else {
          #y <- unclass(x)
          y <- bitwhich_representation(x)
          if (y[1] > 0L) {
            #ret <- rep(FALSE, i[2]-i[1] + 1L)
            #ret[y[i[1] <= y & y <= i[2]] - i[1] + 1L] <- TRUE
            ret <- merge_rangein(c(i[1], i[2]), x)
          } else {
            # ret <- rep(TRUE, i[2]-i[1] + 1L)
            # ret[-y[(-i[1]) >= y & y >= (-i[2])] - i[1] + 1L] <- FALSE
            ret <- merge_rangenotin(c(i[1], i[2]), x, revy=TRUE)
          }
        }
      } else {
        ret <- extract_bitwhich_by_index(x, i, nx)
      }
    } else {
      stop("subscript must be integer (or double) or ri or bitwhich or TRUE or FALSE or missing")
    }
  }
  setattr(ret, "vmode", "boolean")
  ret
}

extract_bitwhich_by_index <- function(x, i, nx) {
  i <- range_nanozero(as.integer(i))
  r <- getsetattr(i, "range_na", NULL)
  n <- length(i)
  if (r[3L] == n)
    return(rep(NA, n))
  if (r[1L] < 0L) {
    if (r[2L] > 0L || r[3L] > 0L)
      stop("only 0's may be mixed with negative subscripts")
    return(extract_bitwhich_negative(x, i, nx, r[1L]))
  }
  if (nx == 0L)
    return(rep(NA, n))
  ret <- if (is.logical(x)) rep(copy_vector(x), n) else in.bitwhich(i, x)
  if (r[3L] > 0L || r[2L] > nx)
    ret[is.na(i) | i > nx] <- NA
  ret
}

extract_bitwhich_negative <- function(x, i, nx, min_i) {
  if (nx == 0L)
    return(logical())
  if (min_i < -nx) {
    i <- i[i >= -nx]
    if (length(i) == 0L)
      return(as.logical(x))
  }
  if (!intisasc(i, na.method = "none"))
    i <- sort.int(i, method = "radix")
  excl <- merge_unique(i)
  out_len <- nx - length(excl)
  if (out_len == 0L)
    return(logical())
  if (is.logical(x))
    return(rep(copy_vector(x), out_len))
  pos_excl <- merge_rev(excl)
  positive <- bitwhich_representation(x) > 0L
  ret <- if (positive) logical(out_len) else rep(TRUE, out_len)
  keep <- merge_setdiff(x, excl, revx = !positive, revy = TRUE, method = "exact")
  if (length(keep))
    ret[keep - findInterval(keep, pos_excl)] <- positive
  ret
}


#' @rdname Extract
#' @export
`[<-.bitwhich` <- function(x, i, value) {
  nx <- length(x)
  value <- as.logical(value)
  if (anyNA(value))
    value[is.na(value)] <- FALSE
  nv <- length(value)
  if (missing(i))
    i <- TRUE
  if (inherits(i, "bit"))
    stop("please use as.which(bit) for subscripting with bit")
  if (inherits(i, "bitwhich"))
    stop("please use unclass(bitwhich) or as.which(bitwhich) to clarify what you want")
  if (!length(i)) return(x)
  if (is.logical(i)) {
    return(replace_bitwhich_by_filter(x, i, value, nx, nv))
  }
  if (is.numeric(i)) {
    return(replace_bitwhich_by_index(x, i, value, nx, nv))
  }
  stop("subscript must be integer (or double) or ri or bitwhich or TRUE or FALSE or missing")
}

finalize_bitwhich_replace <- function(x, ret) {
  a <- attributes(x)
  a$maxindex <- attr(ret, "maxindex")
  a$poslength <- sum(ret)
  setattributes(ret, a)
  ret
}

replace_bitwhich_by_filter <- function(x, i, value, nx, nv) {
  if (length(i) != 1L || is.na(i))
    stop("logical only scalar TRUE or FALSE allowed")
  if (!i)
    return(x)
  if (nv == 1L) {
    ret <- bitwhich(nx, value)
  } else {
    b <- as.bit(value)
    if (nv == nx) {
      ret <- as.bitwhich(b)
    } else {
      if (nv == 0L)
        stop("replacement has length zero")
      if (nx %% nv)
        warning("number of items to replace is not a multiple of replacement length")
      ret <- as.bitwhich(rep_len(b, nx))
    }
  }
  finalize_bitwhich_replace(x, ret)
}

replace_bitwhich_by_index <- function(x, i, value, nx, nv) {
  if (nv > 1L) {
    b <- as.bit(x)
    b[i] <- value
    return(finalize_bitwhich_replace(x, as.bitwhich(b)))
  }
  if (inherits(i, "ri")) {
    if (i[1] < 1L)
      stop("illegal range index 'ri'") # nocov
    biggest_mentioned_index <- max(abs(i[1:2]))
    i <- i[1]:i[2]
    ni <- length(i)
  } else if (inherits(i, "which")) {
    ni <- length(i)
    biggest_mentioned_index <- i[ni]
  } else {
    i <- range_nanozero(as.integer(i))
    r <- getsetattr(i, "range_na", NULL)
    if (!length(i)) {
      return(x)
    }
    if (r[3] > 0L)
      stop("NAs are not allowed in subscripted assignments")
    if (r[1] > 0L) {
      # since value is a scalar removing duplicates does not harm and speeds up
      i <- bit_sort_unique(i, range_na = r)
      ni <- length(i)
      biggest_mentioned_index <- r[2L]
    } else {
      if (r[2] > 0L)
        stop("only 0's may be mixed with negative subscripts")
      i <- bit_sort_unique(i, range_na = r)
      i <- i[i >= -nx]
      if (!length(i)) {
        if (!nx)
          return(x)
        return(replace_bitwhich_by_filter(x, i=TRUE, value, nx, nv))
      }
      ni <- nx - length(i)
      biggest_mentioned_index <- nx
    }
  }
  if (!ni) {
    return(x)
  }
  if (nv == 0L)
    stop("replacement has length zero")
  if (biggest_mentioned_index > nx) {
    length(x) <- biggest_mentioned_index
    nx <- biggest_mentioned_index
  }
  y <- bitwhich_representation(x)
  if (is.logical(y) && value == y) {
    # assignment doesn't change anything
    return(x)
  }
  ret <- replace_bitwhich_scalar(x, i, value, nx, y)
  finalize_bitwhich_replace(x, ret)
}

replace_bitwhich_scalar <- function(x, i, value, nx, y) {
  if (is.logical(y)) {
    if (value) {
      # assignment has first inclusions
      poslength <- if (i[1] < 0) nx - length(i) else length(i)
      return(bitwhich(nx, i, poslength=poslength))
    }
    # assignment has first exclusions
    poslength <- if (i[1] < 0) length(i) else nx - length(i)
    return(bitwhich(nx, copy_vector(i, revx=TRUE), poslength=poslength))
  }
  if (y < 0) {
    # object maintains exclusions
    res <- if (value) {
      if (i[1] < 0) {
        merge_intersect(x, i, method="exact")
      } else {
        merge_setdiff(x, i, revy=TRUE, method="exact")
      }
    } else if (i[1] < 0) {
      merge_setdiff(i, x, revx=TRUE, revy=TRUE, method="exact")
    } else {
      merge_union(x, i, revy=TRUE, method="exact")
    }
  } else {
    # object maintains inclusions
    res <- if (value) {
      if (i[1] < 0) {
        merge_setdiff(i, x, revy=TRUE, method="exact")
      } else {
        merge_union(x, i, method="exact")
      }
    } else if (i[1] < 0) {
      merge_intersect(x, i, revy=TRUE, method="exact")
    } else {
      merge_setdiff(x, i, method="exact")
    }
  }
  bitwhich(nx, res, xempty=value, is.unsorted=FALSE, has.dup=FALSE)
}



#' Range index
#'
#' A range index can be used to extract or replace a continuous ascending part
#' of the data. It can be constructed with `ri(from, to, maxindex)` or with a
#' two-element vector `ri(c(from, to), maxindex = ...)`. `print.ri` prints a
#' summary of the range index and returns `x` invisibly.
#'
#' @param from first position (or a length-2 integer vector `c(from, to)` when `to` is
#'   `NULL`)
#' @param to last position (or `NULL` if `from` provides both endpoints)
#' @param x an object of class 'ri'
#' @param maxindex the maximal length of the object-to-be-subscripted (if
#' known)
#' @param ... further arguments
#' @return For `ri`, a three-element integer vector `c(from, to, maxindex)` with class
#'   `c("booltype", "ri")`. For `print.ri`, `x` invisibly.
#' @author Jens Oehlschlägel
#' @seealso [ff::as.hi()]
#' @keywords classes logic
#' @examples
#'
#'  bit(12)[ri(1, 6)]
#'
#' @export ri
ri <- function(from, to=NULL, maxindex=NA) {
  if (is.null(to)) {
    x <- as.integer(c(from, maxindex))
  } else {
    x <- as.integer(c(from, to, maxindex))
  }
  if (length(x) != 3)
    stop("range must have exactly three elements")
  if (is.na(x[[1L]]) || is.na(x[[2L]]))
    stop("lower and upper bound must not be NA")
  if (x[[1]] < 1L)
    stop("range must at least select one element")
  if (x[[1]] > x[[2]])
    stop("lower bound must be smaller or equal than upper bound")
  if (!is.na(x[[3]]) && x[[2]] > x[[3]])
    stop("lower and upper bound must be smaller or equal to maxindex")
  oldClass(x) <- c("booltype", "ri")
  x
}

#' @rdname ri
#' @export
print.ri <- function(x, ...) {
  cat("range index (ri) from", x[[1]], "to", x[[2]], "maxindex",  x[[3]], "\n")
  invisible(x)
}

#' @rdname length.bit
#' @export
length.ri <- function(x) x[[3]]

#' @rdname Summaries
#' @export
all.ri <- function(x, range=NULL, ...) {
  if (is.null(range)) {
    range[[1]] <- 1L
    range[[2]] <- x[[3]]
  }
  x[[1]] <= range[[1]] && x[[2]] >= range[[2]]
}

#' @rdname Summaries
#' @export
any.ri <- function(x, range=NULL, ...) {
  if (is.null(range))
    return(TRUE)
  x[[1]] <= range[[2]] && x[[2]] >= range[[1]]
}

#' @rdname Summaries
#' @export
anyNA.ri <- function(x, recursive = FALSE) FALSE

#' @rdname Summaries
#' @export
sum.ri <- function(x, ...) {
  if (any(names(match.call(expand.dots = TRUE)) == "range") && !is.null(list(...)$range))
    stop("parameter 'range' allowed only for 'bit' but not for 'ri'")
  x[[2]] - x[[1]] + 1L
}

#' @rdname Summaries
#' @export
min.ri <- function(x, ...) {
  if (any(names(match.call(expand.dots = TRUE)) == "range") && !is.null(list(...)$range))
    stop("parameter 'range' allowed only for 'bit' but not for 'ri'")
  x[[1]]
}

#' @rdname Summaries
#' @export
max.ri <- function(x, ...) {
  if (any(names(match.call(expand.dots = TRUE)) == "range") && !is.null(list(...)$range))
    stop("parameter 'range' allowed only for 'bit' but not for 'ri'")
  x[[2]]
}

#' @rdname Summaries
#' @export
range.ri <- function(x, ...) {
  if (any(names(match.call(expand.dots = TRUE)) == "range") && !is.null(list(...)$range))
    stop("parameter 'range' allowed only for 'bit' but not for 'ri'")
  x[1:2]
}

#' @rdname Summaries
#' @export
summary.ri <- function(object, ...) {
  if (any(names(match.call(expand.dots = TRUE)) == "range") && !is.null(list(...)$range))
    stop("parameter 'range' allowed only for 'bit' but not for 'ri'")
  s <- object[[2]] - object[[1]] + 1L
  c(`FALSE` = object[[3]] - s, `TRUE` = s, Min. = object[[1]], Max. = object[[2]])
}

# this version without vmode() will be overwritte by the version in package ff
#' @rdname PhysVirt
#' @export
physical.default <- function(x) {
  p <- attributes(attr(x, "physical"))
  p <- p[is.na(match(names(p), "class"))]
  p
}
#' @rdname PhysVirt
#' @export
`physical<-.default` <- function(x, value) {
  attributes(attr(x, "physical")) <- c(value, list(class="physical"))
  x
}

#' @rdname PhysVirt
#' @export
virtual.default <- function(x) {
  v <- attributes(attr(x, "virtual"))
  v[is.na(match(names(v), "class"))]
}
#' @rdname PhysVirt
#' @export
`virtual<-.default` <- function(x, value) {
  attributes(attr(x, "virtual")) <- c(value, list(class="virtual"))
  x
}

# Fast direct lookup of a single virtual attribute without allocating via virtual()
virtual_attr <- function(x, which) {
  attr(attr(x, "virtual", exact = TRUE), which, exact = TRUE)
}

#' @rdname PhysVirt
#' @export
print.physical <- function(x, ...) {
  cat(
    "(hidden, use physical(x) to access the physical attributes and vmode(x) for accessing vmode)\n"
  )
  invisible(x)
}

#' @rdname PhysVirt
#' @export
print.virtual <- function(x, ...) {
  cat("(hidden, use virtual(x) to access the virtual attributes)\n")
  invisible(x)
}

# not exported - just here to avoid cross calling the dll from ff
R_bit_as_hi <- function(x, range, offset) .Call(C_R_bit_as_hi, x, range, offset)
