# Package intialization
# (c) 2008-2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk

# nolint next: coalesce_linter. obv ;-)
if (!exists("%||%", "package:base")) `%||%` = function(x, y) if (is.null(x)) y else x

# nocov start
if (getRversion() < "4.0.0") {
  # On R < 4.0.0, rep_len() does not fall back to rep() S3 dispatch.
  rep_len <- function(x, length.out) {
    # nolint next: rep_len_linter. obv ;-)
    if (is.object(x)) rep(x, length.out = length.out) else base::rep_len(x, length.out)
  }
}
# nocov end

# nocov start
#' @useDynLib bit, .registration = TRUE, .fixes = "C_"
#' @importFrom utils packageDescription
.onLoad <- function(lib, pkg) {
  bit_init()
}

.onUnload <- function(libpath) {
  bit_done()
  library.dynam.unload("bit", libpath)
}
# nocov end
