#ifndef BIT_SRC_INTEGERUTIL_H_
#define BIT_SRC_INTEGERUTIL_H_

#include <Rinternals.h>

SEXP R_bitwhich_representation(SEXP x_);
SEXP R_copy_vector(SEXP x_, SEXP revx_);
SEXP R_firstNA(SEXP x_);
SEXP R_get_length(SEXP x_);
SEXP R_range_na(SEXP x_);
SEXP R_range_nanozero(SEXP x_);
SEXP R_range_sortna(SEXP x_, SEXP decreasing_, SEXP na_last_);
SEXP R_reverse_vector(SEXP x_);
SEXP R_still_identical(SEXP x_, SEXP y_);

#endif  // BIT_SRC_INTEGERUTIL_H_
