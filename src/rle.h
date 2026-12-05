#ifndef BIT_SRC_RLE_H_
#define BIT_SRC_RLE_H_

#include <Rinternals.h>

SEXP R_first_zero(SEXP x);
SEXP R_int_is_asc_break(SEXP x);
SEXP R_int_is_asc_none(SEXP x);
SEXP R_int_is_asc_skip(SEXP x);
SEXP R_int_is_desc_break(SEXP x);
SEXP R_int_is_desc_none(SEXP x);
SEXP R_int_is_desc_skip(SEXP x);
SEXP R_int_rle(SEXP x_);
SEXP R_int_diffrle(SEXP x_);
SEXP R_int_rleunpack(SEXP first_, SEXP values_, SEXP lengths_);

#endif  // BIT_SRC_RLE_H_
