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
// Returns an rle object of first differences of x_, or NULL if packing is
// inefficient (length < 4 or < 3x compression) or if any NA / integer-diff
// overflow prevents lossless encoding.
// Preconditions assumed to be handled by the caller:
//   - x_ is an INTSXP.
SEXP R_int_diffrle(SEXP x_);
// Unpacks a delta-encoded rle (starting at first_ with step values_ and run
// lengths_) into an INTSXP, propagating NA and warning on integer overflow.
// Preconditions assumed to be handled by the caller:
//   - first_, values_, and lengths_ are INTSXPs.
SEXP R_int_rleunpack(SEXP first_, SEXP values_, SEXP lengths_);

#endif  // BIT_SRC_RLE_H_
