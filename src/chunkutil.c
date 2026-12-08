/*
# C-Code for chunk utilities
# (c) 2012 Jens Oehlschaegel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include <stdint.h>
#include <R.h>
#include <Rinternals.h>

#include "chunkutil.h"

SEXP R_bit_vecseq(SEXP x_, SEXP y_)
{
    const int *x, *y;
    int *ret;
    R_len_t K, k, i;
    int64_t n;
    SEXP ret_;
    K = LENGTH(x_);

    x = INTEGER_RO(x_);
    y = INTEGER_RO(y_);

    n = 0;
    for (k = 0; k < K; k++) {
      int64_t xk = x[k];
      int64_t yk = y[k];
      n += xk <= yk ? yk - xk + 1 : xk - yk + 1;
      if (n > R_LEN_T_MAX)
        error("result would be too long a vector");
    }
    ret_ = PROTECT(allocVector(INTSXP, (R_len_t) n));
    ret = INTEGER(ret_);

    i = 0;
    for (k = 0; k < K; k++) {
      int val = x[k];
      int lim = y[k];
      if (val <= lim) {
        int64_t len = (int64_t) lim - val + 1;
        for (int64_t m = 0; m < len; m++) {
          ret[i++] = (int) ((int64_t) val + m);
        }
      } else {
        int64_t len = (int64_t) val - lim + 1;
        for (int64_t m = 0; m < len; m++) {
          ret[i++] = (int) ((int64_t) val - m);
        }
      }
    }
    UNPROTECT(1);
    return(ret_);
}
