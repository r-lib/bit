/*
# C-Code for chunk utilities
# (c) 2012 Jens Oehlschaegel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include <R.h>
#include <Rinternals.h>

#include "chunkutil.h"

SEXP R_bit_vecseq(SEXP x_, SEXP y_)
{
    const int *x, *y;
    int *ret;
    int val, lim;
    R_len_t K,k,n,i;
    SEXP ret_;
    K = LENGTH(x_);
    
    x = INTEGER_RO(x_);
    y = INTEGER_RO(y_);
    
    n = 0;
    for (k=0; k<K; k++) 
      n += x[k] < y[k] ? y[k] - x[k] + 1 : x[k] - y[k] + 1;
    ret_ = PROTECT(allocVector(INTSXP, n));
    ret = INTEGER(ret_);
    
    i = 0;
    for (k=0; k<K; k++) {
      lim = y[k];
      val = x[k];
      if (val < lim){
        while(val<=lim){
          ret[i++] = val++;
        }
      }else{
        while(val>=lim){
          ret[i++] = val--;
        }
      }
    }
    UNPROTECT(1);
    return(ret_);
}
