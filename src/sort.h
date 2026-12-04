/*
# Fallback integer sorting
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#ifndef BIT_SRC_SORT_H_
#define BIT_SRC_SORT_H_

#include <Rinternals.h>

#define INSERTIONSORT_LIMIT 32

void int_quicksort3(int *x, int l, int r);

SEXP R_int_countsort(SEXP x_, SEXP range_, SEXP na_last_);
SEXP R_int_quicksort2(SEXP x_, SEXP range_, SEXP na_last_);
SEXP R_int_quicksort3(SEXP x_, SEXP range_, SEXP na_last_);

#endif  // BIT_SRC_SORT_H_
