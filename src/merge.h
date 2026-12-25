/*
# Fast methods for sorted integers
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#ifndef BIT_SRC_MERGE_H_
#define BIT_SRC_MERGE_H_

#include <Rinternals.h>

void int_merge_union_all(const int *a, int na, const int *b, int nb, int *c);

SEXP R_merge_anyDuplicated(SEXP x_, SEXP revx_);
SEXP R_merge_duplicated(SEXP x_, SEXP revx_);
SEXP R_merge_first(SEXP x_, SEXP revx_);
SEXP R_merge_firstin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_firstnotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_in(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_intersect(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_);
SEXP R_merge_last(SEXP x_, SEXP revx_);
SEXP R_merge_lastin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_lastnotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_match(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP nomatch_);
SEXP R_merge_notin(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_rangediff(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_rangein(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_rangenotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_merge_rangesect(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_);
// Counts elements of y_ in the inclusive range rangex_.
// Preconditions assumed to be handled by the caller:
//   - rangex_ is a non-NA INTSXP of length >= 2 with rangex_[0] <= rangex_[1].
//   - y_ is a strictly increasing non-NA INTSXP (reversed/negated when revy_ is TRUE).
//   - revy_ is a scalar non-NA logical.
SEXP R_merge_rangesum(SEXP rangex_, SEXP y_, SEXP revy_);
SEXP R_merge_rev(SEXP x_);
SEXP R_merge_setdiff(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_);
SEXP R_merge_setequal(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_);
SEXP R_merge_sumDuplicated(SEXP x_, SEXP revx_);
SEXP R_merge_symdiff(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_);
SEXP R_merge_union(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_);
SEXP R_merge_unique(SEXP x_, SEXP revx_);

#endif  // BIT_SRC_MERGE_H_
