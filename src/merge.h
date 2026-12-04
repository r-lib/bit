/*
# Fast methods for sorted integers
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#ifndef ALREADY_DEFINED_merge
#define ALREADY_DEFINED_merge

#include <R.h>
#include <Rinternals.h>

typedef int IndexT;
typedef int ValueT;

#define ABS(X)(X)
#define LT(A,B) (ABS(A) < ABS(B))
#define EQ(A,B) (ABS(A) == ABS(B))
#define NE(A,B) (ABS(A) != ABS(B))

#define MOVE(TO,FROM) TO=FROM;
#define EXCH(A,B,t) {MOVE(t,A) MOVE(A,B) MOVE(B,t)}

#define INSERTIONSORT_LIMIT 32


void int_merge_match(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c, IndexT nomatch);
void int_merge_in(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_notin(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_union_all(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_exact(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_unique(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_exact(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_unique(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_exact(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_unique(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_exact(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_unique(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setequal_exact(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);
int int_merge_setequal_unique(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);

void int_merge_match_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c, IndexT nomatch);
void int_merge_in_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_notin_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_union_all_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_exact_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_unique_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_exact_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_unique_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_exact_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_unique_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_exact_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_unique_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setequal_exact_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);
int int_merge_setequal_unique_revab(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);

void int_merge_match_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c, IndexT nomatch);
void int_merge_in_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_notin_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_union_all_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_exact_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_unique_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_exact_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_unique_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_exact_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_unique_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_exact_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_unique_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setequal_exact_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);
int int_merge_setequal_unique_reva(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);

void int_merge_match_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c, IndexT nomatch);
void int_merge_in_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_notin_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
void int_merge_union_all_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_exact_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_union_unique_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_exact_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_intersect_unique_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_exact_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_symdiff_unique_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_exact_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setdiff_unique_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_setequal_exact_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);
int int_merge_setequal_unique_revb(const ValueT *a, IndexT na, const ValueT *b, IndexT nb);

#endif
