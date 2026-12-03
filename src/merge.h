/*
# Fast methods for sorted integers
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#ifndef ALREADY_DEFINED_merge
#define ALREADY_DEFINED_merge

#include <R.h>
//#include <Rdefines.h>
#include <Rinternals.h>

#undef DEBUG
#define NDEBUG 1
// #define DEBUG
// #undef NDEBUG

typedef int IndexT;
typedef int ValueT;
typedef struct RangeIndexTStruct {
  IndexT min;
  IndexT max;
} RangeIndexT;

#define MALLOC(n,typ) (typ *) R_Calloc((n),typ)
#define FREE(x) R_Free(x)

#ifdef NDEBUG
#define   assert(EX) ((void)0)
#define   debugprint(...)((void)0)
#else
#define  assert(EX) (void)((EX) || (error("assert(" #EX ") file %s line %d", __FILE__, __LINE__), 0))
#define   debugprint(...) {Rprintf( __VA_ARGS__); R_FlushConsole();}
#endif /* NDEBUG */

#define ABS(X)(X)
#define LT(A,B) (ABS(A) < ABS(B))
#define LE(A,B) (ABS(A) <= ABS(B))
#define GT(A, B) LT((B), (A))
#define GE(A, B) LE((B), (A))
#define EQ(A,B) (ABS(A) == ABS(B))
#define NE(A,B) (ABS(A) != ABS(B))

#define MOVE(TO,FROM) TO=FROM; 
#define EXCH(A,B,t) {MOVE(t,A) MOVE(A,B) MOVE(B,t)}
#define COMPEXCH(A,B,t) if (LT(B,A)) EXCH(A,B,t)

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
int int_merge_posdiff_exact(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_posdiff_unique(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_exact(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_unique(IndexT na, const ValueT *b, IndexT nb, ValueT *c);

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
int int_merge_posdiff_exact_revab(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_posdiff_unique_revab(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_exact_revab(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_unique_revab(IndexT na, const ValueT *b, IndexT nb, ValueT *c);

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
int int_merge_posdiff_exact_reva(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_posdiff_unique_reva(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_exact_reva(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_unique_reva(IndexT na, const ValueT *b, IndexT nb, ValueT *c);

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
int int_merge_posdiff_exact_revb(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_posdiff_unique_revb(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_exact_revb(IndexT na, const ValueT *b, IndexT nb, ValueT *c);
int int_merge_negdiff_unique_revb(IndexT na, const ValueT *b, IndexT nb, ValueT *c);

#endif
