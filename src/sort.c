/*
# Fallback integer sorting
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include <limits.h>
#include <stdint.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>

#include "sort.h"

// SplitMix64 (Steele et al., 2014): deterministic local PRNG for quicksort
// pivot selection so sorting never reads or mutates R's global .Random.seed.
static const uint64_t SPLITMIX64_GAMMA = UINT64_C(0x9e3779b97f4a7c15);
static const uint64_t SPLITMIX64_MIX1  = UINT64_C(0xbf58476d1ce4e5b9);
static const uint64_t SPLITMIX64_MIX2  = UINT64_C(0x94d049bb133111eb);

static inline int rand_index(uint64_t *state, int n) {
  uint64_t z = (*state += SPLITMIX64_GAMMA);
  z = (z ^ (z >> 30)) * SPLITMIX64_MIX1;
  z = (z ^ (z >> 27)) * SPLITMIX64_MIX2;
  z ^= z >> 31;
  return (int) (((z >> 32) * (uint64_t) n) >> 32);
}

static inline void exch_int(int *a, int *b) {
  int t = *a;
  *a = *b;
  *b = t;
}

static void int_insertionsort(int *x, int l, int r) {
  int i;
  for (i = r; i > l; i--) {
    if (x[i] < x[i - 1]) {
      exch_int(&x[i - 1], &x[i]);
    }
  }
  for (i = l + 2; i <= r; i++) {
    int j = i;
    int v = x[i];
    while (v < x[j - 1]) {
      x[j] = x[j - 1];
      j--;
    }
    x[j] = v;
  }
}

static void int_quicksort2(int *x, int l, int r, uint64_t *rng_state) {
  if (r - l < INSERTIONSORT_LIMIT) {
    int_insertionsort(x, l, r);
    return;
  }
  int i = l + rand_index(rng_state, r - l + 1);
  int v = x[i];
  exch_int(&x[i], &x[r]); // pivot now in v and x[r]
  i = l - 1;
  int j = r;
  for (;;) {
    while (x[++i] < v); // sentinel stop of for loop
    while (v < x[--j]) {
      if (j <= i)       // explicit stop of for loop
        break;
    }
    if (j <= i)
      break;
    exch_int(&x[i], &x[j]);
  }
  exch_int(&x[i], &x[r]);
  int_quicksort2(x, l, i - 1, rng_state);
  int_quicksort2(x, i + 1, r, rng_state);
}

static void int_quicksort3_impl(int *x, int l, int r, uint64_t *rng_state) {
  if (r - l < INSERTIONSORT_LIMIT) {
    int_insertionsort(x, l, r);
    return;
  }
  int i = l + rand_index(rng_state, r - l + 1);
  int v = x[i];
  exch_int(&x[i], &x[r]); // pivot now in v and x[r]
  int p = l - 1;
  int q = r;
  i = p;
  int j = q;
  for (;;) {
    while (x[++i] < v); // sentinel stop of for loop
    while (v < x[--j]) {
      if (j <= i)       // explicit stop of for loop
        break;
    }
    if (j <= i)
      break;
    exch_int(&x[i], &x[j]);
    if (x[i] == v) {
      ++p;
      exch_int(&x[p], &x[i]);
    }
    if (v == x[j]) {
      --q;
      exch_int(&x[j], &x[q]);
    }
  }
  exch_int(&x[i], &x[r]);
  j = i - 1;
  i = i + 1;
  for (int k = l; k < p; k++, j--)
    exch_int(&x[k], &x[j]);
  for (int k = r - 1; k > q; k--, i++)
    exch_int(&x[i], &x[k]);
  int_quicksort3_impl(x, l, j, rng_state);
  int_quicksort3_impl(x, i, r, rng_state);
}

void int_quicksort3(int *x, int l, int r) {
  uint64_t rng_state = 0;
  int_quicksort3_impl(x, l, r, &rng_state);
}

static void int_countsort(int *x, int *count, int offset, int nrange, int l, int r) {
  memset(count, 0, (size_t) nrange * sizeof(*count));
  for (int i = l; i <= r; i++)
    count[x[i] - offset]++;
  for (int i = 0; i < nrange; i++) {
    int v = i + offset;
    for (int lim = l + count[i]; l < lim; l++)
      x[l] = v;
  }
}

// ATTENTION: the following sorting algos assume that the input has been prepared using range_sortna, which implies
// - data vector x has been copied already hence we can do inplace (if not R's copying semantics are violated)
// - position and number of NAs are known (if wrong R might crash)
// - NAs are already in position which na_last dictates (if not R might crash)
// range_ is only needed for its third elements which contains the number of NAs
// NAs are kept outside the sort
// other range restrictions are *not* implemented
//   -- range has nothing to do with the l,r positions
//   -- range is about values, not positions
//   -- the first two range elements are ignored

SEXP R_int_countsort(SEXP x_, SEXP range_, SEXP na_last_) {
  const int *range = INTEGER_RO(range_);
  int r0 = range[0];
  int r1 = range[1];
  int n_na = range[2];
  int64_t nrange = (int64_t) r1 - (int64_t) r0 + 1;
  if (nrange > INT_MAX)
    error("range too large for countsort");
  int na_last = asLogical(na_last_);
  int *count = (int *) R_alloc((size_t) nrange, sizeof(int));
  int *x = INTEGER(x_);
  int n = LENGTH(x_);
  if (na_last == FALSE) {
    int_countsort(x, count, r0, (int) nrange, n_na, n - 1);    // skipping over number of NAs
  } else {
    int_countsort(x, count, r0, (int) nrange, 0, n - 1 - n_na); // limiting for number of NAs at the end
  }
  return x_;
}

SEXP R_int_quicksort2(SEXP x_, SEXP range_, SEXP na_last_) {
  int *x = INTEGER(x_);
  int n = LENGTH(x_);
  const int *range = INTEGER_RO(range_);
  int na_last = asLogical(na_last_);
  uint64_t rng_state = 0;
  if (na_last == FALSE) {
    int_quicksort2(x, range[2], n - 1, &rng_state);
  } else {
    int_quicksort2(x, 0, n - range[2] - 1, &rng_state);
  }
  return x_;
}

SEXP R_int_quicksort3(SEXP x_, SEXP range_, SEXP na_last_) {
  int *x = INTEGER(x_);
  int n = LENGTH(x_);
  const int *range = INTEGER_RO(range_);
  int na_last = asLogical(na_last_);
  if (na_last == FALSE) {
    int_quicksort3(x, range[2], n - 1);
  } else {
    int_quicksort3(x, 0, n - range[2] - 1);
  }
  return x_;
}
