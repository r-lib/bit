/*
# Fast methods for sorted integers
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <string.h> // strcmp

#include <R.h>
#include <Rinternals.h>

#include "merge.h"

// Force inlining of large multi-method *_unique_impl helpers at their 4-way
// literal true/false call sites; otherwise gcc/clang -O2 can emit a single
// out-of-line runtime-bool copy and regress performance by 10-40%.
#if defined(__GNUC__) || defined(__clang__)
#define MERGE_ALWAYS_INLINE static inline __attribute__((always_inline))
#else
#define MERGE_ALWAYS_INLINE static inline
#endif

// Iterator helpers for sorted integer vectors (forward or negated-reversed)

static inline int vec_init(int n, bool rev) {
  return rev ? n - 1 : 0;
}

static inline int vec_step(bool rev) {
  return rev ? -1 : 1;
}

static inline bool vec_still(int i, int n, bool rev) {
  return rev ? i >= 0 : i < n;
}

static inline int neg_int(int x) {
  return x == NA_INTEGER ? NA_INTEGER : -x;
}

static inline int vec_val(const int *a, int i, bool rev) {
  return rev ? neg_int(a[i]) : a[i];
}

static inline int vec_pos1(int i, int n, bool rev) {
  return rev ? n - i : i + 1;
}

static inline int vec_next_unique(const int *a, int n, int i, bool rev) {
  int step = vec_step(rev);
  int cur = a[i];
  i += step;
  while (vec_still(i, n, rev) && a[i] == cur) {
    i += step;
  }
  return i;
}

static inline int vec_append_unique(const int *a, int n, int i, bool rev, int *c, int ic) {
  while (vec_still(i, n, rev)) {
    c[ic++] = vec_val(a, i, rev);
    i = vec_next_unique(a, n, i, rev);
  }
  return ic;
}

// Iterator helpers for inclusive integer ranges ra[0]..ra[1]

static inline const int *validate_range(SEXP rangex_) {
  if (TYPEOF(rangex_) != INTSXP || LENGTH(rangex_) < 2) {
    error("rx must be an integer range of length >= 2");
  }
  const int *rx = INTEGER_RO(rangex_);
  if (rx[0] == NA_INTEGER || rx[1] == NA_INTEGER) {
    error("rx must not contain NA");
  }
  if (rx[0] > rx[1]) {
    error("rx[1] must be <= rx[2]");
  }
  return rx;
}

static inline int range_length(const int *rx) {
  int64_t len = (int64_t) rx[1] - (int64_t) rx[0] + 1;
  if (len > INT_MAX) {
    error("range length exceeds INT_MAX");
  }
  return (int) len;
}

static inline int64_t range_init(const int *ra, bool rev) {
  return rev ? (int64_t) ra[1] : (int64_t) ra[0];
}

static inline bool range_still(int64_t i, const int *ra, bool rev) {
  return rev ? i >= (int64_t) ra[0] : i <= (int64_t) ra[1];
}

static inline int range_val(int64_t i, bool rev) {
  return rev ? (int) -i : (int) i;
}

// Unary merge helpers

static inline int merge_unique_impl(const int *a, int na, int *c, bool rev_a) {
  return vec_append_unique(a, na, vec_init(na, rev_a), rev_a, c, 0);
}

static inline void merge_duplicated_impl(const int *a, int na, int *c, bool rev_a) {
  int ia = vec_init(na, rev_a);
  int step = vec_step(rev_a);
  int ic = 0;
  while (vec_still(ia, na, rev_a)) {
    int last = a[ia];
    c[ic++] = FALSE;
    ia += step;
    while (vec_still(ia, na, rev_a) && a[ia] == last) {
      c[ic++] = TRUE;
      ia += step;
    }
  }
}

static inline Rboolean merge_anyDuplicated_impl(const int *a, int na, bool rev_a) {
  int ia = vec_init(na, rev_a);
  int step = vec_step(rev_a);
  while (vec_still(ia, na, rev_a)) {
    int last = a[ia];
    ia += step;
    if (vec_still(ia, na, rev_a) && a[ia] == last) {
      return TRUE;
    }
  }
  return FALSE;
}

// Duplicate count is invariant to scan direction and negation, so scan forward
// unconditionally (also enables branchless auto-vectorization).
static int merge_sumDuplicated_impl(const int *a, int na) {
  int ic = 0;
  for (int i = 1; i < na; i++) {
    ic += (a[i] == a[i - 1]);
  }
  return ic;
}

// Binary merge helpers

static inline void merge_match_impl(
    const int *a, int na, const int *b, int nb, int *c, int nomatch,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      ib += step_b;
    } else {
      c[ic++] = (va < vb) ? nomatch : vec_pos1(ib, nb, rev_b);
      ia += step_a;
    }
  }
  while (vec_still(ia, na, rev_a)) {
    c[ic++] = nomatch;
    ia += step_a;
  }
}

static inline void merge_membership_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b, bool invert) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  int hit = invert ? FALSE : TRUE;
  int miss = invert ? TRUE : FALSE;
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      ib += step_b;
    } else {
      c[ic++] = (va < vb) ? miss : hit;
      ia += step_a;
    }
  }
  while (vec_still(ia, na, rev_a)) {
    c[ic++] = miss;
    ia += step_a;
  }
}

// Classical stable merge: takes from a instead of b in case of ties
static inline void merge_union_all_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      c[ic++] = vb;
      ib += step_b;
    } else {
      c[ic++] = va;
      ia += step_a;
    }
  }
  while (vec_still(ia, na, rev_a)) {
    c[ic++] = vec_val(a, ia, rev_a);
    ia += step_a;
  }
  while (vec_still(ib, nb, rev_b)) {
    c[ic++] = vec_val(b, ib, rev_b);
    ib += step_b;
  }
}

void int_merge_union_all(const int *a, int na, const int *b, int nb, int *c) {
  merge_union_all_impl(a, na, b, nb, c, false, false);
}

static inline int merge_union_exact_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      c[ic++] = vb;
      ib += step_b;
    } else {
      c[ic++] = va;
      ia += step_a;
      if (va == vb) {
        ib += step_b;
      }
    }
  }
  while (vec_still(ia, na, rev_a)) {
    c[ic++] = vec_val(a, ia, rev_a);
    ia += step_a;
  }
  while (vec_still(ib, nb, rev_b)) {
    c[ic++] = vec_val(b, ib, rev_b);
    ib += step_b;
  }
  return ic;
}

MERGE_ALWAYS_INLINE int merge_union_unique_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      c[ic++] = vb;
      ib = vec_next_unique(b, nb, ib, rev_b);
    } else {
      c[ic++] = va;
      ia = vec_next_unique(a, na, ia, rev_a);
      if (va == vb) {
        ib = vec_next_unique(b, nb, ib, rev_b);
      }
    }
  }
  ic = vec_append_unique(a, na, ia, rev_a, c, ic);
  ic = vec_append_unique(b, nb, ib, rev_b, c, ic);
  return ic;
}

static inline int merge_setdiff_exact_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (va < vb) {
      c[ic++] = va;
      ia += step_a;
    } else if (vb < va) {
      ib += step_b;
    } else {
      ia += step_a;
      ib += step_b;
    }
  }
  while (vec_still(ia, na, rev_a)) {
    c[ic++] = vec_val(a, ia, rev_a);
    ia += step_a;
  }
  return ic;
}

MERGE_ALWAYS_INLINE int merge_setdiff_unique_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (va < vb) {
      c[ic++] = va;
      ia = vec_next_unique(a, na, ia, rev_a);
    } else if (vb < va) {
      ib = vec_next_unique(b, nb, ib, rev_b);
    } else {
      ia = vec_next_unique(a, na, ia, rev_a);
      ib = vec_next_unique(b, nb, ib, rev_b);
    }
  }
  return vec_append_unique(a, na, ia, rev_a, c, ic);
}

static inline int merge_setequal_exact_impl(
    const int *a, int na, const int *b, int nb,
    bool rev_a, bool rev_b) {
  if (na != nb) {
    return FALSE;
  }
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b);
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a)) {
    if (vec_val(a, ia, rev_a) != vec_val(b, ib, rev_b)) {
      return FALSE;
    }
    ia += step_a;
    ib += step_b;
  }
  return TRUE;
}

static inline int merge_setequal_unique_impl(
    const int *a, int na, const int *b, int nb,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    if (vec_val(a, ia, rev_a) != vec_val(b, ib, rev_b)) {
      return FALSE;
    }
    ia = vec_next_unique(a, na, ia, rev_a);
    ib = vec_next_unique(b, nb, ib, rev_b);
  }
  return !vec_still(ia, na, rev_a) && !vec_still(ib, nb, rev_b);
}

static inline int merge_intersect_exact_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      ib += step_b;
    } else if (va < vb) {
      ia += step_a;
    } else {
      c[ic++] = va;
      ia += step_a;
      ib += step_b;
    }
  }
  return ic;
}

MERGE_ALWAYS_INLINE int merge_intersect_unique_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      ib = vec_next_unique(b, nb, ib, rev_b);
    } else if (va < vb) {
      ia = vec_next_unique(a, na, ia, rev_a);
    } else {
      c[ic++] = va;
      ia = vec_next_unique(a, na, ia, rev_a);
      ib = vec_next_unique(b, nb, ib, rev_b);
    }
  }
  return ic;
}

static inline int merge_symdiff_exact_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      c[ic++] = vb;
      ib += step_b;
    } else if (va < vb) {
      c[ic++] = va;
      ia += step_a;
    } else {
      ia += step_a;
      ib += step_b;
    }
  }
  while (vec_still(ia, na, rev_a)) {
    c[ic++] = vec_val(a, ia, rev_a);
    ia += step_a;
  }
  while (vec_still(ib, nb, rev_b)) {
    c[ic++] = vec_val(b, ib, rev_b);
    ib += step_b;
  }
  return ic;
}

MERGE_ALWAYS_INLINE int merge_symdiff_unique_impl(
    const int *a, int na, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int ia = vec_init(na, rev_a), ib = vec_init(nb, rev_b), ic = 0;
  while (vec_still(ia, na, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = vec_val(a, ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      c[ic++] = vb;
      ib = vec_next_unique(b, nb, ib, rev_b);
    } else if (va < vb) {
      c[ic++] = va;
      ia = vec_next_unique(a, na, ia, rev_a);
    } else {
      ia = vec_next_unique(a, na, ia, rev_a);
      ib = vec_next_unique(b, nb, ib, rev_b);
    }
  }
  ic = vec_append_unique(a, na, ia, rev_a, c, ic);
  ic = vec_append_unique(b, nb, ib, rev_b, c, ic);
  return ic;
}

// Range merge helpers (first argument is inclusive range ra[0]..ra[1])

static inline int merge_firstin_impl(
    const int *ra, const int *b, int nb,
    bool rev_a, bool rev_b) {
  int64_t ia = range_init(ra, rev_a);
  int ib = vec_init(nb, rev_b);
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (range_still(ia, ra, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = range_val(ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (va < vb) {
      ia += step_a;
    } else if (vb < va) {
      ib += step_b;
    } else {
      return va;
    }
  }
  return NA_INTEGER;
}

static inline int merge_firstnotin_impl(
    const int *ra, const int *b, int nb,
    bool rev_a, bool rev_b) {
  int64_t ia = range_init(ra, rev_a);
  int ib = vec_init(nb, rev_b);
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (range_still(ia, ra, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = range_val(ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (va < vb) {
      return va;
    }
    if (vb < va) {
      ib += step_b;
    } else {
      ia += step_a;
      ib += step_b;
    }
  }
  return range_still(ia, ra, rev_a) ? range_val(ia, rev_a) : NA_INTEGER;
}

static inline int merge_rangesect_impl(
    const int *ra, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int64_t ia = range_init(ra, rev_a);
  int ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (range_still(ia, ra, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = range_val(ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (va < vb) {
      ia += step_a;
    } else if (vb < va) {
      ib += step_b;
    } else {
      c[ic++] = va;
      ia += step_a;
      ib += step_b;
    }
  }
  return ic;
}

static inline int merge_rangediff_impl(
    const int *ra, const int *b, int nb, int *c,
    bool rev_a, bool rev_b) {
  int64_t ia = range_init(ra, rev_a);
  int ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  while (range_still(ia, ra, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = range_val(ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (va < vb) {
      c[ic++] = va;
      ia += step_a;
    } else if (vb < va) {
      ib += step_b;
    } else {
      ia += step_a;
      ib += step_b;
    }
  }
  while (range_still(ia, ra, rev_a)) {
    c[ic++] = range_val(ia, rev_a);
    ia += step_a;
  }
  return ic;
}

static inline void merge_range_membership_impl(
    const int *ra, const int *b, int nb, int *c,
    bool rev_a, bool rev_b, bool invert) {
  int64_t ia = range_init(ra, rev_a);
  int ib = vec_init(nb, rev_b), ic = 0;
  int step_a = vec_step(rev_a), step_b = vec_step(rev_b);
  int hit = invert ? FALSE : TRUE;
  int miss = invert ? TRUE : FALSE;
  while (range_still(ia, ra, rev_a) && vec_still(ib, nb, rev_b)) {
    int va = range_val(ia, rev_a), vb = vec_val(b, ib, rev_b);
    if (vb < va) {
      ib += step_b;
    } else {
      c[ic++] = (va < vb) ? miss : hit;
      ia += step_a;
    }
  }
  while (range_still(ia, ra, rev_a)) {
    c[ic++] = miss;
    ia += step_a;
  }
}

// R .Call entry points
//
// Direction-dependent wrappers below dispatch on revx/revy with compile-time
// literal true/false arguments so the compiler constant-folds vec_*/range_*
// helpers out of inner loops. Passing runtime bools instead incurs >=15%
// overhead across all of these helpers under gcc/clang -O2 (up to 2-3x on
// tight loops such as anyDuplicated and setequal exact).

SEXP R_merge_rev(SEXP x_) {
  SEXP y_;
  int i, j, n = LENGTH(x_);
  const int *intx;
  int *inty;
  const double *realx;
  double *realy;
  switch (TYPEOF(x_)) {
  case REALSXP:
    PROTECT(y_ = allocVector(REALSXP, n));
    realx = REAL_RO(x_);
    realy = REAL(y_);
    for (i = 0, j = n - 1; i < n; i++, j--)
      realy[i] = -realx[j];
    break;
  case LGLSXP:
    PROTECT(y_ = allocVector(LGLSXP, n));
    intx = LOGICAL_RO(x_);
    inty = LOGICAL(y_);
    for (i = 0, j = n - 1; i < n; i++, j--)
      inty[i] = TRUE - intx[j];
    break;
  case INTSXP:
    PROTECT(y_ = allocVector(INTSXP, n));
    intx = INTEGER_RO(x_);
    inty = INTEGER(y_);
    for (i = 0, j = n - 1; i < n; i++, j--)
      inty[i] = neg_int(intx[j]);
    break;
  case CPLXSXP:
  case STRSXP:
  default:
    error("non-implemented type in merge_rev");
  }
  UNPROTECT(1);
  return y_;
}

SEXP R_merge_match(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP nomatch_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  int nomatch = asInteger(nomatch_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx));
  int *ret = INTEGER(ret_);
  if (revx) {
    if (revy)
      merge_match_impl(x, nx, y, ny, ret, nomatch, true, true);
    else
      merge_match_impl(x, nx, y, ny, ret, nomatch, true, false);
  } else {
    if (revy)
      merge_match_impl(x, nx, y, ny, ret, nomatch, false, true);
    else
      merge_match_impl(x, nx, y, ny, ret, nomatch, false, false);
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_in(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(LGLSXP, nx));
  int *ret = LOGICAL(ret_);
  if (revx) {
    if (revy)
      merge_membership_impl(x, nx, y, ny, ret, true, true, false);
    else
      merge_membership_impl(x, nx, y, ny, ret, true, false, false);
  } else {
    if (revy)
      merge_membership_impl(x, nx, y, ny, ret, false, true, false);
    else
      merge_membership_impl(x, nx, y, ny, ret, false, false, false);
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_notin(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(LGLSXP, nx));
  int *ret = LOGICAL(ret_);
  if (revx) {
    if (revy)
      merge_membership_impl(x, nx, y, ny, ret, true, true, true);
    else
      merge_membership_impl(x, nx, y, ny, ret, true, false, true);
  } else {
    if (revy)
      merge_membership_impl(x, nx, y, ny, ret, false, true, true);
    else
      merge_membership_impl(x, nx, y, ny, ret, false, false, true);
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_unique(SEXP x_, SEXP revx_) {
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx));
  int *ret = INTEGER(ret_);
  int n = asLogical(revx_) ? merge_unique_impl(x, nx, ret, true)
                           : merge_unique_impl(x, nx, ret, false);
  if (n < nx) {
    ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_duplicated(SEXP x_, SEXP revx_) {
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  SEXP ret_ = PROTECT(allocVector(LGLSXP, nx));
  int *ret = LOGICAL(ret_);
  if (asLogical(revx_)) {
    merge_duplicated_impl(x, nx, ret, true);
  } else {
    merge_duplicated_impl(x, nx, ret, false);
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_anyDuplicated(SEXP x_, SEXP revx_) {
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  // Keep literal true/false dispatch: preserves short-circuit scan order and
  // avoids >130% runtime-bool overhead under gcc/clang -O2.
  return ScalarLogical(asLogical(revx_) ? merge_anyDuplicated_impl(x, nx, true)
                                        : merge_anyDuplicated_impl(x, nx, false));
}

SEXP R_merge_sumDuplicated(SEXP x_, SEXP revx_) {
  (void) revx_;
  return ScalarInteger(merge_sumDuplicated_impl(INTEGER_RO(x_), LENGTH(x_)));
}

static const char *get_merge_method(SEXP method_) {
  if (!isString(method_) || LENGTH(method_) < 1 || STRING_ELT(method_, 0) == NA_STRING)
    error("illegal method");
  return CHAR(STRING_ELT(method_, 0));
}

SEXP R_merge_union(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  const char *method = get_merge_method(method_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx + ny));
  int *ret = INTEGER(ret_);
  if (strcmp(method, "all") == 0) {
    if (revx) {
      if (revy)
        merge_union_all_impl(x, nx, y, ny, ret, true, true);
      else
        merge_union_all_impl(x, nx, y, ny, ret, true, false);
    } else {
      if (revy)
        merge_union_all_impl(x, nx, y, ny, ret, false, true);
      else
        merge_union_all_impl(x, nx, y, ny, ret, false, false);
    }
  } else {
    int n;
    if (strcmp(method, "unique") == 0) {
      if (revx) {
        n = revy ? merge_union_unique_impl(x, nx, y, ny, ret, true, true)
                 : merge_union_unique_impl(x, nx, y, ny, ret, true, false);
      } else {
        n = revy ? merge_union_unique_impl(x, nx, y, ny, ret, false, true)
                 : merge_union_unique_impl(x, nx, y, ny, ret, false, false);
      }
    } else if (strcmp(method, "exact") == 0) {
      if (revx) {
        n = revy ? merge_union_exact_impl(x, nx, y, ny, ret, true, true)
                 : merge_union_exact_impl(x, nx, y, ny, ret, true, false);
      } else {
        n = revy ? merge_union_exact_impl(x, nx, y, ny, ret, false, true)
                 : merge_union_exact_impl(x, nx, y, ny, ret, false, false);
      }
    } else {
      error("illegal method"); // # nocov
    }
    if (n < nx + ny) {
      ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
    }
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_setdiff(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  const char *method = get_merge_method(method_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx));
  int *ret = INTEGER(ret_);
  int n;
  if (strcmp(method, "unique") == 0) {
    if (revx) {
      n = revy ? merge_setdiff_unique_impl(x, nx, y, ny, ret, true, true)
               : merge_setdiff_unique_impl(x, nx, y, ny, ret, true, false);
    } else {
      n = revy ? merge_setdiff_unique_impl(x, nx, y, ny, ret, false, true)
               : merge_setdiff_unique_impl(x, nx, y, ny, ret, false, false);
    }
  } else if (strcmp(method, "exact") == 0) {
    if (revx) {
      n = revy ? merge_setdiff_exact_impl(x, nx, y, ny, ret, true, true)
               : merge_setdiff_exact_impl(x, nx, y, ny, ret, true, false);
    } else {
      n = revy ? merge_setdiff_exact_impl(x, nx, y, ny, ret, false, true)
               : merge_setdiff_exact_impl(x, nx, y, ny, ret, false, false);
    }
  } else {
    error("illegal method");
  }
  if (n < nx) {
    ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_setequal(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  const char *method = get_merge_method(method_);
  int res;
  if (strcmp(method, "unique") == 0) {
    if (revx) {
      res = revy ? merge_setequal_unique_impl(x, nx, y, ny, true, true)
                 : merge_setequal_unique_impl(x, nx, y, ny, true, false);
    } else {
      res = revy ? merge_setequal_unique_impl(x, nx, y, ny, false, true)
                 : merge_setequal_unique_impl(x, nx, y, ny, false, false);
    }
  } else if (strcmp(method, "exact") == 0) {
    if (revx) {
      res = revy ? merge_setequal_exact_impl(x, nx, y, ny, true, true)
                 : merge_setequal_exact_impl(x, nx, y, ny, true, false);
    } else {
      res = revy ? merge_setequal_exact_impl(x, nx, y, ny, false, true)
                 : merge_setequal_exact_impl(x, nx, y, ny, false, false);
    }
  } else {
    error("illegal method");
  }
  return ScalarLogical(res);
}

SEXP R_merge_intersect(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  const char *method = get_merge_method(method_);
  // intersection can't wind up with more than this many elements
  int nmin = nx < ny ? nx : ny;
  SEXP ret_ = PROTECT(allocVector(INTSXP, nmin));
  int *ret = INTEGER(ret_);
  int n;
  if (strcmp(method, "unique") == 0) {
    if (revx) {
      n = revy ? merge_intersect_unique_impl(x, nx, y, ny, ret, true, true)
               : merge_intersect_unique_impl(x, nx, y, ny, ret, true, false);
    } else {
      n = revy ? merge_intersect_unique_impl(x, nx, y, ny, ret, false, true)
               : merge_intersect_unique_impl(x, nx, y, ny, ret, false, false);
    }
  } else if (strcmp(method, "exact") == 0) {
    if (revx) {
      n = revy ? merge_intersect_exact_impl(x, nx, y, ny, ret, true, true)
               : merge_intersect_exact_impl(x, nx, y, ny, ret, true, false);
    } else {
      n = revy ? merge_intersect_exact_impl(x, nx, y, ny, ret, false, true)
               : merge_intersect_exact_impl(x, nx, y, ny, ret, false, false);
    }
  } else {
    error("illegal method");
  }
  if (n < nmin) {
    ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_symdiff(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_) {
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  const char *method = get_merge_method(method_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx + ny));
  int *ret = INTEGER(ret_);
  int n;
  if (strcmp(method, "unique") == 0) {
    if (revx) {
      n = revy ? merge_symdiff_unique_impl(x, nx, y, ny, ret, true, true)
               : merge_symdiff_unique_impl(x, nx, y, ny, ret, true, false);
    } else {
      n = revy ? merge_symdiff_unique_impl(x, nx, y, ny, ret, false, true)
               : merge_symdiff_unique_impl(x, nx, y, ny, ret, false, false);
    }
  } else if (strcmp(method, "exact") == 0) {
    if (revx) {
      n = revy ? merge_symdiff_exact_impl(x, nx, y, ny, ret, true, true)
               : merge_symdiff_exact_impl(x, nx, y, ny, ret, true, false);
    } else {
      n = revy ? merge_symdiff_exact_impl(x, nx, y, ny, ret, false, true)
               : merge_symdiff_exact_impl(x, nx, y, ny, ret, false, false);
    }
  } else {
    error("illegal method");
  }
  if (n < nx + ny) {
    ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_first(SEXP x_, SEXP revx_) {
  if (LENGTH(x_) == 0)
    return ScalarInteger(NA_INTEGER);
  if (asLogical(revx_))
    return ScalarInteger(neg_int(INTEGER_RO(x_)[LENGTH(x_) - 1]));
  return ScalarInteger(INTEGER_RO(x_)[0]);
}

SEXP R_merge_last(SEXP x_, SEXP revx_) {
  if (LENGTH(x_) == 0)
    return ScalarInteger(NA_INTEGER);
  if (asLogical(revx_))
    return ScalarInteger(neg_int(INTEGER_RO(x_)[0]));
  return ScalarInteger(INTEGER_RO(x_)[LENGTH(x_) - 1]);
}

SEXP R_merge_firstin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *rx = validate_range(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  int res;
  if (revx) {
    res = revy ? merge_firstin_impl(rx, y, ny, true, true)
               : merge_firstin_impl(rx, y, ny, true, false);
  } else {
    res = revy ? merge_firstin_impl(rx, y, ny, false, true)
               : merge_firstin_impl(rx, y, ny, false, false);
  }
  return ScalarInteger(res);
}

SEXP R_merge_lastin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *orig = validate_range(rangex_);
  int rx[2] = {-orig[1], -orig[0]};
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = !asLogical(revy_);
  int res;
  if (revx) {
    res = revy ? merge_firstin_impl(rx, y, ny, true, true)
               : merge_firstin_impl(rx, y, ny, true, false);
  } else {
    res = revy ? merge_firstin_impl(rx, y, ny, false, true)
               : merge_firstin_impl(rx, y, ny, false, false);
  }
  return ScalarInteger(res == NA_INTEGER ? NA_INTEGER : -res);
}

SEXP R_merge_firstnotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *rx = validate_range(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  int res;
  if (revx) {
    res = revy ? merge_firstnotin_impl(rx, y, ny, true, true)
               : merge_firstnotin_impl(rx, y, ny, true, false);
  } else {
    res = revy ? merge_firstnotin_impl(rx, y, ny, false, true)
               : merge_firstnotin_impl(rx, y, ny, false, false);
  }
  return ScalarInteger(res);
}

SEXP R_merge_lastnotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *orig = validate_range(rangex_);
  int rx[2] = {-orig[1], -orig[0]};
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = !asLogical(revy_);
  int res;
  if (revx) {
    res = revy ? merge_firstnotin_impl(rx, y, ny, true, true)
               : merge_firstnotin_impl(rx, y, ny, true, false);
  } else {
    res = revy ? merge_firstnotin_impl(rx, y, ny, false, true)
               : merge_firstnotin_impl(rx, y, ny, false, false);
  }
  return ScalarInteger(res == NA_INTEGER ? NA_INTEGER : -res);
}

SEXP R_merge_rangesect(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *rx = validate_range(rangex_);
  int nx = range_length(rx);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx));
  int *ret = INTEGER(ret_);
  int n;
  if (revx) {
    n = revy ? merge_rangesect_impl(rx, y, ny, ret, true, true)
             : merge_rangesect_impl(rx, y, ny, ret, true, false);
  } else {
    n = revy ? merge_rangesect_impl(rx, y, ny, ret, false, true)
             : merge_rangesect_impl(rx, y, ny, ret, false, false);
  }
  if (n < nx) {
    ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_rangediff(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *rx = validate_range(rangex_);
  int nx = range_length(rx);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(INTSXP, nx));
  int *ret = INTEGER(ret_);
  int n;
  if (revx) {
    n = revy ? merge_rangediff_impl(rx, y, ny, ret, true, true)
             : merge_rangediff_impl(rx, y, ny, ret, true, false);
  } else {
    n = revy ? merge_rangediff_impl(rx, y, ny, ret, false, true)
             : merge_rangediff_impl(rx, y, ny, ret, false, false);
  }
  if (n < nx) {
    ret_ = Rf_lengthgets(ret_, n); // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_rangein(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *rx = validate_range(rangex_);
  int nx = range_length(rx);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(LGLSXP, nx));
  int *ret = LOGICAL(ret_);
  if (revx) {
    if (revy)
      merge_range_membership_impl(rx, y, ny, ret, true, true, false);
    else
      merge_range_membership_impl(rx, y, ny, ret, true, false, false);
  } else {
    if (revy)
      merge_range_membership_impl(rx, y, ny, ret, false, true, false);
    else
      merge_range_membership_impl(rx, y, ny, ret, false, false, false);
  }
  UNPROTECT(1);
  return ret_;
}

SEXP R_merge_rangenotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_) {
  const int *rx = validate_range(rangex_);
  int nx = range_length(rx);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  bool revx = asLogical(revx_);
  bool revy = asLogical(revy_);
  SEXP ret_ = PROTECT(allocVector(LGLSXP, nx));
  int *ret = LOGICAL(ret_);
  if (revx) {
    if (revy)
      merge_range_membership_impl(rx, y, ny, ret, true, true, true);
    else
      merge_range_membership_impl(rx, y, ny, ret, true, false, true);
  } else {
    if (revy)
      merge_range_membership_impl(rx, y, ny, ret, false, true, true);
    else
      merge_range_membership_impl(rx, y, ny, ret, false, false, true);
  }
  UNPROTECT(1);
  return ret_;
}
