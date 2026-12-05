/*
# fast rle handling for bit and ff
# (c) 2007-2009 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
# Created: 2007-08-24
# Last changed: 2007-11-29
*/

#include <limits.h>
#include <stdint.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>

#include "rle.h"

/* returns position of first zero found */
SEXP R_first_zero(SEXP x)
{
  int i, res = 0;
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);
  for (i = 0; i < n; i++) {
    if (p[i] == 0) {
      res = i + 1;
      break;
    }
  }
  return ScalarInteger(res);
}

SEXP R_int_is_asc_none(SEXP x)
{
  Rboolean status = TRUE;
  int i;
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);

  for (i = 1; i < n; i++) {
    if (p[i] < p[i - 1]) {
      status = FALSE;
      break;
    }
  }

  return ScalarLogical(status);
}

SEXP R_int_is_asc_skip(SEXP x)
{
  Rboolean status = TRUE;
  int i, last = NA_INTEGER; // assignment to keep compiler quiet
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);

  for (i = 0; i < n; i++) {
    if (p[i] != NA_INTEGER) {
      last = p[i];
      break;
    }
  }
  for (i++; i < n; i++) {
    if (p[i] != NA_INTEGER) {
      if (p[i] < last) {
        status = FALSE;
        break;
      }
      last = p[i];
    }
  }

  return ScalarLogical(status);
}


SEXP R_int_is_asc_break(SEXP x)
{
  Rboolean status = TRUE;
  int i;
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);

  if (n) {
    if (p[0] == NA_INTEGER) {
      status = NA_LOGICAL;
    } else {
      for (i = 1; i < n; i++) {
        if (p[i] == NA_INTEGER) {
          status = NA_LOGICAL;
          break;
        } else if (p[i] < p[i - 1]) {
          status = FALSE;
        }
      }
    }
  }

  return ScalarLogical(status);
}

SEXP R_int_is_desc_none(SEXP x)
{
  Rboolean status = TRUE;
  int i;
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);

  for (i = 1; i < n; i++) {
    if (p[i] > p[i - 1]) {
      status = FALSE;
      break;
    }
  }

  return ScalarLogical(status);
}

SEXP R_int_is_desc_skip(SEXP x)
{
  Rboolean status = TRUE;
  int i, last = NA_INTEGER; // assignment to keep compiler quiet
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);

  for (i = 0; i < n; i++) {
    if (p[i] != NA_INTEGER) {
      last = p[i];
      break;
    }
  }
  for (i++; i < n; i++) {
    if (p[i] != NA_INTEGER) {
      if (p[i] > last) {
        status = FALSE;
        break;
      }
      last = p[i];
    }
  }

  return ScalarLogical(status);
}


SEXP R_int_is_desc_break(SEXP x)
{
  Rboolean status = TRUE;
  int i;
  int n = LENGTH(x);
  const int *p = INTEGER_RO(x);

  if (n) {
    if (p[0] == NA_INTEGER) {
      status = NA_LOGICAL;
    } else {
      for (i = 1; i < n; i++) {
        if (p[i] == NA_INTEGER) {
          status = NA_LOGICAL;
          break;
        } else if (p[i] > p[i - 1]) {
          status = FALSE;
        }
      }
    }
  }

  return ScalarLogical(status);
}



static SEXP make_rle_sexp(const int *val, const int *len, int c)
{
  SEXP values_ = PROTECT(allocVector(INTSXP, c));
  memcpy(INTEGER(values_), val, (size_t) c * sizeof(int));
  SEXP lengths_ = PROTECT(allocVector(INTSXP, c));
  memcpy(INTEGER(lengths_), len, (size_t) c * sizeof(int));

  SEXP ret_ = PROTECT(allocVector(VECSXP, 2));
  SEXP names_ = PROTECT(allocVector(STRSXP, 2));
  SEXP class_ = PROTECT(allocVector(STRSXP, 1));

  SET_STRING_ELT(names_, 0, mkChar("lengths"));
  SET_STRING_ELT(names_, 1, mkChar("values"));
  SET_STRING_ELT(class_, 0, mkChar("rle"));
  SET_VECTOR_ELT(ret_, 0, lengths_);
  SET_VECTOR_ELT(ret_, 1, values_);
  setAttrib(ret_, R_NamesSymbol, names_);
  classgets(ret_, class_);

  UNPROTECT(5);
  return ret_;
}

static inline Rboolean safe_int_diff(int a, int b, int *out)
{
  if (a == NA_INTEGER || b == NA_INTEGER)
    return FALSE;
  int64_t diff = (int64_t) b - (int64_t) a;
  if (diff > (int64_t) INT_MAX || diff < -(int64_t) INT_MAX)
    return FALSE;
  *out = (int) diff;
  return TRUE;
}

/* create integer rle
   NOTE if rle is not efficient we return NULL instead of an rle object
*/
SEXP R_int_rle(SEXP x_)
{
  int lv, ln, i, c = 0;
  int n2, n = LENGTH(x_);
  if (n < 3)
    return R_NilValue;
  n2 = n / 3; /* xx EXPLANATION: max RAM requirement 2x, but rle only if at least 2/3 savings, using 2 instead of 3 would need 50% more time, have max RAM requirement 2.5x for savings of any size */

  int *val = (int *) R_alloc((size_t) n2, sizeof(int));
  int *len = (int *) R_alloc((size_t) n2, sizeof(int));
  const int *x = INTEGER_RO(x_);
  lv = x[0];
  ln = 1;
  for (i = 1; i < n; i++) {
    if (x[i] == lv) {
      ln++;
    } else {
      val[c] = lv;
      len[c] = ln;
      c++;
      if (c == n2) {
        return R_NilValue;
      }
      lv = x[i];
      ln = 1;
    }
  }
  val[c] = lv;
  len[c] = ln;
  c++;
  return make_rle_sexp(val, len, c);
}

/* Single-pass first-difference RLE for rlepack.integer().
   Returns an rle object of first differences, or NULL if packing is not
   efficient (< 3x compression, length < 4) or if any NA / integer-diff
   overflow prevents lossless diff-RLE encoding.
*/
SEXP R_int_diffrle(SEXP x_)
{
  int n = LENGTH(x_);
  if (n < 4)
    return R_NilValue;
  int n2 = (n - 1) / 3;

  int *val = (int *) R_alloc((size_t) n2, sizeof(int));
  int *len = (int *) R_alloc((size_t) n2, sizeof(int));
  const int *x = INTEGER_RO(x_);

  int lv;
  if (!safe_int_diff(x[0], x[1], &lv))
    return R_NilValue;
  int ln = 1;
  int c = 0;
  int prev = x[1];

  for (int i = 2; i < n; i++) {
    int curr = x[i];
    int d;
    if (!safe_int_diff(prev, curr, &d))
      return R_NilValue;
    if (d == lv) {
      ln++;
    } else {
      val[c] = lv;
      len[c] = ln;
      c++;
      if (c == n2)
        return R_NilValue;
      lv = d;
      ln = 1;
    }
    prev = curr;
  }
  val[c] = lv;
  len[c] = ln;
  c++;
  return make_rle_sexp(val, len, c);
}

SEXP R_int_rleunpack(SEXP first_, SEXP values_, SEXP lengths_)
{
  int k = LENGTH(values_);
  if (LENGTH(lengths_) != k)
    Rf_error("lengths and values must have the same length");
  const int *lengths = INTEGER_RO(lengths_);
  int64_t total = 1;
  for (int i = 0; i < k; i++) {
    if (lengths[i] < 0)
      Rf_error("lengths must be non-negative");
    total += lengths[i];
  }
  if (total > INT_MAX)
    Rf_error("unpacked length exceeds maximum integer vector length");

  SEXP ret_ = PROTECT(allocVector(INTSXP, (R_xlen_t) total));
  int *ret = INTEGER(ret_);
  const int *values = INTEGER_RO(values_);
  lengths = INTEGER_RO(lengths_);

  int first = asInteger(first_);
  ret[0] = first;
  int64_t acc = first;
  Rboolean has_na = (first == NA_INTEGER);
  int pos = 1;

  for (int i = 0; i < k; i++) {
    int len = lengths[i];
    if (len == 0)
      continue;
    int step = values[i];
    if (has_na || step == NA_INTEGER) {
      has_na = TRUE;
      for (int j = 0; j < len; j++)
        ret[pos++] = NA_INTEGER;
      continue;
    }
    int64_t end = acc + (int64_t) len * (int64_t) step;
    if (end <= (int64_t) INT_MAX && end >= -(int64_t) INT_MAX) {
      int v = (int) acc;
      for (int j = 0; j < len; j++) {
        v += step;
        ret[pos++] = v;
      }
      acc = v;
    } else {
      for (int j = 0; j < len; j++) {
        acc += step;
        if (acc > (int64_t) INT_MAX || acc < -(int64_t) INT_MAX) {
          has_na = TRUE;
          Rf_warning("NAs produced by integer overflow");
          for (; j < len; j++)
            ret[pos++] = NA_INTEGER;
          break;
        }
        ret[pos++] = (int) acc;
      }
    }
  }

  UNPROTECT(1);
  return ret_;
}


