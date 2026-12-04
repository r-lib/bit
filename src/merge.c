/*
# Fast methods for sorted integers
# (c) 2016 - 2017 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include "merge.h"

#define REV_A
#define REV_B
#include "merge.c.h"
#include "range.c.h"

#undef REV_A
#include "merge.c.h"
#include "range.c.h"

#define REV_A
#undef REV_B
#include "merge.c.h"
#include "range.c.h"

#undef REV_A
#include "merge.c.h"
#include "range.c.h"

SEXP R_merge_rev(SEXP x_){
  SEXP y_;
  int i, j, n=LENGTH(x_);
  const int *intx;
  int *inty;
  const double *realx;
  double *realy;
  switch(TYPEOF(x_)) {
  case REALSXP:
    PROTECT( y_ = allocVector(REALSXP,n) );
    realx = REAL_RO(x_);
    realy = REAL(y_);
    for (i=0,j=n-1;i<n;i++,j--)
      realy[i] = -realx[j];
    break;
  case LGLSXP:
    PROTECT( y_ = allocVector(LGLSXP,n) );
    intx = LOGICAL_RO(x_);
    inty = LOGICAL(y_);
    for (i=0,j=n-1;i<n;i++,j--)
      inty[i] = TRUE - intx[j];
    break;
  case INTSXP:
    PROTECT( y_ = allocVector(INTSXP,n) );
    intx = INTEGER_RO(x_);
    inty = INTEGER(y_);
    for (i=0,j=n-1;i<n;i++,j--)
      inty[i] = -intx[j];
    break;
  case CPLXSXP:
  case STRSXP:
  default:
    error("non-implemented type in merge_rev");
  }
  UNPROTECT(1);
  return(y_);
}

SEXP R_merge_match(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP nomatch_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  int nomatch = asInteger(nomatch_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx) );
  int *ret = INTEGER(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_))
      int_merge_match_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret, nomatch);
    else
      int_merge_match_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret, nomatch);
  }else{
    if (asLogical(revy_))
      int_merge_match_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret, nomatch);
    else
      int_merge_match((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret, nomatch);
  }
  
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_in(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,nx) );
  int *ret = LOGICAL(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_))
      int_merge_in_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    else
      int_merge_in_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
  }else{
    if (asLogical(revy_))
      int_merge_in_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    else
      int_merge_in((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
  }
  
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_notin(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,nx) );
  int *ret = LOGICAL(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_))
      int_merge_notin_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    else
      int_merge_notin_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
  }else{
    if (asLogical(revy_))
      int_merge_notin_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    else
      int_merge_notin((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
  }
  
  UNPROTECT(1);
  return(ret_);
}



SEXP R_merge_unique(SEXP x_, SEXP revx_){
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  int n;
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx) );
  int *ret = INTEGER(ret_);
  if (asLogical(revx_)){
    n = int_merge_unique_reva((const ValueT *)x,nx,(ValueT *)ret);
  }else{
    n = int_merge_unique((const ValueT *)x,nx,(ValueT *)ret);
  }
  if (n < nx){
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}


SEXP R_merge_duplicated(SEXP x_, SEXP revx_){
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,nx) );
  int *ret = INTEGER(ret_);
  if (asLogical(revx_)){
    int_merge_duplicated_reva((const ValueT *)x,nx,(ValueT *)ret);
  }else{
    int_merge_duplicated((const ValueT *)x,nx,(ValueT *)ret);
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_anyDuplicated(SEXP x_, SEXP revx_){
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,1) );
  if (asLogical(revx_)){
    LOGICAL(ret_)[0] = int_merge_anyDuplicated_reva((const ValueT *)x,nx);
  }else{
    LOGICAL(ret_)[0] = int_merge_anyDuplicated((const ValueT *)x,nx);
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_sumDuplicated(SEXP x_, SEXP revx_){
  const int *x = INTEGER_RO(x_);
  int nx = LENGTH(x_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (asLogical(revx_)){
    INTEGER(ret_)[0] = int_merge_sumDuplicated_reva((const ValueT *)x,nx);
  }else{
    INTEGER(ret_)[0] = int_merge_sumDuplicated((const ValueT *)x,nx);
  }
  UNPROTECT(1);
  return(ret_);
}



SEXP R_merge_union(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx+ny) );
  int *ret = INTEGER(ret_);
  if(strcmp(CHAR(STRING_ELT(method_, 0)), "all") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        int_merge_union_all_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        int_merge_union_all_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        int_merge_union_all_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        int_merge_union_all((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else{
    int n;
    if(strcmp(CHAR(STRING_ELT(method_, 0)), "unique") == 0) {
      if (asLogical(revx_)){
        if (asLogical(revy_))
          n = int_merge_union_unique_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
        else
          n = int_merge_union_unique_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      }else{
        if (asLogical(revy_))
          n = int_merge_union_unique_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
        else
          n = int_merge_union_unique((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      }
    }else if(strcmp(CHAR(STRING_ELT(method_, 0)), "exact") == 0) {
      if (asLogical(revx_)){
        if (asLogical(revy_))
          n = int_merge_union_exact_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
        else
          n = int_merge_union_exact_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      }else{
        if (asLogical(revy_))
          n = int_merge_union_exact_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
        else
          n = int_merge_union_exact((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      }
    }else
      error("illegal method"); // # nocov
    if (n < (nx+ny)){
      ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
    }
  }
UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_setdiff(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  int n;
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx) );
  int *ret = INTEGER(ret_);
  if(strcmp(CHAR(STRING_ELT(method_, 0)), "unique") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        n = int_merge_setdiff_unique_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_setdiff_unique_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        n = int_merge_setdiff_unique_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_setdiff_unique((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else if(strcmp(CHAR(STRING_ELT(method_, 0)), "exact") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        n = int_merge_setdiff_exact_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_setdiff_exact_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        n = int_merge_setdiff_exact_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_setdiff_exact((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else
    error("illegal method");
  if (n < nx){
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_setequal(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,1) );
  if(strcmp(CHAR(STRING_ELT(method_, 0)), "unique") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        LOGICAL(ret_)[0] = int_merge_setequal_unique_revab((const ValueT *)x,nx,(const ValueT *)y,ny);
      else
        LOGICAL(ret_)[0] = int_merge_setequal_unique_reva((const ValueT *)x,nx,(const ValueT *)y,ny);
    }else{
      if (asLogical(revy_))
        LOGICAL(ret_)[0] = int_merge_setequal_unique_revb((const ValueT *)x,nx,(const ValueT *)y,ny);
      else
        LOGICAL(ret_)[0] = int_merge_setequal_unique((const ValueT *)x,nx,(const ValueT *)y,ny);
    }
  }else if(strcmp(CHAR(STRING_ELT(method_, 0)), "exact") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        LOGICAL(ret_)[0] = int_merge_setequal_exact_revab((const ValueT *)x,nx,(const ValueT *)y,ny);
      else
        LOGICAL(ret_)[0] = int_merge_setequal_exact_reva((const ValueT *)x,nx,(const ValueT *)y,ny);
    }else{
      if (asLogical(revy_))
        LOGICAL(ret_)[0] = int_merge_setequal_exact_revb((const ValueT *)x,nx,(const ValueT *)y,ny);
      else
        LOGICAL(ret_)[0] = int_merge_setequal_exact((const ValueT *)x,nx,(const ValueT *)y,ny);
    }
  }else
    error("illegal method");
  UNPROTECT(1);
  return(ret_);
}


SEXP R_merge_intersect(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  int n;
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx) );
  int *ret = INTEGER(ret_);
  if(strcmp(CHAR(STRING_ELT(method_, 0)), "unique") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        n = int_merge_intersect_unique_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_intersect_unique_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        n = int_merge_intersect_unique_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_intersect_unique((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else if(strcmp(CHAR(STRING_ELT(method_, 0)), "exact") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        n = int_merge_intersect_exact_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_intersect_exact_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        n = int_merge_intersect_exact_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_intersect_exact((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else
    error("illegal method");
  if (n < nx){
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_symdiff(SEXP x_, SEXP y_, SEXP revx_, SEXP revy_, SEXP method_){
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  int n;
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx+ny) );
  int *ret = INTEGER(ret_);
  if(strcmp(CHAR(STRING_ELT(method_, 0)), "unique") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        n = int_merge_symdiff_unique_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_symdiff_unique_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        n = int_merge_symdiff_unique_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_symdiff_unique((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else if(strcmp(CHAR(STRING_ELT(method_, 0)), "exact") == 0) {
    if (asLogical(revx_)){
      if (asLogical(revy_))
        n = int_merge_symdiff_exact_revab((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_symdiff_exact_reva((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      if (asLogical(revy_))
        n = int_merge_symdiff_exact_revb((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
      else
        n = int_merge_symdiff_exact((const ValueT *)x,nx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else
    error("illegal method");
  if (n < (nx+ny)){
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}


SEXP R_merge_first(SEXP x_, SEXP revx_){
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (LENGTH(x_)==0)
    INTEGER(ret_)[0] = NA_INTEGER;
  else if (asLogical(revx_))
    INTEGER(ret_)[0] = -INTEGER_RO(x_)[LENGTH(x_)-1];
  else
    INTEGER(ret_)[0] = INTEGER_RO(x_)[0];
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_last(SEXP x_, SEXP revx_){
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (LENGTH(x_)==0)
    INTEGER(ret_)[0] = NA_INTEGER;
  else if (asLogical(revx_))
    INTEGER(ret_)[0] = -INTEGER_RO(x_)[0];
  else
    INTEGER(ret_)[0] = INTEGER_RO(x_)[LENGTH(x_)-1];
  UNPROTECT(1);
  return(ret_);
}



SEXP R_merge_firstin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *rx = INTEGER_RO(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (asLogical(revx_)){
    if (asLogical(revy_)){
      INTEGER(ret_)[0] = int_merge_firstin_revab(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = int_merge_firstin_reva(rx,(const ValueT *)y,ny);
    }
  }else{
    if (asLogical(revy_)){
      INTEGER(ret_)[0] = int_merge_firstin_revb(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = int_merge_firstin(rx,(const ValueT *)y,ny); 
    }
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_lastin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  int rx[2];
  rx[0]  = -INTEGER_RO(rangex_)[1];
  rx[1]  = -INTEGER_RO(rangex_)[0];
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (asLogical(revx_)){
    if (!asLogical(revy_)){
      INTEGER(ret_)[0] = -int_merge_firstin_revab(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = -int_merge_firstin_reva(rx,(const ValueT *)y,ny);
    }
  }else{
    if (!asLogical(revy_)){
      INTEGER(ret_)[0] = -int_merge_firstin_revb(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = -int_merge_firstin(rx,(const ValueT *)y,ny); 
    }
  }
  UNPROTECT(1);
  return(ret_);
}



SEXP R_merge_firstnotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *rx = INTEGER_RO(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (asLogical(revx_)){
    if (asLogical(revy_)){
      INTEGER(ret_)[0] = int_merge_firstnotin_revab(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = int_merge_firstnotin_reva(rx,(const ValueT *)y,ny);
    }
  }else{
    if (asLogical(revy_)){
      INTEGER(ret_)[0] = int_merge_firstnotin_revb(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = int_merge_firstnotin(rx,(const ValueT *)y,ny); 
    }
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_lastnotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  int rx[2];
  rx[0]  = -INTEGER_RO(rangex_)[1];
  rx[1]  = -INTEGER_RO(rangex_)[0];
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,1) );
  if (asLogical(revx_)){
    if (!asLogical(revy_)){
      INTEGER(ret_)[0] = -int_merge_firstnotin_revab(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = -int_merge_firstnotin_reva(rx,(const ValueT *)y,ny);
    }
  }else{
    if (!asLogical(revy_)){
      INTEGER(ret_)[0] = -int_merge_firstnotin_revb(rx,(const ValueT *)y,ny);
    }else{
      INTEGER(ret_)[0] = -int_merge_firstnotin(rx,(const ValueT *)y,ny); 
    }
  }
  UNPROTECT(1);
  return(ret_);
}


SEXP R_merge_rangesect(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *rx = INTEGER_RO(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  int n,nx=abs(rx[1]-rx[0])+1;
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx) );
  int *ret = INTEGER(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_)){
      n = int_merge_rangesect_revab(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      n = int_merge_rangesect_reva(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else{
    if (asLogical(revy_)){
      n = int_merge_rangesect_revb(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      n = int_merge_rangesect(rx,(const ValueT *)y,ny,(ValueT *)ret); 
    }
  }
  if (n < nx){
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_rangediff(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *rx = INTEGER_RO(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  int n,nx=abs(rx[1]-rx[0])+1;
  SEXP ret_;
  PROTECT( ret_ = allocVector(INTSXP,nx) );
  int *ret = INTEGER(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_)){
      n = int_merge_rangediff_revab(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      n = int_merge_rangediff_reva(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else{
    if (asLogical(revy_)){
      n = int_merge_rangediff_revb(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      n = int_merge_rangediff(rx,(const ValueT *)y,ny,(ValueT *)ret); 
    }
  }
  if (n < nx){
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_rangein(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *rx = INTEGER_RO(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  int nx=abs(rx[1]-rx[0])+1;
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,nx) );
  int *ret = LOGICAL(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_)){
      int_merge_rangein_revab(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      int_merge_rangein_reva(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else{
    if (asLogical(revy_)){
      int_merge_rangein_revb(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      int_merge_rangein(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_merge_rangenotin(SEXP rangex_, SEXP y_, SEXP revx_, SEXP revy_){
  const int *rx = INTEGER_RO(rangex_);
  const int *y = INTEGER_RO(y_);
  int ny = LENGTH(y_);
  int nx=abs(rx[1]-rx[0])+1;
  SEXP ret_;
  PROTECT( ret_ = allocVector(LGLSXP,nx) );
  int *ret = LOGICAL(ret_);
  if (asLogical(revx_)){
    if (asLogical(revy_)){
      int_merge_rangenotin_revab(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      int_merge_rangenotin_reva(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }else{
    if (asLogical(revy_)){
      int_merge_rangenotin_revb(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }else{
      int_merge_rangenotin(rx,(const ValueT *)y,ny,(ValueT *)ret);
    }
  }
  UNPROTECT(1);
  return(ret_);
}
