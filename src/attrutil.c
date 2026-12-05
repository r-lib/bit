#include <R.h>
#include <Rinternals.h>

#include "attrutil.h"

SEXP R_bit_set_attr(SEXP x, SEXP which, SEXP value)
{
  if (!isString(which) || LENGTH(which) != 1 || STRING_ELT(which, 0) == NA_STRING ||
      CHAR(STRING_ELT(which, 0))[0] == '\0')
    error("'which' must be a single non-NA, non-empty character string");
  /* xx looking at R sources setAttrib would directly accept a string, however this is not documented */
  return setAttrib(x, install(CHAR(STRING_ELT(which, 0))), value);
}
