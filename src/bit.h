#ifndef BIT_SRC_BIT_H_
#define BIT_SRC_BIT_H_

#include <Rinternals.h>

void bit_init_symbols(void);

SEXP R_bit_all(SEXP b_, SEXP range_);
SEXP R_bit_and(SEXP b1_, SEXP b2_, SEXP ret_);
SEXP R_bit_any(SEXP b_, SEXP range_);
SEXP R_bit_anyDuplicated(SEXP b_, SEXP i_, SEXP range_, SEXP na_rm_);
SEXP R_bit_as_hi(SEXP b_, SEXP range_, SEXP offset_);
SEXP R_bit_duplicated(SEXP b_, SEXP i_, SEXP range_, SEXP ret_, SEXP na_rm_);
SEXP R_bit_equal(SEXP b1_, SEXP b2_, SEXP ret_);
SEXP R_bit_extract(SEXP b_, SEXP i_);
SEXP R_bit_get_integer(SEXP b_, SEXP l_, SEXP range_);
SEXP R_bit_get_logical(SEXP b_, SEXP l_, SEXP range_);
SEXP R_bit_in_table(SEXP b_, SEXP i_, SEXP t_, SEXP range_na_, SEXP ret_);
SEXP R_bit_intersect(SEXP b_, SEXP x_, SEXP y_, SEXP range_na_);
// Clears unused high bits (>= dn) in the last word of b_ in place and returns b_.
// Preconditions (unchecked; guaranteed by caller):
//   - b_ is an unshared, non-empty INTSXP (mutated in place; indexes b_[LENGTH(b_) - 1]).
//   - dn_ is a scalar non-NA integer with 1 <= dn < 32 (bit_low_mask() is UB outside [0, 31]
//     and dn == 0 would zero the entire last word).
SEXP R_bit_mask_tail(SEXP b_, SEXP dn_);
SEXP R_bit_max(SEXP b_, SEXP range_);
SEXP R_bit_min(SEXP b_, SEXP range_);
SEXP R_bit_not(SEXP b_);
SEXP R_bit_or(SEXP b1_, SEXP b2_, SEXP ret_);
SEXP R_bit_rangediff(SEXP b_, SEXP rx_, SEXP y_, SEXP revx_, SEXP revy_);
SEXP R_bit_recycle(SEXP b_, SEXP r_);
SEXP R_bit_replace(SEXP b_, SEXP i_, SEXP l_);
SEXP R_bit_reverse(SEXP bsource_, SEXP btarget_);
SEXP R_bit_set_integer(SEXP b_, SEXP l_, SEXP range_);
SEXP R_bit_set_logical(SEXP b_, SEXP l_, SEXP range_);
SEXP R_bit_setdiff(SEXP b_, SEXP x_, SEXP y_, SEXP range_na_);
SEXP R_bit_setequal(SEXP bx_, SEXP by_, SEXP x_, SEXP y_, SEXP range_na_);
SEXP R_bit_shiftcopy(SEXP bsource_, SEXP btarget_, SEXP otarget_, SEXP n_);
SEXP R_bit_sort(SEXP b_, SEXP i_, SEXP range_, SEXP na_last_, SEXP depth_);
SEXP R_bit_sort_unique(SEXP b_, SEXP i_, SEXP range_, SEXP nalast_, SEXP decreasing_);
SEXP R_bit_sum(SEXP b_, SEXP range_);
SEXP R_bit_sumDuplicated(SEXP b_, SEXP i_, SEXP range_, SEXP na_rm_);
SEXP R_bit_symdiff(SEXP bx_, SEXP by_, SEXP x_, SEXP y_, SEXP range_na_, SEXP xhasNA_, SEXP yhasNA_);
SEXP R_bit_table_in(SEXP b_, SEXP i_, SEXP t_, SEXP range_na_, SEXP ret_);
SEXP R_bit_union(SEXP b_, SEXP x_, SEXP y_, SEXP range_na_);
SEXP R_bit_unique(SEXP b_, SEXP i_, SEXP range_, SEXP na_rm_);
SEXP R_bit_which(SEXP b_, SEXP s_, SEXP range_, SEXP negative_);
SEXP R_bit_xor(SEXP b1_, SEXP b2_, SEXP ret_);

#endif  // BIT_SRC_BIT_H_
