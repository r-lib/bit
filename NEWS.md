# bit 4.6.99 (in development)

## BREAKING CHANGES

1. `bit_init()` and `bit_done()` (and their internal C entry points `R_bit_init` and `R_bit_done`) have been removed; bit masks are now computed directly via inline helpers rather than dynamically allocated on the heap.

## NEW FEATURES

1. Character vector support is restored to `still.identical()`.

1. `sum()`, `min()`, `max()`, `range()`, and `summary()` on `ri` objects now accept the `range` argument (matching `all()`, `any()`, and other boolean vector types), #139.

## BUG FIXES

1. Avoid some 0-length accesses in coercions to/from bit, #44.

1. `xor.logical()` preserves attributes such as matrix `dim`, `dimnames`, and `names`, matching `base::xor()`, #8. Thanks @seblucie for the report.

1. `is.na()` now dispatches to `is.na.bit()` for `bit` vectors (returning an all-`FALSE` `bit` vector of the same length instead of inspecting the underlying `int32` storage), #64.

1. `merge_setequal(..., method = "unique")` returns correct results when `revx != revy`, #73.

1. `merge_symdiff()`, `merge_union()`, and `merge_unique()` handle empty inputs without dropping elements or accessing out-of-bounds memory, #74.

1. `bit_union()`, `bit_intersect()`, and `bit_symdiff()` handle:

   + empty and all-`NA` inputs without erroring on `NA` range comparisons, #75

   + `NA` properly when inputs have disjoint non-`NA` ranges, #76.

1. `any.bit(..., range = ...)` no longer returns `TRUE` when the final 32-bit word contains a `TRUE` bit outside `range`, #86.

1. `bit()`, `length<-.bit`, and `rep.bit()` now reject negative, `NA`, and non-scalar lengths instead of segfaulting for lengths between -31 and -1, #103.

1. `print()` methods for `bit`, `bitwhich`, `physical`, and `virtual` objects now consistently return `x` invisibly (matching `print.ri()` and base R's `print()` convention).

1. `[[<-` on `bitwhich` vectors now properly extends the vector with either `TRUE` or `FALSE` without erroring or corrupting subsequent `as.bit()` calls, #102.

1. `as.bitwhich()` on `bit` vectors no longer returns uninitialized memory when `range` is supplied or crashes when `poslength` is inconsistent, #107.

1. `as.which()` on `bit` vectors avoids signed integer overflow undefined behavior at index `.Machine$integer.max`, #127.

1. `length<-.bitwhich()` returns `x` unchanged when the new length equals `length(x)` instead of failing with `object 'a' not found`, #118.

1. Logical flags (`revx`, `revy`, `decreasing`, `has.dup`) in `copy_vector()`, `merge_*()`, `bit_sort()`, `bit_sort_unique()`, and `bit_rangediff()` now reject `NA` and non-scalar values instead of silently treating `NA` as `TRUE`, #131.

1. `*.bit` summary methods (`all`, `any`, `sum`, `min`, `max`, `range`, `summary`) and `as.which.bit()` reject reversed or `NA` `range` bounds with `"illegal range"`, #130.

1. `c()` on zero-length `bit` or `bitwhich` vectors no longer segfaults, #96.

1. `bitwhich_representation()` and `in.bitwhich()` no longer segfault on zero-length integer inputs, #106.

1. `in.bitwhich()` now returns correct results for unsorted `x` and returns `FALSE` for `NA` and out-of-range indices across all `bitwhich` representations, #116.

1. `rep()` on zero-length `bit` or `bitwhich` vectors with positive `length.out` now returns an all-`FALSE` vector instead of hanging indefinitely, #105.

1. Extending the result of `rep()` on a `bit` vector with `length<-` now reliably fills new positions with `FALSE` instead of spurious `TRUE`s, #112.

1. `merge_range*()`, `merge_*in()`, `merge_*notin()`, and `bit_rangediff()` no longer segfault near `.Machine$integer.max` or on full integer ranges, and reject `NA` or reversed ranges instead of returning uninitialized memory, #100.

1. `merge_rev()`, `copy_vector()`, `merge_*()`, and `bit_rangediff()` avoid signed integer overflow undefined behavior on `NA_integer_` inputs, #124.

1. `merge_setdiff()`, `merge_symdiff()`, `merge_intersect()`, and `merge_setequal()` now validate and partially match `method=`, as `merge_union()` already did, #128.

1. `length<-` on `bit` vectors near `.Machine$integer.max` avoids integer overflow and properly clears truncated trailing bits, #126.

1. `min()`, `max()`, `range()`, and `summary()` on `bitwhich` vectors now respect `range`, #134.

1. `setattr()`, `getsetattr()`, and `setattributes()` now raise clear errors on empty, `NA`, non-character, or unnamed attribute specifications, #129.

1. `vecseq()` handles `y = NULL`, empty inputs, `NA`s, `.Machine$integer.max` endpoints, and overflowing output lengths without segfaulting, #99.

1. `bitwhich()` returns an all-`FALSE` `bitwhich` when integer positions contain only zeros (such as `bitwhich(10L, 0L)`), #119.

1. `firstNA()` detects `NaN` in addition to `NA` in double vectors (matching `is.na()`), #117.

1. `countsort()` avoids signed integer overflow and raises a clean error when the input range exceeds `.Machine$integer.max`, #125.

1. `chunks()` avoids integer overflow when `to = .Machine$integer.max` (including with `overlap` and `maxindex`), #121.

1. `any.ri()` returns `TRUE` when `range` is `NULL` (even when `maxindex` is `NA`) and checks interval overlap rather than containment when `range` is supplied, #113.

1. `bit_rangediff()` now returns the expected set difference on `ri()` range inputs instead of returning wrong results or erroring, #109.

1. `as.bit()` on `double` vectors now treats non-zero fractional, large, and infinite values as `TRUE` without warning (matching `as.bitwhich()`), #115.

1. `` `[.bit` `` matches its documented behavior and that of `` `[.bitwhich` `` and consistently rejects logical `NA` and non-scalar all-`FALSE` logical subscripts instead of crashing on `NA` or silently returning `logical(0)`, #123.

1. `bit_anyDuplicated(..., na.rm = TRUE)` returns the correct index on low-density inputs instead of `0L` when only duplicates or only `NA`s are present, #110.

1. `[<-` on `bit` vectors no longer reads out of bounds or produces corrupted results when given out-of-range negative subscripts, #104.

1. Functional replacement calls on `bit` vectors, e.g. `` `[<-`(x, 1L, TRUE) `` and `` `[[<-`(x, 1L, TRUE) ``, avoid incorrectly mutating `x` in place, #135.

1. `[<-` on `bitwhich` vectors now preserves the updated length when extending beyond bounds (avoiding segfaults in `as.bit()`), ignores out-of-range negative subscripts, and `bitwhich()` validates out-of-range indices when `poslength` is supplied, #101.

1. `booltype()` returns `booltypes[["nobool"]]` for `ff::hi` objects instead of throwing `subscript out of bounds`, #120.

1. `rlepack()` now preserves `NA` values and overflowing integer differences without losing data or causing `unique()` / `rleunpack()` to error, #122.

1. `bit_sort_unique()`, `bit_unique()`, `bit_duplicated()`, `bit_anyDuplicated()`, and `bit_sumDuplicated()` now error cleanly instead of segfaulting when `range_na` does not cover `x`, #108.

1. `merge_rev()` and `copy_vector(..., revx = TRUE)` on `logical` vectors now preserve `NA` and negate values properly instead of corrupting them, #114.

1. `ff::as.hi()` on all-`FALSE` `bit` vectors with a virtual window (`vw`) offset preserves `NA_integer_` for `first` and `last` instead of corrupting them, #111.

1. `rev()` on `bit` vectors returns correct results when the length is a multiple of 32 (`>= 64`) and is substantially faster, #97.

1. `as.ri()` now raises a clear error on empty or all-`FALSE` inputs (and `ri()` rejects `NA` bounds) instead of failing with `missing value where TRUE/FALSE needed`, #138.

1. Deterministic integer sorting functions (`bit_sort()`, `bit_sort_unique()`, `bitsort()`, `quicksort2()`, `quicksort3()`, and `bit_rangediff()`) no longer mutate `.Random.seed`, #132.

## NOTES

1. Minimum R version dependency has been bumped to `R (>= 3.6.0)` (matching {bit64}).

1. `range_sortna()` now documents `decreasing = TRUE` as officially supported (matching its C implementation), #49. Thanks @SantoshMettu for the report.

1. `vignette("bit-performance")` exits cleanly when {microbenchmark} is not installed, and renders substantially faster, #40.

1. `bit_intersect()` and `merge_intersect()` are much faster and use far less memory when input lengths differ widely.

1. `length()` on `bit` vectors is substantially faster.

1. Binary logical operators (`&`, `|`, `==`, `!=`, `xor`) on matching `bit` or `bitwhich` operands are substantially faster.

1. `bit_sort_unique()` is dramatically faster and uses much less memory on sparse integer inputs.

1. `bit_sort()` is faster on sparse inputs.

1. Extracting indices from `bit` vectors with `as.which()` and `as.bitwhich()` is substantially faster, especially on sparse or very dense vectors.

1. `bit_sort()`, `bit_sort_unique()`, and `bit_rangediff()` are substantially faster, especially on sparse inputs.

1. `bit_sort_unique()` and `bit_rangediff()` are faster and reduce peak memory allocation on dense inputs.

1. Coercing logical or integer vectors to `bit` and assigning ranges into `bit` vectors is substantially faster.

1. Scalar range assignment and negative-index scalar replacement on `bit` vectors are substantially faster.

1. Extracting indices from `bit` vectors via `ff::as.hi()` is substantially faster, especially on sparse vectors.

1. `merge_first*()`, `merge_last*()`, and `merge_range*()` are dramatically faster on asymmetric inputs, and `merge_rangesect()` uses much less memory on large ranges.

1. `all()`, `any()`, and `sum()` with `range` on `bitwhich` objects are dramatically faster and avoid allocating range-sized temporary vectors.

1. Summary methods (`all()`, `any()`, `anyNA()`, `sum()`, `min()`, `max()`, `range()`, and `summary()`) on `which` objects are dramatically faster and avoid dense allocations.

1. `merge_in()`, `merge_notin()`, and `merge_match()` are dramatically faster on asymmetric inputs.

1. `rep()` on sparse `bitwhich` vectors is dramatically faster and avoids allocating dense `bit` vectors.

1. `c()` on sparse `bitwhich` vectors is dramatically faster and avoids allocating dense `bit` vectors.

1. `[` on sparse `bitwhich` vectors is dramatically faster and avoids allocating dense `bit` vectors.

1. `rlepack()` and `rleunpack()` are substantially faster and use much less memory.

# bit 4.6.0

## BUG FIXES

1. Corrected the function prototype for a C function, #36. Thanks @aitap for investigating and suggesting a fix.

1. `chunk()` works if {ff} is loaded but not attached, #3. Thanks @dschlaep for the report.

## NOTES

1. After creating, developing, and maintaining {bit} for about 16 years, Jens Oehlschlägel has decided to step down as maintainer of the package. As with {bit64}, Michael Chirico will take over in this duty. Thank you Jens for creating such a wonderful & important part of the R ecosystem!

  I don't have any major plans for new features, and mostly hope to keep the package running and up to date. Contributors most welcome! I am also trying to freshen up the code base to make contribution easier.

# bit 4.5.0.1

Patch change to fix r-devel failures, thank you Prof. Brian Ripley for the fix

# bit NEWS for versions 1.1.0 through 4.5.0 are now in [NEWS.0](https://github.com/r-lib/bit/blob/main/NEWS.0)
