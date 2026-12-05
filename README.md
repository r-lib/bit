# bit

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/bit)](https://CRAN.R-project.org/package=bit)
[![R-CMD-check](https://github.com/r-lib/bit/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-lib/bit/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/r-lib/bit/graph/badge.svg)](https://app.codecov.io/gh/r-lib/bit)
<!-- badges: end -->

`{bit}` provides fast, memory-efficient Boolean selection classes and integer set/sorting utilities for R:

- **Compact Boolean vectors**: `bit` stores 1 bit per element (32x smaller than `logical`, without `NA`), and `bitwhich` stores skewed Boolean selections sparsely as sorted positive or negative integer indices.
- **Specialized selection classes**: `which` (sorted positive indices retaining `maxindex`) and `ri` (contiguous range indices `from:to`).
- **Fast integer sorting & set operations**: bit-vector and counting-sort methods for unsorted integers (`bit_sort()`, `bit_sort_unique()`, `bit_in()`, `bit_unique()`, `bit_duplicated()`, `bit_union()`, `bit_intersect()`, `bit_setdiff()`, `bit_symdiff()`, `bit_setequal()`, `bit_rangediff()`) and linear-time merge operations for sorted integers (`merge_*()`).
- **Foundations for `{ff}`**: chunked range iteration (`chunks()`, `chunk()`), run-length index compression (`intrle()`, `rlepack()`), and in-place attribute utilities.

## Installation

Install the released version from CRAN:

```r
install.packages("bit")
```

Or install the development version from GitHub:

```r
# install.packages("pak")
pak::pak("r-lib/bit")
```

## Examples

### Compact Boolean vectors

```r
library(bit)

n <- 1e7L
b1 <- bit(n)
b1[10:30] <- TRUE

# 1 bit per element (~1.25 MB vs ~40 MB for logical(1e7))
object.size(b1)
summary(b1)

# Even more compact for skewed selections
w1 <- as.bitwhich(b1)
object.size(w1)

# Fast bitwise operations and range-restricted summaries
b2 <- bit(n)
b2[20:40] <- TRUE
summary(b1 & b2)
summary(b1, range = c(1L, 100L))
```

### Fast integer sorting and set operations

```r
set.seed(1L)
x <- sample(1e5L, 1e5L, replace = TRUE)
y <- sample(1e5L, 1e5L, replace = TRUE)

sx <- bit_sort_unique(x)
sy <- bit_sort_unique(y)

# Bit-vector operations on unsorted integers
length(bit_intersect(x, y))
bit_anyDuplicated(x)

# Linear-time merge operations on sorted integers
length(merge_intersect(sx, sy))
merge_setequal(sx, sy)
```

## Vignettes

- `vignette("bit-demo", package = "bit")` — quick walkthrough of `bit`, `bitwhich`, and chunked processing
- `vignette("bit-usage", package = "bit")` — comprehensive guide to Boolean types, coercion, sorting, and set operations
- `vignette("bit-performance", package = "bit")` — memory and runtime benchmarks against base R
