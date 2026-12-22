/*
# C-Code for 1-bit boolean vectors for R
# first bit is stored in lowest (rightmost) bit of forst word
# remember that rightshifting is dangerous because we use the sign position
# (c) 2012 Jens Oehlschägel
# Licence: GPL2
# Provided 'as is', use at your own risk
*/

#include <stdbool.h>
#include <stdint.h>
#include <string.h>

#include <R.h>
#include <Rinternals.h>

#include "bit.h"
#include "merge.h"
#include "sort.h"


// Configuration: set this to 32 and keep in sync with .BITS in bit.R
#define BITS 32
#define LASTBIT (BITS - 1)

/*
& bitwise and
| bitwise or
^ bitwise xor
~ bitwise not
*/

typedef unsigned int bitint;

static inline bitint bit_mask1(int k) {
  return (bitint) 1u << k;
}

static inline bitint bit_mask0(int k) {
  return ~((bitint) 1u << k);
}

// Mask with the lowest k bits set (valid for 1 <= k < BITS)
static inline bitint bit_low_mask(int k) {
  return ((bitint) 1u << k) - 1u;
}

// Mask with bits k0..k1 set (valid for 0 <= k0 <= k1 < BITS)
static inline bitint bit_range_mask(int k0, int k1) {
  return (0xFFFFFFFFu << k0) & (0xFFFFFFFFu >> (LASTBIT - k1));
}

// Count trailing zeros in a non-zero 32-bit word (0..31)
static inline int bit_ctz32(bitint x) {
#if defined(__GNUC__) || defined(__clang__)
  return __builtin_ctz(x);
#else
  // De Bruijn sequence containing every 5-bit pattern once: multiplying by
  // the isolated lowest set bit (2^k) shifts it left by k, so the top 5 bits
  // (>> 27) uniquely identify k via debruijn[].
  const bitint debruijn_seq = 0x077CB531u;
  static const int debruijn[32] = {
    0, 1, 28, 2, 29, 14, 24, 3, 30, 22, 20, 15, 25, 17, 4, 8,
    31, 27, 13, 23, 21, 19, 16, 7, 26, 12, 18, 6, 11, 5, 10, 9
  };
  bitint lowest_bit = x & (~x + 1u); // unsigned-safe x & -x
  return debruijn[(bitint) (lowest_bit * debruijn_seq) >> 27];
#endif
}

// Count leading zeros in a non-zero 32-bit word (0..31)
static inline int bit_clz32(bitint x) {
#if defined(__GNUC__) || defined(__clang__)
  return __builtin_clz(x);
#else
  // Smear the highest set bit into all lower positions (0...011...1),
  // then isolate just that highest bit with x - (x >> 1).
  x |= x >> 1;
  x |= x >> 2;
  x |= x >> 4;
  x |= x >> 8;
  x |= x >> 16;
  return LASTBIT - bit_ctz32(x - (x >> 1));
#endif
}

// 32-bit SWAR (parallel) popcount; gcc/clang -mpopcnt pattern-match this to hardware popcnt
static inline int bit_popcount(bitint x) {
  const bitint mask_1bit = 0x55555555u; // 0101...     -> 2-bit counts
  const bitint mask_2bit = 0x33333333u; // 0011...     -> 4-bit counts
  const bitint mask_4bit = 0x0F0F0F0Fu; // 00001111... -> 8-bit counts
  const bitint byte_sum  = 0x01010101u; // sums all 4 byte counts into bits 24..31
  x = x - ((x >> 1) & mask_1bit);
  x = (x & mask_2bit) + ((x >> 2) & mask_2bit);
  return (int) ((((x + (x >> 4)) & mask_4bit) * byte_sum) >> 24);
}

static inline SEXP bit_maybe_duplicate(SEXP b_) {
  return MAYBE_SHARED(b_) ? shallow_duplicate(b_) : b_;
}

static inline int bit_check_index(int64_t ib, int nb) {
  if (ib < 0 || ib >= nb)
    Rf_error("value out of range_na bounds");
  return (int) ib;
}

/*
copy 'n' bits from 'bfrom' to 'bto' with offset 'oto'
NOTE that remaining target bits AFTER the copied area are overwritten with zero
*/
static void bit_shiftcopy(
    const bitint *bsource /* bit source */
, bitint *btarget /* bit target */
, int otarget     /* offset target */
, int n      /* number of bits to copy */
){
  int upshift = otarget % BITS;    /* this is used for leftshifting bsource to meet btarget */
int downshift = BITS - upshift;
int downshiftrest = downshift - 1;    /* this is used for downshiftresting bsource to meet btarget */

int source_i  = 0;
int target_i  = otarget;
int source_i1 = n - 1;
int target_i1 = otarget + n - 1;

int source_j  = source_i  / BITS;
int target_j  = target_i  / BITS;
int source_j1 = source_i1 / BITS;
int target_j1 = target_i1 / BITS;

//int source_k  = source_i  % BITS;
//int target_k  = target_i  % BITS;
//int source_k1 = source_i1 % BITS;
//int target_k1 = target_i1 % BITS;

if (upshift){
  /* clean the positions of the new bits for the following OR */
  btarget[target_j] = (((btarget[target_j] << downshift) >> 1) & bit_mask0(LASTBIT)) >> downshiftrest; /* special treatment of the leftmost bit in downshift to make sure the downshift is filled with zeros */
  /* now copy into part using OR */
  btarget[target_j] |= bsource[source_j] << upshift;
  target_j++;
  for (; source_j<source_j1; source_j++,target_j++){
    /* & bit_mask0(LASTBIT) */
    btarget[target_j] = ( ((bsource[source_j] >> 1) & bit_mask0(LASTBIT)) >> downshiftrest ) | ( bsource[source_j+1] << upshift ); /* special treatment of the leftmost bit in downshift to make sure the downshift is filled with zeros */
  }
}else{
  for (; source_j<source_j1; source_j++,target_j++){
    btarget[target_j] = bsource[source_j];
  }
}
if (target_j==target_j1){
  if (upshift){
    /* clean the positions of the new bits for the following OR */
    btarget[target_j1] = ( ((btarget[target_j1] >> 1) & bit_mask0(LASTBIT)) >> (upshift-1)) << upshift;
    /*  & bit_mask0(LASTBIT) */
    btarget[target_j1] |= ( ((bsource[source_j1] >> 1) & bit_mask0(LASTBIT)) >> downshiftrest ); /* special treatment of the leftmost bit in downshift to make sure the downshift is filled with zeros */
  }else{
    btarget[target_j1] = bsource[source_j1];
  }
}
}

// { --- bit reversal ---

// 32-bit SWAR (parallel) word bit-reversal: swap adjacent 1-, 2-, 4-, 8-, then 16-bit chunks.
// In step 1, 0x55555555u repeats 0x5 (0101), keeping each pair's right bit. On x = abcd:
//   (x & 0101) << 1 = 0b0d << 1   = b0d0  (keep right bits, shift left)
//   (x >> 1) & 0101 = 0abc & 0101 = 0a0c  (shift left bits right, mask out b)
//   b0d0 | 0a0c                   = badc  (merge disjoint slots)
static inline bitint bit_reverse_word(bitint x) {
  x = ((x & 0x55555555u) << 1) | ((x >> 1) & 0x55555555u);
  x = ((x & 0x33333333u) << 2) | ((x >> 2) & 0x33333333u);
  x = ((x & 0x0F0F0F0Fu) << 4) | ((x >> 4) & 0x0F0F0F0Fu);
  x = ((x & 0x00FF00FFu) << 8) | ((x >> 8) & 0x00FF00FFu);
  return (x << 16) | (x >> 16);
}

static void bit_reverse(const bitint *s, bitint *t, int n) {
  int nwords = (n - 1) / BITS + 1;
  int rem = n % BITS;
  if (rem == 0) {
    for (int j = 0; j < nwords; j++) {
      t[nwords - 1 - j] = bit_reverse_word(s[j]);
    }
    return;
  }
  int shift = BITS - rem;
  bitint curr = bit_reverse_word(s[nwords - 1]);
  for (int j = 0; j < nwords - 1; j++) {
    bitint next = bit_reverse_word(s[nwords - 2 - j]);
    t[j] = (curr >> shift) | (next << rem);
    curr = next;
  }
  t[nwords - 1] = curr >> shift;
}

// } --- bit reversal ---



// { --- transfer between bit and logical for certain range of b ---

// get logical from range of bit
static void bit_get(const bitint *b, int *l, int from, int to){
  from--;
  to--;
  bitint word;
  int i=0;
  int k=from%BITS;
  int j=from/BITS;
  int k1=to%BITS;
  int j1=to/BITS;
  if (j<j1){
    word = b[j];
    for(; k<BITS; k++){
      l[i++] = word & bit_mask1(k) ? 1 : 0;
    }
    for (j++; j<j1; j++){
      word = b[j];
      for(k=0 ;k<BITS ;k++){
        l[i++] = word & bit_mask1(k) ? 1 : 0;
      }
    }
    k=0;
  }
  if (j==j1 && k<=k1){
    word = b[j];
    for(; k<=k1 ;k++){
      l[i++] = word & bit_mask1(k) ? 1 : 0;
    }
  }
}

// set range of bit from logical
static void bit_set(bitint *b, const int *l, int from, int to) {
  from--;
  to--;
  bitint word = 0;  /* this init only to keep compiler quiet */
  int i = 0;
  int k = from % BITS;
  int j = from / BITS;
  int k1 = to % BITS;
  int j1 = to / BITS;
  if (j < j1) {
    word = b[j];
    for (; k < BITS; k++, i++) {
      if (l[i] == FALSE || l[i] == NA_INTEGER)
        word &= bit_mask0(k);
      else
        word |= bit_mask1(k);
    }
    b[j] = word;
    for (j++; j < j1; j++) {
      word = b[j];
      for (k = 0; k < BITS; k++, i++) {
        if (l[i] == FALSE || l[i] == NA_INTEGER)
          word &= bit_mask0(k);
        else
          word |= bit_mask1(k);
      }
      b[j] = word;
    }
    k = 0;
  }
  if (j == j1 && k <= k1) {
    word = b[j];
    for (; k <= k1; k++, i++) {
      if (l[i] == FALSE || l[i] == NA_INTEGER)
        word &= bit_mask0(k);
      else
        word |= bit_mask1(k);
    }
    b[j] = word;
  }
}




// dito but recycles logical
static void bit_set_recycle(bitint *b, const int *l, int from, int to, int nl){
  from--;
  to--;
  bitint word = 0;  /* this init only to keep compiler quiet */
    int il=0;
    int k=from%BITS;
    int j=from/BITS;
    int k1=to%BITS;
    int j1=to/BITS;
    if (j<j1){
      word = b[j];
      for(; k<BITS; k++){
        if (l[il]==FALSE || l[il]==NA_INTEGER)
          word &= bit_mask0(k);
        else
          word |= bit_mask1(k);
        if (++il>=nl)
          il -= nl; // recycle l
      }
      b[j] = word;
      for (j++; j<j1; j++){
        word = b[j];
        for(k=0 ;k<BITS; k++){
          if (l[il]==FALSE || l[il]==NA_INTEGER)
            word &= bit_mask0(k);
          else
            word |= bit_mask1(k);
          if (++il>=nl)
            il -= nl; // recycle l
        }
        b[j] = word;
      }
      k = 0;
    }
    if (j==j1 && k<=k1){
      word = b[j];
      for(; k<=k1 ;k++){
        if (l[il]==FALSE || l[il]==NA_INTEGER)
          word &= bit_mask0(k);
        else
          word |= bit_mask1(k);
        if (++il>=nl)
          il -= nl; // recycle l
      }
      b[j] = word;
    }
}










// dito but with scalar logical
static void bit_set_one(bitint *b, int l, int from, int to) {
  from--;
  to--;
  bitint word = 0;  /* this init only to keep compiler quiet */
  int k = from % BITS;
  int j = from / BITS;
  int k1 = to % BITS;
  int j1 = to / BITS;
  if (l == NA_INTEGER)
    l = FALSE;
  if (j < j1) {
    word = b[j];
    for (; k < BITS; k++) {
      if (l == FALSE)
        word &= bit_mask0(k);
      else
        word |= bit_mask1(k);
    }
    b[j] = word;
    for (j++; j < j1; j++) {
      word = b[j];
      for (k = 0; k < BITS; k++) {
        if (l == FALSE)
          word &= bit_mask0(k);
        else
          word |= bit_mask1(k);
      }
      b[j] = word;
    }
    k = 0;
  }
  if (j == j1 && k <= k1) {
    word = b[j];
    for (; k <= k1; k++) {
      if (l == FALSE)
        word &= bit_mask0(k);
      else
        word |= bit_mask1(k);
    }
    b[j] = word;
  }
}


// } --- transfer between bit and logical for certain range of b ---


// { --- transfer from bit to which for certain range of b ---

// Example: from=30, to=70 (0-based 29..69) spans 3 words (base = R index of bit 0):
//   word 0 (base =  1): bits 29..31 -> b[0] & (0xFFFFFFFFu << 29)
//   word 1 (base = 33): bits  0..31 -> b[1]                        (skipped if 0)
//   word 2 (base = 65): bits  0..5  -> b[2] & (0xFFFFFFFFu >> 26)
// Inside each word, bit_ctz32(w) gives the lowest 1-bit (e.g. bit 29 -> 1+29 = 30),
// and w &= w - 1u clears it (10100 & 10011 = 10000).
static void bit_which_positive(
  const bitint *b,
  int *l,
  int from,
  int to,
  int offset // shifts which by offset
) {
  from--;
  to--;
  int h = 0;
  int k = from % BITS;
  int j = from / BITS;
  int k1 = to % BITS;
  int j1 = to / BITS;
  int64_t base = (int64_t) j * BITS + 1 + (int64_t) offset;

  if (j == j1) {
    bitint w = b[j] & bit_range_mask(k, k1);
    while (w) {
      l[h++] = (int) (base + bit_ctz32(w));
      w &= w - 1u;
    }
    return;
  }

  bitint w = b[j] & (0xFFFFFFFFu << k);
  while (w) {
    l[h++] = (int) (base + bit_ctz32(w));
    w &= w - 1u;
  }
  base += BITS;

  for (j++; j < j1; j++, base += BITS) {
    w = b[j];
    while (w) {
      l[h++] = (int) (base + bit_ctz32(w));
      w &= w - 1u;
    }
  }

  w = b[j1] & (0xFFFFFFFFu >> (LASTBIT - k1));
  while (w) {
    l[h++] = (int) (base + bit_ctz32(w));
    w &= w - 1u;
  }
}


static void bit_which_negative(const bitint *b, int *l, int from, int to) {
  from--;
  to--;
  int h = 0;
  int k0 = from % BITS;
  int j0 = from / BITS;
  int k1 = to % BITS;
  int j = to / BITS;
  int base = -(j * BITS + 1);

  if (j == j0) {
    bitint w = (~b[j]) & bit_range_mask(k0, k1);
    while (w) {
      int bit = LASTBIT - bit_clz32(w);
      l[h++] = base - bit;
      w ^= bit_mask1(bit);
    }
    return;
  }

  bitint w = (~b[j]) & (0xFFFFFFFFu >> (LASTBIT - k1));
  while (w) {
    int bit = LASTBIT - bit_clz32(w);
    l[h++] = base - bit;
    w ^= bit_mask1(bit);
  }
  base += BITS;

  for (j--; j > j0; j--, base += BITS) {
    w = ~b[j];
    while (w) {
      int bit = LASTBIT - bit_clz32(w);
      l[h++] = base - bit;
      w ^= bit_mask1(bit);
    }
  }

  w = (~b[j0]) & (0xFFFFFFFFu << k0);
  while (w) {
    int bit = LASTBIT - bit_clz32(w);
    l[h++] = base - bit;
    w ^= bit_mask1(bit);
  }
}

// } --- transfer from bit to which for certain range of b ---


// { --- transfer between bit and logical for certain subscripts ---

// extract at positive unsorted subscripts i
// skip over ZEROs
// NAs and out of range (and negative) mapped to NA
static int bit_extract_unsorted(const bitint *b, int nb, const int *i, int ni, int *l){
  int ii, il, ib, j, k;
  for (ii=0,il=0; ii<ni; ii++){
    if (i[ii] > 0){ // positive = neither NA nor negative nor zero
      ib = i[ii] - 1;
      if (ib<nb){  // in range
        j = ib/BITS;
        k = ib%BITS;
        l[il++] = b[j] & bit_mask1(k) ? 1 : 0;
      }else{
        l[il++] = NA_INTEGER;
      }
    }else if (i[ii] < 0){ // either NA or negative, skip over zero
      l[il++] = NA_INTEGER;
    }
  }
  return il;
}

// extract all but at negative sorted subscripts i
// 'all' never includes ZERO or NA
// using jb and w avoids multiplication
// i is one-based and compared to w which is zero-based
// instead of comparing -i[ni]-1 against w
// we maintain jb and w negative using the following transformations
// while loop transformation (where i<0 and w>0)
//   while( (-i[ni]-1) < w )
//   while( (-i[ni]) < (w+1) )
//   while( i[ni] > -w-1 )
//   which means exclusion if
//   i[ni] = -w-1
//   or inclusion if 
//   i[ni] < -w-1
//   instead of inclusion if -i[ni]-1) != w
// hence when defining w = -w-1
//   while( i[ni] > w) )
//   which means exclusion if
//   i[ni] = w
//   or inclusion if 
//   i[ni] < w
static int bit_extract_but_sorted(const bitint *b, int nb, const int *i, int ni, int *l){
  int jb, k, w, il=0;
  int j, n = nb/BITS;
  ni--; // serves as index into i 
  for (j=0,jb=-1; j<n; j++,jb-=BITS){
    for (k=0; k<BITS; k++){
      w = jb-k; 
      while( i[ni] > w ){
        if (ni>0)
          ni--;
        else 
          goto finmain;
      }
      // filter transformation
      if ( i[ni] < w){
        l[il++] = b[j] & bit_mask1(k) ? 1 : 0;
      }
    }
  }
  n = nb%BITS;
  k=0;
  
  for (; k<n; k++){
    w = jb-k ;
    while( i[ni] > w ){
      if (ni>0)
        ni--;
      else 
        goto finrest;
    }
    if ( i[ni] < w){
      l[il++] = b[j] & bit_mask1(k) ? 1 : 0;
    }
  }
  return il;
  
  finmain:
    for (; k<BITS; k++){
      l[il++] = b[j] & bit_mask1(k) ? 1 : 0;
    }
    for (++j; j<n; j++){
      for (k=0; k<BITS; k++){
        l[il++] = b[j] & bit_mask1(k) ? 1 : 0;
      }
    }
    n = nb%BITS;
  k = 0;
  
  finrest:
    for (; k<n; k++){
      l[il++] = b[j] & bit_mask1(k) ? 1 : 0;
    }
    
    return il;
}


// replace at positive unsorted subscripts i
// skip over ZEROs and NAs (and negative)
// there is never positive out of range because vector was extended
static void bit_replace_unsorted(bitint *b, const int *i, int ni, const int *l){
  int ii, il, ib, j, k;
  for (ii=0,il=0; ii<ni; ii++){
    if (i[ii]>0){ /* and != NA_INTEGER */
      ib = i[ii] - 1;
      j = ib/BITS;
      k = ib%BITS;
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      ++il;
    }
  }
}

// dito but l is allowed to be shorter than i
static void bit_replace_unsorted_recycle(bitint *b, const int *i, int ni, const int *l, int nl){
  int ii, il, ib, j, k;
  for (ii=0,il=0; ii<ni; ii++){
    if (i[ii]>0){
      ib = i[ii] - 1;
      j = ib/BITS;
      k = ib%BITS;
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
    }
    if (++il>=nl)
      il -= nl;  // recycle l
  }
}

// dito but with scalar l
static void bit_replace_unsorted_one(bitint *b, const int *i, int ni, int l){
  int ii, ib, j, k;
  if (l==NA_INTEGER)
    l = FALSE;
  for (ii=0; ii<ni; ii++){
    if (i[ii]>0){
      ib = i[ii] - 1;
      j = ib/BITS;
      k = ib%BITS;
      if (l==FALSE)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
    }
  }
}

// replace at all but negative sorted subscripts i
// there is never ZERO or NA or positive out of range
// only neg may contain out of range but needs no checking
static void bit_replace_but_sorted(bitint *b, int nb, const int *i, int ni, const int *l){
  int jb, k, w, il=0;
  int j, n = nb/BITS;
  ni--; // serves as index into i 
  for (j=0,jb=-1; j<n; j++,jb-=BITS){
    for (k=0; k<BITS; k++){
      w = jb-k; 
      while( i[ni] > w ){
        if (ni>0)
          ni--;
        else 
          goto finmain;
      }
      if ( i[ni] < w){
        if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
          b[j] &= bit_mask0(k);
        else
          b[j] |= bit_mask1(k);
        il++;
      }
    }
  }
  n = nb%BITS;
  k=0;
  
  for (; k<n; k++){
    w = jb-k; 
    while( i[ni] > w ){
      if (ni>0)
        ni--;
      else 
        goto finrest;
    }
    if ( i[ni] < w){
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      il++;
    }
  }
  return;
  
  finmain:
    for (; k<BITS; k++){
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      il++;
    }
    for (++j; j<n; j++){
      for (k=0; k<BITS; k++){
        if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
          b[j] &= bit_mask0(k);
        else
          b[j] |= bit_mask1(k);
        il++;
      }
    }
    n = nb%BITS;
    k = 0;
  
  finrest:
    for (; k<n; k++){
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      il++;
    }
}



// replace at all but negative sorted subscripts i
// there is never ZERO or NA or positive out of range
// only neg may contain out of range but needs no checking
static void bit_replace_but_sorted_recycle(bitint *b, int nb, const int *i, int ni, const int *l, int nl){
  int jb, k, w, il=0;
  int j, n = nb/BITS;
  ni--; // serves as index into i 
  for (j=0,jb=-1; j<n; j++,jb-=BITS){
    for (k=0; k<BITS; k++){
      w = jb-k; 
      while( i[ni] > w ){
        if (ni>0)
          ni--;
        else 
          goto finmain;
      }
      if ( i[ni] < w){
        //Rprintf("1 main j=%d k=%d w=%d il=%d\n", j, k, w, il);
        if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
          b[j] &= bit_mask0(k);
        else
          b[j] |= bit_mask1(k);
        if (++il>=nl)
          il -= nl;  // recycle l
      }
    }
  }
  n = nb%BITS;
  k=0;
  
  for (; k<n; k++){
    w = jb-k; 
    while( i[ni] > w ){
      if (ni>0)
        ni--;
      else 
        goto finrest;
    }
    if ( i[ni] < w){
      //Rprintf("1 rest j=%d k=%d w=%d il=%d\n", j, k, w, il);
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      if (++il>=nl)
        il -= nl;  // recycle l
    }
  }
  return;
  
  finmain:
    for (; k<BITS; k++){
      //Rprintf("2 pre j=%d k=%d w=%d il=%d\n", j, k, w, il);
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      if (++il>=nl)
        il -= nl;  // recycle l
    }
    for (++j; j<n; j++){
      for (k=0; k<BITS; k++){
        //Rprintf("2 main j=%d k=%d w=%d il=%d\n", j, k, w, il);
        if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
          b[j] &= bit_mask0(k);
        else
          b[j] |= bit_mask1(k);
        if (++il>=nl)
          il -= nl;  // recycle l
      }
    }
    n = nb%BITS;
    k = 0;
  
  finrest:
    for (; k<n; k++){
      //Rprintf("2 post j=%d k=%d w=%d il=%d\n", j, k, w, il);
      if (l[il]==FALSE || l[il]==NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
      if (++il>=nl)
        il -= nl;  // recycle l
    }
}


// replace at all but negative sorted subscripts i
// there is never ZERO or NA or positive out of range
// only neg may contain out of range but needs no checking
static void bit_replace_but_sorted_one(bitint *b, int nb, const int *i, int ni, int l) {
  int jb, k, w;
  int j, n = nb / BITS;
  ni--; // serves as index into i
  for (j = 0, jb = -1; j < n; j++, jb -= BITS) {
    for (k = 0; k < BITS; k++) {
      w = jb - k;
      while (i[ni] > w) {
        if (ni > 0)
          ni--;
        else
          goto finmain;
      }
      if (i[ni] < w) {
        if (l == FALSE || l == NA_INTEGER)  // testing both allows l to be integer (not only logical)
          b[j] &= bit_mask0(k);
        else
          b[j] |= bit_mask1(k);
      }
    }
  }
  n = nb % BITS;
  k = 0;

  for (; k < n; k++) {
    w = jb - k;
    while (i[ni] > w) {
      if (ni > 0)
        ni--;
      else
        goto finrest;
    }
    if (i[ni] < w) {
      if (l == FALSE || l == NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
    }
  }
  return;

  finmain:
    for (; k < BITS; k++) {
      if (l == FALSE || l == NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
    }
    for (++j; j < n; j++) {
      for (k = 0; k < BITS; k++) {
        if (l == FALSE || l == NA_INTEGER)  // testing both allows l to be integer (not only logical)
          b[j] &= bit_mask0(k);
        else
          b[j] |= bit_mask1(k);
      }
    }
    n = nb % BITS;
    k = 0;

  finrest:
    for (; k < n; k++) {
      if (l == FALSE || l == NA_INTEGER)  // testing both allows l to be integer (not only logical)
        b[j] &= bit_mask0(k);
      else
        b[j] |= bit_mask1(k);
    }
}




// { --- special case for bit_rangediff ---
// allows y outside low high and NAs

// set all bits in low-high at y-low to TRUE
static void bit_rangediff_int2bit_lr(int low, int high, const int *y, int ny, bitint *b){
  int i, x, j, k;
  for (i=0; i<ny; i++){
    x = y[i];
    if (x != NA_INTEGER && low <= x && x <= high){
      j = (x-low)/BITS;
      k = (x-low)%BITS;
      if (~b[j] & bit_mask1(k)){
        b[j] |= bit_mask1(k);
      }
    }
  }
}

// set all bits in low-high at high-y to TRUE
static void bit_rangediff_int2bit_rl(int low, int high, const int *y, int ny, bitint *b){
  int i, x, j, k;
  for (i=0; i<ny; i++){
    x = y[i];
    if (x != NA_INTEGER && low <= x && x <= high){
      j = (high-x)/BITS;
      k = (high-x)%BITS;
      if (~b[j] & bit_mask1(k)){
        b[j] |= bit_mask1(k);
      }
    }
  }
}


// write from low to high values with zero-bit with original sign
static int bit_rangediff_bit2int_lr(int low, int high, const bitint *b, int *ret) {
  int u = 0;
  int len = high - low + 1;
  int n = len / BITS;
  int j, jb;
  for (j = 0, jb = 0; j < n; j++, jb += BITS) {
    bitint w = ~b[j];
    while (w) {
      ret[u++] = low + jb + bit_ctz32(w);
      w &= w - 1u;
    }
  }
  int rem = len % BITS;
  if (rem) {
    bitint w = (~b[j]) & bit_low_mask(rem);
    while (w) {
      ret[u++] = low + jb + bit_ctz32(w);
      w &= w - 1u;
    }
  }
  return u;
}

// write from high to low values with zero-bit with original sign
static int bit_rangediff_bit2int_rl(int low, int high, const bitint *b, int *ret) {
  int u = 0;
  int len = high - low + 1;
  int n = len / BITS;
  int j, jb;
  for (j = 0, jb = 0; j < n; j++, jb += BITS) {
    bitint w = ~b[j];
    while (w) {
      ret[u++] = high - (jb + bit_ctz32(w));
      w &= w - 1u;
    }
  }
  int rem = len % BITS;
  if (rem) {
    bitint w = (~b[j]) & bit_low_mask(rem);
    while (w) {
      ret[u++] = high - (jb + bit_ctz32(w));
      w &= w - 1u;
    }
  }
  return u;
}

// write from low to high values with zero-bit with reversed sign
static int bit_rangediff_bit2int_lr_rev(int low, int high, const bitint *b, int *ret) {
  int u = 0;
  int len = high - low + 1;
  int n = len / BITS;
  int j, jb;
  for (j = 0, jb = 0; j < n; j++, jb += BITS) {
    bitint w = ~b[j];
    while (w) {
      ret[u++] = -low - jb - bit_ctz32(w);
      w &= w - 1u;
    }
  }
  int rem = len % BITS;
  if (rem) {
    bitint w = (~b[j]) & bit_low_mask(rem);
    while (w) {
      ret[u++] = -low - jb - bit_ctz32(w);
      w &= w - 1u;
    }
  }
  return u;
}

// write from high to low values with zero-bit with reversed sign
static int bit_rangediff_bit2int_rl_rev(int low, int high, const bitint *b, int *ret) {
  int u = 0;
  int len = high - low + 1;
  int n = len / BITS;
  int j, jb;
  for (j = 0, jb = 0; j < n; j++, jb += BITS) {
    bitint w = ~b[j];
    while (w) {
      ret[u++] = (jb + bit_ctz32(w)) - high;
      w &= w - 1u;
    }
  }
  int rem = len % BITS;
  if (rem) {
    bitint w = (~b[j]) & bit_low_mask(rem);
    while (w) {
      ret[u++] = (jb + bit_ctz32(w)) - high;
      w &= w - 1u;
    }
  }
  return u;
}

// } --- special case for bit_rangediff ---


// { --- special case for bit_sort_unique and bit_sort ---
// allows NAs in i but all i must be within bit range of offset

// set all bits at i-low to TRUE and return number of NAs
static int bit_sort_int2bit_lr(const int *i, int ni, int low, bitint *b, int nb){
  int ii, ib, j, k, sumNA=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      sumNA++;
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) low, nb);
      j = ib/BITS;
      k = ib%BITS;
      b[j] |= bit_mask1(k);
    }
  }
  return sumNA;
}

// set all bits but at high-i to TRUE and return number of NAs
static int bit_sort_int2bit_rl(const int *i, int ni, int high, bitint *b, int nb){
  int ii, ib, j, k, sumNA=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      sumNA++;
    }else{
      ib = bit_check_index((int64_t) high - (int64_t) i[ii], nb);
      j = ib/BITS;
      k = ib%BITS;
      b[j] |= bit_mask1(k);
    }
  }
  return sumNA;
}


// write all TRUE bit positions+offset to i
static int bit_sort_bit2int_lr(const bitint *b, int nb, int low, int *i) {
  int ii = 0;
  int n = nb / BITS;
  int j, jb;
  for (j = 0, jb = 0; j < n; j++, jb += BITS) {
    bitint w = b[j];
    while (w) {
      i[ii++] = low + jb + bit_ctz32(w);
      w &= w - 1u;
    }
  }
  int rem = nb % BITS;
  if (rem) {
    bitint w = b[j] & bit_low_mask(rem);
    while (w) {
      i[ii++] = low + jb + bit_ctz32(w);
      w &= w - 1u;
    }
  }
  return ii;
}


static int bit_sort_bit2int_rl(const bitint *b, int nb, int high, int *i) {
  int ii = 0;
  int n = nb / BITS;
  int j, jb;
  for (j = 0, jb = 0; j < n; j++, jb += BITS) {
    bitint w = b[j];
    while (w) {
      i[ii++] = high - (jb + bit_ctz32(w));
      w &= w - 1u;
    }
  }
  int rem = nb % BITS;
  if (rem) {
    bitint w = b[j] & bit_low_mask(rem);
    while (w) {
      i[ii++] = high - (jb + bit_ctz32(w));
      w &= w - 1u;
    }
  }
  return ii;
}


// receives integers in x and returns sorted in y // [[Rcpp::export]]
// while making use of b
static int *bit_sort(bitint *b, int nb, int offset, int ni, int *x, int *y, int depth) {
  int ib, r, w, j, k, n = nb / BITS;
  int *z;
  // walk front to back and check bit values of x-offset
  // if they are FALSE do nothing but set x-offset to TRUE
  // if they are TRUE we have a duplicate and write the duplicate from front to back
  // (yes, overwriting values of x, but those can be recovered fro the bit vector)
  for (r = 0, w = 0; r < ni; r++) {
    ib = x[r] - offset;
    j = ib / BITS;
    k = ib % BITS;
    if (b[j] & bit_mask1(k)) {
      x[w++] = x[r];
    } else {
      b[j] |= bit_mask1(k);
    }
  }
  // now we have w unsorted elements in 0..(w-1)
  // now restore the sorted set of nb-w values from the bit vector
  // in positions w..(ni-1)
  // this is like bit_sort_bit2int(b, ni-w, offset, x+w);
  // but freeing the bit vector for further use
  z = x + w; // first position to write to
  r = 0;     // now used as write index
  for (j = 0, ib = 0; j < n; j++, ib += BITS) {
    bitint word = b[j];
    if (word) {
      b[j] = 0u;
      do {
        z[r++] = offset + ib + bit_ctz32(word);
        word &= word - 1u;
      } while (word);
    }
  }
  n = nb % BITS;
  if (n) {
    bitint word = b[j] & bit_low_mask(n);
    b[j] = 0u;
    while (word) {
      z[r++] = offset + ib + bit_ctz32(word);
      word &= word - 1u;
    }
  }
  // now recursively sort the w unsorted elements
  // and merge the two sorted sequences
  if (depth <= 1 || w < INSERTIONSORT_LIMIT) {
    // sorting in-place with three-way quicksort
    // because we have duplicates !!
    int_quicksort3(x, 0, w - 1);
    int_merge_union_all(x, w, x + w, ni - w, y);
    return y;
  } else {
    // sorting to y
    z = bit_sort(b, nb, offset, w, x, y, depth - 1);
    if (z == x) {
      // merge to y
      int_merge_union_all(x, w, x + w, ni - w, y);
      return y;
    } else {
      // merging inplace to x while reading from x and y
      // int_merge_union_all is stable,
      // hence first takes from the first vector
      // hence can be used here
      // xx OPTIMIZATION OPPORTUNITY: theoretically we can stop merging as soon as y[0..(w-1)] is exhausted
      //    however, presortedness is unlikely to be the case here
      //    since the w are a (duplicate) sample of ni-w
      int_merge_union_all(y, w, x + w, ni - w, x);
      return x;
    }
  }
}


// returns all positions where i-offset is not duplicated
// treat NA like all other values (except for the fact that it is not mapped into the bit vector)
static int bit_unique_compareNA(const int *i, int ni, int offset, bitint *b, int nb, int *ret){
  int ii, ib, j, k, u=0, hasNA=FALSE;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      if (!hasNA){
        hasNA = TRUE;
        ret[u++] = NA_INTEGER;
      }
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (!(b[j] & bit_mask1(k))){
        ret[u++] = i[ii];
        b[j] |= bit_mask1(k);
      }
    }
  }
  return u;
}

// returns all positions where i-offset is not duplicated
// NAs are never marked as duplicated and hence always returned in the unique set
static int bit_unique_incomparableNA(const int *i, int ni, int offset, bitint *b, int nb, int *ret){
  int ii, ib, j, k, u=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      ret[u++] = NA_INTEGER;
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (!(b[j] & bit_mask1(k))){
        ret[u++] = i[ii];
        b[j] |= bit_mask1(k);
      }
    }
  }
  return u;
}

// returns all positions where i-offset is not duplicated
// NAs are always marked as duplicated and hence never returned in the unique set
static int bit_unique_removeNA(const int *i, int ni, int offset, bitint *b, int nb, int *ret){
  int ii, ib, j, k, u=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] != NA_INTEGER){
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (!(b[j] & bit_mask1(k))){
        ret[u++] = i[ii];
        b[j] |= bit_mask1(k);
      }
    }
  }
  return u;
}

// set all bits where i-offset is duplicated
// treat NA like all other values (except for the fact that it is not mapped into the bit vector)
static void bit_duplicated_compareNA(const int *i, int ni, int offset, bitint *b, int nb, bitint *ret){
  int ii, ib, j, k, hasNA = FALSE;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      if (hasNA){
        j = ii/BITS;
        k = ii%BITS;
        ret[j] |= bit_mask1(k);
      }else
        hasNA = TRUE;
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        j = ii/BITS;
        k = ii%BITS;
        ret[j] |= bit_mask1(k);
      }else
        b[j] |= bit_mask1(k);
    }
  }
}


// set all bits where i-offset is duplicated
// NAs are never marked as duplicated and hence always returned in the unique set
static void bit_duplicated_incomparableNA(const int *i, int ni, int offset, bitint *b, int nb, bitint *ret){
  int ii, ib, j, k;
  for (ii=0; ii<ni; ii++){
    if (i[ii] != NA_INTEGER){
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        j = ii/BITS;
        k = ii%BITS;
        ret[j] |= bit_mask1(k);
      }else
        b[j] |= bit_mask1(k);
    }
  }
}


// set all bits where i-offset is duplicated
// NAs are always marked as duplicated and hence never returned in the unique set
static void bit_duplicated_removeNA(const int *i, int ni, int offset, bitint *b, int nb, bitint *ret){
  int ii, ib, j, k;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      j = ii/BITS;
      k = ii%BITS;
      ret[j] |= bit_mask1(k);
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        j = ii/BITS;
        k = ii%BITS;
        ret[j] |= bit_mask1(k);
      }else
        b[j] |= bit_mask1(k);
    }
  }
}


static int bit_anyDuplicated_compareNA(const int *i, int ni, int offset, bitint *b, int nb){
  int ii, ib, j, k, hasNA=FALSE, s=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      if (hasNA){
        s=ii+1; // one-based position of first NA duplicate
        break;
      }else
        hasNA = TRUE;
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        s=ii+1; // one-based position of first non-NA duplicate
        break;
      }else
        b[j] |= bit_mask1(k);
    }
  }
  return s;
}

// check whether any i-offset is duplicated
static int bit_anyDuplicated_incomparableNA(const int *i, int ni, int offset, bitint *b, int nb){
  int ii, ib, j, k, s=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] != NA_INTEGER){
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        s=ii+1; // one-based position of first non-NA duplicate
        break;
      }else
        b[j] |= bit_mask1(k);
    }
  }
  return s;
}

static int bit_anyDuplicated_removeNA(const int *i, int ni, int offset, bitint *b, int nb){
  int ii, ib, j, k, s=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      s=ii+1; // one-based position of first NA
      break;
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        s=ii+1; // one-based position of first non-NA duplicate
        break;
      }else
        b[j] |= bit_mask1(k);
    }
  }
  return s;
}

// return number of bits where i-offset is duplicated and the number of NAs
static void bit_sumDuplicatedNA(const int *i, int ni, int offset, bitint *b, int nb, int *ret){
  int ii, ib, j, k, s=0, sumNA=0;
  for (ii=0; ii<ni; ii++){
    if (i[ii] == NA_INTEGER){
      sumNA++;
    }else{
      ib = bit_check_index((int64_t) i[ii] - (int64_t) offset, nb);
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k))
        s++;
      else
        b[j] |= bit_mask1(k);
    }
  }
  ret[0] = s;
  ret[1] = sumNA;
}


// match x in t by first bitmapping t to trange and then verifying each x in trange
// table has NAs and each NA is mapped to TRUE
static void bit_in_table_NA(const int *t, int nt, const int *x, int nx, int tmin, int tmax, bitint *b, bitint *ret){
  int i, n = nx/BITS;
  int bt, jt, kt;
  int bx, jx, kx;
  // mark table in bits
  for (i=0; i<nt; i++){
    if (t[i] != NA_INTEGER){
      bt = t[i] - tmin;
      jt = bt/BITS;
      kt = bt%BITS;
      b[jt] |= bit_mask1(kt);
    }
  }
  for (jx=0,i=0; jx<n; jx++){
    for (kx=0; kx<BITS; kx++,i++){
      bx = x[i];
      if (bx == NA_INTEGER){
        ret[jx] |= bit_mask1(kx);
      }else if (tmin<=bx && bx<=tmax){
        bx -= tmin;
        jt = bx/BITS;
        kt = bx%BITS;
        if (b[jt] & bit_mask1(kt))
          ret[jx] |= bit_mask1(kx);
      }
    }
  }
  for (kx=0; i<nx; kx++,i++){
    bx = x[i];
    if (bx == NA_INTEGER){
      ret[jx] |= bit_mask1(kx);
    }else if (tmin<=bx && bx<=tmax){
      bx -= tmin;
      jt = bx/BITS;
      kt = bx%BITS;
      if (b[jt] & bit_mask1(kt))
        ret[jx] |= bit_mask1(kx);
    }
  }
}

// match x in t by first bitmapping t to trange and then verifying each x in trange
// table has no NAs and each NA is mapped to FALSE (do nothing)
static void bit_in_table_NoNA(const int *t, int nt, const int *x, int nx, int tmin, int tmax, bitint *b, bitint *ret){
  int i, n = nx/BITS;
  int bt, jt, kt;
  int bx, jx, kx;
  // mark table in bits
  for (i=0; i<nt; i++){
    bt = t[i] - tmin;
    jt = bt/BITS;
    kt = bt%BITS;
    b[jt] |= bit_mask1(kt);
  }
  for (jx=0,i=0; jx<n; jx++){
    for (kx=0; kx<BITS; kx++,i++){
      bx = x[i];
      if (bx != NA_INTEGER && tmin<=bx && bx<=tmax){
        bx -= tmin;
        jt = bx/BITS;
        kt = bx%BITS;
        if (b[jt] & bit_mask1(kt))
          ret[jx] |= bit_mask1(kx);
      }
    }
  }
  for (kx=0; i<nx; kx++,i++){
    bx = x[i];
    if (bx != NA_INTEGER && tmin<=bx && bx<=tmax){
      bx -= tmin;
      jt = bx/BITS;
      kt = bx%BITS;
      if (b[jt] & bit_mask1(kt))
        ret[jx] |= bit_mask1(kx);
    }
  }
}  

// match x in larger t by bitmapping t to xrange and then verifying x in xrange
// table has NAs and each NA is mapped to TRUE
static void bit_table_in_NA(const int *t, int nt, const int *x, int nx, int xmin, int xmax, bitint *b, bitint *ret){
  int i, n = nx/BITS;
  int bt, jt, kt;
  int bx, jx, kx;
  int hasna = FALSE;
  // mark table in bits until NA found
  for (i=0; i<nt; i++){
    bt = t[i];
    if (bt  == NA_INTEGER){
      hasna = TRUE;
      i++;
      break; // jump into cheaper loop
    }else if (xmin<=bt && bt<=xmax){
      bt -= xmin;
      jt = bt/BITS;
      kt = bt%BITS;
      b[jt] |= bit_mask1(kt);
    }
  }
  // mark table in bits skipping marking NA
  for (; i<nt; i++){
    bt = t[i];
    if (bt  != NA_INTEGER  && xmin<=bt && bt<=xmax){
      bt -= xmin;
      jt = bt/BITS;
      kt = bt%BITS;
      b[jt] |= bit_mask1(kt);
    }
  }
  for (jx=0,i=0; jx<n; jx++){
    for (kx=0; kx<BITS; kx++,i++){
      bx = x[i];
      if (bx == NA_INTEGER){
        if (hasna)
          ret[jx] |= bit_mask1(kx);
      }else{
        bx -= xmin;
        jt = bx/BITS;
        kt = bx%BITS;
        if (b[jt] & bit_mask1(kt))
          ret[jx] |= bit_mask1(kx);
      }
    }
  }
  for (kx=0; i<nx; kx++,i++){
    bx = x[i];
    if (bx == NA_INTEGER){
      if (hasna)
        ret[jx] |= bit_mask1(kx);
    }else{
      bx -= xmin;
      jt = bx/BITS;
      kt = bx%BITS;
      if (b[jt] & bit_mask1(kt))
        ret[jx] |= bit_mask1(kx);
    }
  }
}


static void bit_table_in_NoNA(const int *t, int nt, const int *x, int nx, int xmin, int xmax, bitint *b, bitint *ret){
  int i, n = nx/BITS;
  int bt, jt, kt;
  int bx, jx, kx;
  // mark table in bits ignoring NA
  for (i=0; i<nt; i++){
    bt = t[i];
    if (bt  != NA_INTEGER && xmin<=bt && bt<=xmax){
      bt -= xmin;
      jt = bt/BITS;
      kt = bt%BITS;
      b[jt] |= bit_mask1(kt);
    }
  }
  for (jx=0,i=0; jx<n; jx++){
    for (kx=0; kx<BITS; kx++,i++){
      bx = x[i];
      bx -= xmin;
      jt = bx/BITS;
      kt = bx%BITS;
      if (b[jt] & bit_mask1(kt))
        ret[jx] |= bit_mask1(kx);
    }
  }
  for (kx=0; i<nx; kx++,i++){
    bx = x[i];
    bx -= xmin;
    jt = bx/BITS;
    kt = bx%BITS;
    if (b[jt] & bit_mask1(kt))
      ret[jx] |= bit_mask1(kx);
  }
}


static int bit_union_NA(const int *x, int nx, const int *y, int ny, int low, bitint *b, int *ret){
  int i;
  int ib, j, k;
  int hasNA = FALSE;
  int u = 0;
  for (i=0; i<nx; i++){
    if (x[i] == NA_INTEGER){
      if (!hasNA){
        hasNA = TRUE;
        ret[u++] = NA_INTEGER;
      }
    }else{
      ib = x[i] - low;
      j = ib/BITS;
      k = ib%BITS;
      if (!(b[j] & bit_mask1(k))){
        ret[u++] = x[i];
        b[j] |= bit_mask1(k);
      }
    }
  }
  for (i=0; i<ny; i++){
    if (y[i] == NA_INTEGER){
      if (!hasNA){
        hasNA = TRUE;
        ret[u++] = NA_INTEGER;
      }
    }else{
      ib = y[i] - low;
      j = ib/BITS;
      k = ib%BITS;
      if (!(b[j] & bit_mask1(k))){
        ret[u++] = y[i];
        b[j] |= bit_mask1(k);
      }
    }
  }
  return u;
}

static int bit_union_NoNA(const int *x, int nx, const int *y, int ny, int low, bitint *b, int *ret){
  int i;
  int ib, j, k;
  int u = 0;
  for (i=0; i<nx; i++){
    ib = x[i] - low;
    j = ib/BITS;
    k = ib%BITS;
    if (!(b[j] & bit_mask1(k))){
      ret[u++] = x[i];
      b[j] |= bit_mask1(k);
    }
  }
  for (i=0; i<ny; i++){
    ib = y[i] - low;
    j = ib/BITS;
    k = ib%BITS;
    if (!(b[j] & bit_mask1(k))){
      ret[u++] = y[i];
      b[j] |= bit_mask1(k);
    }
  }
  return u;
}


// the first set (x) determines the order, hence we first register the second set
static int bit_intersect_NA(const int *x, int nx, const int *y, int ny, int low, int high, bitint *b, int *ret){
  int i;
  int ib, j, k;
  int hasNA = FALSE;
  int u = 0;
  for (i=0; i<ny; i++){
    ib = y[i];
    if (ib == NA_INTEGER){
      if (!hasNA){
        hasNA = TRUE;
      }
    }else if (low <= ib && ib <= high){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      b[j] |= bit_mask1(k);
    }
  }
  for (i=0; i<nx; i++){
    ib = x[i];
    if (ib == NA_INTEGER){
      if (hasNA){
        hasNA = FALSE;
        ret[u++] = NA_INTEGER;
      }
    }else if (low <= ib && ib <= high){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        ret[u++] = x[i];
        b[j] &= bit_mask0(k);
      }
    }
  }
  return u;
}

static int bit_intersect_NoNA(const int *x, int nx, const int *y, int ny, int low, int high, bitint *b, int *ret){
  int i;
  int ib, j, k;
  int u = 0;
  for (i=0; i<ny; i++){
    ib = y[i];
    if (low <= ib && ib <= high){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      b[j] |= bit_mask1(k);
    }
  }
  for (i=0; i<nx; i++){
    ib = x[i];
    if (low <= ib && ib <= high){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      if (b[j] & bit_mask1(k)){
        ret[u++] = x[i];
        b[j] &= bit_mask0(k);
      }
    }
  }
  return u;
}


// the first set (x) determines the order, hence we first register the second set
static int bit_setdiff_NA(const int *x, int nx, const int *y, int ny, int low, int high, bitint *b, int *ret){
  int i;
  int ib, j, k;
  int hasNA = FALSE;
  int u = 0;
  for (i=0; i<ny; i++){
    ib = y[i];
    if (ib == NA_INTEGER){
      if (!hasNA){
        hasNA = TRUE;
      }
    }else if (low <= ib && ib <= high){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      b[j] |= bit_mask1(k);
    }
  }
  for (i=0; i<nx; i++){
    ib = x[i];
    if (ib == NA_INTEGER){
      if (!hasNA){
        hasNA = TRUE;
        ret[u++] = NA_INTEGER;
      }
    }else{
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      if (~b[j] & bit_mask1(k)){
        ret[u++] = x[i];
        b[j] |= bit_mask1(k);
      }
    }
  }
  return u;
}

static int bit_setdiff_NoNA(const int *x, int nx, const int *y, int ny, int low, int high, bitint *b, int *ret){
  int i;
  int ib, j, k;
  int u = 0;
  for (i=0; i<ny; i++){
    ib = y[i];
    if (ib != NA_INTEGER && low <= ib && ib <= high){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      b[j] |= bit_mask1(k);
    }
  }
  for (i=0; i<nx; i++){
    ib = x[i] - low;
    j = ib/BITS;
    k = ib%BITS;
    if (~b[j] & bit_mask1(k)){
      ret[u++] = x[i];
      b[j] |= bit_mask1(k);
    }
  }
  return u;
}


static int bit_symdiff_NA(const int *x, int nx, const int *y, int ny, int low, int xhasNA, int yhasNA, bitint *bx, bitint *by, int *ret){
  int i;
  int j, k;
  int u = 0;
  int hasNA = (xhasNA != yhasNA) ? TRUE : FALSE;
  // register x in bx and y in by (except for NAs which we know already)
  if (yhasNA){ 
    for (i=0; i<ny; i++){
      if (y[i] != NA_INTEGER){
        j = (y[i] - low)/BITS;
        k = (y[i] - low)%BITS;
        by[j] |= bit_mask1(k);
      }
    }
  }else{
    for (i=0; i<ny; i++){
      j = (y[i] - low)/BITS;
      k = (y[i] - low)%BITS;
      by[j] |= bit_mask1(k);
    }
  }
  if (xhasNA){ 
    for (i=0; i<nx; i++){
      if (x[i] != NA_INTEGER){
        j = (x[i] - low)/BITS;
        k = (x[i] - low)%BITS;
        bx[j] |= bit_mask1(k);
      }
    }
  }else{
    for (i=0; i<nx; i++){
      j = (x[i] - low)/BITS;
      k = (x[i] - low)%BITS;
      bx[j] |= bit_mask1(k);
    }
  }
  // now scan x and y using by and bx
  if (xhasNA){ 
    for (i=0; i<nx; i++){
      if (x[i] == NA_INTEGER){
        if (hasNA){
          ret[u++] = NA_INTEGER;
          hasNA = FALSE;
        }
      }else{
        j = (x[i] - low)/BITS;
        k = (x[i] - low)%BITS;
        if (!(by[j] & bit_mask1(k))){
          by[j] |= bit_mask1(k);
          ret[u++] = x[i];
        }
      }
    }
  }else{
    for (i=0; i<nx; i++){
      j = (x[i] - low)/BITS;
      k = (x[i] - low)%BITS;
      if (!(by[j] & bit_mask1(k))){
        by[j] |= bit_mask1(k);
        ret[u++] = x[i];
      }
    }
  }
  
  if (yhasNA){ 
    for (i=0; i<ny; i++){
      if (y[i] == NA_INTEGER){
        if (hasNA){
          ret[u++] = NA_INTEGER;
          hasNA = FALSE;
        }
      }else{
        j = (y[i] - low)/BITS;
        k = (y[i] - low)%BITS;
        if (!(bx[j] & bit_mask1(k))){
          bx[j] |= bit_mask1(k);
          ret[u++] = y[i];
        }
      }
    }
  }else{
    for (i=0; i<ny; i++){
      j = (y[i] - low)/BITS;
      k = (y[i] - low)%BITS;
      if (!(bx[j] & bit_mask1(k))){
        bx[j] |= bit_mask1(k);
        ret[u++] = y[i];
      }
    }
  }
  return u;
}


static int bit_symdiff_NoNA(const int *x, int nx, const int *y, int ny, int low, bitint *bx, bitint *by, int *ret){
  int i;
  int j, k;
  int u = 0;
  // register x in bx and y in by
  for (i=0; i<ny; i++){
    j = (y[i] - low)/BITS;
    k = (y[i] - low)%BITS;
    by[j] |= bit_mask1(k);
  }
  for (i=0; i<nx; i++){
    j = (x[i] - low)/BITS;
    k = (x[i] - low)%BITS;
    bx[j] |= bit_mask1(k);
  }
  // now scan x and y using by and bx
  for (i=0; i<nx; i++){
    j = (x[i] - low)/BITS;
    k = (x[i] - low)%BITS;
    if (!(by[j] & bit_mask1(k))){
      by[j] |= bit_mask1(k);
      ret[u++] = x[i];
    }
  }
  for (i=0; i<ny; i++){
    j = (y[i] - low)/BITS;
    k = (y[i] - low)%BITS;
    if (!(bx[j] & bit_mask1(k))){
      bx[j] |= bit_mask1(k);
      ret[u++] = y[i];
    }
  }
  return u;
}



static int bit_setequal_NA(const int *x, int nx, const int *y, int ny, int low, int high, bitint *bx, bitint *by){
  int i;
  int ib, j, k;
  for (i=0; i<nx; i++){
    ib = x[i];
    if (ib != NA_INTEGER){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      bx[j] |= bit_mask1(k);
    }
  }
  for (i=0; i<ny; i++){
    ib = y[i];
    if (ib != NA_INTEGER){
      ib -= low;
      j = ib/BITS;
      k = ib%BITS;
      by[j] |= bit_mask1(k);
    }
  }
  nx = (high-low+1);
  nx = nx/BITS + (nx%BITS ? 1 : 0);
  for (i=0; i<nx; i++){
    if (bx[i]!=by[i])
      return(FALSE);
  }
  return TRUE;
}

static int bit_setequal_NoNA(const int *x, int nx, const int *y, int ny, int low, int high, bitint *bx, bitint *by){
  int i;
  int ib, j, k;
  for (i=0; i<nx; i++){
    ib = x[i] - low;
    j = ib/BITS;
    k = ib%BITS;
    bx[j] |= bit_mask1(k);
  }
  for (i=0; i<ny; i++){
    ib = y[i] - low;
    j = ib/BITS;
    k = ib%BITS;
    by[j] |= bit_mask1(k);
  }
  nx = (high-low+1);
  nx = nx/BITS + (nx%BITS ? 1 : 0);
  for (i=0; i<nx; i++){
    if (bx[i]!=by[i])
      return(FALSE);
  }
  return TRUE;
}




// } --- special case for bit_sort ---

// } --- transfer between bit and logical for certain subscripts ---




static void bit_not(bitint *b, int n){
  int i, ni= n/BITS;
  int k = n%BITS;
  for (i=0; i<ni; i++){
    b[i] = ~b[i];
  }
  if (k){
    // last bitint, clearing unused high bits
    b[i] = (~b[i]) & bit_low_mask(k);
  }
}


static void bit_and(const bitint *b1, const bitint *b2, bitint *ret, int n){
  int i, ni= n/BITS;
  int k = n%BITS;
  for (i=0; i<ni; i++){
    ret[i] = b1[i] & b2[i];
  }
  if (k){
    // last bitint, clearing unused high bits
    ret[i] = (b1[i] & b2[i]) & bit_low_mask(k);
  }
}

static void bit_or(const bitint *b1, const bitint *b2, bitint *ret, int n){
  int i, ni= n/BITS;
  int k = n%BITS;
  for (i=0; i<ni; i++){
    ret[i] = b1[i] | b2[i];
  }
  if (k){
    // last bitint, clearing unused high bits
    ret[i] = (b1[i] | b2[i]) & bit_low_mask(k);
  }
}

static void bit_xor(const bitint *b1, const bitint *b2, bitint *ret, int n){
  int i, ni= n/BITS;
  int k = n%BITS;
  for (i=0; i<ni; i++){
    ret[i] = b1[i] ^ b2[i];
  }
  if (k){
    // last bitint, clearing unused high bits
    ret[i] = (b1[i] ^ b2[i]) & bit_low_mask(k);
  }
}

static void bit_equal(const bitint *b1, const bitint *b2, bitint *ret, int n){
  int i, ni= n/BITS;
  int k = n%BITS;
  for (i=0; i<ni; i++){
    ret[i] = ~(b1[i] ^ b2[i]);
  }
  if (k){
    // last bitint, clearing unused high bits
    ret[i] = (~(b1[i] ^ b2[i])) & bit_low_mask(k);
  }
}


static int bit_sum(const bitint *b, int from, int to) {
  from--;
  to--;
  int s = 0;
  int k = from % BITS;
  int j = from / BITS;
  int k1 = to % BITS;
  int j1 = to / BITS;
  if (j < j1) {
    s += bit_popcount(b[j] & (~((bitint) 0u) << k));
    for (j++; j < j1; j++) {
      s += bit_popcount(b[j]);
    }
    k = 0;
  }
  if (j == j1 && k <= k1) {
    bitint hi = (k1 == LASTBIT) ? ~((bitint) 0u) : bit_low_mask(k1 + 1);
    s += bit_popcount(b[j] & hi & (~((bitint) 0u) << k));
  }
  return s;
}


static int bit_all(const bitint *b, int from, int to){
  from--;
  to--;
  bitint word;
  int k=from%BITS;
  int j=from/BITS;
  int k1=to%BITS;
  int j1=to/BITS;
  if (j<j1){
    word = b[j];
    for(; k<BITS; k++){
      if (!(word & bit_mask1(k)))
        return 0;
    }
    for (j++; j<j1; j++){
      if(~(b[j]))
        return 0;
    }
    k=0;
  }
  if (j==j1 && k<=k1){
    word = b[j];
    for(; k<=k1; k++){
      if (!(word & bit_mask1(k)))
        return 0;
    }
  }
  return 1;
}



static int bit_any(const bitint *b, int from, int to){
  from--;
  to--;
  bitint word;
  int k=from%BITS;
  int j=from/BITS;
  int k1=to%BITS;
  int j1=to/BITS;
  if (j<j1){
    word = b[j];
    for(; k<BITS; k++){
      if (word & bit_mask1(k))
        return 1;
    }
    for (j++; j<j1; j++){
      if(b[j])
        return 1;
    }
    k=0;
  }
  if (j == j1 && k <= k1) {
    word = b[j];
    for (; k <= k1; k++) {
      if (word & bit_mask1(k))
        return 1;
    }
  }
  return 0;
}



static int bit_min(const bitint *b, int from, int to){
  from--;
  to--;
  bitint word;
  int k=from%BITS;
  int j=from/BITS;
  int k1=to%BITS;
  int j1=to/BITS;
  if (j<j1){
    word = b[j];
    if(word){
      for(; k<BITS; k++){
        if (word & bit_mask1(k)){
          return j*BITS + k + 1;
        }
      }
    }
    for (j++; j<j1; j++){
      word = b[j];
      if (word)
        for(k=0; k<BITS ;k++){
          if (word & bit_mask1(k)){
            return j*BITS + k + 1;
          }
        }
    }
    k=0;
  }
  if (j==j1 && k<=k1){
    word = b[j];
    if (word)
      for(; k<=k1; k++){
        if (word & bit_mask1(k)){
          return j*BITS+k+1;
        }
      }
  }
  
  return NA_INTEGER;
}



static int bit_max(const bitint *b, int from, int to){
  from--;
  to--;
  bitint word;
  int k0=from%BITS;
  int j0=from/BITS;
  int k=to%BITS;
  int j=to/BITS;
  if (j>j0){
    word = b[j];
    if (word){
      for(; k>=0; k--){
        if (word & bit_mask1(k))
          return j*BITS+k+1;
      }
    }
    for (j--; j>j0; j--){
      word = b[j];
      if (word){
        for(k=LASTBIT; k>=0; k--){
          if (word & bit_mask1(k))
            return j*BITS+k+1;
        }
      }
    }
    k=LASTBIT;
  }
  if (j==j0 && k>=k0){
    word = b[j];
    if (word){
      for(; k>=k0; k--){
        if (word & bit_mask1(k))
          return j*BITS+k+1;
      }
    }
  }
  return NA_INTEGER;
}


/* R interface functions -------------------- */

static SEXP bit_sym_virtual = NULL;
static SEXP bit_sym_Length = NULL;

void bit_init_symbols(void) {
  bit_sym_virtual = install("virtual");
  bit_sym_Length = install("Length");
}

static inline int bit_length(SEXP b_) {
  SEXP bvirt = PROTECT(getAttrib(b_, bit_sym_virtual));
  SEXP bleng = PROTECT(getAttrib(bvirt, bit_sym_Length));
  int nb = asInteger(bleng);
  UNPROTECT(2);
  return nb;
}

SEXP R_bit_shiftcopy(
    SEXP bsource_  /* bit source */
, SEXP btarget_    /* bit target: assuming FALSE in the target positions and above */
, SEXP otarget_    /* offset target */
, SEXP n_          /* number of bits to copy */
){
  const bitint *bsource = (const bitint*) INTEGER_RO(bsource_);
  bitint *btarget = (bitint*) INTEGER(btarget_);
  int otarget = asInteger(otarget_);
  int n = asInteger(n_);
  bit_shiftcopy(bsource, btarget, otarget, n);
  return(btarget_);
}

SEXP R_bit_reverse(
  SEXP bsource_  /* bit source */
, SEXP btarget_  /* bit target: assuming equal length and FALSE in the target positions and above */
){
  const bitint *bsource = (const bitint*) INTEGER_RO(bsource_);
  bitint *btarget = (bitint*) INTEGER(btarget_);
  int ns = bit_length(bsource_);
  int nt = bit_length(btarget_);
  if (ns!= nt)
    Rf_error("source and target must have same length in R_bit_reverse"); // # nocov
  bit_reverse(bsource, btarget, ns);
  return(btarget_);
}

// alters b_
SEXP R_bit_recycle(SEXP b_, SEXP r_){
  bitint *b = (bitint*) INTEGER(b_);
  const bitint *r = (const bitint*) INTEGER_RO(r_);
  int nb = bit_length(b_);
  int nr = bit_length(r_);
  if (nr == 0)
    return b_;
  int dr,i,k,n;
  if (nb<nr){
    k = nb % BITS;
    n = nb / BITS;
    for (i=0; i<n; i++)
      b[i] = r[i];
    if (k){
      b[i] = r[i] & bit_low_mask(k);
    }
  }else{
    k = nr % BITS;
    n = nr / BITS;
    for (i=0; i<n; i++)
      b[i] = r[i];
    if (k){
      b[i] = r[i];
    }
    while(nr<nb){
      dr = nb - nr;
      if (dr>nr)
        dr = nr;
      bit_shiftcopy(b, b, nr, dr);
      nr += dr;
    }
    k = nb % BITS;
    if (k) {
      b[nb / BITS] &= bit_low_mask(k);
    }
  }
  return(b_);
}


// alters l_
SEXP R_bit_get_logical(SEXP b_, SEXP l_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  int *l = LOGICAL(l_);
  const int *range = INTEGER_RO(range_);
  bit_get(b, l, range[0], range[1]);
  return(l_);
}

// alters l_
SEXP R_bit_get_integer(SEXP b_, SEXP l_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  int *l = INTEGER(l_);
  const int *range = INTEGER_RO(range_);
  bit_get(b, l, range[0], range[1]);
  return(l_);
}


// alters b_ in place only when unshared
SEXP R_bit_set_logical(SEXP b_, SEXP l_, SEXP range_){
  PROTECT(b_ = bit_maybe_duplicate(b_));
  bitint *b = (bitint*) INTEGER(b_);
  const int *l = LOGICAL_RO(l_);
  const int *range = INTEGER_RO(range_);
  int nr, nl = LENGTH(l_);
  if (nl==1) 
    bit_set_one(b, l[0], range[0], range[1]);
  else if (nl == (nr = range[1] - range[0] + 1)) 
    bit_set(b, l, range[0], range[1]);
  else
    bit_set_recycle(b, l, range[0], range[1], nl);
  UNPROTECT(1);
  return(b_);
}

// alters b_
SEXP R_bit_set_integer(SEXP b_, SEXP l_, SEXP range_){
  bitint *b = (bitint*) INTEGER(b_);
  const int *l = INTEGER_RO(l_);
  const int *range = INTEGER_RO(range_);
  int nl = LENGTH(l_);
  if (nl==1) 
    bit_set_one(b, l[0], range[0], range[1]);
  else 
    bit_set(b, l, range[0], range[1]);
  return(b_);
}

SEXP R_bit_mask_tail(SEXP b_, SEXP dn_) {
  bitint *b = (bitint *) INTEGER(b_);
  b[LENGTH(b_) - 1] &= bit_low_mask(asInteger(dn_));
  return b_;
}


SEXP R_bit_which(SEXP b_, SEXP s_, SEXP range_, SEXP negative_) {
  const bitint *b = (const bitint *) INTEGER_RO(b_);
  const int *range = INTEGER_RO(range_);
  int s = asInteger(s_);
  int neg = asLogical(negative_);
  int npos = bit_sum(b, range[0], range[1]);
  int expected = neg ? (range[1] - range[0] + 1) - npos : npos;
  if (s != expected) {
    Rf_error("wrong poslength");
  }
  SEXP ret_ = PROTECT(allocVector(INTSXP, s));
  if (s > 0) {
    int *ret = INTEGER(ret_);
    if (neg) {
      bit_which_negative(b, ret, range[0], range[1]);
    } else {
      bit_which_positive(b, ret, range[0], range[1], 0);
    }
  }
  UNPROTECT(1);
  return ret_;
}


SEXP R_bit_sort(SEXP b_, SEXP i_, SEXP range_, SEXP na_last_, SEXP depth_){
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  int *i = INTEGER(i_);
  const int *r = INTEGER_RO(range_);
  int na_last = asLogical(na_last_);
  int ni = LENGTH(i_);
  int depth = asInteger(depth_);
  //SEXP x_;
  SEXP y_;
  //PROTECT( x_ = allocVector(INTSXP,ni) );
  PROTECT( y_ = allocVector(INTSXP,ni) );
  //int *x = INTEGER(x_);
  int *y = INTEGER(y_);
  int *z;
  int ii;
  GetRNGstate();
  if (na_last==FALSE){
    // NAs at beginning
    //for(ii=ni-1;ii>=r[2]; ii--)
    //  x[ii] = i[ii];
    z = bit_sort(b, nb, r[0], ni-r[2], i+r[2], y+r[2], depth) - r[2];
    for(ii=r[2]-1;ii>=0; ii--){
      z[ii] = NA_INTEGER;
    }
  }else{
    // NAs at end
    //for (ii=ni-r[2]-1; ii>=0; ii--)
    //  x[ii] = i[ii];
    z = bit_sort(b, nb, r[0], ni-r[2], i, y, depth);
    for(ii=ni-r[2]; ii<ni; ii++)
      z[ii] = NA_INTEGER;
  }
  PutRNGstate();
  UNPROTECT(1);
  if (z==i){
    return i_;
  }else{
    return y_;
  }
}

SEXP R_bit_sort_unique(SEXP b_, SEXP i_, SEXP range_, SEXP nalast_, SEXP decreasing_) {
  bitint *b = (bitint *) INTEGER(b_);
  int nb = bit_length(b_);
  int nalast = asLogical(nalast_);
  int decreasing = asLogical(decreasing_);
  const int *i = INTEGER_RO(i_);
  const int *r = INTEGER_RO(range_);
  int ni = LENGTH(i_);
  int sumNA;
  SEXP ret_;
  int *ret;
  if (decreasing)
    sumNA = bit_sort_int2bit_rl(i, ni, r[1], b, nb);
  else
    sumNA = bit_sort_int2bit_lr(i, ni, r[0], b, nb);
  if (sumNA == 0 || nalast == NA_LOGICAL) {
    PROTECT(ret_ = allocVector(INTSXP, ni));
    ret = INTEGER(ret_);
    if (decreasing)
      ni = bit_sort_bit2int_rl(b, nb, r[1], ret);
    else
      ni = bit_sort_bit2int_lr(b, nb, r[0], ret);
    ret_ = Rf_lengthgets(ret_, ni);  // no REPROTECT needed as long as we leave function immediately
  } else if (nalast == TRUE) {
    PROTECT(ret_ = allocVector(INTSXP, ni + 1));
    ret = INTEGER(ret_);
    if (decreasing)
      ni = bit_sort_bit2int_rl(b, nb, r[1], ret);
    else
      ni = bit_sort_bit2int_lr(b, nb, r[0], ret);
    ret[ni] = NA_INTEGER;
    ret_ = Rf_lengthgets(ret_, ni + 1);  // no REPROTECT needed as long as we leave function immediately
  } else {
    PROTECT(ret_ = allocVector(INTSXP, ni + 1));
    ret = INTEGER(ret_);
    ret[0] = NA_INTEGER;
    if (decreasing)
      ni = bit_sort_bit2int_rl(b, nb, r[1], ret + 1);
    else
      ni = bit_sort_bit2int_lr(b, nb, r[0], ret + 1);
    ret_ = Rf_lengthgets(ret_, ni + 1);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_bit_rangediff(SEXP b_, SEXP rx_, SEXP y_, SEXP revx_, SEXP revy_) {
  bitint *b = (bitint *) INTEGER(b_);
  int revx = asLogical(revx_);
  int revy = asLogical(revy_);
  const int *rx = INTEGER_RO(rx_);
  const int *y = INTEGER_RO(y_);
  int nx, ny = LENGTH(y_);
  SEXP ret_;
  int *ret;
  int decreasing = 0;
  if (rx[0] > rx[1]) {
    decreasing = 1;
    nx = rx[0] - rx[1] + 1;
  } else {
    nx = rx[1] - rx[0] + 1;
  }
  PROTECT(ret_ = allocVector(INTSXP, nx));
  ret = INTEGER(ret_);
  if (decreasing) {
    if (revx) {
      if (revy) {
        bit_rangediff_int2bit_lr(rx[1], rx[0], y, ny, b);
        nx = bit_rangediff_bit2int_lr_rev(rx[1], rx[0], b, ret);
      } else {
        bit_rangediff_int2bit_rl(-rx[0], -rx[1], y, ny, b);
        nx = bit_rangediff_bit2int_rl(-rx[0], -rx[1], b, ret);
      }
    } else {
      if (revy) {
        bit_rangediff_int2bit_lr(-rx[0], -rx[1], y, ny, b);
        nx = bit_rangediff_bit2int_lr_rev(-rx[0], -rx[1], b, ret);
      } else {
        bit_rangediff_int2bit_rl(rx[1], rx[0], y, ny, b);
        nx = bit_rangediff_bit2int_rl(rx[1], rx[0], b, ret);
      }
    }
  } else {
    if (revx) {
      if (revy) {
        bit_rangediff_int2bit_rl(rx[0], rx[1], y, ny, b);
        nx = bit_rangediff_bit2int_rl_rev(rx[0], rx[1], b, ret);
      } else {
        bit_rangediff_int2bit_lr(-rx[1], -rx[0], y, ny, b);
        nx = bit_rangediff_bit2int_lr(-rx[1], -rx[0], b, ret);
      }
    } else {
      if (revy) {
        bit_rangediff_int2bit_rl(-rx[1], -rx[0], y, ny, b);
        nx = bit_rangediff_bit2int_rl_rev(-rx[1], -rx[0], b, ret);
      } else {
        bit_rangediff_int2bit_lr(rx[0], rx[1], y, ny, b);
        nx = bit_rangediff_bit2int_lr(rx[0], rx[1], b, ret);
      }
    }
  }
  ret_ = Rf_lengthgets(ret_, nx);  // no REPROTECT needed as long as we leave function immediately
  UNPROTECT(1);
  return(ret_);
}


SEXP R_bit_unique(SEXP b_, SEXP i_, SEXP range_, SEXP na_rm_){
  SEXP ret_;
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  int na_rm = asLogical(na_rm_);
  const int *i = INTEGER_RO(i_);
  const int *r = INTEGER_RO(range_);
  int n = LENGTH(i_);
  PROTECT( ret_ = allocVector(INTSXP,n) );
  int *ret = INTEGER(ret_);
  if (na_rm == NA_INTEGER){
    n = bit_unique_compareNA(i, n, r[0], b, nb, ret);
  }else if (na_rm == FALSE){
    n = bit_unique_incomparableNA(i, n, r[0], b, nb, ret);
  }else{  // na_rm == TRUE
    n = bit_unique_removeNA(i, n, r[0], b, nb, ret);
  }
  ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  UNPROTECT(1);
  return(ret_);
}

SEXP R_bit_duplicated(SEXP b_, SEXP i_, SEXP range_, SEXP ret_, SEXP na_rm_){
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  bitint *ret = (bitint*) INTEGER(ret_);
  int na_rm = asLogical(na_rm_);
  const int *i = INTEGER_RO(i_);
  const int *r = INTEGER_RO(range_);
  int n = LENGTH(i_);
  if (na_rm == NA_INTEGER){
    bit_duplicated_compareNA(i, n, r[0], b, nb, ret);
  }else if (na_rm == FALSE){
    bit_duplicated_incomparableNA(i, n, r[0], b, nb, ret);
  }else{  // na_rm == TRUE
    bit_duplicated_removeNA(i, n, r[0], b, nb, ret);
  }
  return(ret_);
}

SEXP R_bit_in_table(SEXP b_, SEXP i_, SEXP t_, SEXP range_na_, SEXP ret_){
  bitint *b = (bitint*) INTEGER(b_);
  bitint *ret = (bitint*) INTEGER(ret_);
  const int *i = INTEGER_RO(i_);
  const int *t = INTEGER_RO(t_);
  int ni = LENGTH(i_);
  int nt = LENGTH(t_);
  const int *range_na = INTEGER_RO(range_na_);
  if (range_na[2]>0)
    bit_in_table_NA(t, nt, i, ni, range_na[0], range_na[1], b, ret);
  else
    bit_in_table_NoNA(t, nt, i, ni, range_na[0], range_na[1], b, ret);
  return(ret_);
}

SEXP R_bit_table_in(SEXP b_, SEXP i_, SEXP t_, SEXP range_na_, SEXP ret_){
  bitint *b = (bitint*) INTEGER(b_);
  bitint *ret = (bitint*) INTEGER(ret_);
  const int *i = INTEGER_RO(i_);
  const int *t = INTEGER_RO(t_);
  int ni = LENGTH(i_);
  int nt = LENGTH(t_);
  const int *range_na = INTEGER_RO(range_na_);
  if (range_na[2]>0)
    bit_table_in_NA(t, nt, i, ni, range_na[0], range_na[1], b, ret);
  else
    bit_table_in_NoNA(t, nt, i, ni, range_na[0], range_na[1], b, ret);
  return(ret_);
}


SEXP R_bit_union(SEXP b_, SEXP x_, SEXP y_, SEXP range_na_){
  SEXP ret_;
  bitint *b = (bitint*) INTEGER(b_);
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  const int *range_na = INTEGER_RO(range_na_);
  int n=nx+ny;
  PROTECT( ret_ = allocVector(INTSXP,n) );
  int *ret = INTEGER(ret_);
  if (range_na[2]>0){
    n = bit_union_NA(x, nx, y, ny, range_na[0], b, ret);
  }else{
    n = bit_union_NoNA(x, nx, y, ny, range_na[0], b, ret);
  }
  ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  UNPROTECT(1);
  return(ret_);
}


SEXP R_bit_intersect(SEXP b_, SEXP x_, SEXP y_, SEXP range_na_){
  SEXP ret_;
  bitint *b = (bitint*) INTEGER(b_);
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  const int *range_na = INTEGER_RO(range_na_);
  // intersection can't wind up with more than this many elements
  int nmin = nx < ny ? nx : ny;
  PROTECT( ret_ = allocVector(INTSXP, nmin) );
  int *ret = INTEGER(ret_);
  int n;
  if (range_na[2] > 0) {
    n = bit_intersect_NA(x, nx, y, ny, range_na[0], range_na[1], b, ret);
  } else {
    n = bit_intersect_NoNA(x, nx, y, ny, range_na[0], range_na[1], b, ret);
  }
  if (n < nmin) {
    ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  }
  UNPROTECT(1);
  return(ret_);
}

SEXP R_bit_setdiff(SEXP b_, SEXP x_, SEXP y_, SEXP range_na_){
  SEXP ret_;
  bitint *b = (bitint*) INTEGER(b_);
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  const int *range_na = INTEGER_RO(range_na_);
  int n=nx;
  PROTECT( ret_ = allocVector(INTSXP,n) );
  int *ret = INTEGER(ret_);
  if (range_na[2]>0){
    n = bit_setdiff_NA(x, nx, y, ny, range_na[0], range_na[1], b, ret);
  }else{
    n = bit_setdiff_NoNA(x, nx, y, ny, range_na[0], range_na[1], b, ret);
  }
  ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  UNPROTECT(1);
  return(ret_);
}

SEXP R_bit_symdiff(SEXP bx_, SEXP by_, SEXP x_, SEXP y_, SEXP range_na_, SEXP xhasNA_, SEXP yhasNA_){
  SEXP ret_;
  bitint *bx = (bitint*) INTEGER(bx_);
  bitint *by = (bitint*) INTEGER(by_);
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  const int *range_na = INTEGER_RO(range_na_);
  int xhasNA = asLogical(xhasNA_);
  int yhasNA = asLogical(yhasNA_);
  int n=nx+ny;
  PROTECT( ret_ = allocVector(INTSXP,n) );
  int *ret = INTEGER(ret_);
  if (range_na[2]>0){
    n = bit_symdiff_NA(x, nx, y, ny, range_na[0], xhasNA, yhasNA, bx, by, ret);
  }else{
    n = bit_symdiff_NoNA(x, nx, y, ny, range_na[0], bx, by, ret);
  }
  ret_ = Rf_lengthgets(ret_, n);  // no REPROTECT needed as long as we leave function immediately
  UNPROTECT(1);
  return(ret_);
}

SEXP R_bit_setequal(SEXP bx_, SEXP by_, SEXP x_, SEXP y_, SEXP range_na_){
  bitint *bx = (bitint*) INTEGER(bx_);
  bitint *by = (bitint*) INTEGER(by_);
  const int *x = INTEGER_RO(x_);
  const int *y = INTEGER_RO(y_);
  int nx = LENGTH(x_);
  int ny = LENGTH(y_);
  const int *range_na = INTEGER_RO(range_na_);
  if (range_na[2] > 0) {
    return ScalarLogical(bit_setequal_NA(x, nx, y, ny, range_na[0], range_na[1], bx, by));
  }
  return ScalarLogical(bit_setequal_NoNA(x, nx, y, ny, range_na[0], range_na[1], bx, by));
}


SEXP R_bit_anyDuplicated(SEXP b_, SEXP i_, SEXP range_, SEXP na_rm_){
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  int na_rm = asLogical(na_rm_);
  const int *i = INTEGER_RO(i_);
  const int *r = INTEGER_RO(range_);
  int n = LENGTH(i_);
  if (na_rm == NA_INTEGER) {
    return ScalarInteger(bit_anyDuplicated_compareNA(i, n, r[0], b, nb));
  }
  if (na_rm == FALSE) {
    return ScalarInteger(bit_anyDuplicated_incomparableNA(i, n, r[0], b, nb));
  }
  return ScalarInteger(bit_anyDuplicated_removeNA(i, n, r[0], b, nb));
}

SEXP R_bit_sumDuplicated(SEXP b_, SEXP i_, SEXP range_, SEXP na_rm_){
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  int na_rm = asLogical(na_rm_);
  const int *i = INTEGER_RO(i_);
  const int *r = INTEGER_RO(range_);
  int n = LENGTH(i_);
  int counter[2];
  bit_sumDuplicatedNA(i, n, r[0], b, nb, counter);
  if (na_rm == NA_INTEGER) {
    return ScalarInteger(counter[0] + ((counter[1] > 0) ? (counter[1] - 1) : 0));
  }
  if (na_rm == FALSE) {
    return ScalarInteger(counter[0]);
  }
  return ScalarInteger(counter[0] + counter[1]);
}


typedef struct {
  int *val;
  int *len;
  int n2;
  int c;
  int li;
  int ld;
  int ln;
  int s;
} RleState;

static inline bool rle_append_diff(RleState *st, int i) {
  int d = i - st->li;
  st->li = i;
  if (d == st->ld) {
    st->ln++;
    return true;
  }
  st->val[st->c] = st->ld;
  st->len[st->c] = st->ln;
  st->s += st->ln;
  st->c++;
  if (st->c == st->n2) {
    return false;
  }
  st->ld = d;
  st->ln = 1;
  return true;
}

/* last=0 means aborting rle */

SEXP R_bit_as_hi(SEXP b_, SEXP range_, SEXP offset_)
{
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  R_len_t b_length = LENGTH(b_);
  const int *range = INTEGER_RO(range_);
  int offset = asInteger(offset_);
  SEXP ret_, first_, dat_, last_, len_, retnames_, rlepackclass_;
  int protectcount = 0;

  bitint word;
  int k = (range[0] - 1) % BITS;
  int j = (range[0] - 1) / BITS;
  int k1 = (range[1] - 1) % BITS;
  int j1 = (range[1] - 1) / BITS;
  int first = NA_INTEGER;
  int last = -1;  /* setting this to NA_INTEGER means: abort rle */

  int i = NA_INTEGER; /* position */
  RleState st = {NULL, NULL, 0, 0, NA_INTEGER, NA_INTEGER, 0, 1};

  /* begin determine first and first increment d (stored in last_diff ld) */
  if (b_length > 0 && j < j1) {
    word = b[j];
    for (; k < BITS; k++) {
      if (word & bit_mask1(k)) {
        if (first == NA_INTEGER)
          first = j * BITS + k;
        else {
          st.li = j * BITS + k;
          st.ld = st.li - first;
          st.ln = 1;
          break;
        }
      }
    }
    if (!st.ln) {
      for (j++; j < j1; j++) {
        word = b[j];
        for (k = 0; k < BITS; k++) {
          if (word & bit_mask1(k)) {
            if (first == NA_INTEGER)
              first = j * BITS + k;
            else {
              st.li = j * BITS + k;
              st.ld = st.li - first;
              st.ln = 1;
              j = j1 + 1;
              break;
            }
          }
        }
      }
    }
    k = 0;
  }
  if (b_length > 0 && !st.ln && j == j1 && k <= k1) {
    word = b[j];
    for (; k <= k1; k++) {
      if (word & bit_mask1(k)) {
        if (first == NA_INTEGER)
          first = j * BITS + k;
        else {
          st.li = j * BITS + k;
          st.ld = st.li - first;
          st.ln = 1;
          break;
        }
      }
    }
  }
  /* end determine first and first increment d */

  if (first != NA_INTEGER) {  /* we have found at least one TRUE position */
    int n = range[1] - first;

    if (st.ln && n >= 3) {
      /* see function intrle in package ff:
      max RAM requirement 2x, but rle only if at least 2/3 savings,
      using 2 instead of 3 would need 50% more time,
      have max RAM requirement 2.5x for savings of any size
      NOTE that n is a fuzzy worst case estimate of the number of TRUEs
      i.e. in some cases we miss the rle abort and use rle although simple positions would cost less RAM
      */
      st.n2 = n / 3;
      st.val = (int *) R_alloc((size_t) st.n2, sizeof(int));
      st.len = (int *) R_alloc((size_t) st.n2, sizeof(int));

      i = first + st.ld;
      k = (i + 1) % BITS;
      j = (i + 1) / BITS;

      /* begin determine increments */
      if (b_length > 0 && j < j1) {
        word = b[j];
        for (; k < BITS; k++) {
          i++;
          if (word & bit_mask1(k)) {
            if (!rle_append_diff(&st, i)) {
              last = NA_INTEGER;
              j = j1 + 1;
              break;
            }
          }
        }
        if (last != NA_INTEGER) { /* not aborted rle */
          for (j++; j < j1; j++) {
            word = b[j];
            for (k = 0; k < BITS; k++) {
              i++;
              if (word & bit_mask1(k)) {
                if (!rle_append_diff(&st, i)) {
                  last = NA_INTEGER;
                  j = j1 + 1;
                  break;
                }
              }
            }
          }
        }
        k = 0;
      }
      if (b_length > 0 && last != NA_INTEGER && j == j1) { /* not aborted rle */
        word = b[j];
        for (; k <= k1; k++) {
          i++;
          if (word & bit_mask1(k)) {
            if (!rle_append_diff(&st, i)) {
              last = NA_INTEGER;
              break;
            }
          }
        }
      }
      if (last != NA_INTEGER) { /* not aborted rle */
        int *values, *lengths;
        SEXP lengths_, values_, datnames_, rleclass_;
        st.s += st.ln;
        st.val[st.c] = st.ld;
        st.len[st.c] = st.ln;
        st.c++;
        first++;
        last = range[1] - (i - st.li);
        /* end determine increments */
        PROTECT(values_ = allocVector(INTSXP, st.c));
        values = INTEGER(values_);
        memcpy(values, st.val, (size_t) st.c * sizeof(int));
        PROTECT(lengths_ = allocVector(INTSXP, st.c));
        lengths = INTEGER(lengths_);
        memcpy(lengths, st.len, (size_t) st.c * sizeof(int));

        PROTECT(dat_ = allocVector(VECSXP, 2));
        PROTECT(datnames_ = allocVector(STRSXP, 2));
        PROTECT(rleclass_ = allocVector(STRSXP, 1));

        SET_STRING_ELT(datnames_, 0, mkChar("lengths"));
        SET_STRING_ELT(datnames_, 1, mkChar("values"));
        SET_STRING_ELT(rleclass_, 0, mkChar("rle"));
        SET_VECTOR_ELT(dat_, 0, lengths_);
        SET_VECTOR_ELT(dat_, 1, values_);
        setAttrib(dat_, R_NamesSymbol, datnames_);
        classgets(dat_, rleclass_);

        protectcount += 5;
      }

    } else {
      last = NA_INTEGER; /* abort rle */
    }

    /* if rle aborted, do the simple positions */

    if (last == NA_INTEGER) {
      int *dat;

      first++;
      st.s = bit_sum(b, first, range[1]);
      PROTECT(dat_ = allocVector(INTSXP, st.s));
      dat = INTEGER(dat_);
      bit_which_positive(b, dat, first, range[1], offset);
      last = dat[st.s - 1] - offset;

      protectcount++;
    }

  } else {
    /* all FALSE */
    last = NA_INTEGER;
    st.s = 0;
    PROTECT(dat_ = allocVector(INTSXP, 0));
    protectcount++;
  }

  PROTECT(first_ = ScalarInteger(first == NA_INTEGER ? NA_INTEGER : offset + first));
  PROTECT(last_ = ScalarInteger(last == NA_INTEGER ? NA_INTEGER : offset + last));
  PROTECT(len_ = ScalarInteger(st.s));
  PROTECT(ret_ = allocVector(VECSXP, 4));

  PROTECT(retnames_ = allocVector(STRSXP, 4));
  SET_STRING_ELT(retnames_, 0, mkChar("first"));
  SET_STRING_ELT(retnames_, 1, mkChar("dat"));
  SET_STRING_ELT(retnames_, 2, mkChar("last"));
  SET_STRING_ELT(retnames_, 3, mkChar("len"));
  SET_VECTOR_ELT(ret_, 0, first_);
  SET_VECTOR_ELT(ret_, 1, dat_);
  SET_VECTOR_ELT(ret_, 2, last_);
  SET_VECTOR_ELT(ret_, 3, len_);
  setAttrib(ret_, R_NamesSymbol, retnames_);

  PROTECT(rlepackclass_ = allocVector(STRSXP, 1));
  SET_STRING_ELT(rlepackclass_, 0, mkChar("rlepack"));
  classgets(ret_, rlepackclass_);

  protectcount += 6;

  UNPROTECT(protectcount);
  return ret_;
}


// i_ must be either all pos or all neg
// we expect negative subscripts i_ to be sorted
// pos and neg may contain zeros and out of range
// but only pos may contain NAs
SEXP R_bit_extract(SEXP b_, SEXP i_){
  SEXP l_;
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  int nb = bit_length(b_);
  int *l;
  const int *i = INTEGER_RO(i_);
  int nl, ni = LENGTH(i_);
  if (ni==0){
    nl = 0;
    PROTECT( l_ = allocVector(LGLSXP,nl) );
    // only neg is sorted, hence we must identify neg
    // upper end of neg may be zero, , hence we must query lower end
    // NA is also <0 but not allowed with neg, hence we must exclude NA
  }else if(i[0]<0 && i[0] != NA_INTEGER){ 
    PROTECT( l_ = allocVector(LGLSXP,nb) );
    l = LOGICAL(l_);
    nl = bit_extract_but_sorted(b, nb, i, ni, l); // nl < n if any effective i_
    if (nl<nb){
      l_ = Rf_lengthgets(l_, nl);  // no REPROTECT needed as long as we leave function immediately
    }
  }else{
    PROTECT( l_ = allocVector(LGLSXP,ni) );
    l = LOGICAL(l_);
    nl = bit_extract_unsorted(b, nb, i, ni, l); // nl < n if i_ contains zeros
    if (nl<ni){
      l_ = Rf_lengthgets(l_, nl);  // no REPROTECT needed as long as we leave function immediately
    }
  }
  UNPROTECT(1);
  return(l_);
}

// alters b_ in place only when unshared
// we expect subscripts i_ to be sorted
// either all pos or all neg
// pos and neg may contain zeros
// only neg may contain out of range
// only pos may contain NAs
SEXP R_bit_replace(SEXP b_, SEXP i_, SEXP l_){
  int ni = LENGTH(i_);
  if (ni == 0) {
    return(b_);
  }

  PROTECT(b_ = bit_maybe_duplicate(b_));
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  const int *i = INTEGER_RO(i_);
  const int *l = LOGICAL_RO(l_);
  int nl = LENGTH(l_);
  if (i[0] < 0 && i[0] != NA_INTEGER) {
    if (nl == 1) bit_replace_but_sorted_one(b, nb, i, ni, l[0]);
    else if (nl >= (nb - ni)) bit_replace_but_sorted(b, nb, i, ni, l);
    else bit_replace_but_sorted_recycle(b, nb, i, ni, l, nl);
  } else {
    if (nl == 1) bit_replace_unsorted_one(b, i, ni, l[0]);
    else if (nl >= ni) bit_replace_unsorted(b, i, ni, l);
    else bit_replace_unsorted_recycle(b, i, ni, l, nl);
  }
  UNPROTECT(1);
  return(b_);
}


// this alters b_
SEXP R_bit_not(SEXP b_){
  bitint *b = (bitint*) INTEGER(b_);
  int nb = bit_length(b_);
  bit_not(b, nb);
  return(b_);
}

// this alters ret_
SEXP R_bit_and(SEXP b1_, SEXP b2_, SEXP ret_){
  const bitint *b1 = (const bitint*) INTEGER_RO(b1_);
  const bitint *b2 = (const bitint*) INTEGER_RO(b2_);
  bitint *ret = (bitint*) INTEGER(ret_);
  int nb = bit_length(b1_);
  bit_and(b1, b2, ret, nb);
  return(ret_);
}

// this alters ret_
SEXP R_bit_or(SEXP b1_, SEXP b2_, SEXP ret_){
  const bitint *b1 = (const bitint*) INTEGER_RO(b1_);
  const bitint *b2 = (const bitint*) INTEGER_RO(b2_);
  bitint *ret = (bitint*) INTEGER(ret_);
  int nb = bit_length(b1_);
  bit_or(b1, b2, ret, nb);
  return(ret_);
}

// this alters ret_
SEXP R_bit_xor(SEXP b1_, SEXP b2_, SEXP ret_){
  const bitint *b1 = (const bitint*) INTEGER_RO(b1_);
  const bitint *b2 = (const bitint*) INTEGER_RO(b2_);
  bitint *ret = (bitint*) INTEGER(ret_);
  int nb = bit_length(b1_);
  bit_xor(b1, b2, ret, nb);
  return(ret_);
}

// this alters ret_
SEXP R_bit_equal(SEXP b1_, SEXP b2_, SEXP ret_){
  const bitint *b1 = (const bitint*) INTEGER_RO(b1_);
  const bitint *b2 = (const bitint*) INTEGER_RO(b2_);
  bitint *ret = (bitint*) INTEGER(ret_);
  int nb = bit_length(b1_);
  bit_equal(b1, b2, ret, nb);
  return(ret_);
}


SEXP R_bit_sum(SEXP b_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  const int *range = INTEGER_RO(range_);
  return ScalarInteger(bit_sum(b, range[0], range[1]));
}

SEXP R_bit_all(SEXP b_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  const int *range = INTEGER_RO(range_);
  return ScalarLogical(bit_all(b, range[0], range[1]));
}


SEXP R_bit_any(SEXP b_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  const int *range = INTEGER_RO(range_);
  return ScalarLogical(bit_any(b, range[0], range[1]));
}

SEXP R_bit_min(SEXP b_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  const int *range = INTEGER_RO(range_);
  return ScalarInteger(bit_min(b, range[0], range[1]));
}

SEXP R_bit_max(SEXP b_, SEXP range_){
  const bitint *b = (const bitint*) INTEGER_RO(b_);
  const int *range = INTEGER_RO(range_);
  return ScalarInteger(bit_max(b, range[0], range[1]));
}

