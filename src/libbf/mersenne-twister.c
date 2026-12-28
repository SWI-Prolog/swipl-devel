/*
 * The Mersenne Twister pseudo-random number generator (PRNG)
 *
 * This is an implementation of fast PRNG called MT19937, meaning it has a
 * period of 2^19937-1, which is a Mersenne prime.
 *
 * This PRNG is fast and suitable for non-cryptographic code.  For instance, it
 * would be perfect for Monte Carlo simulations, etc.
 *
 * For all the details on this algorithm, see the original paper:
 * http://www.math.sci.hiroshima-u.ac.jp/~m-mat/MT/ARTICLES/mt.pdf
 *
 * Written by Christian Stigen Larsen
 * Distributed under the modified BSD license.
 * 2015-02-17, 2017-12-06
 *
 * mt_randseed() is adapted from init_by_array() in mt19937ar.c, which is
 * covered by the following license:
 *
 * Copyright (C) 1997 - 2002, Makoto Matsumoto and Takuji Nishimura,
 * All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 *
 *   1. Redistributions of source code must retain the above copyright
 *      notice, this list of conditions and the following disclaimer.
 *
 *   2. Redistributions in binary form must reproduce the above copyright
 *      notice, this list of conditions and the following disclaimer in the
 *      documentation and/or other materials provided with the distribution.
 *
 *   3. The names of its contributors may not be used to endorse or promote
 *      products derived from this software without specific prior written
 *      permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
 * "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
 * LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
 * A PARTICULAR PURPOSE ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT OWNER OR
 * CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
 * EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
 * PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
 * PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
 * LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
 * NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
 * SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#include <stdio.h>
#include "mersenne-twister.h"

// Better on older Intel Core i7, but worse on newer Intel Xeon CPUs (undefine
// it on those).
//#define MT_UNROLL_MORE

/*
 * We have an array of 624 32-bit values, and there are 31 unused bits, so we
 * have a seed value of 624*32-31 = 19937 bits.
 */
#define DIFF   (MT_SIZE - MT_PERIOD)
#define MAGIC  0x9908b0df

#define M32(x) (0x80000000 & x) // 32nd MSB
#define L31(x) (0x7FFFFFFF & x) // 31 LSBs

#define UNROLL(expr) \
  y = M32(state->MT[i]) | L31(state->MT[i+1]); \
  state->MT[i] = state->MT[expr] ^ (y >> 1) ^ (y & 1 ? MAGIC : 0); \
  ++i;

void
mt_temper(MTState *state)
{ uint32_t y;

// Temper all numbers in a batch
  for (size_t i = 0; i < MT_SIZE; ++i) {
    y = state->MT[i];
    y ^= y >> 11;
    y ^= y << 7  & 0x9d2c5680;
    y ^= y << 15 & 0xefc60000;
    y ^= y >> 18;
    state->MT_TEMPERED[i] = y;
  }
}

static void
generate_numbers(MTState *state)
{
  /*
   * For performance reasons, we've unrolled the loop three times, thus
   * mitigating the need for any modulus operations. Anyway, it seems this
   * trick is old hat: http://www.quadibloc.com/crypto/co4814.htm
   */

  size_t i = 0;
  uint32_t y;

  // i = [0 ... 226]
  while ( i < DIFF ) {
    /*
     * We're doing 226 = 113*2, an even number of steps, so we can safely
     * unroll one more step here for speed:
     */
    UNROLL(i+MT_PERIOD);

#ifdef MT_UNROLL_MORE
    UNROLL(i+MT_PERIOD);
#endif
  }

  // i = [227 ... 622]
  while ( i < MT_SIZE -1 ) {
    /*
     * 623-227 = 396 = 2*2*3*3*11, so we can unroll this loop in any number
     * that evenly divides 396 (2, 4, 6, etc). Here we'll unroll 11 times.
     */
    UNROLL(i-DIFF);

#ifdef MT_UNROLL_MORE
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
    UNROLL(i-DIFF);
#endif
  }

  {
    // i = 623, last step rolls over
    y = M32(state->MT[MT_SIZE-1]) | L31(state->MT[0]);
    state->MT[MT_SIZE-1] = state->MT[MT_PERIOD-1] ^ (y >> 1) ^ (y & 1 ? MAGIC : 0);
  }

  mt_temper(state);

  state->index = 0;
}

/* Set the state from an array of 32 bit words.  This is init_by_array()
 * from the reference implementation (mt19937ar.c).  It mixes all words of
 * the seed into the entire state.
 */

void
mt_randseed(MTState *state, const uint32_t *data, size_t len)
{ uint32_t *MT = state->MT;
  uint32_t i, k;
  size_t j, n;

  state->mark  = ~0;		/* so we have no leading zeros, simplifying saving the state */
  state->index = MT_SIZE;

  MT[0] = 19650218;
  for(i=1; i<MT_SIZE; i++)
    MT[i] = 1812433253*(MT[i-1] ^ MT[i-1]>>30) + i;

  i = 1;
  j = 0;
  for(n = len > MT_SIZE ? len : MT_SIZE; n > 0; n--)
  { uint32_t key = len > 0 ? data[j] : 0; /* bigint 0 has no limbs */

    MT[i] = (MT[i] ^ (MT[i-1] ^ MT[i-1]>>30)*1664525) + key + (uint32_t)j;
    if ( ++i >= MT_SIZE )
    { MT[0] = MT[MT_SIZE-1];
      i = 1;
    }
    if ( ++j >= len )
      j = 0;
  }
  for(k=MT_SIZE-1; k > 0; k--)
  { MT[i] = (MT[i] ^ (MT[i-1] ^ MT[i-1]>>30)*1566083941) - i;
    if ( ++i >= MT_SIZE )
    { MT[0] = MT[MT_SIZE-1];
      i = 1;
    }
  }
  MT[0] = 0x80000000;		/* assure non-zero initial array */
}

uint32_t
mt_rand_u32(MTState *state)
{
  if ( state->index == MT_SIZE ) {
    generate_numbers(state);
    state->index = 0;
  }

  return state->MT_TEMPERED[state->index++];
}
