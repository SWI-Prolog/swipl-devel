/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/


#include "pl-incl.h"

#ifndef _PL_HEADSEL_H
#define _PL_HEADSEL_H

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Head patterns for clause selection.  See doc/vm/headsel.md.

A head pattern is the list of tests that the arguments of a call must
pass for the head of a clause to unify.  Each test applies to the
subterm at a path: an argument number followed by at most two
sub-argument numbers (all 0-based), and checks that this subterm is a
given constant (atom or small integer) or a compound with a given
functor.  A test is only reached if the test of the enclosing compound
passed.  A variable subterm in the call passes every test below it.

The pattern is *exact* if passing all its tests with nonvar subterms
implies that the head unifies.  It is not exact if the head has a
repeated variable, a constant that is not an atom or small integer, or
structure beyond the path depth or test limit: such parts are not
tested.  A pattern never rejects a call whose head unifies.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define HSEL_MAX_DEPTH	3		/* argument + 2 sub-arguments */
#define HSEL_MAX_TESTS	32		/* tests per clause */

/* Head tests (HT_CONST, HT_FUNCTOR) come from head unification.  Guard
 * tests come from the type tests, ==/2 and \==/2 against an atom or
 * small integer that start the body (see head_pattern()).  They apply
 * to the subterm after head unification.
 */

typedef enum
{ HT_CONST = 1,				/* head: atom or small integer */
  HT_FUNCTOR,				/* head: compound with functor */
  HT_TYPE,				/* guard: class in value (mask) */
  HT_EQ,				/* guard: == value */
  HT_NEQ,				/* guard: \== value */
  HT_ACMP_VI,				/* guard: <cmp> small integer value */
  HT_ACMP_VV				/* guard: <cmp> subterm at path value */
} hsel_test_kind;

#define HT_IS_GUARD(kind) ((kind) >= HT_TYPE)
#define HT_IS_ACMP(kind)  ((kind) >= HT_ACMP_VI)

/* Arithmetic guards (HT_ACMP_*) compare two small integers.  Their `cmp`
 * holds the orderings for which the comparison succeeds.  hsel_ord()
 * returns the ordering of `a` and `b` as a bit number: 0, 1 or 2.
 */
#define HSEL_ORD_LT	0x1
#define HSEL_ORD_EQ	0x2
#define HSEL_ORD_GT	0x4
#define HSEL_ORD_ALL	0x7

static inline int
hsel_ord(sword a, sword b)
{ return (a > b) - (a < b) + 1;
}

/* Classes of a subterm, as distinguished by S_HSEL_SWITCH.  HSEL_C_ATOM
 * is a text atom (atom/1), HSEL_C_BLOB any other atom, including [].
 */

#define HSEL_C_VAR	0x001
#define HSEL_C_ATTVAR	0x002
#define HSEL_C_ATOM	0x004
#define HSEL_C_BLOB	0x008
#define HSEL_C_INT	0x010
#define HSEL_C_RAT	0x020		/* rational that is not an integer */
#define HSEL_C_FLOAT	0x040
#define HSEL_C_STRING	0x080
#define HSEL_C_COMPOUND	0x100
#define HSEL_C_UNBOUND	(HSEL_C_VAR|HSEL_C_ATTVAR)
#define HSEL_C_ALL	0x1ff

#define HSEL_NCLASSES	7		/* bound classes: atom .. compound */
#define HSEL_CLASS_INDEX(c) (__builtin_ctz(c)-2)

typedef struct hsel_test
{ uint8_t	depth;			/* # valid path elements */
  uint8_t	kind;			/* hsel_test_kind */
  bool		approx;			/* guard: class does not decide */
  uint8_t	cmp;			/* HT_ACMP_*: HSEL_ORD_* that pass */
  uint16_t	path[HSEL_MAX_DEPTH];	/* 0-based argument numbers */
  bool		dup;			/* an earlier test has this path */
  code		code;			/* encoded path (see encode_paths()) */
  word		value;			/* constant, functor_t or mask */
} hsel_test;

typedef struct hsel_pattern
{ unsigned int	ntests;			/* # tests */
  bool		supported;		/* clause can be selected on */
  bool		exact;			/* head tests imply unification */
  bool		inexact;		/* not exact, not (only) by repeats */
  uint64_t	repeats;		/* arguments with a repeated var */
  bool		commits;		/* body starts with guards and ! */
  bool		ssu;			/* Head => Body or Head ?=> Body */
  hsel_test	tests[HSEL_MAX_TESTS];
} hsel_pattern;

bool	head_pattern(Clause cl, hsel_pattern *p);
Code	hselSupervisor(Definition def, Word argv);
void	hselDefinitionCleaned(Definition def);
void	hselNewMode(Definition def, Code ip, uint64_t bound);

#define HSEL_MODE_CALLS 8		/* calls binding a new argument */
Code	unify_hsel_vmi(term_t t, code op, Code ip);

/* A path is encoded in a single code: bits 0-1 hold the depth, followed
 * by three argument numbers of HSEL_PATH_BITS bits.  Tests on paths
 * with a larger argument number are dropped (see hsel_test_fits()).
 */

#if SIZEOF_CODE == 8
#define HSEL_PATH_BITS 16
#else
#define HSEL_PATH_BITS 9
#endif
#define HSEL_PATH_MAX_ARG (((size_t)1<<HSEL_PATH_BITS)-1)
#define HSEL_PATH_ARG(path, i) \
	((size_t)(((path)>>(2+HSEL_PATH_BITS*(i)))&HSEL_PATH_MAX_ARG))
#define HSEL_PATH_DEPTH(path)  ((int)((path)&0x3))

/* hsel_subterm() returns the dereferenced subterm at `path` of the
 * arguments `argv`.
 */

static inline Word
hsel_subterm(Word argv, code path)
{ Word p = argv + HSEL_PATH_ARG(path, 0);

  deRef(p);
  if ( HSEL_PATH_DEPTH(path) > 1 )
  { p = argTermP(*p, HSEL_PATH_ARG(path, 1));
    deRef(p);
    if ( HSEL_PATH_DEPTH(path) > 2 )
    { p = argTermP(*p, HSEL_PATH_ARG(path, 2));
      deRef(p);
    }
  }

  return p;
}

/* hsel_subterm_depth() is hsel_subterm() for a path whose depth is the
 * constant `depth`, for the specialised forms of S_HSEL_KEY.
 */

static inline Word
hsel_subterm_depth(Word argv, code path, int depth)
{ Word p = argv + HSEL_PATH_ARG(path, 0);

  deRef(p);
  if ( depth > 1 )
  { p = argTermP(*p, HSEL_PATH_ARG(path, 1));
    deRef(p);
    if ( depth > 2 )
    { p = argTermP(*p, HSEL_PATH_ARG(path, 2));
      deRef(p);
    }
  }

  return p;
}

/* S_HSEL_KEY(Path, Key, Unbound, Bound) is a switch on at most one Key
 * (0: none) whose bound classes have the same target.  Unbound holds
 * the targets for an unbound and an attributed variable, Bound the
 * targets for Key and anything else, as two signed offsets of half a
 * code relative to the instruction: the first in the low half.  If a
 * target does not fit (HSEL_PAIR_FITS()), no tree is built.
 *
 * S_HSEL_KEY<D><K> are S_HSEL_KEY with the same operands for a path of
 * depth D and a Key that is a functor (F) or a constant (C).  They avoid
 * decoding the path depth and the kind of key, which are data-dependent
 * branches in a single instruction otherwise.  S_HSEL_KEY remains for
 * a switch without key.  isHselKeyOp() is true for all of them.
 */

#define isHselKeyOp(op) \
	( (op) == S_HSEL_KEY || \
	  (op) == S_HSEL_KEY1C || (op) == S_HSEL_KEY1F || \
	  (op) == S_HSEL_KEY2C || (op) == S_HSEL_KEY2F || \
	  (op) == S_HSEL_KEY3C || (op) == S_HSEL_KEY3F )

#define HSEL_HALF_BITS	 (SIZEOF_CODE*4)
#define HSEL_HALF_MASK	 (((code)1<<HSEL_HALF_BITS)-1)
#define HSEL_PAIR(lo, hi) \
	(((code)(lo) & HSEL_HALF_MASK) | ((code)(hi)<<HSEL_HALF_BITS))
#define HSEL_PAIR_LO(c)	 (((scode)((code)(c)<<HSEL_HALF_BITS))>>HSEL_HALF_BITS)
#define HSEL_PAIR_HI(c)	 (((scode)(c))>>HSEL_HALF_BITS)
#define HSEL_PAIR_FITS(t) \
	((t) >= -((scode)1<<(HSEL_HALF_BITS-1)) && \
	 (t) < ((scode)1<<(HSEL_HALF_BITS-1)))

/* Keys (atoms, functors and small integers) are stored in a code, as
 * the operands of H_ATOM, H_FUNCTOR, etc.  Atoms and functors always
 * fit.  A tagged integer fits if code2word() restores it, which holds
 * for all of them if a code is a word.  hselCodeKey() returns 0 for a
 * key that does not fit; 0 is never a key.  hselKeyWord() is the
 * inverse.
 */

static inline code
hselCodeKey(word key)
{ code c = (code)key;

  if ( SIZEOF_CODE < SIZEOF_WORD && isTaggedInt(key) && code2word(c) != key )
    return 0;
  return c;
}

static inline word
hselKeyWord(code c)
{ return isTaggedInt((word)c) ? code2word(c) : (word)c;
}

/* Layout of the table of S_HSEL_SWITCH, relative to the table start.
 * Targets are offsets relative to the S_HSEL_SWITCH instruction.  A
 * bound subterm whose key is not in the table jumps on its class.
 */

#define HSEL_TAB_N	 0		/* # key/target pairs or hashed */
#define HSEL_TAB_VAR	 1		/* unbound subterm */
#define HSEL_TAB_ATTVAR	 2		/* attributed variable */
#define HSEL_TAB_CLASS	 3		/* no key matches: per bound class */
#define HSEL_TAB_KEYS	 (HSEL_TAB_CLASS+HSEL_NCLASSES)

/* A table with more than HSEL_HASH_MIN keys is a perfect hash: key k
 * is in slot hselSlot(mult, shift, k).  Its HSEL_TAB_N entry is
 * HSEL_HASHED and HSEL_TAB_KEYS holds the multiplier and shift,
 * followed by the slots (key, target) with key 0 for an empty slot.
 */

#define HSEL_HASH_MIN	 4
#define HSEL_HASHED	 ((code)1<<(sizeof(code)*8-1))
#define HSEL_CLASSES	 ((code)1<<(sizeof(code)*8-2)) /* class targets differ */
#define HSEL_NKEYS(n)	 ((size_t)((n) & ~(HSEL_HASHED|HSEL_CLASSES)))
#define HSEL_TAB_SHIFT	 (HSEL_TAB_KEYS)
#define HSEL_TAB_MULT	 (HSEL_TAB_KEYS+1)	/* CODES_PER_WORD codes */
#define HSEL_TAB_SLOTS	 (HSEL_TAB_MULT+CODES_PER_WORD)

#define hselSlot(mult, shift, key) \
	((size_t)(((uint64_t)(key)*(mult)) >> (shift)))

static inline uint64_t
hselTabMult(const code *tab)
{ uint64_t m;

  memcpy(&m, tab+HSEL_TAB_MULT, sizeof(m));
  return m;
}

/* The key of a clause choicepoint created by S_HSEL_TRY holds the
 * remaining candidates: bit i of the mask is set if the clause i+1
 * positions after the choicepoint's `cref` (counting only clauses
 * visible in the frame's generation) is a candidate.  The tag is never
 * used by an index key: hashed keys have STG_GLOBAL cleared and functor
 * keys are tagged as atoms.
 */

#define HSEL_KEY_TAG	 (TAG_COMPOUND|STG_GLOBAL)
#define HSEL_KEY_SHIFT	 7
#define isHselKey(k)	 (((k)&(TAG_MASK|STG_MASK)) == HSEL_KEY_TAG)
#define hselKeyMask(k)	 ((uint64_t)(k)>>HSEL_KEY_SHIFT)
#define mkHselKey(m)	 ((word)(((uint64_t)(m)<<HSEL_KEY_SHIFT)|HSEL_KEY_TAG))
#define HSEL_MAX_CLAUSES 32

#endif /*_PL_HEADSEL_H*/
