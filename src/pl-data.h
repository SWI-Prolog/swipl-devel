/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1996-2024, University of Amsterdam
			      CWI, Amsterdam
			      SWI-Prolog Solutions b.v.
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

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This file provides the access macros and inline functions for all Prolog
data. As of version 9.3.4, all Prolog data   is of type `word`, which is
64 bits, also on 32-bit hardware. The  current data representation is an
_intermediate_ between the 32/64 bit  model   of  previous  versions and
taking full advantage of the 64 bit space. Notably, where older versions
used _relative_ addresses with a _storage_   tag  that tells relative to
which memory area, the current version uses _absolute_ addresses.

Tags
====

Tags are stored in the low bits.  This allows extracting the value using
a single shift and creating a tagged version as a shift+bitwise-or.

We need type and GC bits. GC requires   two bits: the `MARK` bit is used
to mark that data  is  accessible  and   the  `FIRST`  plays  two roles:
indicate the _head of a relocation chain_ and   the end of a range while
traversing the graph of linked Prolog data. These two bits are zero when
not in GC and are used by  many   algorithms  on  terms to avoid cycles,
avoid processing terms twice, etc.

The type currently consists of a combination of type and _storage_ mask.
The latter was used to indicate the   memory  area of the (old) relative
pointer, but still keeps its role  as   type  indication. For example, a
string is represented as `TAG_STRING|STG_GLOBAL`   as Prolog data, while
the string itself is stored on the  global stack guarded by an _indirect
guard_ tagged as `TAG_STRING|STG_LOCAL`.

Types:
======

Sorted to standard order of terms:

Storage places:

	S (00)	Static/inline/trail
	L (10)	Local stack
	G (01)	Global stack
	T (00)	Trail stack
	- (00)	Inline

	      INDEX  STORAGE
----------------------------
Var		0      -
Integer		1      G-
Float		2      G
Atom		3      S
String		4      G
List		5      G
Term		6      G
Reference	7      LG
-----------------------------

Bit layout
==========

```
 63                                     8 7 6 5 4 3 2 1 0
+----------------------------------------+-+-+-+---+-----+
|                 value                  |F|M|V|stg| tag |
+----------------------------------------+-+-+-+---+-----+
```

 - The value is in the top 56 bits, so extracting it is just a
   shift.

 - Type is the low 3-bits, so a simple mask yields the coarse type.

 - Storage in bits 3 and 4 and the variant bit (V) in bit 5.  Together
   with the tag these form the kind of the cell, tagex().  The variant
   bit tells kinds apart that share tag and storage: KIND_MPQ marks
   rationals.

 - GC masks (M: mark, F: first) in bits 6 and 7.  As they are normally
   both 0, shifting suffices for this too.

 - An aligned pointer has 000 in the tag, which no atom or functor has,
   so raw pointers on the stacks never look like atoms.

 - Keeping the kind in the top byte instead was implemented and
   measured; it is slower on x86-64 and ARM64 (doc/tagging/top-tags.md).

Variables
=========

SWI-Prolog uses the `word` 0 for a  Prolog variable. Unlike most systems
that create a variable as a  _self   reference_.  The  advantage of self
references is that you can always pass Prolog data as a `word` (i.e., by
value). In SWI-Prolog we typically pass `Word`,   a  pointer to a `word`
or, when robustness against GC/SHIFT is  required, as `term_t`, which is
an offset to the local stack where we can find the `word`.

The advantage of this approach is  that  we   can  use  the _value_ of a
variable for making annotations about  it   in  many  algorithms such as
copy_term/2, variant/2, etc.

Global stack data
=================

 - Terms (compound) uses <functor_t, word*>, where functor_t
   uses `TAG_ATOM|STG_GLOBAL`.

Indirect data
-------------

Data that is too big to fit  in   a  64 bit `word` is called _indirect_.
This is stored on the global stack  as   a  binary  blob, guarded by two
equal quard words. The guards indicate the  type and length of the blob.
The guards are required for GC to be   able  to enumerate the objects on
the stack both upward and downward.

 - Using normal tag, but the storage-specifier is STG_LOCAL.  Tag
   is only INTEGER, STRING or FLOAT

 - Using value: size in words of the object * 8

 - String uses the low-order 3 bits for specifying the amount of
   padding bytes (0-7, 0 means 8).  Note that we cannot store the
   size in bytes instead as this would get a rounded down word-size
   of the blob while the size needs to be rounded up.

NOTE: the tag-numbers are  mapped  to   public  constants  (PL_*) in the
type_map array in pl-fli.c.  Make  sure   this  is  consistent  with the
definitions below. Also the tagtypeex[] array defined in pl-setup.c must
be kept consistent.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#include "os/pl-buffer.h"

#define LMASK_BITS	8		/* total # mask bits */

#define TAG_MASK	0x00000007L	/* mask for tag */
#define TAG_VAR		0x00000000L	/* tag for variable (= 0L) */
#define TAG_ATTVAR	0x00000001L	/* tag for attributed variable */
#define TAG_FLOAT	0x00000002L	/* Floating point number */
#define TAG_INTEGER	0x00000003L	/* Tagged small int, 64-bit indirect, */
					/* GMP mpz or mpq (rational) */
#define TAG_STRING	0x00000004L	/* String */
#define TAG_ATOM	0x00000005L	/* an atom */
#define TAG_COMPOUND	0x00000006L	/* Compound term */
#define TAG_REFERENCE	0x00000007L	/* Reference pointer */

					/* Trail tag-bits */
#define TAG_TRAILMASK	0x00000001L	/* mask for tag */
#define TAG_TRAILADDR	0x00000000L	/* Trail-only: address */
#define TAG_TRAILVAL	0x00000001L	/* Trail-only: value */
#define tagTrailPtr(p)	((Word)((uintptr_t)(p)|TAG_TRAILVAL))
#define isTrailVal(p)	((uintptr_t)(p)&TAG_TRAILVAL)
#define trailValP(p)	((Word)((uintptr_t)(p)&~TAG_TRAILMASK))
#define trailVal(p)	(*trailValP(p))

#define STG_MASK	(0x3<<3)
#define STG_STATIC	(0x0<<3)	/* storage masks */
#define STG_GLOBAL	(0x1<<3)	/* global stack */
#define STG_LOCAL	(0x2<<3)	/* local stack */
#define STG_RESERVED	(0x3<<3)

#define STG_INLINE	STG_STATIC
#define STG_TRAIL	STG_STATIC

/* The variant bit distinguishes kinds that share a tag and storage, such
   as integers and rationals.  tagex() includes it.
*/
#define VARIANT_BIT	(0x1<<5)
#define TAGEX_MASK	(TAG_MASK|STG_MASK|VARIANT_BIT)

/* The kind of an indirect is its tagex() without the storage: the
   tag or, for rationals, KIND_MPQ.  consIndirect() and mkIndHdr() take
   a kind and indKind() returns it for a cell or a header, so the kind
   survives copying an indirect.
*/
#define KIND_MPQ	(TAG_INTEGER|VARIANT_BIT)
#define indKind(w)	((word)tagex(w) & ~(word)STG_MASK)

#define MARK_MASK	(0x1<<6)	/* GC mark */
#define FIRST_MASK	(0x2<<6)	/* GC first mark */

#define set_marked(p)	do { *(p) |= MARK_MASK; } while(0)
#define set_first(p)	do { *(p) |= FIRST_MASK; } while(0)
#define clear_marked(p)	do { *(p) &= ~MARK_MASK; } while(0)
#define clear_first(p)	do { *(p) &= ~FIRST_MASK; } while(0)
#define clear_both(p)	do { *(p) &= ~(FIRST_MASK|MARK_MASK); } while(0)
#define is_marked(p)	(*(p) & MARK_MASK)
#define is_first(p)	(*(p) & FIRST_MASK)
#define is_marked_or_first(p) (*(p) & (MARK_MASK|FIRST_MASK))

#define tag(w)		((w) & TAG_MASK)
#define storage(w)	((w) & STG_MASK)
#define hasTag(w, t)	(tag(w) == (t))
#define valInt(w)	((sword)(w) >> LMASK_BITS)
#define valUInt(w)	((word)(w) >> LMASK_BITS)
#define CELL_VAL_SHIFT	LMASK_BITS
/* CELL_VAL_SHIFT is the lowest bit of the value of a small integer or
   index cell.  Multiplicative hashes of cells shift it out first, so
   consecutive values step by 1 (see child_hash() in pl-trie.c).
*/

		 /*******************************
		 *	  EXTENDED TAG		*
		 *******************************/

#define EXBIT(w)	((word)1<<(w))
#define INDIRECT_BM	( EXBIT(STG_GLOBAL|TAG_INTEGER) | \
			  EXBIT(STG_LOCAL|TAG_INTEGER) | \
			  EXBIT(STG_GLOBAL|KIND_MPQ) | \
			  EXBIT(STG_LOCAL|KIND_MPQ) | \
			  EXBIT(STG_GLOBAL|TAG_FLOAT) | \
			  EXBIT(STG_LOCAL|TAG_FLOAT) | \
			  EXBIT(STG_GLOBAL|TAG_STRING) | \
			  EXBIT(STG_LOCAL|TAG_STRING) \
			)

#define tagex(w)	((w) & TAGEX_MASK)
#define isIndirect(w)	(EXBIT(tagex(w)) & INDIRECT_BM)

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Code outside this file must not depend on   the bit layout of a cell. It
uses the tagex() values below, the  constructors   and  tests  below and
consPtr()/valPtr() from pl-inline.h rather   than  LMASK_BITS, STG_* and
storage().

The TAGEX_* values are what tagex()  returns   and  may  be used as case
labels. The second group are cells   that  never appear as Prolog data:
private markers of the compiler, read/1, tries and variant/2.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define TAGEX_COUNT		64	/* tagex() is in 0..TAGEX_COUNT-1 */

#define TAGEX_VAR		(TAG_VAR|STG_STATIC)
#define TAGEX_ATTVAR		(TAG_ATTVAR|STG_GLOBAL)
#define TAGEX_INDIRECT_FLOAT	(TAG_FLOAT|STG_GLOBAL)
#define TAGEX_TAGGED_INT	(TAG_INTEGER|STG_INLINE)
#define TAGEX_INDIRECT_INT	(TAG_INTEGER|STG_GLOBAL)	/* MPZ (int64) */
#define TAGEX_INDIRECT_MPQ	(KIND_MPQ|STG_GLOBAL)
#define TAGEX_PTRINT		(TAG_INTEGER|STG_INLINE|VARIANT_BIT)
#define TAGEX_INDIRECT_STRING	(TAG_STRING|STG_GLOBAL)
#define TAGEX_ATOM		(TAG_ATOM|STG_STATIC)
#define TAGEX_FUNCTOR		(TAG_ATOM|STG_GLOBAL)
#define TAGEX_COMPOUND		(TAG_COMPOUND|STG_GLOBAL)
#define TAGEX_REF		(TAG_REFERENCE|STG_GLOBAL)
#define TAGEX_REF_LOCAL		(TAG_REFERENCE|STG_LOCAL)

#define TAGEX_VARINFO		(TAG_VAR|STG_RESERVED)	  /* compiler, read/1 */
#define TAGEX_TRIE_RESERVED	(TAG_VAR|STG_LOCAL)	  /* trie special keys */
#define TAGEX_TRIE_ATTVAR	(TAG_ATTVAR|STG_STATIC)	  /* <begin_attvar N> */
#define TAGEX_TRIE_ATTVAR_END	(TAG_ATTVAR|STG_RESERVED) /* <end_attvar N> */
#define TAGEX_VARIANT_COMPOUND	(TAG_COMPOUND|STG_STATIC) /* variant/2 */
#define TAGEX_VARREF		(TAG_REFERENCE|STG_STATIC) /* decompiler */

/* Cells holding a number (index, counter) rather than an address.
   consTagged(n, tx) is a cell with tagex() tx and value n.
*/
#define consTagged(n, tx)	(((word)(n)<<LMASK_BITS)|(tx))
#define valTagged(w)		((word)(w)>>LMASK_BITS)

/* Cells holding an address.  The address is a word; consPtr() and
   valPtr() in pl-inline.h are the typed versions.  Adding
   addrDelta(d) to a pointer cell moves its address by d bytes.
   consAddr() drops the top LMASK_BITS bits of the address and
   valAddr() restores them by sign extension, so the top LMASK_BITS+1
   bits of an address must be equal.  Solaris on 64-bit SPARC maps
   the stacks near the top of the address space.
*/
#define consAddr(a, tx)		(((word)(a)<<LMASK_BITS)|(tx))
#define valAddr(w)		((word)((sword)(w)>>LMASK_BITS))
#define addrDelta(d)		((word)(d)<<LMASK_BITS)

/* Storage tests.  The current layout uses the same bits for different
   purposes depending on where the cell lives.

     - isGlobalPtr(w) is true if w points into the global stack.  It is
       also true for a functor_t, so callers that may see a functor
       must test isFunctor() first.
     - isIndirectHdr(w) is true if a cell _on the global stack_ is the
       guard of an indirect.  isMarkedOrIndHdr(w) is true if the cell
       has a GC bit set or is such a guard; GC uses it to scan the
       global stack downward.
     - isLocalPtr(w) is true if a cell _outside the global stack_ points
       into the local stack.  Such cells only exist during GC and stack
       shifts and in PushPtr()/PopPtr() references.
*/
#define isGlobalPtr(w)		(storage(w) == STG_GLOBAL)
#define INDHDR_BIT		STG_LOCAL
#define isIndirectHdr(w)	(storage(w) == STG_LOCAL)
#define isMarkedOrIndHdr(w)	((w) & (MARK_MASK|FIRST_MASK|INDHDR_BIT))
#define isLocalPtr(w)		(storage(w) == STG_LOCAL)
#define isLocalRef(w)		(tagex(w) == TAGEX_REF_LOCAL)

/* nonFunctorKey(k) modifies a hash key such that it differs from any
   functor_t.  Used for clause index keys of indirect data.
*/
#define nonFunctorKey(k)	((k) & ~consTagged(0, STG_GLOBAL))


		 /*******************************
		 *	 BASIC TYPE TESTS	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
For atom, we use tagex() to avoid detecting functor_t on stacks. This is
only important for the  atom-garbage  collector   that  must  make  this
distinction while scanning the global stack   as well as for record-keys
and while loading .wic files.  It comes at no price.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/*#define isVar(w)	(tag(w)   == TAG_VAR)*/
#define isVar(w)	((w)      == (word)0)
#define isAtom(w)	(tagex(w) == (TAG_ATOM|STG_STATIC))
#define isFunctor(w)	(tagex(w) == (TAG_ATOM|STG_GLOBAL))
#define isTextAtom(w)	(isAtom(w) && ison(atomValue(w)->type, PL_BLOB_TEXT))
#define isCallableAtom(w) (isTextAtom(w) || (w == ATOM_nil))
#define isRational(w)	hasTag(w, TAG_INTEGER)
#define isFloat(w)	hasTag(w, TAG_FLOAT)
#define isString(w)	hasTag(w, TAG_STRING)
#define isTerm(w)	hasTag(w, TAG_COMPOUND)
#define isConst(w)	(isAtom(w) || isTaggedInt(w)) /* H_ATOM, B_ATOM, H_SMALLINT, B_SMALLINT */

#if O_BIGNUM
#define isInteger(w)	( isTaggedInt(w) || \
			  tagex(w) == TAGEX_INDIRECT_INT )
#else
#define isInteger(w)	isRational(w)
#endif

		 /*******************************
		 *	    REFERENCES		*
		 *******************************/

#define isRef(w)	hasTag(w, TAG_REFERENCE)
#define unRef(w)	valPtr(w)
#define deRef(p)	{ while(isRef(*(p))) (p) = unRef(*(p)); }
#define deRef2(p, d)	{ (d) = (p); deRef(d); }
#define makeRefG(p)	consPtr(p, TAG_REFERENCE|STG_GLOBAL)
#ifdef O_ATTVAR
#define needsRef(w)	(tag(w) <= TAG_ATTVAR)
#else
#define needsRef(w)	isVar(w)
#endif

/* We use local references during GC and shift */
#define makeRefLok(p)	consPtr(p, TAG_REFERENCE|STG_LOCAL)
#define makeRefLG(p)	((void*)(p) >= (void*)lBase ? makeRefLok(p) : makeRefG(p))

		 /*******************************
		 *	 POINTER CELLS		*
		 *******************************/

#define consCompound(p)	consPtr(p, TAGEX_COMPOUND)
#define consAttVar(p)	consPtr(p, TAGEX_ATTVAR)
/* kind is TAG_FLOAT, TAG_INTEGER, KIND_MPQ or TAG_STRING */
#define consIndirect(p, kind) consPtr(p, (kind)|STG_GLOBAL)


		 /*******************************
		 *	COMPOUNDS AND LISTS	*
		 *******************************/

#define functorTerm(w)	word2functor(valueTerm(w)->definition)
#define arityTerm(w)	arityFunctor(valueTerm(w)->definition)
#define valueTerm(w)	((Functor)valPtr(w))
#define hasFunctor(w,f) (isTerm(w) && valueTerm(w)->definition == (f))
#define argTerm(w, n)	(valueTerm(w)->arguments[n])
#define argTermP(w, n)	(&argTerm(w, n))

#define isList(w)	hasFunctor(w, FUNCTOR_dot2)
#define isNil(w)	((w) == ATOM_nil)

		 /*******************************
		 *     ATTRIBUTED VARIABLES	*
		 *******************************/

#define isAttVar(w)	hasTag(w, TAG_ATTVAR)
#define valPAttVar(w)	valPtr(w)

#define canBind(w)	needsRef(w)


		 /*******************************
		 *	      INDIRECTS		*
		 *******************************/

#if SIZEOF_WORD == 8
#define PADBITS 3
#define PADMASK (sizeof(word)-1)
#else
#error "Word must be 8 bytes"
#endif

static inline word
mkIndHdr(size_t size, int tag)
{ return consTagged((word)size<<PADBITS, tag|STG_LOCAL);
}

static inline size_t
wsizeofInd(word w)
{ return (size_t)(valTagged(w)>>PADBITS);
}

#define addressIndirect(w)	valPtr(w)		/* Pointer to start guard */
#define valIndirectP(w)		(((Word)valPtr(w))+1)	/* Pointer to the blob data */

#define padHdr(iw)		((size_t)((valTagged(iw) & PADMASK) ?	\
					  (valTagged(iw) & PADMASK) : sizeof(word)))
#define mkPadHdr(n)		consTagged((n)&PADMASK, 0)
#define mkBlobHdr(n,pad,tag)	(mkIndHdr(n, tag)|mkPadHdr(pad))
#define wsizeofIndirect(w)	(wsizeofInd(*addressIndirect(w)))

/* isTaggedInt() is true for small integers and pointer integers: both
   hold their value as a small integer.  A pointer integer (TAGEX_PTRINT,
   with the variant bit) holds a C pointer created by PL_put_pointer() and
   friends.  It is an integer to Prolog, but never identical to a plain
   integer: unification fails and compare/3 orders it directly after the
   plain integer with the same value.  Prolog code cannot create one.
*/
#define isTaggedInt(w)	(((w) & (TAG_MASK|STG_MASK)) == (TAG_INTEGER|STG_INLINE))
#define isPtrInt(w)	(tagex(w) == TAGEX_PTRINT)
#define consPtrInt(i)	(consInt(i)|VARIANT_BIT)
/* O_BIG_ADDRESS: pointers may not fit a small integer.  64-bit Android
   tags heap pointers in the top byte.  PL_put_pointer() then creates a
   plain (big) integer and PL_get_pointer() accepts integers that are not
   small.  Elsewhere such a pointer raises a representation error.
*/
#ifndef O_BIG_ADDRESS
#if SIZEOF_VOIDP == 8 && defined(__ANDROID__)
#define O_BIG_ADDRESS 1
#else
#define O_BIG_ADDRESS 0
#endif
#endif
/* isInlineInt(w) is isTaggedInt(w) for a w that is known to be an
   integer (tag(w) == TAG_INTEGER), i.e., it tells a tagged integer from
   an indirect one.  It is cheaper than isTaggedInt().
*/
#define isInlineInt(w)	(storage(w) == STG_INLINE)


/* valFloat(w) moved to pl-inline.h */
#define isBString(w)	(isString(w) && ((char *)valIndirectP(w))[0] == 'B')
#define isWString(w)	(isString(w) && ((char *)valIndirectP(w))[0] == 'W')

		 /*******************************
		 *	       VALUES		*
		 *******************************/

/* TODO: putting a prototype here to satisfy the compiler, but fetchAtomArray()
 * may want to be moved somewhere else.  */
static inline Atom	fetchAtomArray(size_t index);
#define indexAtom(w)	((size_t)valTagged(w))
#define atomValue(w)	fetchAtomArray(indexAtom(w))
#define stringAtom(w)	(atomValue(w)->name)

		 /*******************************
		 *	      FUNCTORS		*
		 *******************************/

#define F_ARITY_BITS	5		/* upto 32 inlined arity */
#define F_ARITY_MASK	((1<<F_ARITY_BITS)-1)
#define MK_FUNCTOR(n, a) (functor_t)consTagged(((word)(n)<<F_ARITY_BITS)|(a), \
					       TAG_ATOM|STG_GLOBAL)
#define functorHashValue(f, n)	(valTagged(f) & ((n)-1))
#define indexFunctor(w)	((size_t)(valTagged(w)>>F_ARITY_BITS))
#define valueFunctor(w) fetchFunctorArray(indexFunctor(w))
#define _arityFunc_(w)	((size_t)(valTagged(w) & F_ARITY_MASK))
#define arityFunctor(w) (unlikely(_arityFunc_(w) == F_ARITY_MASK) \
				? valueFunctor(w)->arity \
				: _arityFunc_(w) )
#define isAtomFunctor(w) (arityFunctor(w) == 0)
#define nameFunctor(w)	(valueFunctor(w)->name)

		 /*******************************
		 *	  DERIVED TESTS		*
		 *******************************/

#define nonvar(w)	(!isVar(w))
#define isNumber(w)	(isRational(w) || isFloat(w))
#define isAtomic(w)	(!canBind(w) && !isTerm(w))


		 /*******************************
		 *	   CREATING WORDS	*
		 *******************************/

#define consInt(n)	(((word)(n)<<LMASK_BITS) | TAG_INTEGER)
#define consUInt(n)	(((word)(n)<<LMASK_BITS) | TAG_INTEGER)
#define TAGGED_INT_BITS	(WORDBITSIZE-LMASK_BITS) /* bits in a tagged int */
