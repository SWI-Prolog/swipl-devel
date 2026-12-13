/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1985-2026, University of Amsterdam
                              VU University Amsterdam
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

#include "pl-incl.h"

#ifndef _PL_PRIMS_H
#define _PL_PRIMS_H

typedef enum
{ MEMBER_FOUND,				/* s->cell's head may unify */
  MEMBER_NIL,				/* list ends in [] */
  MEMBER_PARTIAL,			/* s->cell is an unbound tail */
  MEMBER_NOT_LIST,			/* s->cell is a non-list tail */
  MEMBER_CYCLIC,			/* cyclic list without a match */
  MEMBER_OVERFLOW,			/* stack overflow, see s->rc */
  MEMBER_SIGNAL				/* time to check for signals */
} member_status;

typedef struct member_scan_state
{ Word		cell;			/* dereferenced current cell */
  Word		check;			/* Brent cycle check cell or NULL */
  size_t	power;			/* Brent's algorithm; init to 1 */
  size_t	lam;
  size_t	steps;
  boolex_t	rc;			/* stack overflow code */
} member_scan_state;

		 /*******************************
		 *    FUNCTION DECLARATIONS	*
		 *******************************/

#if USE_LD_MACROS
#define	unify_ptrs(t1, t2, flags)	LDFUNC(unify_ptrs, t1, t2, flags)
#define	unify_vp(vp, val)		LDFUNC(unify_vp, vp, val)
#define	compareStandard(t1, t2, eq)	LDFUNC(compareStandard, t1, t2, eq)
#define	compareStandardOrder(t1, t2, c1, c2) \
	LDFUNC(compareStandardOrder, t1, t2, c1, c2)
#define	raiseIncomparable(c1, c2)	LDFUNC(raiseIncomparable, c1, c2)
#define	skip_list(l, tailp)		LDFUNC(skip_list, l, tailp)
#define lengthList(l, e)		LDFUNC(lengthList, l, e)
#define	is_acyclic(p)			LDFUNC(is_acyclic, p)
#define	numberVars(t, opts, n)		LDFUNC(numberVars, t, opts, n)
#define	pl_statistics_ld(k, value, ld)	LDFUNC(pl_statistics_ld, k, value, ld)
#define	ground(p)			LDFUNC(ground, p)
#define	PL_same_term(t1, t2)		LDFUNC(PL_same_term, t1, t2)
#define do_unify(t1, t2)		LDFUNC(do_unify, t1, t2)
#define setarg(n, term, value, flags)   LDFUNC(setarg, n, term, value, flags)
#define member_scan(e, s)		LDFUNC(member_scan, e, s)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

HOT boolex_t	do_unify(Word t1, Word t2);
boolex_t	unify_ptrs(Word t1, Word t2, int flags);
void		unify_vp(Word vp, Word val);
bool		can_unify(Word t1, Word t2, term_t ex);
cmpex_t		compareStandard(Word t1, Word t2, bool eq);
cmpex_t		compareStandardOrder(Word t1, Word t2, Word *c1, Word *c2);
cmpex_t		raiseIncomparable(Word c1, Word c2);
cmp_t		compareAtoms(atom_t a1, atom_t a2);
intptr_t	skip_list(Word l, Word *tailp);
intptr_t	lengthList(term_t list, bool errors);
boolex_t	is_acyclic(Word p);
intptr_t	numberVars(term_t t, nv_options *opts, intptr_t n);
word		stringToList(char *s);
foreign_t	pl_sub_atom(term_t atom,
			    term_t before, term_t len, term_t after,
			    term_t sub, control_t h);
foreign_t	pl_repeat(control_t h);
foreign_t	pl_fail(void);
foreign_t	pl_true(void);
bool		pl_statistics_ld(term_t k, term_t value,
				 PL_local_data_t *ld);
bool		set_pl_option(const char *name, const char *value);
foreign_t	pl_novice(term_t old, term_t new);
Word		ground(Word p);
bool		PL_factorize_term(term_t term,
				  term_t template, term_t factors);
bool		PL_var_occurs_in(term_t var, term_t value);
COLD void		raiseInferenceLimitException(void);
bool		PL_same_term(term_t t1, term_t t2);
bool		setarg(size_t argn, term_t term, term_t value,
		       unsigned int flags);
member_status	member_scan(Word e, member_scan_state *s);

#undef LDFUNC_DECLARATIONS

#define SETARG_BACKTRACKABLE    0x1
#define SETARG_LINK		0x2

#endif /*_PL_PRIMS_H*/
