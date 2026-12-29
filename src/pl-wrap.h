/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2019-2022, University of Amsterdam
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

#ifndef _PL_WRAP_H
#define _PL_WRAP_H

typedef struct closure
{ struct definition def;
} closure;

#if USE_LD_MACROS
#define	get_closure_predicate(t, def)	LDFUNC(get_closure_predicate, t, def)
#define	unify_wrapped_goal(t, head, def, wname) \
	LDFUNC(unify_wrapped_goal, t, head, def, wname)
#endif /*USE_LD_MACROS*/

extern PL_blob_t _PL_closure_blob;	/* defined in pl-wrap.c */

/* True if w is a closure or a term whose name is a closure */

static inline bool
is_closure_goal(word w)
{ if ( isTerm(w) )
    w = valueFunctor(word2functor(valueTerm(w)->definition))->name;

  return isAtom(w) && atomValue(word2atom(w))->type == &_PL_closure_blob;
}

/* A wrapper supervisor starts with S_CALLWRAPPER or S_TABLED.  Both
 * have the same arguments: <wrapper clause> <closure> <wrapper name>
 */
#define isCallWrapper(c) ((c) == encode(S_CALLWRAPPER) || \
			  (c) == encode(S_TABLED))

#define LDFUNC_DECLARATIONS

void	  initWrap(void);
void	  resetWrappedSupervisor(Definition def, bool do_linger);
void	  unregisterWrappedSupervisor(Code codes);
Code	  skipWrapperPrefix(Code PC);
bool	  get_closure_predicate(term_t t, Definition *def);
bool	  unify_wrapped_goal(term_t t, term_t head, Definition def,
			     atom_t wname);

#undef LDFUNC_DECLARATIONS


#endif /*_PL_WRAP_H*/
