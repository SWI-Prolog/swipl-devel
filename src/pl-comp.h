/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2022-2025, University of Amsterdam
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

#ifndef PL_COMP_H_INCLUDED
#define PL_COMP_H_INCLUDED

#if USE_LD_MACROS
#define	initWamTable(_) LDFUNC(initWamTable, _)
#define	get_head_and_body_clause(clause, head, body, m, flags) \
	LDFUNC(get_head_and_body_clause, clause, head, body, m, flags)
#define	compileClause(cp, head, body, proc, module, warnings, flags) \
	LDFUNC(compileClause, cp, head, body, proc, module, warnings, flags)
#define	assert_term(term, m, where, owner, loc, flags, ref) \
	LDFUNC(assert_term, term, m, where, owner, loc, flags, ref)
#define	det_goal_error(fr, PC, found) LDFUNC(det_goal_error, fr, PC, found)
#define unify_functor(t, fd, how) LDFUNC(unify_functor, t, fd, how)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

void		initWamTable(void);
void		cleanupWamTable(void);
COLD void		separate_vmi(int nop);
void		freeVarDefs(PL_local_data_t *ld);
bool		get_head_and_body_clause(term_t clause,
					 term_t head, term_t body,
					 Module *m, int *flags);
Procedure	lookupBodyProcedure(functor_t functor, Module tm);
ssize_t		compileClause(Clause *cp, Word head, Word body,
			      Procedure proc, Module module,
			      term_t warnings, int flags);
Clause		assert_term(term_t term, Module m, ClauseRef where,
			    atom_t owner, SourceLoc loc, int flags,
			    term_t ref);
bool		forAtomsInCodes(size_t size, Code PC,
				int (func)(atom_t a, void*), void *ctx);
void		register_clause_symbols(Clause clause, bool local);
bool		forAtomsAndFunctorsInClause(Clause clause,
				int (func)(atom_t a, void*), void *ctx,
				void (*ffunc)(functor_t f),
				void (*pfunc)(Procedure proc),
				void (*mfunc)(Module m));
bool		forAtomsInClause(Clause clause,
				 int (func)(atom_t a, void*), void *ctx);
Code		stepDynPC(Code PC, const code_info *ci);
bool		decompileHead(Clause clause, term_t head);
COLD bool		det_goal_error(LocalFrame fr, Code PC,
			       atom_t found);
Code		skipArgs(Code PC, ssize_t skip, ssize_t *in_hvoid);
void		fuseClauseCodes(Code PC, Code end);
void		fuseDefinition(Definition def);
bool		argKey(Code PC, size_t skip, word *key);
functor_t	cmpFunctor(int cmp);
bool		arg1Key(Code PC, word *key);
const Code	prevPC(const Clause clause, const Code pc);
bool		decompile(Clause clause, term_t term, term_t bindings);
functor_t	clause_functor(unsigned int flags);
word		pl_nth_clause(term_t p, term_t n, term_t ref,
			      control_t h);
void		wamListClause(Clause clause);
Code		wamListInstruction(IOSTREAM *out, Code relto, Code bp);
bool		unify_definition(Module ctx, term_t head, Definition def,
				 term_t thehead, int flags);
void		cleanupBreakPoints(void);
code		replacedBreak(Code PC);
code		replacedBreakUnlocked(Code PC);
int		clearBreakPointsClause(Clause clause) WUNUSED;
Clause		dupClause(Clause clause);
bool		unify_functor(term_t t, functor_t fd, int how);
void		vm_list(Code code, Code end);
Module		clauseBodyContext(const Clause cl);

#undef LDFUNC_DECLARATIONS

static inline code
fetchop(Code PC)
{ code op = decode(*PC);

  if ( unlikely(op == D_BREAK) )
    op = decode(replacedBreak(PC));

  return op;
}

static inline code			/* caller must hold the L_BREAK lock */
fetchop_unlocked(Code PC)
{ code op = decode(*PC);

  if ( unlikely(op == D_BREAK) )
    op = decode(replacedBreakUnlocked(PC));

  return op;
}

/* The A_<cmp>_VV and A_<cmp>_VI instructions differ only in the
   comparison, which is also their first argument.
*/
#define CASE_A_CMP_VV \
	case A_LT_VV: case A_GT_VV: case A_LE_VV: \
	case A_GE_VV: case A_NE_VV: case A_EQ_VV
#define CASE_A_CMP_VI \
	case A_LT_VI: case A_GT_VI: case A_LE_VI: \
	case A_GE_VI: case A_NE_VI: case A_EQ_VI

static inline bool
isACmpVV(code op)
{ switch(op)
  { CASE_A_CMP_VV:
      return true;
    default:
      return false;
  }
}

static inline Code
stepPC(Code PC)
{ code op = fetchop(PC++);

  if ( unlikely(codeTable[op].arguments == VM_DYNARGC) )
    return stepDynPC(PC, &codeTable[op]);
  else
    return PC + codeTable[op].arguments;
}


static inline Code
stepPC_unlocked(Code PC)
{ code op = fetchop_unlocked(PC++);

  if ( unlikely(codeTable[op].arguments == VM_DYNARGC) )
    return stepDynPC(PC, &codeTable[op]);
  else
    return PC + codeTable[op].arguments;
}


static inline Code
code_get_indirect(Code pc, Word mp, Word *data)
{ Word wpc = (Word)pc;		/* TBD: May not be aligned */
  word m = *wpc++;
  *data = wpc;
  wpc += wsizeofInd(m);
  *mp = m;

  return (Code)wpc;
}


static inline Code
code_get_word(Code pc, Word wp)
{ Word wpc = (Word)pc;		/* TBD: May not be aligned */
  *wp = *wpc++;

  return (Code)wpc;
}


#endif /*PL_COMP_H_INCLUDED*/
