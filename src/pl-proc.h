/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1985-2025, University of Amsterdam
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

#ifndef _PL_PROC_H
#define _PL_PROC_H

		 /*******************************
		 *    FUNCTION DECLARATIONS	*
		 *******************************/

#if USE_LD_MACROS
#define abolishThreadLocalProcedure(proc, module, unpin) \
	LDFUNC(abolishThreadLocalProcedure, proc, module, unpin)
#define	isCurrentProcedure(f, m)		LDFUNC(isCurrentProcedure, f, m)
#define	pinCurrentProcedure(f, m)		LDFUNC(pinCurrentProcedure, f, m)
#define	get_head_functor(head, fdef, flags)	LDFUNC(get_head_functor, head, fdef, flags)
#define	assertDefinition(def, clause, where)	LDFUNC(assertDefinition, def, clause, where)
#define	assertProcedure(proc, clause, where)	LDFUNC(assertProcedure, proc, clause, where)
#define	assertDynamicProcedure(proc, clause, where) \
	LDFUNC(assertDynamicProcedure, proc, clause, where)
#define	retract_clause(clause, gen)		LDFUNC(retract_clause, clause, gen)
#define	reconsultFinalizePredicate(rl, def, r)	LDFUNC(reconsultFinalizePredicate, rl, def, r)
#define	resolveProcedure(f, module)		LDFUNC(resolveProcedure, f, module)
#define	resolveVolatileProcedure(f, module)	LDFUNC(resolveVolatileProcedure, f, module)
#define	resolveMetaCallProcedure(key, extra, module) \
	LDFUNC(resolveMetaCallProcedure, key, extra, module)
#define	cachedMetaCallProcedure(key, extra, module) \
	LDFUNC(cachedMetaCallProcedure, key, extra, module)
#define	lookupBodyProcedureRef(f, module)	LDFUNC(lookupBodyProcedureRef, f, module)
#define	isCurrentProcedureRef(f, m)		LDFUNC(isCurrentProcedureRef, f, m)
#define	lookupProcedureRef(f, m)		LDFUNC(lookupProcedureRef, f, m)
#define	lookupProcedureToDefineRef(f, m)	LDFUNC(lookupProcedureToDefineRef, f, m)
#define	trapUndefined(undef)			LDFUNC(trapUndefined, undef)
#define isDefinedProcedure(def)			LDFUNC(isDefinedProcedure, def)
#define hasClausesDefinition(def)		LDFUNC(hasClausesDefinition, def)
#define localClauseGC(_)			LDFUNC(localClauseGC, _)
#define localClauseGCDue(_)			LDFUNC(localClauseGCDue, _)
#define postponeLocalClauseGC(_)		LDFUNC(postponeLocalClauseGC, _)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

Procedure	lookupProcedure(functor_t f, Module m) WUNUSED;
void		unallocProcedure(Procedure proc);
Procedure	isCurrentProcedure(functor_t f, Module m);
Procedure	pinCurrentProcedure(functor_t f, Module m);
bool		importDefinitionModule(Module m,
				       Definition def, int flags);
Procedure	lookupProcedureToDefine(functor_t def, Module m);
ClauseRef	hasClausesDefinition(Definition def);
void		installClauses(Definition def, Clause *clauses,
			       size_t count, gen_t generation);
Procedure	getDefinitionProc(Definition def);
bool		isDefinedProcedure(Procedure proc);
void		shareDefinition(Definition def);
int		unshareDefinition(Definition def);
void		lingerDefinition(Definition def);
void		setLastModifiedPredicate(Definition def, gen_t gen, int flags);
bool		get_head_functor(term_t head, functor_t *fdef,
				 int flags);
bool		get_functor(term_t descr, functor_t *fdef,
			    Module *m, term_t h, int how);
bool		get_procedure(term_t descr, Procedure *proc,
			      term_t he, int f);
bool		checkModifySystemProc(functor_t f);
bool		overruleImportedProcedure(Procedure proc, Module target);
foreign_t	pl_current_predicate(term_t name, term_t functor, control_t h);
void		clear_meta_declaration(Definition def);
void		setMetapredicateMask(Definition def, const arg_info *args);
bool		isTransparentMetamask(Definition def, const arg_info *args);
ClauseRef	assertDefinition(Definition def, Clause clause,
				 ClauseRef where);
ClauseRef	assertProcedure(Procedure proc, Clause clause,
				ClauseRef where);
ClauseRef	assertDynamicProcedure(Procedure proc, Clause clause,
				ClauseRef where);
bool		abolishProcedure(Procedure proc, Module module);
bool		abolishThreadLocalProcedure(Procedure proc, Module module,
					    bool unpin);
void		unpinProcedure(Procedure proc, Module m);
Procedure	allocProcedure(void);
void		initProcedureGC(void);
bool		retract_clause(Clause clause, gen_t gen);
bool		retractClauseDefinition(Definition def, Clause clause,
					int notify);
void		countNewClause(Clause c);
void		unallocClause(Clause c);
void		freeClause(Clause c);
void		lingerClauseRef(ClauseRef c);
void		freeClauseRef(ClauseRef cref);
void		acquire_clause(Clause cl);
int		announceErasedClause(Clause clause) WUNUSED;
void		release_clause(Clause cl);
ClauseRef	newClauseRef(Clause cl, word key);
void		registerDroppedFacts(Definition def);
size_t		removeClausesPredicate(Definition def,
				       size_t sfindex, int fromfile);
void		reconsultFinalizePredicate(sf_reload *rl, Definition def,
					   p_reload *r);
void		destroyDefinition(Definition def);
void		unallocDefinition(Definition def);
void		releaseDefinition(Definition def);
void		releaseDefinitionClause(Definition def);
void		initProcedures(void);
void		cleanupProcedures(void);
Procedure	resolveProcedure(functor_t f, Module module);
Procedure	resolveVolatileProcedure(functor_t f, Module module);
Procedure	resolveMetaCallProcedure(word key, unsigned int extra,
					 Module module);
void		flushMetaCallCache(PL_local_data_t *ld);
Procedure	lookupBodyProcedureRef(functor_t f, Module module);
Procedure	isCurrentProcedureRef(functor_t f, Module m);
Procedure	lookupProcedureRef(functor_t f, Module m);
Procedure	lookupProcedureToDefineRef(functor_t f, Module m);
bool		acquireTableProcedure(Module m, functor_t f, Procedure proc);
void		pinProcedureRef(Procedure proc);
void		acquireProcedureRef(Procedure proc);
void		releaseProcedureRef(Procedure proc);
size_t		collectVolatileProcedures(void);
void		purgeProcedureCandidates(Module m);
void		disableProcedureGC(void);
void		enableProcedureGC(void);
COLD Definition	trapUndefined(Definition undef);
foreign_t	pl_abolish(term_t atom, term_t arity);
foreign_t	pl_abolish1(term_t pred);
bool		redefineProcedure(Procedure proc, SourceFile sf,
				  unsigned int suppress);
foreign_t	pl_index(term_t pred);
Definition	autoImport(functor_t f, Module m);
foreign_t	pl_require(term_t pred);
foreign_t	pl_check_definition(term_t spec);
foreign_t	pl_list_generations(term_t desc);
foreign_t	pl_check_procedure(term_t desc);
void		checkDefinition(Definition def);
Procedure	isStaticSystemProcedure(functor_t fd);
foreign_t	pl_garbage_collect_clauses(void);
size_t		localClauseGC(void);
bool		localClauseGCDue(void);
void		postponeLocalClauseGC(void);
bool		setDynamicDefinition(Definition def, bool isdyn);
bool		implicitDynamicProcedure(Procedure proc);
bool		setThreadLocalDefinition(Definition def, bool isdyn);
bool		setAttrDefinition(Definition def, uint64_t attr, bool val);
bool		PL_meta_predicate(predicate_t def, const char*);
void		ddi_add_access_gen(DirtyDefInfo ddi, gen_t access);
void		ddi_keep_all(DirtyDefInfo ddi);
bool		ddi_contains_gen(DirtyDefInfo ddi, gen_t access);
bool		ddi_is_garbage(DirtyDefInfo ddi,
			       gen_t start, Buffer tr_starts,
			       Clause cl);
size_t		sizeof_predicate(Definition def);

#undef LDFUNC_DECLARATIONS

/* True if `def` has clauses, possibly not yet loaded, or a foreign
   function.  Use this to see whether a hook is defined. */

static inline bool
isImplemented(Definition def)
{ return def->impl.any.defined || ison(def, P_QLF_PENDING);
}

/* True if `proc`, found by enumerating a module's procedure table, is
   a volatile procedure that may be collected.  Such procedures are
   undefined.  Code that enumerates the table must skip them and must
   use acquireTableProcedure() to access other unpinned procedures.
   See procedure GC in pl-proc.c.
*/

static inline bool
isVolatileProcedure(Procedure proc)
{ return (LOAD_SEQ_CST(proc->flags)&(PROC_VOLATILE|PROC_DESTROY)) != 0;
}

		 /*******************************
		 *	INLINE DEFINITIONS	*
		 *******************************/

static inline Definition lookupDefinition(functor_t f, Module m) WUNUSED;
static inline Definition
lookupDefinition(functor_t f, Module m)
{ Procedure proc = lookupProcedure(f, m);

  return proc ? proc->definition : NULL;
}

/* The meta-call cache: see resolveMetaCallProcedure().  A hit needs
   no synchronisation.  Changes that may change what the meta-call of
   a goal resolves to call MCALL_CACHE_INVALIDATE().
*/

#define MCALL_CACHE_INVALIDATE() \
	ATOMIC_INC(&GD->procedures.mcall_generation)

static inline Procedure
cachedMetaCallProcedure(DECL_LD word key, unsigned int extra, Module m)
{ if ( likely(LD->mcall_cache.generation ==
	      GD->procedures.mcall_generation) )
  { for(int i=0; i<MCALL_CACHE_SIZE; i++)
    { if ( LD->mcall_cache.entry[i].key    == key &&
	   LD->mcall_cache.entry[i].module == m &&
	   LD->mcall_cache.entry[i].extra  == extra )
	return LD->mcall_cache.entry[i].procedure;
    }
  }

  return NULL;
}

/* The nth-0 argument of def has mode `-`
 */

static inline bool
mode_arg_is_unbound(Definition def, size_t arg0)
{ return def->impl.any.args[arg0].meta == MA_VAR;
}

static inline bool
mode_arg_is_bound(Definition def, size_t arg0)
{ return def->impl.any.args[arg0].meta == MA_NONVAR;
}

#endif /*_PL_PROC_H*/
