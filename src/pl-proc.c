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

/*#define O_DEBUG 1*/
#include "pl-proc.h"
#include "pl-facts.h"
#include "pl-comp.h"
#include "pl-dbref.h"
#include "pl-event.h"
#include "pl-tabling.h"
#include "pl-transaction.h"
#include "pl-util.h"
#include "pl-supervisor.h"
#include "pl-index.h"
#include "pl-qlf.h"
#include "pl-srcfile.h"
#include "pl-pro.h"
#include "pl-modul.h"
#include "pl-wam.h"
#include "pl-ddebug.h"
#include "pl-fli.h"
#include "pl-gc.h"
#include "pl-funct.h"
#include "pl-attvar.h"
#include "pl-headsel.h"

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
General  handling  of  procedures:  creation;  adding/removing  clauses;
finding source files, etc.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#undef LD
#define LD LOCAL_LD

#if USE_LD_MACROS
#define	visibleProcedure(f, m)		LDFUNC(visibleProcedure, f, m)
#define	registerDirtyDefinition(def)	LDFUNC(registerDirtyDefinition, def)
#define pinProcedure(m, f, p, c)	LDFUNC(pinProcedure, m, f, p, c)
#define lookupProcTable(m, f)		LDFUNC(lookupProcTable, m, f)
#define visibleProcedureNoPin(f, m)	LDFUNC(visibleProcedureNoPin, f, m)
#define isDefinedOrAutoloadProcedure(proc) \
	LDFUNC(isDefinedOrAutoloadProcedure, proc)
#define keepVolatileProcedure(marking, ptr) \
	LDFUNC(keepVolatileProcedure, marking, ptr)
#define destroyVolatileProcedure(proc) \
	LDFUNC(destroyVolatileProcedure, proc)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool	resetProcedure(Procedure proc, bool isnew);
static bool	abolishedProcedure(Procedure proc);
static void	unvolatileProcedure(Procedure proc);
static void	freeOrphanProcedure(Procedure proc);
static atom_t	autoLoader(Definition def);
static Procedure visibleProcedure(functor_t f, Module m);
static int	isDefinedOrAutoloadProcedure(Procedure proc);
static bool	setDynamicDefinition_unlocked(Definition def, bool isdyn);
static void	registerDirtyDefinition(Definition def);
#define registerErasedClauses(def, n) LDFUNC(registerErasedClauses, def, n)
static void	registerErasedClauses(Definition def, size_t n);
static void	unregisterDirtyDefinition(Definition def);
static void	requestMergeClauses(Definition def);
static ClauseRef find_prev(Definition def, ClauseRef prev, ClauseRef cref);
#define eraseSegment(def, clause, update) \
	LDFUNC(eraseSegment, def, clause, update)
static bool	eraseSegment(Definition def, Clause clause, bool update);
static gen_t	ddi_oldest_generation(DirtyDefInfo ddi);
static void	gcClauseRefs(void);

#undef LDFUNC_DECLARATIONS

#ifdef O_DEBUG
static bool	isProtectedCRef(ClauseRef cref);
#else
#define unprotectCRef(cref) (void)0
#define protectCRef(cref)   (void)0
#endif

/* Enforcing this limit demands we propagate NULL from lookupProcedure()
   through the whole system.  This is not done
*/
#define O_PROGLIMIT_INCL_PRED 0
#define SIZEOF_PROC (sizeof(struct procedure) + sizeof(struct definition))

/* A new definition of `fd` in `m`, used by one procedure.  If
   `permanent` is false, the definition is for a volatile procedure
   and holds a counted reference to its functor.  See procedure GC.
*/

static Definition
newDefinition(FunctorDef fd, Module m, bool permanent)
{ Definition def = allocHeapOrHalt(sizeof(*def));

  memset(def, 0, sizeof(*def));
  if ( permanent )
  { permanentFunctor(fd->functor);	/* see pl-funct.c */
  } else
  { acquireFunctor(fd->functor);	/* released by unallocDefinition() */
    def->functor_ref = true;
  }
  def->functor = fd;
  def->module  = m;
  ATOMIC_INC(&m->definitions);		/* see module GC and unallocDefinition() */
#if defined(__SANITIZE_ADDRESS__) && defined(HAVE_SANITIZER_LSAN_INTERFACE_H)
  def->name = strdup(predicateName(def));
  __lsan_ignore_object(def->name);
#endif
  def->shared  = 1;
  def->clause_refs = 1;
  if ( fd->arity > 0 )
  { def->impl.any.args = allocHeapOrHalt(sizeof(arg_info)*fd->arity);
    memset(def->impl.any.args, 0, sizeof(arg_info)*fd->arity);
  }

  return def;
}


		 /*******************************
		 *	   PROCEDURE GC		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Procedure garbage collection

Calling an undefined predicate through call/N creates a stub procedure
in the context module, and abolish/1 leaves an empty procedure.  Without
GC, programs that create predicates from data leak procedures,
definitions and functors.  This is modelled after atom and functor GC
(see pl-funct.c):

  - Kernel code may keep a procedure pointer it found, as it always
    could.  Lookups that do not count the reference, such as
    isCurrentProcedure() and lookupProcedure(), therefore pin the
    procedure (PROC_PINNED): it is never collected.  Procedures created
    by lookupProcedure() are pinned from the start.
  - Code that only needs a procedure for a while uses a counted
    reference (procedure->references): isCurrentProcedureRef(),
    lookupProcedureRef(), lookupProcedureToDefineRef(), get_procedure()
    with GP_REF and the compiler (lookupBodyProcedureRef()), and calls
    releaseProcedureRef() when done.  Registered clauses hold a
    reference for each procedure they call.  Code that enumerates a
    module's procedure table uses acquireTableProcedure().  This is
    used by assert/1, retract/1, abolish/1, clause/2, dynamic/1, etc.
    A missed path pins the procedure, i.e., it only stops collection.
  - The meta-call (resolveVolatileProcedure()) protects an unpinned
    procedure by the thread's hazard pointer
    LD->atoms.volatile_procedure until it has pushed a frame for it.
    The hazard remains until the thread resolves the next procedure.
  - '$destroy_module'/1 drops the pins of the procedures of a temporary
    module before abolishing them (unpinProcedure()).  So, a pin only
    protects a procedure that is found in a permanent module (see
    isPermanentModule()).  Lookups that do not pin protect a pinned
    procedure of any other module as if it is not pinned.
  - Unpinned procedures that are undefined are volatile
    (PROC_VOLATILE): new stubs and unpinned procedures that are
    abolished (abolishedProcedure()).  Lookups act as if volatile
    procedures do not exist.  Defining one makes it non-volatile; this
    is serialized with abolish using LOCKDEF().  Volatile procedures
    are kept in GD->procedures.gc.candidates (PROC_CANDIDATE).
  - collectVolatileProcedures() runs as part of the clause GC pass,
    under GD->clauses.cgc_active and GD->procedures.gc.mutex.  It sets
    PROC_DESTROY on unreferenced volatile candidates with a pristine
    definition, then, for each thread, clears PROC_DESTROY for the
    hazard and for definitions referenced from frames or by
    pushPredicateAccess().  It unlinks and frees the remaining ones.
  - Clauses asserted into an unpinned procedure keep their definition
    alive (CL_DEF_REF, see releaseDefinition()), as clause references
    may keep an erased clause alive after clause GC removed it.

The hazard or reference is set before checking PROC_DESTROY, while the
collector sets PROC_DESTROY before checking the hazards and references.
The hazard of a thread is scanned before its stack.  If the hazard was
replaced before the scan, the frame for the old procedure was pushed
before that and is thus found by the stack scan.  A lookup that sees
PROC_DESTROY waits for the collector by locking the mutex and retries.

The struct procedure of a collected procedure is never freed, so a
lock-free lookup that read it from the table just before it was
unlinked does not access freed memory.  Collected procedures are reused
for new procedures from the next collection onwards (allocProcedure()).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define PROC_GC_MIN_CREATED 1000	/* see considerProcedureGC() */
#define STORE_SEQ_CST(var, val) PUBLISH_HAZARD(var, val) /* atomic store */

typedef struct proc_candidate
{ Procedure	procedure;		/* The volatile procedure */
  Module	module;			/* Module it was created in */
  struct proc_candidate *next;
} proc_candidate, *ProcCandidate;

static inline void
waitProcedureGC(void)
{ simpleMutexLock(&GD->procedures.gc.mutex);
  simpleMutexUnlock(&GD->procedures.gc.mutex);
}

/* Pin `proc`, found as `f` in `m`, such that it is never collected.
   If `proc` is volatile and `create` is false, return NULL: the
   procedure is undefined, so the caller should act as if it does not
   exist.  Returns the (possibly re-looked-up) procedure or NULL.
*/

static Procedure
pinProcedure(DECL_LD Module m, functor_t f, Procedure proc, bool create)
{ for(;;)
  { unsigned int flags = LOAD_SEQ_CST(proc->flags);

    if ( (flags&PROC_PINNED) )
    { return proc;
    } else if ( (flags&PROC_DESTROY) )
    { waitProcedureGC();
    } else if ( (flags&PROC_VOLATILE) && !create )
    { return NULL;
    } else if ( COMPARE_AND_SWAP_UINT(&proc->flags, flags,
				      (flags&~PROC_VOLATILE)|PROC_PINNED) )
    { permanentFunctor(f);
      if ( lookupHTableWP(m->procedures, f) == proc )
	return proc;
					/* stale; we pinned a reused one */
    } else
    { continue;
    }

    if ( !(proc = lookupHTableWP(m->procedures, f)) )
      return NULL;
  }
}

static inline Procedure
lookupProcTable(DECL_LD Module m, functor_t f)
{ Procedure proc = lookupHTableWP(m->procedures, f);

  if ( proc && unlikely(!(LOAD_SEQ_CST(proc->flags)&PROC_PINNED)) )
    proc = pinProcedure(m, f, proc, true);

  return proc;
}

/* Push the list from `head` to `tail` onto the candidates */

static void
pushProcedureCandidates(ProcCandidate head, ProcCandidate tail)
{ ProcCandidate o;

  do
  { o          = LOAD_SEQ_CST(GD->procedures.gc.candidates);
    tail->next = o;
  } while( !COMPARE_AND_SWAP_PTR(&GD->procedures.gc.candidates, o, head) );
}

static ProcCandidate
takeProcedureCandidates(void)
{ ProcCandidate list;

  do
  { list = LOAD_SEQ_CST(GD->procedures.gc.candidates);
  } while( !COMPARE_AND_SWAP_PTR(&GD->procedures.gc.candidates, list, NULL) );

  return list;
}

static void
free_proc_list(Procedure p)
{ Procedure next;

  for(; p; p=next)
  { next = (Procedure)p->source_no;
    freeHeap(p, sizeof(*p));
  }
}

/* Called by cleanupProcedures() at halt */

static void
cleanupProcedureGC(void)
{ ProcCandidate c, next;

  for(c=takeProcedureCandidates(); c; c=next)
  { next = c->next;
    freeHeap(c, sizeof(*c));
  }
  free_proc_list(GD->procedures.gc.free);
  free_proc_list(GD->procedures.gc.pending);
  GD->procedures.gc.free = GD->procedures.gc.pending = NULL;
}

/* Procedure GC is enabled if the flag gc_code is `procedure` or
   `module` and no profile data disables it (disableProcedureGC()).
   If it is disabled, procedures are created pinned and abolishing a
   procedure does not make it volatile, i.e., procedures are never
   collected.
*/

static inline bool
procedureGCEnabled(void)
{ return ( gcCodeLevel() >= GC_CODE_PROCEDURE &&
	   !LOAD_SEQ_CST(GD->procedures.gc.disabled) );
}

#define considerProcedureGC(_) LDFUNC(considerProcedureGC, _)
static void
considerProcedureGC(DECL_LD)
{ size_t created = ATOMIC_INC(&GD->procedures.gc.created);

  if ( created >= PROC_GC_MIN_CREATED &&
       created >= (size_t)GD->statistics.predicates/4 &&
       procedureGCEnabled() &&
       !isSignalledGCThread(SIG_CLAUSE_GC) )
    signalGCThread(SIG_CLAUSE_GC);
}

/* Allocate a procedure.  Collected procedures are reused from the next
   collection onwards (see procedure GC).
*/

Procedure
allocProcedure(void)
{ Procedure proc;

  simpleMutexLock(&GD->procedures.gc.free_mutex);
  if ( (proc=GD->procedures.gc.free) )
    GD->procedures.gc.free = (Procedure)proc->source_no;
  simpleMutexUnlock(&GD->procedures.gc.free_mutex);
  if ( !proc )
    proc = allocHeapOrHalt(sizeof(struct procedure));

  return proc;
}

/* Undo allocProcedure() for a procedure that was never
   published.
*/

static void
freeUnpublishedProcedure(Procedure proc)
{ Definition def = proc->definition;
  Module m = def->module;

  ATOMIC_SUB(&m->code_size, SIZEOF_PROC);
  unallocDefinition(def);
  proc->definition = NULL;
  proc->flags = PROC_DESTROY;
  simpleMutexLock(&GD->procedures.gc.free_mutex);
  proc->source_no = (size_t)GD->procedures.gc.free;
  GD->procedures.gc.free = proc;
  simpleMutexUnlock(&GD->procedures.gc.free_mutex);
}

/* visibleProcedure() for the meta-call.  A procedure that is not
   pinned or whose pin may be dropped (see protectProcedure()) is
   protected by the thread's hazard pointer, which remains until the
   thread resolves the next procedure, after it pushed a frame for this
   one.  If it was abolished concurrently we act as if it is not
   visible.
*/

/* The visible procedure `f` defined in `m` itself, or NULL.  See
   visibleProcedureNoPin().
*/

#define moduleProcedureNoPin(f, m) LDFUNC(moduleProcedureNoPin, f, m)
static inline Procedure
moduleProcedureNoPin(DECL_LD functor_t f, Module m)
{ Procedure p;

  if ( (p = lookupHTableWP(m->procedures, f)) )
  { unsigned int flags = LOAD_SEQ_CST(p->flags);

    if ( !(flags&(PROC_VOLATILE|PROC_DESTROY)) &&
	 !((flags&PROC_PINNED) && isPermanentModule(m)) )
    { PUBLISH_HAZARD(LD->atoms.volatile_procedure, p);
      flags = LOAD_SEQ_CST(p->flags);
      if ( lookupHTableWP(m->procedures, f) != p )
	flags |= PROC_DESTROY;
    }
    if ( !(flags&(PROC_VOLATILE|PROC_DESTROY)) &&
	 isDefinedOrAutoloadProcedure(p) )
      return p;
  }

  return NULL;
}

static Procedure
visibleProcedureNoPin(DECL_LD functor_t f, Module m)
{ ListCell c;
  Procedure p;

  for(;;)
  { next:

    if ( (p = moduleProcedureNoPin(f, m)) )
      return p;

    for(c=m->supers; c; c=c->next)
    { if ( c->next )
      { if ( (p=visibleProcedureNoPin(f, c->value)) )
	  return p;
      } else
      { m = c->value;
	goto next;
      }
    }

    return NULL;
  }
}

/* Find `f` in `m` and protect it against procedure GC without pinning
   it:

     - VP_HAZARD: publish it in the thread's hazard pointer.  The caller
       must push a frame for it before calling us again.
     - VP_REF: add a reference (procedure->references).  The caller
       must call releaseProcedureRef().  Pinned procedures also get a
       reference in this case.

   The hazard or reference is set before checking PROC_DESTROY, while
   the collector sets PROC_DESTROY before checking the hazards and
   references.  Returns NULL if there is no such procedure.

   A pinned procedure needs no protection if `m` is permanent.
   Otherwise '$destroy_module'/1 may drop the pin after we tested it,
   after which the procedure may be collected.  As a module never stops
   being permanent, the order of the two tests is irrelevant.
*/

#define VP_HAZARD 0
#define VP_REF    1

#define protectProcedure(m, f, how) LDFUNC(protectProcedure, m, f, how)

static Procedure
protectProcedure(DECL_LD Module m, functor_t f, int how)
{ Procedure proc;

  while( (proc = lookupHTableWP(m->procedures, f)) )
  { if ( (LOAD_SEQ_CST(proc->flags)&PROC_PINNED) &&
	 isPermanentModule(m) )
    { if ( how == VP_REF )
	acquireProcedureRef(proc);
      return proc;
    }
    if ( how == VP_HAZARD )
      PUBLISH_HAZARD(LD->atoms.volatile_procedure, proc);
    else
      ATOMIC_INC(&proc->references);	/* seq_cst; see collector */
    if ( !(LOAD_SEQ_CST(proc->flags)&PROC_DESTROY) &&
	 lookupHTableWP(m->procedures, f) == proc )
      return proc;
    if ( how == VP_REF )
      ATOMIC_DEC(&proc->references);
    waitProcedureGC();
  }

  return NULL;
}

/* Find or create a procedure `f` in `m`, protected as described with
   protectProcedure().  New procedures are volatile.
*/

#define volatileProcedure(f, m, how) LDFUNC(volatileProcedure, f, m, how)

static Procedure
volatileProcedure(DECL_LD functor_t f, Module m, int how)
{ Procedure proc;

  for(;;)
  { if ( (proc = protectProcedure(m, f, how)) )
      return proc;

    if ( !procedureGCEnabled() )
    { proc = lookupProcedure(f, m);
      if ( how == VP_REF )
	acquireProcedureRef(proc);
      return proc;
    }

    Procedure oproc;
    Definition def = newDefinition(valueFunctor(f), m, false);
    ProcCandidate cell = allocHeapOrHalt(sizeof(*cell));

    proc = allocProcedure();
    proc->definition = def;
    proc->source_no  = 0;
    proc->flags      = 0;
    proc->references = (how == VP_REF ? 1 : 0);
    resetProcedure(proc, true);
    ATOMIC_ADD(&m->code_size, SIZEOF_PROC);
    ATOMIC_INC(&GD->statistics.predicates);
    PUBLISH_HAZARD(proc->flags, PROC_VOLATILE|PROC_CANDIDATE);
    if ( how == VP_HAZARD )
      PUBLISH_HAZARD(LD->atoms.volatile_procedure, proc);

    if ( (oproc=addHTableWP(m->procedures, f, proc)) == proc )
    { DEBUG(MSG_PROC_COUNT, Sdprintf("Created volatile %s at %p\n",
				     procedureName(proc), proc));
      cell->procedure = proc;
      cell->module    = m;
      pushProcedureCandidates(cell, cell);
      considerProcedureGC();
      return proc;
    }

    freeHeap(cell, sizeof(*cell));
    freeUnpublishedProcedure(proc);
  }
}

/* Code that enumerates a module's procedure table uses this to access
   `proc`, found as `f` in `m`, if it is not pinned.  Returns false if
   the procedure is being collected.  Otherwise the caller must call
   releaseProcedureRef() when done.
*/

bool
acquireTableProcedure(Module m, functor_t f, Procedure proc)
{ GET_LD

  ATOMIC_INC(&proc->references);	/* seq_cst; see collector */
  if ( !(LOAD_SEQ_CST(proc->flags)&PROC_DESTROY) &&
       lookupHTableWP(m->procedures, f) == proc )
    return true;
  ATOMIC_DEC(&proc->references);

  return false;
}

/* Pin `proc`, for which the caller has a counted reference */

void
pinProcedureRef(Procedure proc)
{ unsigned int flags;

  do
  { flags = LOAD_SEQ_CST(proc->flags);
    if ( (flags&PROC_PINNED) )
      return;
  } while( !COMPARE_AND_SWAP_UINT(&proc->flags, flags,
				  (flags&~PROC_VOLATILE)|PROC_PINNED) );
  permanentFunctor(proc->definition->functor->functor);
}

/* Drop the pin of `proc` in `m`.  Called by '$destroy_module'/1 for
   the procedures of a temporary module before abolishing them, such
   that procedure GC can collect them (see destroyTemporaryModule()).
   An unpinned procedure must not have clauses that do not keep its
   definition alive (see CL_DEF_REF and releaseDefinition()).
*/

void
unpinProcedure(Procedure proc, Module m)
{ Definition def = proc->definition;

  if ( !(LOAD_SEQ_CST(proc->flags)&PROC_PINNED) )
    return;
  if ( !ensureLoaded(def) )
    PL_clear_exception();

  LOCKDEF(def);
  if ( def->module == m &&
       isoff(def, P_FOREIGN|P_THREAD_LOCAL) &&
       LOAD_SEQ_CST(def->clause_refs) > 0 )
  { for(ClauseRef c = def->impl.clauses.first_clause; c; c = c->next)
    { Clause cl = c->value.clause;

      if ( isoff(cl, CL_DEF_REF) &&
	   cl->predicate == def )	/* freeClause() releases this */
      { ATOMIC_INC(&def->clause_refs);
	set(cl, CL_DEF_REF);
      }
    }
  }
  ATOMIC_AND(&proc->flags, ~PROC_PINNED);
  UNLOCKDEF(def);
}

/* Called while abolishing `proc`.  If it is not pinned, nobody keeps
   an uncounted reference to it, so we may collect it after clause GC
   has removed its clauses.  We make it volatile, which makes it
   invisible to isCurrentProcedure(), and add it to the candidates.
   Called with LOCKDEF() held, which serializes with assertDefinition_()
   making the procedure non-volatile.  Returns true if the procedure is
   a new candidate.
*/

static bool
abolishedProcedure(Procedure proc)
{ unsigned int flags;

  if ( !procedureGCEnabled() )
    return false;

  do
  { flags = LOAD_SEQ_CST(proc->flags);
    if ( (flags&(PROC_PINNED|PROC_VOLATILE)) )
      return false;
  } while( !COMPARE_AND_SWAP_UINT(&proc->flags, flags,
				  flags|PROC_VOLATILE|PROC_CANDIDATE) );

  if ( !(flags&PROC_CANDIDATE) )
  { ProcCandidate cell = allocHeapOrHalt(sizeof(*cell));

    cell->procedure = proc;
    cell->module    = proc->definition->module;
    pushProcedureCandidates(cell, cell);
  }
  MCALL_CACHE_INVALIDATE();

  return true;
}

/* resolveVolatileProcedure() is resolveProcedure() for the meta-call.
   If the predicate does not exist, it creates a volatile procedure.
   The caller must push a frame for the returned procedure before
   calling us again.
*/

Procedure
resolveVolatileProcedure(DECL_LD functor_t f, Module m0)
{ Module m = m0;
  Procedure proc;
  ListCell c;

  for(;;)				/* as visibleProcedureNoPin(), */
  { next:				/* but avoiding a call */
    if ( (proc = moduleProcedureNoPin(f, m)) )
      return proc;

    for(c=m->supers; c; c=c->next)
    { if ( c->next )
      { if ( (proc=visibleProcedureNoPin(f, c->value)) )
	  return proc;
      } else
      { m = c->value;
	goto next;
      }
    }

    break;
  }

  m = m0;

  return volatileProcedure(f, m, VP_HAZARD);
}

/* The meta-call cache

The meta-call resolves the procedure for a goal on every call: a lookup
in the context module, and one in each import module until the goal is
found.  Each lookup synchronises with concurrent table resizes and
procedure GC (memory barriers, hazard pointers).  Therefore each thread
caches the last MCALL_CACHE_SIZE resolutions, keyed by the atom or
functor of the goal, the context module and the number of extra
arguments of call/N.  A hit needs no synchronisation.

  - The cache holds a counted reference to its procedures, so
    procedure GC does not free them (see releaseProcedureRef()).
  - The cache is valid as long as LD->mcall_cache.generation equals
    GD->procedures.mcall_generation.  MCALL_CACHE_INVALIDATE()
    increments the latter for each change that may change the result
    of resolving a goal: adding a procedure to a module, a procedure
    becoming defined (clauses, flags, foreign code, the end of a reload
    or transaction) or volatile, changing the import modules and
    destroying a module.  The cache is also invalidated if a procedure
    becomes undefined (abolish, removing the clauses of a static
    procedure), as the goal may then resolve to an import module.
  - A hit that races with an invalidation returns what a lookup just
    before the change returned.
  - Volatile procedures (undefined, see procedure GC) are not cached.
*/

static void
releaseMetaCallCacheEntries(PL_local_data_t *ld)
{ for(int i=0; i<MCALL_CACHE_SIZE; i++)
  { Procedure proc = ld->mcall_cache.entry[i].procedure;

    ld->mcall_cache.entry[i].key       = 0;
    ld->mcall_cache.entry[i].module    = NULL;
    ld->mcall_cache.entry[i].extra     = 0;
    ld->mcall_cache.entry[i].procedure = NULL;
    if ( proc )
      releaseProcedureRef(proc);
  }
}

void
flushMetaCallCache(PL_local_data_t *ld)
{ releaseMetaCallCacheEntries(ld);
}

#define metaCallFunctor(key, extra) LDFUNC(metaCallFunctor, key, extra)
static functor_t
metaCallFunctor(DECL_LD word key, unsigned int extra)
{ if ( isAtom(key) )
    return lookupFunctorDef(word2atom(key), extra);
  if ( extra == 0 )
    return (functor_t)key;

  FunctorDef fd = valueFunctor((functor_t)key);
  return lookupFunctorDef(fd->name, fd->arity+extra);
}

/* resolveMetaCallProcedure() resolves the goal with name or functor
   `key` extended with `extra` arguments in `m` and adds the result to
   the cache.  The caller first tried cachedMetaCallProcedure().
*/

Procedure
resolveMetaCallProcedure(DECL_LD word key, unsigned int extra, Module m)
{ unsigned int gen = LOAD_SEQ_CST(GD->procedures.mcall_generation);
  Procedure proc = resolveVolatileProcedure(metaCallFunctor(key, extra), m);

  if ( LD->mcall_cache.generation != gen )
  { releaseMetaCallCacheEntries(LD);
    LD->mcall_cache.generation = gen;
  }

  if ( !(LOAD_SEQ_CST(proc->flags)&PROC_VOLATILE) )
  { int last = MCALL_CACHE_SIZE-1;
    Procedure old = LD->mcall_cache.entry[last].procedure;

    acquireProcedureRef(proc);		/* still protected by the hazard */
    for(int i=last; i>0; i--)
      LD->mcall_cache.entry[i] = LD->mcall_cache.entry[i-1];
    LD->mcall_cache.entry[0].key       = key;
    LD->mcall_cache.entry[0].module    = m;
    LD->mcall_cache.entry[0].extra     = extra;
    LD->mcall_cache.entry[0].procedure = proc;
    if ( old )
      releaseProcedureRef(old);
  }

  return proc;
}

/* lookupBodyProcedureRef() is lookupBodyProcedure() for the compiler.
   It returns the procedure with a reference that the compiler releases
   after the clause is registered, which adds a reference for each call
   in the clause.  See register_clause_symbols() and freeClause().
   Undefined procedures are created as volatile procedures that are
   collected when no clause refers to them.
*/

Procedure
lookupBodyProcedureRef(DECL_LD functor_t functor, Module tm)
{ Procedure proc;

  if ( (proc = protectProcedure(tm, functor, VP_REF)) )
  { if ( !(LOAD_SEQ_CST(proc->flags)&PROC_VOLATILE) &&
	 ( isDefinedProcedure(proc) ||
	   ison(proc->definition, P_REDEFINED)
	 ) )
      return proc;
    releaseProcedureRef(proc);
  }

  if ( tm != MODULE_system &&
       (proc = isCurrentProcedure(functor, MODULE_system)) &&
       ison(proc->definition, P_ISO) &&
       !GD->bootsession )
  { acquireProcedureRef(proc);
    return proc;
  }

  return volatileProcedure(functor, tm, VP_REF);
}

/* As isCurrentProcedure(), but return a counted reference that does
   not pin the procedure.  The caller must call releaseProcedureRef().
*/

Procedure
isCurrentProcedureRef(DECL_LD functor_t f, Module m)
{ Procedure proc;

  if ( (proc = protectProcedure(m, f, VP_REF)) &&
       (LOAD_SEQ_CST(proc->flags)&PROC_VOLATILE) )
  { releaseProcedureRef(proc);
    return NULL;
  }

  return proc;
}

/* As lookupProcedure(), but return a counted reference that does not
   pin the procedure.  The caller is about to define the procedure, so
   it is no longer volatile.  The caller must call releaseProcedureRef().
*/

static void
unvolatileProcedure(Procedure proc)
{ unsigned int flags;

  while( ((flags=LOAD_SEQ_CST(proc->flags))&PROC_VOLATILE) )
  { if ( COMPARE_AND_SWAP_UINT(&proc->flags, flags, flags&~PROC_VOLATILE) )
    { MCALL_CACHE_INVALIDATE();
      break;
    }
  }
}

Procedure
lookupProcedureRef(DECL_LD functor_t f, Module m)
{ Procedure proc = volatileProcedure(f, m, VP_REF);

  unvolatileProcedure(proc);

  return proc;
}

/* As lookupProcedureToDefine(), using counted references */

Procedure
lookupProcedureToDefineRef(DECL_LD functor_t f, Module m)
{ Procedure proc;

  if ( (proc = isCurrentProcedureRef(f, m)) )
  { if ( !overruleImportedProcedure(proc, m) )
    { releaseProcedureRef(proc);
      return NULL;
    }

    return proc;
  }

  if ( checkModifySystemProc(f) )
    return lookupProcedureRef(f, m);

  return NULL;
}

/* As visibleProcedure(), using counted references */

#define visibleProcedureRef(f, m) LDFUNC(visibleProcedureRef, f, m)

static Procedure
visibleProcedureRef(DECL_LD functor_t f, Module m)
{ ListCell c;
  Procedure p;

  for(;;)
  { next:

    if ( (p = isCurrentProcedureRef(f, m)) )
    { if ( isDefinedOrAutoloadProcedure(p) )
	return p;
      releaseProcedureRef(p);
    }

    for(c=m->supers; c; c=c->next)
    { if ( c->next )
      { if ( (p=visibleProcedureRef(f, c->value)) )
	  return p;
      } else
      { m = c->value;
	goto next;
      }
    }

    return NULL;
  }
}

/* True if `f` is visible in `m`, without pinning it */

#define hasVisibleProcedure(f, m) LDFUNC(hasVisibleProcedure, f, m)

static bool
hasVisibleProcedure(DECL_LD functor_t f, Module m)
{ Procedure proc;

  if ( (proc = visibleProcedureRef(f, m)) )
  { releaseProcedureRef(proc);
    return true;
  }

  return false;
}

/* Counted references from clauses and C code that does not pin the
   procedure.  The caller has a reference, e.g., from the clause it
   registers, or the procedure is pinned.
*/

void
acquireProcedureRef(Procedure proc)
{ ATOMIC_INC(&proc->references);
}

void
releaseProcedureRef(Procedure proc)
{ if ( ATOMIC_DEC(&proc->references) == 0 &&
       (LOAD_SEQ_CST(proc->flags)&PROC_ORPHAN) )
    freeOrphanProcedure(proc);
}

/* Free an orphaned procedure: unallocProcedure() was called while
   clauses still referred to it.  Called by unallocProcedure() and the
   last releaseProcedureRef().  The CAS ensures only one frees it.
*/

static void
freeOrphanProcedure(Procedure proc)
{ unsigned int flags = LOAD_SEQ_CST(proc->flags);

  if ( !(flags&PROC_FREED) &&
       COMPARE_AND_SWAP_UINT(&proc->flags, flags, flags|PROC_FREED) )
    freeHeap(proc, sizeof(*proc));
}


Procedure
lookupProcedure(functor_t f, Module m)
{ GET_LD
  Procedure proc, oproc;
  Definition def;

  if ( (proc = lookupProcTable(m, f)) )
  { DEBUG(MSG_PROC, Sdprintf("lookupProcedure(%s) --> %s\n",
			     PL_atom_chars(m->name),
			     procedureName(proc)));
    return proc;
  }

#if O_PROGLIMIT_INCL_PRED
  if ( m->code_limit &&
       m->code_size + SIZEOF_PROC > m->code_limit )
  { PL_error(NULL, 0, NULL, ERR_RESOURCE, ATOM_program_space);
    return NULL;
  }
#endif

  proc = allocProcedure();	/* reuse collected procedures */
  def  = newDefinition(valueFunctor(f), m, true);
  proc->definition = def;
  proc->flags      = PROC_PINNED;
  proc->references = 0;
  proc->source_no  = 0;
  resetProcedure(proc, true);

  DEBUG(MSG_PROC_COUNT, Sdprintf("Created %s at %p\n",
				 procedureName(proc), proc));
  DEBUG(MSG_PRED_COUNT, Sdprintf("Created %s at %p\n",
				 predicateName(def), def));
  ATOMIC_INC(&GD->statistics.predicates);
  ATOMIC_ADD(&m->code_size, SIZEOF_PROC);

  for(;;)
  { if ( (oproc=addHTableWP(m->procedures, f, proc)) == proc )
    { MCALL_CACHE_INVALIDATE();
      return proc;
    }
    if ( (oproc=pinProcedure(m, f, oproc, true)) )
    { unallocProcedure(proc);
      return oproc;
    }
  }					/* collected; try again */
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
lingerDefinition() deals with (undefined) definitions  that are replaced
due to importing. These definitions can be   in  use with other threads.
This needs to be improved, possibly using a technique similar to the RDF
database. For now, we merely collect them in  a single place, so we know
what is going on. In addition, we can collect lingering definitions when
destroying a module, resulting in leak-free temporary modules.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
lingerDefinition(Definition def)
{ ListCell c = allocHeapOrHalt(sizeof(*c));
  Module m = def->module;
  ListCell o;

  c->value     = def;
  do
  { o            = m->lingering;
    c->next      = o;
  } while( !COMPARE_AND_SWAP_PTR(&m->lingering, o, c) );

  DEBUG(MSG_PROC_COUNT, Sdprintf("Linger %s\n", predicateName(def)));
  ATOMIC_SUB(&m->code_size, sizeof(*def));
					/* not counted; see module GC */
  if ( isoff(def, P_LOCALISED) && ATOMIC_DEC(&m->definitions) == 0 )
    moduleGCCandidate(m);

  /*GC_LINGER(def);*/
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
destroyDefinition() is called to destroy predicates from destroyModule()
as well as destroying thread-local  instantiations   while  a  thread is
being terminated. In both  cases  is  the   predicate  known  to  be not
referenced.

However, we cannot simply discard  everything   as  the predicate may be
involved in clause-GC. Therefore we need to leave the entire cleaning to
clause-GC. This is somewhat slower than  the   old  way around. The good
news is the it works towards more   general garbage collection for code,
e.g., eventually we may be able  to   destroy  modules even if we cannot
guarantee they are not in use.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
destroyDefinition(Definition def)
{ if ( def->module )
    ATOMIC_SUB(&def->module->code_size, sizeof(*def));

  DEBUG(MSG_CGC_PRED,
	Sdprintf("destroyDefinition(%s)\n", predicateName(def)));

  freeCodesDefinition(def, false);

  if ( isoff(def, P_FOREIGN|P_THREAD_LOCAL) )	/* normal Prolog predicate */
  { GET_LD

    LOCKDEF(def);
    deleteIndexesDefinition(def);
    removeClausesPredicate(def, 0, false);
    UNLOCKDEF(def);
    if ( GD->halt.cleaning != CLN_DATA )
    { registerDirtyDefinition(def);
      DEBUG(MSG_PRED_COUNT, Sdprintf("Erased %s at\n", predicateName(def), def));
      def->module = NULL;
      set(def, P_ERASED);
      return;
    } else
    { free_lingering(&def->lingering, GEN_MAX);
    }
  } else					/* foreign and thread-local */
  {
#ifdef O_PLMT
    DEBUG(MSG_PRED_COUNT, Sdprintf("Unalloc foreign/thread-local: %s\n",
				   predicateName(def)));
    if ( ison(def, P_THREAD_LOCAL) )
      destroyLocalDefinitions(def);
#endif
  }

  if ( ison(def, P_DIRTYREG) )
    unregisterDirtyDefinition(def);
  releaseDefinition(def);
}

/* Finish the job when P_ERASED is det in destroyDefinition() */

static void
delayedDestroyDefinition(Definition def)
{ DEBUG(MSG_PRED_COUNT, Sdprintf("Delayed unalloc %s at %p\n",
				 predicateName(def), def));
  MEMORY_ACQUIRE();			/* sync with destroyDefinition() */
  assert(def->module == NULL);
  if ( def->impl.clauses.first_clause == NULL ||
       GD->halt.cleaning == CLN_DATA )
  { if ( GD->halt.cleaning == CLN_DATA )
      removeClausesPredicate(def, 0, false);

    DEBUG(1,
	  if ( def->lingering )
	  { Sdprintf("maybeUnregisterDirtyDefinition(%s): lingering data\n",
		     predicateName(def));
	  });
    unregisterDirtyDefinition(def);
    deleteIndexes(def, &def->impl.clauses, true);
    releaseDefinition(def);
  }
}


/* Clauses asserted into an unpinned procedure keep their definition
   alive (CL_DEF_REF).  Clause references may keep an erased clause
   alive after it is removed from the definition, and these still
   access clause->predicate.  def->clause_refs is 1 plus the number of
   such clauses.  releaseDefinition() drops the 1 when the definition
   is destroyed; the last of these frees it.

   The same applies to the clauses of a local definition of a
   thread-local predicate, which is destroyed if its thread ends.
*/

void
releaseDefinition(Definition def)
{ if ( LOAD_SEQ_CST(def->clause_refs) <= 1 ||
       ATOMIC_DEC(&def->clause_refs) == 0 )
    unallocDefinition(def);
}

void
releaseDefinitionClause(Definition def)
{ if ( ATOMIC_DEC(&def->clause_refs) == 0 )
    unallocDefinition(def);
}

void
unallocDefinition(Definition def)
{ Module m = ison(def, P_LOCALISED) ? NULL : def->module; /* see newDefinition() */

  bool owner = isoff(def, P_LOCALISED);	/* a thread's copy shares its */
					/* tabling and events with the global */
  if ( def->tabling && owner )
    tbl_free_table_props(def);
  if ( def->impl.any.args )
    freeHeap(def->impl.any.args, sizeof(arg_info)*def->functor->arity);
  if ( def->erased_args )
    freeHeap(def->erased_args, sizeof(arg_info)*def->functor->arity);
  if ( def->events && owner )
    destroy_event_list(&def->events);
  freeCodesDefinition(def, false);
  dropPendingClauses(def);
  free_lingering(&def->lingering, GEN_MAX);

  DEBUG(MSG_PRED_COUNT, Sdprintf("Freed %s at %p\n", predicateName(def), def));
  if ( def->functor_ref )
    releaseFunctor(def->functor->functor);
  freeHeap(def, sizeof(*def));
  ATOMIC_DEC(&GD->statistics.predicates);
  if ( m && ATOMIC_DEC(&m->definitions) == 0 )
    moduleGCCandidate(m);		/* see module GC */
}


void
unallocProcedure(Procedure proc)
{ Definition def = proc->definition;

  DEBUG(MSG_PROC_COUNT, Sdprintf("Freed procedure %s at %p\n",
				 predicateName(def), proc));

  if ( unshareDefinition(def) == 0 )
  { DEBUG(MSG_PROC, Sdprintf("Reclaiming %s\n", predicateName(def)));
    def->module = NULL;
    destroyDefinition(def);
  }
  if ( proc->source_no )
    releaseSourceFileNo(proc->source_no);
  ATOMIC_OR(&proc->flags, PROC_ORPHAN);	/* clauses may refer to it */
  if ( LOAD_SEQ_CST(proc->references) == 0 )
    freeOrphanProcedure(proc);
}


static void
free_ddi_symbol(table_key_t name, table_value_t value)
{ DirtyDefInfo ddi = val2ptr(value);
  Definition def = val2ptr(name);

  PL_free(ddi);
  if ( ison(def, P_ERASED) )
    delayedDestroyDefinition(def);
}


/* Procedures may be created before initProcedures(), e.g., by
   initTries().  initModules() therefore initialises the mutexes of
   procedure GC.  On Windows, these must be initialised before use.
*/

void
initProcedureGC(void)
{ simpleMutexInit(&GD->procedures.gc.mutex);
  simpleMutexInit(&GD->procedures.gc.free_mutex);
}

void
initProcedures(void)
{ GD->procedures.dirty = newHTablePP(32);
  GD->procedures.dirty->free_symbol = free_ddi_symbol;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
cleanupProcedures()  deals  with  the  cleanup    during   halt.  Normal
procedures are cleaned by cleanupModules(). This   deals mostly with the
allocations pending on clause GC.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
cleanupProcedures(void)
{ if ( GD->procedures.dirty )
  { destroyHTablePP(GD->procedures.dirty);
    GD->procedures.dirty = NULL;
  }
  cleanupProcedureGC();

  gcClauseRefs();
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Add (import) a definition to a module.  Used by loadImport() for loading
states and QLF files. Must be merged with import/1.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
importDefinitionModule(Module m, Definition def, int flags)
{ GET_LD
  functor_t functor = def->functor->functor;
  Procedure proc;
  bool rc = true;

  LOCKMODULE(m);
  if ( (proc = lookupProcTable(m, functor)) )
  { if ( proc->definition != def )
    { if ( !isDefinedProcedure(proc) )
      { Definition odef = proc->definition;

	shareDefinition(def);
	proc->definition = def;
	if ( unshareDefinition(odef) == 0 )
	  lingerDefinition(odef);
      } else
      { if ( !(flags&PROC_WEAK) )
	  rc = warning("Failed to import %s into %s",
		       predicateName(def), PL_atom_chars(m->name));
      }
    }
  } else
  { proc = allocProcedure();
    shareDefinition(def);
    proc->definition = def;
    proc->flags      = flags|PROC_PINNED;
    proc->references = 0;
    proc->source_no  = 0;
    addNewHTableWP(m->procedures, functor, proc);
    DEBUG(MSG_PROC_COUNT, Sdprintf("Created %s at %p\n",
				   procedureName(proc), proc));
  }
  MCALL_CACHE_INVALIDATE();
  UNLOCKMODULE(m);

  return rc;
}



/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
resetProcedure() is called  by  lookupProcedure()   for  new  ones,  and
abolishProcedure() by abolish/2.

There are two cases where a  complete  reset   is  safe:  if  this is an
unreferenced dynamic predicate and if this is   a  predicate that has no
clause-list. Such predicates can't be active  and can't become active as
that requires clauses which, even under  MT,   can  only  be added after
locking the L_PREDICATE mutex.

If the reset is not complete, the predicate remains wrapped.  This also
applies to foreign predicates, which are abolished if they are registered
again.  This happens when reloading a file that uses a statically linked
foreign library.

(*) A thread may be calling the listeners  of the predicate, which may be
us if a listener abolishes the predicate.   So, we cannot destroy the
event list here and can  only  remove   its  listeners.  This requires the
lock of the list, which we cannot take while holding L_PREDICATE: a
listener is called holding the lock of the list.  So, we return true and
our caller calls clearEventsProcedure() after unlocking the definition.
The list is freed with the definition.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
resetProcedure(Procedure proc, bool isnew)
{ Definition def = proc->definition;
  bool events = false;

  if ( (ison(def, P_DYNAMIC) /*&& def->references == 0*/) ||
       !def->impl.any.defined )
    isnew = true;

  if ( ison(def, P_DIRTYREG) )
    ATOMIC_SUB(&GD->clauses.dirty, def->impl.clauses.number_of_clauses);

  uint64_t flags0, flags;
  bool userpred = stringAtom(def->functor->name)[0] != '$';
  do
  { flags0 = def->flags;
    flags  = flags0 ^ (flags0 & ~(SPY_ME|P_DIRTYREG));
    if ( userpred )
      flags |= TRACE_ME;
  } while(!COMPARE_AND_SWAP_UINT64(&def->flags, flags0, flags));

  if ( (flags0&P_META) && def->impl.any.args ) /* see mode_arg_is_unbound() */
  { for(size_t i=0; i<def->functor->arity; i++)
      def->impl.any.args[i].meta = 0;
  }

  def->impl.clauses.number_of_clauses = 0;
  if ( def->events )			/* see (*) */
    events = true;
  if ( def->tabling )
    tbl_reset_tabling_attributes(def);

  deleteIndexes(def, &def->impl.clauses, isnew);
  /* A foreign predicate has no clauses, but it may be running */
  freeCodesDefinition(def, !isnew || (flags0&P_FOREIGN));

  return events;
}

/* Remove the listeners of `def` that resetProcedure() left.  Called
   after unlocking `def`.
*/

static void
clearEventsProcedure(Definition def)
{ event_list *list;

  if ( (list=def->events) )
    clear_event_list(list);
}


/* Find `f` in `m`.  As the caller may keep the procedure, we pin it.
   Volatile procedures are undefined, so we act as if they do not
   exist.  See procedure GC.
*/

Procedure
isCurrentProcedure(DECL_LD functor_t f, Module m)
{ Procedure proc = lookupHTableWP(m->procedures, f);

  if ( proc && unlikely(!(LOAD_SEQ_CST(proc->flags)&PROC_PINNED)) )
    proc = pinProcedure(m, f, proc, false);

  return proc;
}

/* As isCurrentProcedure(), but if the procedure is a volatile stub,
   make it permanent.  For callers that add procedures to the table
   if the lookup fails.
*/

Procedure
pinCurrentProcedure(DECL_LD functor_t f, Module m)
{ return lookupProcTable(m, f);
}


/* hasClausesDefinition() returns the first visible clause of `def`.
   If a static predicate is not registered as dirty, all its clauses
   are visible.  This does not hold if it has erased clauses that are
   not yet registered.  This happens if abolish/1 runs after retract/1
   erased the last clause and before retract/1 registered the predicate
   as dirty: as abolish/1 erases no clauses, it does not register the
   predicate either.
*/

ClauseRef
hasClausesDefinition(DECL_LD Definition def)
{ if ( isoff(def, P_FOREIGN|P_THREAD_LOCAL) &&
       def->impl.clauses.first_clause )
  { if ( isoff(def, P_DIRTYREG) && isoff(def, P_DYNAMIC) &&
	 def->impl.clauses.erased_clauses == 0 &&
	 LD->reload.generation == GEN_INVALID )
    { return def->impl.clauses.first_clause;
    } else
    { ClauseRef c;
      gen_t generation = global_generation();

      acquire_def(def);
      for(c = def->impl.clauses.first_clause; c; c = c->next)
      { Clause cl = c->value.clause;

	if ( visibleClauseCNT(cl, generation) )
	  break;
      }
      release_def(def);

      return c;
    }
  }

  return NULL;
}


bool
isDefinedProcedure(DECL_LD Procedure proc)
{ Definition def = proc->definition;

  if ( ison(def, PROC_DEFINED) )
    succeed;

  return hasClausesDefinition(def) ? true : false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Find a procedure for defining it.  Here   we check whether the procedure
to be defined is a system predicate.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Procedure
isStaticSystemProcedure(functor_t fd)
{ GET_LD
  Procedure proc;

  if ( !SYSTEM_MODE &&
       MODULE_system &&
       (proc=isCurrentProcedure(fd, MODULE_system)) &&
       ison(proc->definition, P_LOCKED) &&
       isoff(proc->definition, P_DYNAMIC) )
    return proc;

  return NULL;
}


bool
checkModifySystemProc(functor_t fd)
{ Procedure proc;

  if ( (proc = isStaticSystemProcedure(fd)) &&
       ison(proc->definition, P_ISO) )
    return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, proc);

  return true;
}


bool
overruleImportedProcedure(Procedure proc, Module target)
{ GET_LD
  Definition def = proc->definition;	/* we do *not* want a thread-local version */

  if ( ison(def, P_AUTOLOAD) )
    return PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
		    ATOM_redefine, ATOM_imported_procedure, proc);

  if ( def->module == target )
    return true;

  if ( ison(def->module, M_SYSTEM) )
  { return PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
		    ATOM_redefine, ATOM_built_in_procedure, proc);
  } else
  { if ( proc->flags & PROC_WEAK )
    { if ( truePrologFlag(PLFLAG_WARN_OVERRIDE_IMPLICIT_IMPORT) )
      { term_t pi;

	if ( !(pi=PL_new_term_ref()) ||
	     !PL_unify_predicate(pi, proc, GP_NAMEARITY) ||
	     !printMessage(ATOM_warning,
			   PL_FUNCTOR_CHARS, "ignored_weak_import", 2,
			     PL_ATOM, target->name,
			     PL_TERM, pi) )
	  return false;
      }

      return abolishProcedure(proc, target);
    }
  }

  return PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
		  ATOM_redefine, ATOM_imported_procedure, proc);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
lookupProcedureToDefine() locates the proc for  a   functor  in a module
with the aim of providing a  definition   for  this  procedure, e.g., to
declare it as a meta-predicate, dynamic, etc.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Procedure
lookupProcedureToDefine(functor_t def, Module m)
{ GET_LD
  Procedure proc;

  if ( (proc = isCurrentProcedure(def, m)) )
  { if ( !overruleImportedProcedure(proc, m) )
      return NULL;

    return proc;
  }

  if ( checkModifySystemProc(def) )
    return lookupProcedure(def, m);

  return NULL;
}


Procedure
getDefinitionProc(Definition def)
{ GET_LD				/* may be volatile; def is alive */
  Procedure proc = lookupHTableWP(def->module->procedures,
				  def->functor->functor);
  assert(proc);
  return proc;
}


void
shareDefinition(Definition def)
{ int shared = ATOMIC_INC(&def->shared);
  assert(shared > 0);
  (void)shared;
}


int /* returns new access count */
unshareDefinition(Definition def)
{ return ATOMIC_DEC(&def->shared);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
get_functor() translates term  of  the   format  +Name/+Arity  into  the
internal functor represenation. It fails and  raises an exception on the
various possible format or representation errors.  ISO compliant.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
get_arity(term_t t, int extra, int maxarity, int *arity)
{ GET_LD
  int a;

  if ( !PL_get_integer_ex(t, &a) )
    fail;
  if ( a < 0 )
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_not_less_than_zero, t);
  a += extra;
  if ( maxarity >= 0 && a > maxarity )
  { char buf[100];

    Ssprintf(buf, "limit is %d, request = %d", maxarity, a);

    return PL_error(NULL, 0, buf,
		    ERR_REPRESENTATION, ATOM_max_procedure_arity);
  }

  *arity = a;

  return true;
}


bool
get_functor(term_t descr, functor_t *fdef, Module *m, term_t h, int how)
{ GET_LD
  term_t head;
  int dcgpi=false;

  if ( !(how&GP_NOT_QUALIFIED) )
  { head = PL_new_term_ref();
    if ( !PL_strip_module(descr, m, head) )
      return false;
  } else
  { head = descr;
  }

  if ( PL_is_functor(head, FUNCTOR_divide2) ||
       (dcgpi=PL_is_functor(head, FUNCTOR_gdiv2)) )
  { term_t a = PL_new_term_ref();
    atom_t name;
    int arity = 0;

    _PL_get_arg(1, head, a);
    if ( !PL_get_atom_ex(a, &name) )
      return false;
    _PL_get_arg(2, head, a);
    if ( !get_arity(a,
		    (dcgpi ? 2 : 0),
		    (how&GF_PROCEDURE) ? MAXARITY : -1,
		    &arity ) )
      return false;
    *fdef = PL_new_functor(name, arity);
    if ( h )
      PL_put_term(h, head);

    return true;
  } else if ( !(how&GF_NAMEARITY) && PL_get_functor(head, fdef) )
  { if ( h )
      PL_put_term(h, head);

    return true;
  } else
  { if ( how & GP_TYPE_QUIET )
      return false;
    else
      return PL_error(NULL, 0, NULL, ERR_TYPE,
		      ATOM_predicate_indicator, head);
  }
}


bool
get_head_functor(DECL_LD term_t head, functor_t *fdef, int how)
{ FunctorDef fd;

  if ( !PL_get_functor(head, fdef) )
  { if ( how&GP_TYPE_QUIET )
      return false;
    else
      return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_callable, head);
  }

  fd = valueFunctor(*fdef);

  if ( fd->arity > MAXARITY )
  { if ( how&GP_TYPE_QUIET )
    { return false;
    } else
    { char buf[100];

      Ssprintf(buf, "limit is %d, request = %zd", MAXARITY, fd->arity);

      return PL_error(NULL, 0, buf,
		      ERR_REPRESENTATION, ATOM_max_procedure_arity);
    }
  }

  if ( !isCallableAtom(fd->name) )
  { if ( how&GP_TYPE_QUIET )
    { return false;
    } else
    { return PL_error(NULL, 0, NULL,
		      ERR_TYPE, ATOM_callable, head);
    }
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Get the specified procedure from a   Prolog  argument.  This argument is
either a head or a term of the form module:head.  If `create' is true, a
procedure is created in the module.  Otherwise, the system traverses the
module-inheritance chain to find the existing procedure.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* With GP_REF, the module is not pinned.  Instead, *ref is set to the
   module if it is not pinned and the caller must release it.
*/

#define get_module(mname, how, ref) LDFUNC(get_module, mname, how, ref)
static Module
get_module(DECL_LD atom_t mname, int how, Module *ref)
{ if ( mname )
  { switch(how&GP_HOW_MASK)
    { case GP_CREATE:
      case GP_DEFINE:
	return (how&GP_REF) ? lookupModuleRef(mname, ref)
			    : lookupModule(mname);
      case GP_FIND:
      case GP_FINDHERE:
      case GP_RESOLVE:
      { Module m;
	if ( (how&GP_REF) )
	{ if ( (m=acquireModuleRef(mname, ref)) )
	    return m;
	} else if ( (m=isCurrentModule(mname)) )
	  return m;
	return MODULE_user;
      }
    }
  }

  return (environment_frame ? contextModule(environment_frame)
			    : MODULE_user);
}


/* With GP_REF, the procedure is returned with a counted reference and
   the module is not pinned (see procedure and module GC).
*/

#define get_procedure_ref(descr, proc, h, how) \
	LDFUNC(get_procedure_ref, descr, proc, h, how)
static bool get_procedure_ref(DECL_LD term_t descr, Procedure *proc,
			      term_t h, int how);

bool
get_procedure(term_t descr, Procedure *proc, term_t h, int how)
{ GET_LD
  atom_t mname = 0;
  Module m = NULL;
  functor_t fdef;
  Procedure p;

  if ( (how&GP_REF) )
    return get_procedure_ref(descr, proc, h, how);

  if ( (how&GP_NAMEARITY) )
  { if ( !get_functor(descr, &fdef, &m, h,
		      GF_PROCEDURE|(how&GP_TYPE_QUIET)) )
      return false;
  } else
  { term_t head = PL_new_term_ref();
    Word p;

    if ( !(p=stripModuleName(valTermRef(descr), &mname)) )
      return false;
    *valTermRef(head) = linkValNoG(p);

    if ( !(m = get_module(mname, how, NULL)) )
      return false;

    if ( h )
      PL_put_term(h, head);

    if ( !get_head_functor(head, &fdef, how) )
      return false;
  }

  switch( how & GP_HOW_MASK )
  { case GP_CREATE:
      *proc = lookupBodyProcedure(fdef, m);
      break;
    case GP_FINDHERE:
      if ( (p = isCurrentProcedure(fdef, m)) )
      { *proc = p;
	break;
      }
      goto notfound;
    case GP_FIND:
      if ( (p = visibleProcedure(fdef, m)) )
      { *proc = p;
	goto out;
      }
      goto notfound;
    case GP_DEFINE:
      if ( (p = lookupProcedureToDefine(fdef, m)) )
      { if ( !ensureLoaded(p->definition) )
	  return false;
	*proc = p;
	break;
      }
      return false;		/* permission error */
    case GP_RESOLVE:
      if ( (p = resolveProcedure(fdef, m)) )
      { *proc = p;
	break;
      }
      goto notfound;
    default:
      assert(0);
  }
out:
  return true;

notfound:
  if ( (how & GP_EXISTENCE_ERROR) )
    return PL_error(NULL, 0, NULL, ERR_EXISTENCE, ATOM_procedure, descr);
  return false;
}


static bool
get_procedure_ref(DECL_LD term_t descr, Procedure *proc, term_t h, int how)
{ atom_t mname = 0;
  Module m = NULL, mref = NULL;
  functor_t fdef;
  Procedure p;

  if ( (how&GP_NAMEARITY) )
  { term_t plain = PL_new_term_ref();

    if ( !PL_strip_module_ref(descr, &m, plain, &mref, 0) )
      return false;
    if ( !get_functor(plain, &fdef, &m, h,
		      GF_PROCEDURE|GP_NOT_QUALIFIED|(how&GP_TYPE_QUIET)) )
      goto failed;
  } else
  { term_t head = PL_new_term_ref();
    Word p;

    if ( !(p=stripModuleName(valTermRef(descr), &mname)) )
      return false;
    *valTermRef(head) = linkValNoG(p);

    if ( !(m = get_module(mname, how, &mref)) )
      return false;

    if ( h )
      PL_put_term(h, head);

    if ( !get_head_functor(head, &fdef, how) )
      goto failed;
  }

  { switch( how & GP_HOW_MASK )
    { case GP_CREATE:
	p = lookupBodyProcedureRef(fdef, m);
	unvolatileProcedure(p);		/* caller will define it */
	break;
      case GP_FINDHERE:
	p = isCurrentProcedureRef(fdef, m);
	break;
      case GP_FIND:
	p = visibleProcedureRef(fdef, m);
	break;
      case GP_DEFINE:
	if ( !(p = lookupProcedureToDefineRef(fdef, m)) )
	  goto failed;		/* permission error */
	if ( !ensureLoaded(p->definition) )
	{ releaseProcedureRef(p);
	  goto failed;
	}
	break;
      case GP_RESOLVE:
	if ( (p = resolveProcedure(fdef, m)) )
	  acquireProcedureRef(p);	/* pinned */
	break;
      default:
	p = NULL;
	assert(0);
    }
    releaseModuleRef(mref);
    if ( !p )
      goto notfound;
    *proc = p;
    return true;
  }

failed:
  releaseModuleRef(mref);
  return false;

notfound:
  if ( (how & GP_EXISTENCE_ERROR) )
    return PL_error(NULL, 0, NULL, ERR_EXISTENCE, ATOM_procedure, descr);
  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This function  implements  $c_current_predicate/2.   current_predicate/2
itself  is  written  in  Prolog, based on this function.  Having dynamic
linking from super modules and dynamic loading from the  libraries,  the
definition  of current predicate has become a difficult issue.  Normally
it is used for meta-programming and program analysis.  I think it should
succeed  for  each  predicate  that  can   be   called.    The   current
implementation  is VERY slow due to all Prolog overhead.  This should be
reconsidered and probably a large part of this function should be  moved
to C.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

foreign_t
pl_current_predicate(term_t name, term_t spec, control_t h)
{ GET_LD
  TableEnum e;
  atom_t n;
  functor_t f;
  Module m = (Module) NULL;
  Procedure proc;
  term_t functor = PL_new_term_ref();

  if ( ForeignControl(h) == FRG_CUTTED )
  { e = ForeignContextPtr(h);
    freeTableEnum(e);
    succeed;
  }

  if ( !PL_strip_module_flags(spec, &m, functor, SM_NOCREATE) )
    fail;

  if ( !PL_get_atom(name, &n) )
  { if ( PL_is_variable(name) )
      n = NULL_ATOM;
    else
      fail;
  }
  if ( !PL_get_functor(functor, &f) )
  { if ( PL_is_variable(functor) )
      f = 0;
    else
      fail;
  }

  if ( ForeignControl(h) == FRG_FIRST_CALL)
  { if ( f )
    { if ( (proc = lookupHTableWP(m->procedures, f)) &&
	   ( !isVolatileProcedure(proc) ||
	     LOAD_SEQ_CST(proc->references) > 0 ) )
	return PL_unify_atom(name, nameFunctor(f));
      fail;
    }
    e = newTableEnumWP(m->procedures);
  } else
    e = ForeignContextPtr(h);

  table_key_t tk;
  table_value_t tv;
  while( advanceTableEnum(e, &tk, &tv) )
  { FunctorDef fdef;

    proc = val2ptr(tv);
    if ( isVolatileProcedure(proc) &&	/* report if called from code */
	 LOAD_SEQ_CST(proc->references) == 0 ) /* for undefined property */
      continue;
    fdef = valueFunctor((functor_t)tk);

    if ( (n && n != fdef->name) ||
	 !PL_unify_atom(name, fdef->name) ||
	 !PL_unify_functor(functor, fdef->functor) )
      continue;

    ForeignRedoPtr(e);
  }

  freeTableEnum(e);
  fail;
}

		 /*******************************
		 *    ISO CURRENT-PREDICATE/1	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Patterns: ?Name/?Arity
	  ?Module:(?Name/?Arity)
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct
{ functor_t	functor;		/* Functor we are looking for */
  atom_t	name;			/* Name of target pred */
  int		arity;			/* arity of target pred */
  Module	mref;			/* Counted reference; see module GC */
  Module	module;			/* Module to search in */
  Module	super;			/* Walking along super-chain */
  TableEnum	epred;			/* Predicate enumerator */
  ModuleEnum	emod;			/* Module enumerator */
} cur_enum;


static int
isDefinedOrAutoloadProcedure(DECL_LD Procedure proc)
{ Definition def = proc->definition;

  if ( ison(def, PROC_DEFINED|P_AUTOLOAD) )
    succeed;

  return hasClausesDefinition(def) ? true : false;
}


static Procedure
visibleProcedure(DECL_LD functor_t f, Module m)
{ ListCell c;
  Procedure p;

  for(;;)
  { next:

    if ( (p = isCurrentProcedure(f, m)) && isDefinedOrAutoloadProcedure(p) )
      return p;

    for(c=m->supers; c; c=c->next)
    { if ( c->next )
      { if ( (p=visibleProcedure(f, c->value)) )
	  return p;
      } else
      { m = c->value;
	goto next;
      }
    }

    return NULL;
  }
}


static
PRED_IMPL("current_predicate", 1, current_predicate,
	  PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC|PL_FA_ISO)
{ PRED_LD
  cur_enum e0;
  cur_enum *e;
  int rval = false;
  term_t mt = 0;			/* module-term */
  term_t nt = 0;			/* name-term */
  term_t at = 0;			/* arity-term */
  unsigned int aextra = 0;
  term_t spec = A1;

  if ( CTX_CNTRL != FRG_CUTTED )
  { term_t pi = PL_copy_term_ref(spec);

    nt = PL_new_term_ref();
    at = PL_new_term_ref();

    while( PL_is_functor(pi, FUNCTOR_colon2) )
    { if ( !mt )
	mt = PL_new_term_ref();
      _PL_get_arg(1, pi, mt);
      _PL_get_arg(2, pi, pi);
    }

    if ( PL_is_functor(pi, FUNCTOR_divide2) )
    { _PL_get_arg(1, pi, nt);
      _PL_get_arg(2, pi, at);
    } else if ( PL_is_functor(pi, FUNCTOR_gdiv2) )
    { _PL_get_arg(1, pi, nt);
      _PL_get_arg(2, pi, at);
      aextra = 2;
    } else if ( PL_is_variable(pi) )
    { term_t a;

      if ( !(a=PL_new_term_ref()) ||
	   !PL_cons_functor(a, FUNCTOR_divide2, nt, at) ||
	   !PL_unify(pi, a) )
	return false;			/* resource error */
    } else
      goto typeerror;
  }

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { e = &e0;
      memset(e, 0, sizeof(*e));

      if ( !PL_get_atom(nt, &e->name) )
      { if ( !PL_is_variable(nt) )
	  goto typeerror;
      }
      if ( PL_get_integer(at, &e->arity) )
      { if ( e->arity < 0 )
	  return PL_error(NULL, 0, NULL, ERR_DOMAIN,
			  ATOM_not_less_than_zero, at);

	e->arity += aextra;
      } else
      { if ( !PL_is_variable(at) )
	  goto typeerror;
	e->arity = -1;
      }

      if ( e->name && e->arity >= 0 )
	e->functor = PL_new_functor(e->name, e->arity);

      if ( mt )
      { atom_t mname;

	if ( PL_is_variable(mt) )
	{ if ( !(e->emod = newModuleEnum(0)) )
	    return PL_no_memory();

	  if ( !(e->module=advanceModuleEnum(e->emod)) )
	    return false;
	} else if ( PL_get_atom_ex(mt, &mname) )
	{ if ( !(e->module = acquireModuleRef(mname, &e->mref)) )
	    return false;
	} else
	{ return false;
	}
      } else
      { if ( environment_frame )
	  e->module = contextModule(environment_frame);
	else
	  e->module = MODULE_user;
	e->super = e->module;
      }

      if ( e->functor )
      { if ( !e->emod )			/* fully specified */
	{ rval = hasVisibleProcedure(e->functor, e->module);
	  goto clean;
	}
      } else
      { e->epred = newTableEnumWP(e->module->procedures);
      }

      e = allocForeignState(sizeof(*e));
      *e = e0;
      break;
    }
    case FRG_REDO:
      e = CTX_PTR;
      break;
    case FRG_CUTTED:
    { e = CTX_PTR;
      rval = true;
      goto clean;
    }
    default:
    { e = NULL;
      assert(0);
    }
  }

  for(;;)
  { if ( e->functor )			/* _M:foo/2 */
    { if ( hasVisibleProcedure(e->functor, e->module) )
      { PL_unify_atom(mt, e->module->name);

	if ( (e->module=advanceModuleEnum(e->emod)) )
	{ ForeignRedoPtr(e);
	} else
	{ rval = true;
	  goto clean;
	}
      }
    } else
    { table_key_t tk;
      table_value_t tv;

      while( advanceTableEnum(e->epred, &tk, &tv) )
      { functor_t f = (functor_t)tk;
	FunctorDef fd = valueFunctor(f);
	Procedure proc = val2ptr(tv);

	if ( (!e->name     || e->name == fd->name) &&
	     (e->arity < 0 || (unsigned int)e->arity == fd->arity) &&
	     fd->arity >= aextra &&
	     !isVolatileProcedure(proc) &&
	     acquireTableProcedure(e->super ? e->super : e->module,
				   f, proc) )
	{ bool defined = isDefinedProcedure(proc);

	  releaseProcedureRef(proc);
	  if ( !defined )
	    continue;
	  if ( mt )
	    PL_unify_atom(mt, e->module->name);
	  if ( !e->name )
	    PL_unify_atom(nt, fd->name);
	  if ( e->arity < 0 )
	    PL_unify_integer(at, fd->arity-aextra);

	  ForeignRedoPtr(e);
	}
      }
    }

    if ( e->emod )			/* enumerate all modules */
    { Module m;
      while( (m=advanceModuleEnum(e->emod)) )
      {
					/* skip hidden modules */
	if ( SYSTEM_MODE ||
	     m->name == ATOM_system ||
	     m->class != ATOM_system )
	  break;
      }
      if ( m )
	e->super = e->module = m;
      else
	break;
    } else if ( !e->functor && e->super && e->super->supers )
    { e->super = e->super->supers->value;	/* advance to user-modules */
					/* TBD: handle multiple supers */
    } else
      break;				/* finished all modules */

    if ( !e->functor )
    { freeTableEnum(e->epred);
      e->epred = newTableEnumWP(e->super->procedures);
    }
  }

clean:
  if ( e )
  { if ( e->epred )
      freeTableEnum(e->epred);
    if ( e->emod )
      freeModuleEnum(e->emod);
    releaseModuleRef(e->mref);
    if ( e != &e0 )
      freeForeignState(e, sizeof(*e));
  }

  return rval;

typeerror:
  return PL_error(NULL, 0, NULL, ERR_TYPE,
		  ATOM_predicate_indicator, spec);
}


		 /*******************************
		 *	 CLAUSE REFERENCES	*
		 *******************************/

#ifdef O_DEBUG
static TablePW retracted_clauses = NULL;

static void
registerRetracted(Clause cl)
{ GET_LD
  DEBUG(MSG_CGC_CREF_PL, Sdprintf("/**/ r(%p).\n", cl));
  DEBUG(MSG_CGC_CREF_TRACK,
	{ if ( !retracted_clauses )
	    retracted_clauses = newHTablePW(1024);
	  addNewHTablePW(retracted_clauses, cl, 1);
	});
}

static void
reclaimRetracted(Clause cl)
{ DEBUG(MSG_CGC_CREF_TRACK,
	{ GET_LD
	  table_value_t v = deleteHTablePW(retracted_clauses, cl);

	  if ( v != 1 && GD->halt.cleaning == CLN_NORMAL )
	  { Definition def = cl->predicate;
	    Sdprintf("reclaim not retracted from %s\n", predicateName(def));
	  }
	});
}

#else

#define registerRetracted(cl) (void)0
#define reclaimRetracted(cl)  (void)0

#endif


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Clause references are used  to  link   clauses  from  the main predicate
clause list as well as from additional  indexes. They form a linked list
of clauses, indexed according to a  specific   key.  This key is deduced
from the first argument for  the  main   predicate  clause  list or from
alternative arguments for secondary clause lists.

Traversing a list of clause  references   traverses  the ->next pointer,
possibly matches the key and then looks into the associated ->clause for
the born/died generations. If a clause erased, cleanDefinition() removes
the  references  to  it  from  the  linked    lists  and  adds  them  to
GD->lingering_clauses, which uses d.gnext to   link them together rather
then ->next because ->next might be used by some other thread traversing
the clause chain.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
acquire_clause(Clause cl)
{ ATOMIC_INC(&cl->references);
}

void
release_clause(Clause cl)
{ if ( ATOMIC_DEC(&cl->references) == 0 )
  { size_t size = clauseMemory(cl);

    ATOMIC_SUB(&GD->clauses.erased_size, size);
    ATOMIC_DEC(&GD->clauses.erased);

    reclaimRetracted(cl);
    freeClause(cl);
  }
}


ClauseRef
newClauseRef(Clause clause, word key)
{ ClauseRef cref = allocHeapOrHalt(SIZEOF_CREF_CLAUSE);

  DEBUG(MSG_CGC_CREF_PL,
	Sdprintf("/**/ a(%p, %p, %d, '%s').\n",
		 cref, clause, clause->references,
		 predicateName(clause->predicate)));

  cref->next         = NULL;
  cref->d.key        = key;
  cref->value.clause = clause;
  acquire_clause(clause);

  return cref;
}


void
freeClauseRef(ClauseRef cref)
{ Clause cl = cref->value.clause;

  DEBUG(MSG_CGC_CREF_PL,
	Sdprintf("/**/ d(%p, %p, %d).\n",
		 cref, cl, (int)cl->references));

  release_clause(cl);

  freeHeap(cref, SIZEOF_CREF_CLAUSE);
}


void
lingerClauseRef(ClauseRef cref)
{ ClauseRef o;
  GET_LD

  if ( HAS_LD && LD->clauses.local.active )	/* see localClauseGC() */
  { cref->d.gnext = LD->clauses.local.lingering;
    LD->clauses.local.lingering = cref;
    return;
  }

  DEBUG(0,
	if ( isProtectedCRef(cref) )
	{ Clause cl = cref->value.clause;
	  Sdprintf("Ditching clause for %s %lld-%lld\n",
		   predicateName(cl->predicate),
		   cl->generation.created,
		   cl->generation.erased);
	  assert(0);
	});

  if ( GD->halt.cleaning != CLN_DATA )
  { do
    { o = GD->clauses.lingering;
      cref->d.gnext = o;
    } while(!COMPARE_AND_SWAP_PTR(&GD->clauses.lingering, o, cref) );

    ATOMIC_INC(&GD->clauses.lingering_count);
  } else
  { freeClauseRef(cref);
  }
}


static bool activePredicate(const Definition *defs, const Definition def);

/* gcClauseRefs() frees the unlinked clause references whose predicate
   is not announced by a thread that walks its clauses (acquire_def()).
   The others remain lingering.

   (*) The clause lookup of the VM announces the predicate using a plain
   store (acquire_def_lookup()).  A lookup that started before a clause
   reference was unlinked may reach this reference.  If we scan the
   announcements immediately after unlinking we may miss the
   announcement of such a lookup: it may not yet be visible to us.
   Making it visible before the lookup reads the clause list requires
   a full memory barrier in each clause lookup, which is too costly.
   Instead, we wait for a period that is several orders of magnitude
   longer than the time a processor may keep a store to itself before
   we scan the announcements.  All references on the lingering list
   were unlinked before we took the list.  A lookup that starts after
   the reference was unlinked cannot reach it.

   Called from clause GC, i.e., holding GD->clauses.cgc_active, and from
   cleanupProcedures(), where no thread walks clauses.
*/

#define CGC_GRACE_NS 50000		/* 50 usec */

static void
clauseGCGrace(void)			/* see (*) */
{
#ifdef O_PLMT
  if ( GD->halt.cleaning == CLN_DATA ||
       GD->statistics.threads_created - GD->statistics.threads_finished <= 1 )
    return;				/* nobody else walks clauses */

  int64_t start = MonotonicTimeNS();
  int64_t now;

  do
  { MEMORY_BARRIER();
    now = MonotonicTimeNS();
  } while ( now >= start && now - start < CGC_GRACE_NS );
#endif
}

static void
gcClauseRefs(void)
{ ClauseRef cref;

  if ( !(cref = GD->clauses.lingering) ||
       !COMPARE_AND_SWAP_PTR(&GD->clauses.lingering, cref, NULL) )
    return;			/* no work or someone else doing it */
  GD->clauses.lingering_count = 0;

  if ( cref )
  { ClauseRef next;
    Definition *active_defs;

    clauseGCGrace();
    active_defs = predicates_in_use();
#ifdef O_DEBUG
    int freed = 0;
    int kept = 0;
#endif

    for( ; cref; cref = next)
    { Definition def;

      next = cref->d.gnext;
      def = cref->value.clause->predicate;
      if ( !activePredicate(active_defs, def) )
      { freeClauseRef(cref);
#ifdef O_DEBUG
	freed++;
#endif
      } else
      {	lingerClauseRef(cref);
#ifdef O_DEBUG
	kept++;
#endif
      }
    }

    if ( active_defs )
      PL_free(active_defs);

    DEBUG(MSG_CGC_CREF, Sdprintf("GC clause references: freed %d, kept %d\n",
				 freed, kept));
  }
}

static bool
activePredicate(const Definition *defs, const Definition def)
{ if ( defs )
  { for( ; *defs; defs++)
    { if ( *defs == def )
	return true;
    }
  }

  return false;
}

void
setLastModifiedPredicate(Definition def, gen_t gen, int flags)
{ Module m = def->module;

  if ( likely(gen < GEN_TRANSACTION_BASE) )
  { gen_t lmm;
    def->last_modified = gen;

    do
    { lmm = m->last_modified;
    } while ( lmm < gen &&
	      !COMPARE_AND_SWAP_UINT64(&m->last_modified, lmm, gen) );
#ifdef O_PLMT
    if ( ison(def, P_DYNAMIC) )
      wakeupThreads(def, flags);
#endif
  } else
  { transaction_set_last_modified(def, gen, flags);
  }
}


static bool
add_ssu_clause(Definition def, Clause clause)
{ if ( ison(clause, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
  { if ( isoff(def, P_SSU_DET) )
    { if ( def->impl.clauses.number_of_clauses == 0 )
	set(def, P_SSU_DET);
      else
	return PL_error(NULL, 0, NULL, ERR_PERMISSION_SSU_DEF, def);
    }
  } else
  { if ( ison(def, P_SSU_DET) )
    { if ( def->impl.clauses.number_of_clauses == 0 )
	clear(def, P_SSU_DET);
      else
	return PL_error(NULL, 0, NULL, ERR_PERMISSION_SSU_DEF, def);
    }
  }

  return true;
}


		 /*******************************
		 *	      ASSERT		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Assert a clause to a procedure. Where askes to assert either at the head
or at the tail of the clause list.

The `where` argument is one of

  - CL_START (asserta)
  - CL_END   (assertz)
  - The clause reference before which the clause must be inserted.
    This is used by reconsult.

(*) This function updates the indexing information.  If we have a static
procedure, it deletes the supervisor. This is  probably a bit rough, but
deals with -for example- clauses for   term_expansion/2. After the first
definition this will be  called  and   an  S_TRUSTME  supervisor will be
installed, causing further clauses to have no effect.

This function returns NULL on failure. One  of the failure cases is that
the event notification vetoed the assert. In   this  case the clause has
become part of the predicate. The caller should not call freeClause() if
this function failed.

(**) Once the clause is linked, another thread may erase it, e.g.,
using abolish/1, and clause GC may reclaim the clause and `cref`.  We
hold a reference to the clause until we are done with it.  Note that
the caller may not access the returned `cref` if the clause may be
retracted concurrently.

(***) Once the clause is linked, removeClausesPredicate(), e.g., from
abolish/1, may erase it before we set its generations.  It does so
holding L_GENERATION.  If we would overwrite the erased generation, the
clause is erased (CL_ERASED), but remains visible and is never
reclaimed.

(****) assert/1 makes the predicate dynamic before compiling the clause.
If abolish/1 made it static in the meanwhile, we would add the clause to
a static predicate.  As if abolish/1 came first, we make it dynamic
again while holding the lock that abolish/1 uses.

(*****) The definition of `proc` may have been replaced since the caller
fetched `def`, e.g., by autoImport() importing the predicate.  Adding the
clause would add it to a definition that is no longer used or, if `def`
was fetched after the replacement, to the imported definition.  As if
the import came first, we raise a permission error.  See autoImport().

(******) The clauses of a thread-local predicate are in the local
definitions of the threads.  The clause may have been created for the
global definition, e.g., if it is loaded from a .qlf file.  We make it a
clause of our local definition.  See localiseClause().

(*******) The clauses of a local definition of a thread-local predicate
keep it alive (CL_DEF_REF): the local definition is destroyed if its
thread ends, while a clause reference may keep the clause.  See
releaseDefinition().

(********) We got `def` before thread_local/1 made it thread-local (see
setThreadLocalDefinition()).  Its clause list is no longer valid.  As
thread_local/1 raises an error if the predicate is in use, so do we.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define AD_DYNAMIC 0x1			/* assert/1: make dynamic */

#define assertDefinition_(def, clause, where, flags, proc) \
	LDFUNC(assertDefinition_, def, clause, where, flags, proc)
static ClauseRef assertDefinition_(DECL_LD Definition def, Clause clause,
				   ClauseRef where, int flags,
				   Procedure proc);

ClauseRef
assertDefinition(DECL_LD Definition def, Clause clause, ClauseRef where)
{ return assertDefinition_(def, clause, where, 0, NULL);
}

#ifdef O_ENGINES
/* Make `clause`, which is not yet part of a predicate and was created
   for the global definition of a thread-local predicate, a clause of
   our local definition `local`.  The clauses of a local definition
   keep it alive (see releaseDefinition()).
*/

static void
localiseClause(Clause clause, Definition local)
{ Definition odef = clause->predicate;
  bool counted = ison(clause, CL_DEF_REF);

  clause->predicate = local;
  ATOMIC_INC(&local->clause_refs);
  set(clause, CL_DEF_REF);
  if ( counted )
    releaseDefinitionClause(odef);
}

/* Retracting a row from a table is expensive.  If this happened to many
   rows, it probably happens again.  So, we wait until there are many more
   clauses.  Erasing a table in one step, e.g., by retractall/1, does not
   count. */

static inline bool
isVolatileDefinition(Definition def, size_t clauses)
{ return clauses/4 < def->impl.clauses.rows_retracted;
}

/* True if we should ask clause GC to merge clauses.  See mergeClauses().
   The caller holds the lock on def. */

static inline bool
considerMergeClauses(Definition def)
{ ClauseList clist = &def->impl.clauses;

  return ( clist->number_of_clauses >= clist->merge_at &&
	   clist->number_of_clauses >= GD->facts.merge_threshold &&
	   !isVolatileDefinition(def, clist->number_of_clauses) &&
	   ison(def, P_DYNAMIC) && isoff(def, P_LOCALISED) );
}
#endif

/* If `proc` is given and not pinned, it is no longer volatile after
   adding the clause.  We change this while holding the lock, which
   serializes with abolishedProcedure().
*/

static ClauseRef
assertDefinition_(DECL_LD Definition def, Clause clause, ClauseRef where,
		  int flags, Procedure proc)
{ word key;
  ClauseRef cref;
  gen_t created;
  bool merge;

  if ( !add_ssu_clause(def, clause) )
  { freeClause(clause);
    return NULL;
  }
  if ( ison(def, P_FUSED) )		/* see fuseDefinition() */
    fuseClauseCodes(clause->codes, clause->codes+clause->code_size);
  if ( isoff(def, PROC_DEFINED) )	/* may become defined */
    MCALL_CACHE_INVALIDATE();

  argKey(clause->codes, def->impl.clauses.primary_index, &key);
  if ( !(cref=newClauseRef(clause, key)) )
  { freeClause(clause);
    return PL_no_memory(),NULL;
  }
					/* See (**) */
  acquire_clause(clause);

  clause->generation.created = max_generation(def);
  clause->generation.erased  = 1;

#ifdef O_ENGINES
  if ( unlikely(ison(def, P_LOCALISED)) )
  { if ( unlikely(clause->predicate != def) )		/* See (******) */
    { localiseClause(clause, def);
    } else if ( isoff(clause, CL_DEF_REF) )		/* See (*******) */
    { ATOMIC_INC(&def->clause_refs);
      set(clause, CL_DEF_REF);
    }
  }
#endif

  LOCKDEF(def);
#ifdef O_ENGINES
  if ( unlikely(ison(def, P_THREAD_LOCAL)) )		/* See (********) */
  { UNLOCKDEF(def);
    freeHeap(cref, SIZEOF_CREF_CLAUSE);
    freeClause(clause);
    PL_error(NULL, 0, "predicate became thread-local",
	     ERR_MODIFY_THREAD_LOCAL_PROC, def);
    return NULL;
  }
#endif
  if ( proc && unlikely(def != proc->definition) &&	/* See (*****) */
       isoff(def, P_LOCALISED) )
  { UNLOCKDEF(def);
    freeHeap(cref, SIZEOF_CREF_CLAUSE);
    freeClause(clause);
    PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
	     ATOM_redefine, ATOM_imported_procedure, proc);
    return NULL;
  }
  if ( (flags&AD_DYNAMIC) && isoff(def, P_DYNAMIC) &&	/* See (****) */
       def->impl.clauses.number_of_clauses == 0 )
    setDynamicDefinition_unlocked(def, true);
  if ( proc && unlikely(!(LOAD_SEQ_CST(proc->flags)&PROC_PINNED)) )
    unvolatileProcedure(proc);
  if ( unlikely(ison(clause, CL_SEGMENT)) )
    set(def, P_SEGMENTS);
  acquire_def(def);
  waitIndexFills(def);
  if ( !def->impl.clauses.last_clause )
  { def->impl.clauses.last_clause = cref;
    STORE_RELEASE(def->impl.clauses.first_clause, cref);
  } else if ( where == CL_START || where == def->impl.clauses.first_clause )
  { cref->next = def->impl.clauses.first_clause;
    STORE_RELEASE(def->impl.clauses.first_clause, cref);
  } else if ( where == CL_END )
  { ClauseRef last = def->impl.clauses.last_clause;

    STORE_RELEASE(last->next, cref);
    def->impl.clauses.last_clause = cref;
  } else				/* insert before */
  { ClauseRef cr;

    clear(def, P_MERGING);		/* cancel, see mergeClauses() */
    for(cr = def->impl.clauses.first_clause; cr; cr = cr->next)
    { if ( cr->next == where )
      { cref->next = where;
	STORE_RELEASE(cr->next, cref);
	break;
      }
    }
    assert(cr);
  }

  if ( def->impl.clauses.number_of_clauses++ == 0 )
    def->impl.clauses.merge_at = 0;	/* forget about old clauses */
  if ( isoff(clause, UNIT_CLAUSE) )
    def->impl.clauses.number_of_rules++;
  if ( ison(def, P_DIRTYREG) )
    ATOMIC_INC(&GD->clauses.dirty);

  if ( isoff(def, P_DYNAMIC|P_LOCKED_SUPERVISOR) ) /* see (*) above */
    freeCodesDefinition(def, true);

  addClauseToIndexes(def, clause, where);
  release_def(def);
  merge = considerMergeClauses(def);
  DEBUG(CHK_SECURE, checkDefinition(def));
  UNLOCKDEF(def);

  if ( unlikely(!!LD->transaction.generation) && def && ison(def, P_TRANSACT) )
  { if ( LD->transaction.generation < LD->transaction.gen_max )
    { clause->generation.created = created = ++LD->transaction.generation;
      if ( isoff(clause, CL_ERASED) )	/* See (***) */
	clause->generation.erased  = max_generation(def);
    } else
    { PL_representation_error("transaction_generations");
      goto error;
    }
  } else
  { Clause logged = NULL;

    PL_LOCK(L_GENERATION);		/* as retract_clause(): stamp, */
    created = GD->_generation+1;	/* then publish the generation */
    clause->generation.created = created;
    if ( isoff(clause, CL_ERASED) )	/* See (***) */
      clause->generation.erased  = max_generation(def);
#ifdef O_PLMT
    if ( tbl_logged_update(def) )	/* for other threads' tables */
      logged = tbl_log_update(clause, TBL_UPD_ASSERT, created);
#endif
    STORE_RELEASE(GD->_generation, created);
    PL_UNLOCK(L_GENERATION);
    if ( logged )
      release_clause(logged);
  }
					/* clause is visible; see (**) */
  if ( ( def->events &&
	 !(LD->transaction.flags&TR_BULK) &&
	 !predicate_update_event(def,
				 where == CL_START ? ATOM_asserta : ATOM_assertz,
				 clause, 0) ) )
  { error:
    retractClauseDefinition(def, clause, false);
    cref = NULL;
    goto out;
  }

  setLastModifiedPredicate(def, created, TWF_ASSERT);

  if ( LD->transaction.generation &&
       created >= LD->transaction.gen_base )
    transaction_assert_clause(clause, where); /* only visible to us */

out:
  release_clause(clause);
  if ( unlikely(merge) )
    requestMergeClauses(def);

  return cref;
}


/* Install the pending clauses of a predicate without clauses.  See
   loadPendingClauses().  The caller holds the lock on def. */

void
installClauses(Definition def, Clause *clauses, size_t count, gen_t generation)
{ ClauseRef first = NULL, last = NULL;
  unsigned int rules = 0;

  assert(!def->impl.clauses.first_clause);

  for(size_t i=0; i<count; i++)
  { Clause clause = clauses[i];
    ClauseRef cref;
    word key;

    if ( ison(def, P_FUSED) )
      fuseClauseCodes(clause->codes, clause->codes+clause->code_size);
    argKey(clause->codes, def->impl.clauses.primary_index, &key);
    cref = newClauseRef(clause, key);
    clause->generation.created = generation;
    clause->generation.erased  = GEN_MAX;
    if ( isoff(clause, UNIT_CLAUSE) )
      rules++;
    if ( last )
      last->next = cref;
    else
      first = cref;
    last = cref;
  }

  if ( first )
  { if ( ison(first->value.clause, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
      set(def, P_SSU_DET);
    else
      clear(def, P_SSU_DET);
  }
  def->impl.clauses.number_of_clauses = (unsigned int)count;
  def->impl.clauses.number_of_rules   = rules;
  if ( ison(def, P_DIRTYREG) )
    ATOMIC_ADD(&GD->clauses.dirty, count);
  def->impl.clauses.last_clause = last;
  STORE_RELEASE(def->impl.clauses.first_clause, first);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
expandSegments() replaces the fact tables in the clause list by clauses.
This is not an update: the clauses get the generations of the segment.

We create the clauses without holding a lock and replace the segment by the
new list in one step.  Goals that start later find the clauses.  Goals that
are running the segment or have it in a choice point continue using the
table.  They find the remaining clauses as the segment is still linked to
the next clause.  The segment is freed if there are no more such goals.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Find the first segment.  Caller holds the lock. */

static ClauseRef
findSegment(Definition def, ClauseRef *prevp)
{ ClauseRef prev = NULL;

  for(ClauseRef c = def->impl.clauses.first_clause; c; prev = c, c = c->next)
  { if ( ison(c->value.clause, CL_SEGMENT) )
    { *prevp = prev;
      return c;
    }
  }

  return NULL;
}

/* Replace `seg` by `clauses`.  The clauses that are not needed are added to
   `discard`.  Caller holds the lock. */

static void
replaceSegment(Definition def, ClauseRef prev, ClauseRef seg,
	       Clause *clauses, size_t count, Buffer discard)
{ ClauseRef first = NULL, last = NULL;
  Clause from = seg->value.clause;
  FactTable ft = segmentTable(from);
  ClauseRef *crefs = malloc(count*sizeof(*crefs));
  adopted_rows adopted;
  size_t memory = 0;

  if ( !crefs )
    outOfCore();
  waitIndexFills(def);
  clear(def, P_MERGING);		/* cancel, see mergeClauses() */
  for(size_t i=0; i<count; i++)
  { Clause clause = clauses[i];
    word key;

    if ( ison(def, P_FUSED) )
      fuseClauseCodes(clause->codes, clause->codes+clause->code_size);
    argKey(clause->codes, def->impl.clauses.primary_index, &key);
    crefs[i] = newClauseRef(clause, key);
    acquire_clause(clause);		/* for the table */
    if ( ison(from, CL_ERASED) )
    { clause->generation.erased = from->generation.erased;
      set(clause, CL_ERASED);
      accountErasedRow(clause);
    } else
    { memory += clauseMemory(clause);
    }
  }

  adoptFactRows(def, ft, clauses, crefs, discard, &adopted);
  for(size_t i=0; i<count; i++)
  { ClauseRef cref = crefs[i];

    if ( !cref )			/* dead row */
      continue;
    if ( last )
      last->next = cref;
    else
      first = cref;
    last = cref;
  }
  if ( last )
  { last->next = seg->next;
  } else				/* all rows are dead */
  { first = seg->next;
    last = prev;
  }
  if ( prev )
    STORE_RELEASE(prev->next, first);
  else
    STORE_RELEASE(def->impl.clauses.first_clause, first);
  deleteIndexes(def, &def->impl.clauses, false); /* these use the segment */
  finishFactRows(ft);
  free(crefs);

  if ( def->impl.clauses.last_clause == seg )
    def->impl.clauses.last_clause = last;
  count -= adopted.dead;
  if ( ison(from, CL_ERASED) )
  { def->impl.clauses.erased_clauses += count;
    def->impl.clauses.erased_clauses--;
  } else
  { count  -= adopted.erased;
    memory -= adopted.memory;
    def->impl.clauses.erased_clauses += adopted.erased;
    def->impl.clauses.number_of_clauses += (unsigned int)count;
    def->impl.clauses.number_of_clauses--;
    if ( def->module )
    { ATOMIC_ADD(&def->module->code_size, memory);
      ATOMIC_SUB(&def->module->code_size, clauseMemory(from));
    }
    if ( ison(def, P_DIRTYREG) )
    { ATOMIC_ADD(&GD->clauses.dirty, count);
      ATOMIC_DEC(&GD->clauses.dirty);
    }
  }
  linger_segment(def, seg);
}

bool
expandSegments(Definition def)
{ bool rc = true;

  while(rc)
  { ClauseRef prev, seg;
    Clause sclause;
    FactTable ft;
    Clause *clauses;
    size_t rows, count;
    bool replaced = false;
    tmp_buffer discard;

    LOCKDEF(def);
    if ( !(seg=findSegment(def, &prev)) )
    { clear(def, P_SEGMENTS);
      UNLOCKDEF(def);
      break;
    }
    sclause = seg->value.clause;
    acquire_clause(sclause);
    UNLOCKDEF(def);

    ft	 = segmentTable(sclause);
    rows = factTableRows(ft);
    if ( !(clauses = malloc(rows*sizeof(*clauses))) )
      outOfCore();
    for(count=0; count<rows; count++)
    { if ( !(clauses[count] = convertFact(ft, count)) )
      { if ( !PL_exception(0) )
	  PL_warning("Invalid fact table for %s", predicateName(def));
	rc = false;
	break;
      }
    }

    initBuffer(&discard);
    if ( rc )
    { LOCKDEF(def);
      if ( (seg=findSegment(def, &prev)) && seg->value.clause == sclause )
      { replaceSegment(def, prev, seg, clauses, count, (Buffer)&discard);
	replaced = true;
      }				/* else another thread did the job */
      UNLOCKDEF(def);
    }
    if ( replaced )
    { registerDroppedFacts(def);
      for(size_t i=0; i<entriesBuffer(&discard, Clause); i++)
	discardRowClause(fetchBuffer(&discard, i, Clause));
    } else
    { for(size_t i=0; i<count; i++)
	freeClause(clauses[i]);
      free(clauses);
    }
    discardBuffer(&discard);
    release_clause(sclause);
  }

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Merging clauses of a dynamic predicate into fact tables

If a dynamic predicate gets many clauses, assertDefinition_() asks clause
GC to replace runs of at least `fact_table_merge_threshold` adjacent facts
by a segment.  Like expandSegments(), this is not an update.  We only merge
clauses that are visible to all goals and transactions that use the
predicate, i.e., that are not newer than the oldest generation at which it
is accessed.  Goals that are using the old clauses continue doing so and
find the remaining clauses after the last one.  See startMergeFacts() for
changes to the old clauses.

  - The tables are created without holding a lock.  P_MERGING is cleared
    and `GD->facts.merge_epoch` changes if something happens in between
    that the merge cannot deal with.
  - A run includes adjacent segments, so we normally have one table.  We
    wait until there are half as many new clauses as rows in the tables.
    So, on average a row is copied twice.  If we could not merge the
    clauses, we try again if their number doubled.  This is the role of
    `merge_at`.
  - A table for which more than half of the rows are dead is replaced by
    one without these rows.  See cleanDefinition().
  - If many rows were retracted we do not merge clauses and the above only
    concerns the tables we have.  See isVolatileDefinition().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
canMergeClauses(Definition def)
{ return ( ison(def, P_DYNAMIC) &&
	   isoff(def, P_FOREIGN|P_LOCALISED|P_THREAD_LOCAL|P_ERASED) &&
	   !def->events && !def->tabling &&
	   !def->retired &&
	   def->functor->arity > 0 &&
	   GD->facts.merge_disabled == 0 &&
	   GD->halt.cleaning == CLN_NORMAL );
}

static void
requestMergeClauses(Definition def)
{ GET_LD

  if ( canMergeClauses(def) )
  { set(def, P_MERGE);
    registerDirtyDefinition(def);
    if ( isSignalledGCThread(SIG_CLAUSE_GC) || GD->clauses.cgc_active )
      return;				/* try again at the next assert */
    signalGCThread(SIG_CLAUSE_GC);
  }
  def->impl.clauses.merge_at = (size_t)def->impl.clauses.number_of_clauses*2;
}

typedef struct merge_run
{ FactBuilder fb;			/* NULL if there are no clauses */
  tmp_buffer  clauses;			/* the clauses and segments */
  ClauseRef   first;
  ClauseRef   last;
  ClauseRef   stop;			/* segment that does not fit */
  bool	      segments_only;		/* do not add clauses */
  size_t      memory;			/* size of the clauses */
  size_t      references;		/* clauses with a clause reference */
  size_t      segments;
  size_t      segment_rows;		/* rows in the segments */
  size_t      dead_rows;		/* idem, that no goal can see */
  gen_t	      created;			/* latest created */
} merge_run;

static void
clearMergeRun(merge_run *run)
{ if ( run->fb )
  { freeFactBuilder(run->fb);
    run->fb = NULL;
  }
  emptyBuffer(&run->clauses, 1024*1024);
  run->memory	    = 0;
  run->references   = 0;
  run->segments     = 0;
  run->segment_rows = 0;
  run->dead_rows    = 0;
  run->created	    = 0;
}

static inline size_t
mergeRunLength(merge_run *run)
{ return entriesBuffer(&run->clauses, Clause);
}

/* Add a clause or segment to the run.  Returns false if this is not
   possible.  If this is a segment of which we could only add some rows, this
   sets run->stop. */

static bool
addMergeRun(merge_run *run, Definition def, ClauseRef cref, gen_t oldest)
{ Clause clause = cref->value.clause;

  if ( ison(clause, CL_ERASED|CL_ROW|CL_MERGED) ||
       isoff(clause, UNIT_CLAUSE) ||
       (run->segments_only && isoff(clause, CL_SEGMENT)) ||
       clause->predicate != def ||
       clause->generation.created > oldest ||
       clause->generation.erased != GEN_MAX )
    return false;
  if ( mergeRunLength(run) > 0 )
  { Clause c0 = fetchBuffer(&run->clauses, 0, Clause);

    if ( clause->owner_no  != c0->owner_no ||
	 clause->source_no != c0->source_no )
      return false;
  }
  if ( !run->fb && !(run->fb=newFactBuilder(def->functor->arity, true)) )
    return false;
  if ( ison(clause, CL_SEGMENT) )
  { FactTable ft = segmentTable(clause);

    if ( cref == run->stop )
      return false;
    if ( !addSegmentRows(run->fb, clause) )
    { run->stop = cref;
      return false;
    }
    run->segments++;
    run->segment_rows += factTableRows(ft);
    run->dead_rows    += factTableDeadRows(ft);
  } else
  { if ( !addFact(run->fb, clause) )
      return false;
    clause->merged_row = (clsize_t)(factBuilderRows(run->fb)-1);
    if ( ison(clause, DBREF_CLAUSE) )
      run->references++;
  }
  if ( mergeRunLength(run) == 0 )
    run->first = cref;
  run->last = cref;
  addBuffer(&run->clauses, clause, Clause);
  run->memory += clauseMemory(clause);
  if ( clause->generation.created > run->created )
    run->created = clause->generation.created;

  return true;
}

/* Called with L_FACTS and the definition locked */

static void
linkMergedClauses(Definition def, ClauseRef cref,
		  ClauseRef first, ClauseRef last)
{ ClauseRef prev = find_prev(def, NULL, first);

  set(def, P_SEGMENTS);
  cref->next = last->next;
  if ( prev )
    STORE_RELEASE(prev->next, cref);
  else
    STORE_RELEASE(def->impl.clauses.first_clause, cref);
  if ( def->impl.clauses.last_clause == last )
    def->impl.clauses.last_clause = cref;
  deleteIndexes(def, &def->impl.clauses, false);
}

/* Replace the clauses of `run` by a segment.  Returns false if the merge is
   cancelled. */

static bool
mergeRun(Definition def, merge_run *run, unsigned int epoch)
{ size_t count = mergeRunLength(run);
  Clause segment;
  ClauseRef cref;
  size_t erased, erased_memory;

  if ( !(segment=startMergeFacts(def, run->fb,
				 baseBuffer(&run->clauses, Clause), count,
				 run->created)) )
    return false;

  LOCKDEF(def);
  waitIndexFills(def);
  if ( !canMergeClauses(def) || isoff(def, P_MERGING) ||
       epoch != GD->facts.merge_epoch )
  { cancelMergeFacts(segment);
    UNLOCKDEF(def);
    return false;
  }

  cref = newClauseRef(segment, 0);
  erased = finishMergeFacts(def, cref, run->first, run->last,
			    linkMergedClauses, run->memory, &erased_memory);
  count -= erased;
  def->impl.clauses.erased_clauses    -= erased;
  def->impl.clauses.number_of_clauses -= (unsigned int)count;
  def->impl.clauses.number_of_clauses++;
  if ( def->module )
  { ATOMIC_SUB(&def->module->code_size, run->memory-erased_memory);
    ATOMIC_ADD(&def->module->code_size, clauseMemory(segment));
  }
  if ( ison(def, P_DIRTYREG) )
  { ATOMIC_SUB(&GD->clauses.dirty, count);
    ATOMIC_INC(&GD->clauses.dirty);
  }
  DEBUG(CHK_SECURE, checkDefinition(def));
  UNLOCKDEF(def);

  return true;
}

/* All rows of the segments in the run are dead */

static void
eraseDeadSegments(Definition def, merge_run *run)
{ GET_LD
  size_t count = mergeRunLength(run);

  for(size_t i=0; i<count; i++)
    eraseSegment(def, fetchBuffer(&run->clauses, i, Clause), false);
}

/* True if it is worthwhile to merge the clauses of the run */

static bool
mustMergeRun(merge_run *run)
{ size_t clauses = mergeRunLength(run)-run->segments;

  if ( run->references > clauses/4 )
    return false;			/* the clauses remain */
  if ( clauses > 0 && clauses >= GD->facts.merge_threshold &&
       clauses >= run->segment_rows/2 )
    return true;

  return run->dead_rows > run->segment_rows/2;
}

/* Quick test to avoid copying a large table for a few clauses.  Sets
   `segments_only` if we should only remove dead rows. */

static bool
mustMergeClauses(Definition def, size_t *rowsp, bool *segments_only)
{ size_t rows = 0, clauses = 0;
  bool dead = false;

  for(ClauseRef c=def->impl.clauses.first_clause; c; c=c->next)
  { Clause clause = c->value.clause;

    if ( ison(clause, CL_ERASED) )
      continue;
    if ( ison(clause, CL_SEGMENT) )
    { FactTable ft = segmentTable(clause);

      rows += factTableRows(ft)-factTableDeadRows(ft);
      if ( factTableDeadRows(ft) > factTableRows(ft)/2 )
	dead = true;
    } else
    { clauses++;
    }
  }
  *rowsp = rows;
  *segments_only = isVolatileDefinition(def, clauses);

  return dead || (clauses >= rows/2 && !*segments_only);
}

/* Called by clause GC.  `oldest` is the oldest generation at which `def` is
   accessed.  Returns true if we merged some clauses. */

static bool
mergeClauses(Definition def, gen_t oldest)
{ unsigned int epoch = LOAD_SEQ_CST(GD->facts.merge_epoch);
  size_t rows = 0, left;
  bool merged = false;
  bool stopped = false;
  merge_run run = {0};
  ClauseRef cref;

  clear(def, P_MERGE);
  LOCKDEF(def);
  if ( !canMergeClauses(def) )
  { UNLOCKDEF(def);
    return false;
  }
  set(def, P_MERGING);
  UNLOCKDEF(def);

  initBuffer(&run.clauses);
  if ( !mustMergeClauses(def, &rows, &run.segments_only) )
    goto out;
  rows = 0;
  for(cref = def->impl.clauses.first_clause; ; )
  { size_t count;

    if ( cref && addMergeRun(&run, def, cref, oldest) )
    { cref = cref->next;
      continue;
    }
    count = mergeRunLength(&run);
    if ( run.stop && cref == run.stop && !stopped )
    { if ( count > 0 )			/* create the run without the segment */
	cref = run.first;
      else
	run.stop = NULL;		/* no memory: skip */
      stopped = (count > 0);
      clearMergeRun(&run);
      if ( !stopped )
	cref = cref->next;
      continue;
    }
    stopped = false;
    run.stop = NULL;

    if ( count > 0 )
    { rows += run.segment_rows-run.dead_rows;
      if ( mustMergeRun(&run) )
      { rows += count-run.segments;
	if ( factBuilderRows(run.fb) == 0 )
	{ eraseDeadSegments(def, &run);
	  merged = true;
	  break;			/* cleared P_MERGING */
	} else if ( !mergeRun(def, &run, epoch) )
	{ break;
	}
	merged = true;
      }
    }
    clearMergeRun(&run);
    if ( !cref )
      break;
    if ( count == 0 )			/* cannot merge this clause */
      cref = cref->next;
  }
  clearMergeRun(&run);

out:
  discardBuffer(&run.clauses);
  LOCKDEF(def);
  clear(def, P_MERGING);
  left = def->impl.clauses.number_of_clauses;
  if ( !merged || left >= GD->facts.merge_threshold )
    left *= 2;				/* could not merge these */
  def->impl.clauses.merge_at = left > rows/2 ? left : rows/2;
  UNLOCKDEF(def);
  if ( merged )
    registerDroppedFacts(def);

  return merged;
}


ClauseRef
assertProcedure(DECL_LD Procedure proc, Clause clause, ClauseRef where)
{ Definition def = getProcDefinition(proc);

  return assertDefinition_(def, clause, where, 0, proc);
}

/* As assertProcedure(), for assert/1: the predicate is dynamic */

ClauseRef
assertDynamicProcedure(DECL_LD Procedure proc, Clause clause, ClauseRef where)
{ Definition def = getProcDefinition(proc);

  return assertDefinition_(def, clause, where, AD_DYNAMIC, proc);
}


/*  Abolish a procedure.  Referenced  clauses  are   unlinked  and left
    dangling in the dark until the procedure referencing it deletes it.

    Since we have a foreign language interface we will allow to  abolish
    foreign  predicates  as  well.  Permission testing should be done by
    the caller.

 ** Sun Apr 17 16:18:50 1988  jan@swivax.UUCP (Jan Wielemaker)  */

bool
abolishProcedure(Procedure proc, Module module)
{ Definition def = proc->definition;
  bool events = false;

  DEBUG(MSG_PROC, Sdprintf("abolishProcedure(%s)\n", predicateName(def)));

  MCALL_CACHE_INVALIDATE();		/* it becomes undefined */
  LOCKDEF(def);
  def = proc->definition;		/* another thread may have changed it */
  if ( def->module != module )		/* imported predicate; remove link */
  { Definition ndef	     = newDefinition(def->functor, module, true);
    Definition odef          = def;

    ndef->codes		     = SUPERVISOR(virgin);
    proc->definition         = ndef;
    ATOMIC_INC(&GD->statistics.predicates);
    ATOMIC_ADD(&module->code_size, sizeof(*ndef));
    resetProcedure(proc, true);
    DEBUG(MSG_PRED_COUNT, Sdprintf("Created %s at %p\n",
				   predicateName(ndef), ndef));
    if ( unshareDefinition(odef) == 0 )
      lingerDefinition(odef);
  } else if ( ison(def, P_FOREIGN) )	/* foreign: make normal */
  { def->impl.clauses.first_clause = def->impl.clauses.last_clause = NULL;
    events = resetProcedure(proc, true);
  } else if ( ison(def, P_THREAD_LOCAL) )
  { UNLOCKDEF(def);
    return PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
		    ATOM_modify, ATOM_thread_local_procedure, proc);
  } else				/* normal Prolog procedure */
  { removeClausesPredicate(def, 0, false);
    setDynamicDefinition_unlocked(def, false);
    events = resetProcedure(proc, false);
  }

  bool candidate = abolishedProcedure(proc); /* serialized by LOCKDEF() */
  DEBUG(CHK_SECURE, checkDefinition(def));
  UNLOCKDEF(def);
  if ( events )
    clearEventsProcedure(def);
  if ( candidate )
  { GET_LD
    considerProcedureGC();		/* may start the gc thread */
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
abolishThreadLocalProcedure() is called by '$destroy_module'/1 for a
thread-local predicate defined in a temporary module.  Its clauses are in
the local definitions of the threads that used it.  A thread uses its
local definition without locking, so only the owner can destroy it.  We
therefore only abolish the predicate if no other thread or engine has a
local definition and return false otherwise.  The predicate then remains
and so does the module.

We destroy our own local definition as when our thread exits: clause GC
reclaims its clauses, and a reference to one of them acts as a reference
to an erased clause.  The global definition becomes a normal undefined
predicate, which procedure and module GC reclaim.  A thread that is
about to use the predicate either comes before, in which case we find
its local definition, or after, in which case it uses the global
definition (see localDefinition()).  We keep the vector of local
definitions until the definition is freed.

If `unpin` is true, we also drop the pin of the procedure.  As it has
no clauses, this is simpler than unpinProcedure(), which we cannot call
as it takes the lock of the definition.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
abolishThreadLocalProcedure(DECL_LD Procedure proc, Module module,
			    bool unpin)
{
#ifdef O_ENGINES
  Definition def = proc->definition;
  unsigned int tid = LD->thread.info->pl_tid;
  LocalDefinitions ldefs;
  Definition local;
  bool events, candidate;

  LOCKDEF(def);
  if ( def->module != module ||
       isoff(def, P_THREAD_LOCAL) ||
       !onlyOwnLocalDefinition(def, tid) )
  { UNLOCKDEF(def);
    return false;
  }

  ldefs = def->impl.local.local;
  if ( (local=getProcDefinitionForThread(def, tid)) )
    ldefs->blocks[MSB(tid)][tid] = NULL;
  freeCodesDefinition(def, true);
  clear(def, P_THREAD_LOCAL);
  MEMORY_RELEASE();			/* see localDefinition() */
  def->impl.local.local = NULL;		/* is impl.clauses.first_clause */
  lingerLocalDefinitions(def, ldefs);
  events = resetProcedure(proc, true);
  if ( unpin )				/* no clauses: see unpinProcedure() */
    ATOMIC_AND(&proc->flags, ~PROC_PINNED);
  candidate = abolishedProcedure(proc);	/* serialized by LOCKDEF() */
  UNLOCKDEF(def);

  if ( local )
    destroyOwnLocalDefinition(def, local);
  if ( events )
    clearEventsProcedure(def);
  if ( candidate )
    considerProcedureGC();		/* may start the gc thread */

  return true;
#else
  return false;
#endif
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
`def->last_erased` is the latest generation at which a clause of `def`
was erased.  A goal of this generation or later sees no erased clause.
A goal that finds no clauses that are not erased uses this to decide
that it has no clauses at all, see no_visible_clause() in pl-index.c.
Therefore the functions that erase a clause call setLastErased() while
they hold the predicate lock and before they update the clause counts
of the predicate and its indexes.  They increment the number of erased
clauses before they decrement the number of clauses, with a release
barrier in between, so a goal that reads the decremented number of
clauses also reads the erased clauses and `def->last_erased`.  A clause
that is erased inside a transaction is not included: it was created in
this transaction and goals outside the transaction cannot see it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static inline void
setLastErased(Definition def, gen_t egen)
{ if ( egen < GEN_MAX && egen > def->last_erased )
    def->last_erased = egen;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Remove (mark for  deletion)  all  clauses   that  come  from  the  given
source-file or any sourcefile. Note   that thread-local predicates don't
have clauses from files, so we don't   need to bother. Returns number of
clauses that has been deleted.

This is called for (re)consult and abolish/1.

MT: Caller must hold L_PREDICATE

(*) The supervisors of static predicates with one or two clauses
(S_TRUSTME, S_LIST, S_LIST_FF) embed their clauses and run them without
checking whether they are visible.  A goal of a generation in which one
of these clauses is erased must not run it.  Therefore, the supervisor
is reset to S_VIRGIN before the generation that erases them is
published: a goal in that generation, which reads DEF->codes after
reading the generation (see setGenerationFrame()), finds S_VIRGIN and
creates a supervisor without them.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

size_t
removeClausesPredicate(Definition def, size_t sfindex, int fromfile)
{ GET_LD
  ClauseRef c, next;
  size_t deleted = 0;
  size_t pending = 0;
  size_t memory = 0;
  gen_t update;

  if ( ison(def, P_THREAD_LOCAL) )
    return 0;
  if ( ison(def, P_QLF_PENDING) )	/* static, so all from one file */
  { bool facts = openedFacts(def);

    MCALL_CACHE_INVALIDATE();
    pending = dropPendingClauses(def);
    freeCodesDefinition(def, true);
    if ( facts )
      registerDroppedFacts(def);
  }
					/* before goals can see the erasure */
  if ( isoff(def, P_DYNAMIC) && def->impl.clauses.number_of_clauses )
    registerDirtyDefinition(def);

  if ( GD->halt.cleaning != CLN_DATA )		/* normal operation */
  { waitIndexFills(def);
    clear(def, P_MERGING);		/* cancel, see mergeClauses() */
    PL_LOCK(L_GENERATION);
    update = global_generation()+1;
    acquire_def(def);
    for(c = def->impl.clauses.first_clause; c; c = next)
    { Clause cl = c->value.clause;

      next = c->next;

      if ( (sfindex == 0 || sfindex == cl->owner_no) &&
	   (!fromfile || cl->line_no > 0) &&
	   isoff(cl, CL_ERASED) )
      { set(cl, CL_ERASED);
#ifdef O_LOGICAL_UPDATE
	cl->generation.erased = update;
#endif
	if ( unlikely(ison(cl, CL_SEGMENT)) )
	  eraseFactRows(def, segmentTable(cl), update);
	setLastErased(def, update);
	deleted++;
	memory += clauseMemory(cl);
	def->impl.clauses.erased_clauses++;
	MEMORY_RELEASE();		/* see setLastErased() */
	def->impl.clauses.number_of_clauses--;
	if ( isoff(cl, UNIT_CLAUSE) )
	  def->impl.clauses.number_of_rules--;
	deleteActiveClauseFromIndexes(def, cl);
	registerRetracted(cl);
      }
    }
    release_def(def);
    if ( deleted && isoff(def, P_DYNAMIC|P_LOCKED_SUPERVISOR) )
      freeCodesDefinition(def, true);	/* see (*) */
    MEMORY_RELEASE();
    GD->_generation = update;
    PL_UNLOCK(L_GENERATION);

    if ( deleted )
    { if ( def->module )
	ATOMIC_SUB(&def->module->code_size, memory);
      ATOMIC_ADD(&GD->clauses.erased_size, memory);
      ATOMIC_ADD(&GD->clauses.erased, deleted);
      if( ison(def, P_DIRTYREG) )
	ATOMIC_SUB(&GD->clauses.dirty, deleted);

      registerErasedClauses(def, deleted);
      DEBUG(CHK_SECURE, checkDefinition(def));
    }
  } else				      /* final cleanup */
  { for(c = def->impl.clauses.first_clause; c; c = next)
    { Clause cl = c->value.clause;

      next = c->next;
      set(cl, CL_ERASED);
      freeClauseRef(c);
    }
    def->impl.clauses.first_clause = NULL;
    def->impl.clauses.last_clause = NULL;
  }

  return pending+deleted;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Retract  a  clause  from  a  dynamic  procedure.  Called  from  erase/1,
retract/1 and retractall/1. Returns false  if   the  clause  was already
retracted or retract is vetoed by  the   update  event handling. This is
also used by  trie_gen_compiled/3  to  get   rid  of  the  clauses  that
represent tries.

(*) If the clause was erased at the current generation, e.g., by a
concurrent abolish/1, it is already invisible.  Moving its erased
generation to the next generation would make it visible again until we
update the global generation.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
retract_clause(DECL_LD Clause clause, gen_t generation)
{ Definition def = clause->predicate;
  size_t size = clauseMemory(clause);
  bool row;				/* of a segment, see updateFactRow() */

  if ( def && isoff(def, PROC_DEFINED) )	/* may become undefined */
    MCALL_CACHE_INVALIDATE();

  if ( generation )
  { if ( clause->generation.erased > generation )
      clause->generation.erased = generation;
  } else if ( unlikely(!!LD->transaction.generation) &&
	      def && ison(def, P_TRANSACT) )
  { if ( LD->transaction.generation < LD->transaction.gen_max )
    { if ( LD->transaction.generation < LD->transaction.gen_max )
      { if ( clause->generation.erased >= LD->transaction.generation )
	  clause->generation.erased = ++LD->transaction.generation;
      }
    } else
    { return PL_representation_error("transaction_generations");
    }
  } else
  { Clause logged = NULL;

    PL_LOCK(L_GENERATION);			/* See (*) */
    if ( unlikely(ison(clause, CL_ROW|CL_MERGED)) )
      touchFactRow(clause);
    if ( clause->generation.erased > GD->_generation )
    { gen_t egen = GD->_generation+1;
      clause->generation.erased = egen;
#ifdef O_PLMT
      if ( def && tbl_logged_update(def) ) /* for other threads' tables */
	logged = tbl_log_update(clause, TBL_UPD_RETRACT, egen);
#endif
      MEMORY_RELEASE();
      GD->_generation = egen;
    }
    PL_UNLOCK(L_GENERATION);
    if ( logged )
      release_clause(logged);
  }

  LOCKDEF(def);
  if ( ison(clause, CL_ERASED) )
  { UNLOCKDEF(def);
    return false;
  }

  DEBUG(CHK_SECURE, checkDefinition(def));
  waitIndexFills(def);
  set(clause, CL_ERASED);
  setLastErased(def, clause->generation.erased);
  if ( !(row=(ison(clause, CL_ROW) && erasedFactRow(def, clause))) )
  { deleteActiveClauseFromIndexes(def, clause); /* just updates "dirtyness" */
    def->impl.clauses.erased_clauses++;
    MEMORY_RELEASE();			/* see setLastErased() */
    def->impl.clauses.number_of_clauses--;
    if ( isoff(clause, UNIT_CLAUSE) )
      def->impl.clauses.number_of_rules--;
  }
  DEBUG(CHK_SECURE, checkDefinition(def));
  UNLOCKDEF(def);

					/* update stats */
  registerRetracted(clause);
  if ( ison(clause, DBREF_CLAUSE) )
    ATOMIC_INC(&GD->clauses.db_erased_refs);

  if ( !row )
    ATOMIC_SUB(&def->module->code_size, size);
  ATOMIC_ADD(&GD->clauses.erased_size, size);
  ATOMIC_INC(&GD->clauses.erased);
  if ( !row && ison(def, P_DIRTYREG) )
    ATOMIC_DEC(&GD->clauses.dirty);

  registerErasedClauses(def, 1);
  if ( generation != GEN_TR_DISCARD_ASSERT )
    setLastModifiedPredicate(def, clause->generation.erased, TWF_RETRACT);

  return clearBreakPointsClause(clause) >= 0;
}


bool
retractClauseDefinition(Definition def, Clause clause, int notify)
{ GET_LD

  if ( def->events && notify &&
       !(LD->transaction.flags&TR_BULK) &&
       !predicate_update_event(def, ATOM_retract, clause, 0) )
    return false;

  if ( LD->transaction.generation && ison(def, P_TRANSACT) )
  { int rc;

    if ( (rc=transaction_retract_clause(clause)) == true )
    { MEMORY_BARRIER();			/* see startMergeFacts() */
      if ( unlikely(ison(clause, CL_ROW|CL_MERGED)) )
	touchFactRow(clause);
      return true;
    }
    if ( rc < 0 )
      return false;
  }

  return retract_clause(clause, 0);
}


/* Erase all rows of a segment for retractall/1.  This is an atomic update.
   Returns false if the segment was replaced.  If `update` is false, all rows
   are dead and the predicate does not change. */

static bool
eraseSegment(DECL_LD Definition def, Clause clause, bool update)
{ size_t size = clauseMemory(clause);
  FactTable ft = segmentTable(clause);
  gen_t egen;

  LOCKDEF(def);
  if ( segmentReplaced(ft) || ison(clause, CL_ERASED) )
  { bool rc = !segmentReplaced(ft);
    UNLOCKDEF(def);
    return rc;
  }
  waitIndexFills(def);
  clear(def, P_MERGING);		/* cancel, see mergeClauses() */
  PL_LOCK(L_GENERATION);
  egen = global_generation()+1;
  clause->generation.erased = egen;
  set(clause, CL_ERASED);
  eraseFactRows(def, ft, egen);
  MEMORY_RELEASE();
  GD->_generation = egen;
  PL_UNLOCK(L_GENERATION);
  setLastErased(def, egen);
  deleteActiveClauseFromIndexes(def, clause);
  def->impl.clauses.erased_clauses++;
  MEMORY_RELEASE();			/* see setLastErased() */
  def->impl.clauses.number_of_clauses--;
  UNLOCKDEF(def);

  registerRetracted(clause);
  ATOMIC_SUB(&def->module->code_size, size);
  ATOMIC_ADD(&GD->clauses.erased_size, size);
  ATOMIC_INC(&GD->clauses.erased);
  if ( ison(def, P_DIRTYREG) )
    ATOMIC_DEC(&GD->clauses.dirty);
  registerErasedClauses(def, 1);
  if ( update )
    setLastModifiedPredicate(def, egen, TWF_RETRACT);

  return true;
}


/* countNewClause() accounts for a new clause that is not created by
   the compiler: the counterpart of unallocClause().  The caller must
   have set c->source_no and c->owner_no.
*/

void
countNewClause(Clause c)
{ ATOMIC_ADD(&GD->statistics.codes, c->code_size);
  ATOMIC_INC(&GD->statistics.clauses);
  if ( c->source_no )
  { acquireSourceFileNo(c->source_no);
    if ( c->owner_no != c->source_no )
      acquireSourceFileNo(c->owner_no);
  }
}

void
unallocClause(Clause c)
{ if ( unlikely(ison(c, CL_SEGMENT)) )
    freeFactTable(segmentTable(c));
  if ( ison(c, CL_DEF_REF) )
    releaseDefinitionClause(c->predicate);
  ATOMIC_SUB(&GD->statistics.codes, c->code_size);
  ATOMIC_DEC(&GD->statistics.clauses);
  if ( c->source_no )			/* set by assert_term() */
  { if ( c->owner_no != c->source_no )
      releaseSourceFileNo(c->owner_no);
    releaseSourceFileNo(c->source_no);
  }

#ifdef ALLOC_DEBUG
#define ALLOC_FREE_MAGIC 0xFB
  size_t size = sizeofClause(c->code_size);
  memset(c, ALLOC_FREE_MAGIC, size);
#endif

  PL_free(c);
}

static int
unregister_atom_clause(atom_t a, void *ctx)
{ (void)ctx;
  PL_unregister_atom(a);
  return true;
}

static int
register_atom_clause(atom_t a, void *ctx)
{ (void)ctx;
  PL_register_atom(a);
  return true;
}

static int
register_local_atom_clause(atom_t a, void *ctx)
{ (void)ctx;
  registerAtomLocally(a);
  return true;
}

void
freeClause(Clause c)
{ forAtomsAndFunctorsInClause(c, unregister_atom_clause, NULL,
			      releaseFunctor, releaseProcedureRef,
			      releaseModuleCodeRef);

  for(;;)				/* see release_clause_blob() */
  { unsigned int flags = c->flags;

    if ( !(flags&DBREF_CLAUSE) )
    { unallocClause(c);
      return;
    }
    if ( COMPARE_AND_SWAP_UINT(&c->flags, flags, flags|DBREF_ERASED_CLAUSE) )
      return;				/* will be freed from symbol */
  }
}



int					/* false if there was an error */
announceErasedClause(Clause clause)
{ return callEventHook(PLEV_ERASED_CLAUSE, clause);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
cleanDefinition()
    This function has two tasks. If the predicate needs to be rehashed,
    this is done and all erased clauses from the predicate are returned
    as a linked list.

    We cannot delete the clauses immediately as the debugger requires a
    call-back and we have the L_PREDICATE mutex when running this code.

find_prev() finds the real  previous  clause.   The  not-locked  loop of
cleanDefinition() keep track of this, but  in the meanwhile the previous
may change due to an assert. Now that we are in the locked region we can
search for the real previous, using   the  one from cleanDefinition() as
the likely candidate.

The `ddi->oldest_generation` contains the latest  marked generation that
was found or GEN_MAX  if  the  predicate   is  not  active.  The `start`
generation contains the generation when pl_garbage_collect_clauses() was
started.

(*) A clause that is removed from its  definition may exist longer than
the definition: it lingers  and  a   clause  reference  keeps  it  (see
freeClause()). The clauses of a  pinned   procedure  do  not keep their
definition alive. If the procedure is  unpinned later, unpinProcedure()
only finds the clauses that are  still   listed.  Therefore a clause we
remove keeps its definition alive from   now (CL_DEF_REF). We hold the
lock of the definition, as unpinProcedure() does.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool	mustCleanDefinition(const Definition def);

static ClauseRef
find_prev(Definition def, ClauseRef prev, ClauseRef cref)
{ if ( (!prev && def->impl.clauses.first_clause == cref) ||
       ( prev && prev->next == cref) )
    return prev;

  DEBUG(MSG_PROC, Sdprintf("Fixing prev\n"));
  for(prev = def->impl.clauses.first_clause; prev; prev = prev->next)
  { if ( prev->next == cref )
      return prev;
  }

  assert(0);
  return NULL;
}



/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) This used to be acquire_def(def),  but announceErasedClause may call
Prolog, leading to nested acquired definition. This is not needed anyway
as the acquired definition is only  used   by  clause  GC, we are inside
clause GC and clause GC calls cannot run in parallel.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct cgc_rows
{ DirtyDefInfo ddi;
  gen_t	       start;
  Buffer       tr_starts;
} cgc_rows;

static bool
row_is_garbage(Clause clause, void *closure)
{ cgc_rows *ctx = closure;

  return ddi_is_garbage(ctx->ddi, ctx->start, ctx->tr_starts, clause);
}

static size_t
cleanDefinition(Definition def, DirtyDefInfo ddi, gen_t start,
		Buffer tr_starts, bool *rcp)
{ size_t removed = 0;			/* clauses */
  size_t rows = 0;			/* rows of segments */
  size_t segments = 0;

  DEBUG(CHK_SECURE,
	LOCKDEF(def);
	checkDefinition(def);
	UNLOCKDEF(def));

  if ( mustCleanDefinition(def) && ison(ddi, DDI_MARKING) )
  { ClauseRef cref, prev = NULL;
#if O_DEBUG
    int left = 0;
#endif

    DEBUG(0, { GET_LD
	       assert(GD->clauses.cgc_active ||	/* See (*) */
		      LD->clauses.local.active);
	     });

    for(cref = def->impl.clauses.first_clause;
	cref && (def->impl.clauses.erased_clauses ||
		 def->impl.clauses.erased_rows);
	cref=cref->next)
    { Clause cl = cref->value.clause;

      if ( unlikely(ison(cl, CL_SEGMENT)) )
      { cgc_rows ctx = { ddi, start, tr_starts };
	FactTable ft = segmentTable(cl);

	rows += cleanFactRows(def, ft, row_is_garbage, &ctx, rcp);
	if ( factTableDeadRows(ft) > factTableRows(ft)/2 )
	  set(def, P_MERGE);		/* create a table without them */
      }

      if ( ison(cl, CL_ERASED) && ddi_is_garbage(ddi, start, tr_starts, cl) )
      { if ( isoff(cl, CL_SEGMENT) && !announceErasedClause(cl) )
	  *rcp = false;

	LOCKDEF(def);
	if ( unlikely(ison(cl, CL_SEGMENT)) )
	{ if ( segmentReplaced(segmentTable(cl)) )
	  { UNLOCKDEF(def);		/* while announcing */
	    continue;
	  }
	  unlinkFactRows(def, segmentTable(cl));
	  segments++;
	}
	prev = find_prev(def, prev, cref);
	if ( !prev )
	{ def->impl.clauses.first_clause = cref->next;
	  if ( !cref->next )
	    def->impl.clauses.last_clause = NULL;
	} else
	{ prev->next = cref->next;
	  if ( cref->next == NULL)
	    def->impl.clauses.last_clause = prev;
	}
	if ( unlikely(def->retired != NULL) )
	  relinkRetiredClauses(def, cref);
	removed++;
	def->impl.clauses.erased_clauses--;
	if ( isoff(cl, CL_DEF_REF) &&	/* see (*) */
	     cl->predicate == def &&
	     isoff(def, P_LOCALISED) &&
	     LOAD_SEQ_CST(def->clause_refs) > 0 )
	{ ATOMIC_INC(&def->clause_refs);
	  set(cl, CL_DEF_REF);
	}
	UNLOCKDEF(def);

	lingerClauseRef(cref);
      } else
      { prev = cref;
	DEBUG(MSG_PROC, left++);
      }
    }
    if ( removed )
    { LOCKDEF(def);
      waitIndexFills(def);
      cleanClauseIndexes(def, &def->impl.clauses, ddi, start, tr_starts);
      if ( segments > 0 && !findSegment(def, &prev) )
	clear(def, P_SEGMENTS);
      UNLOCKDEF(def);
    }
    gen_t active = ddi_oldest_generation(ddi);
    if ( start < active )
      active = start;
#ifdef O_PLMT
    if ( ison(def, P_LOCALISED) && def->lingering )
      sync_local_definitions();		/* other threads may walk the */
#endif					/* clause indexes */
    free_lingering(&def->lingering, active);

    DEBUG(CHK_SECURE,
	  LOCKDEF(def);
	  checkDefinition(def);
	  UNLOCKDEF(def));

    DEBUG(MSG_PROC,
	  Sdprintf("cleanDefinition(%s): removed %d, left %d, erased %d\n",
		   predicateName(def), removed, left,
		   def->impl.clauses.erased_clauses));
  }

  return removed+rows;
}


static bool
mustCleanDefinition(const Definition def)
{ return ( def->impl.clauses.erased_clauses > 0 ||
	   def->impl.clauses.erased_rows > 0 ||
	   hasDroppedFactTable(def) );
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Finalize a reloaded predicate. This atomically  makes the new definition
visible.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
reconsultFinalizePredicate(DECL_LD sf_reload *rl, Definition def, p_reload *r)
{ if ( ison(r, P_MODIFIED) )
  { ClauseRef cref;
    gen_t update;
    size_t deleted = 0;
    size_t added   = 0;
    size_t memory  = 0;
    bool was_dirty;

    LOCKDEF(def);
    waitIndexFills(def);
    PL_LOCK(L_GENERATION);
    update = global_generation()+1;
    acquire_def(def);
    for(cref = def->impl.clauses.first_clause; cref; cref=cref->next)
    { Clause cl = cref->value.clause;

      if ( cl->generation.erased == rl->reload_gen && isoff(cl, CL_ERASED) )
      { set(cl, CL_ERASED);
	cl->generation.erased = update;
	setLastErased(def, update);
	deleted++;
	memory += clauseMemory(cl);
	def->impl.clauses.erased_clauses++;
	MEMORY_RELEASE();		/* see setLastErased() */
	def->impl.clauses.number_of_clauses--;
	if ( isoff(cl, UNIT_CLAUSE) )
	  def->impl.clauses.number_of_rules--;
	deleteActiveClauseFromIndexes(def, cl);
	registerRetracted(cl);
	int rc = clearBreakPointsClause(cl);
	(void)rc;			/* in delayEvents(), so cannot fail */
      } else if ( cl->generation.created == rl->reload_gen )
      { cl->generation.created = update;
	added++;
      }
    }
    release_def(def);
    if ( deleted && isoff(def, P_DYNAMIC|P_LOCKED_SUPERVISOR) )
      freeCodesDefinition(def, true);	/* see removeClausesPredicate() */
    MEMORY_RELEASE();
    GD->_generation = update;
    PL_UNLOCK(L_GENERATION);
    was_dirty = ison(def, P_DIRTYREG);
    if ( added || deleted )		/* see maybeUnregisterDirtyDefinition() */
    { def->last_modified = update;
      registerDirtyDefinition(def);
    }
    DEBUG(CHK_SECURE, checkDefinition(def));
    UNLOCKDEF(def);

    DEBUG(MSG_RECONSULT_CLAUSE,
	  Sdprintf("%s: added %ld, deleted %ld clauses "
		   "at gen=%ld, GD->gen = %lld\n",
		   predicateName(def), (long)added, (long)deleted,
		   (long)update, (int64_t)global_generation()));

    if ( added || deleted )
    { int flags = 0;
      if ( added ) flags |= TWF_ASSERT;
      if ( deleted ) flags |= TWF_RETRACT;
      setLastModifiedPredicate(def, update, flags);
    }

    if ( deleted )
    { ATOMIC_SUB(&def->module->code_size, memory);
      ATOMIC_ADD(&GD->clauses.erased_size, memory);
      ATOMIC_ADD(&GD->clauses.erased, deleted);
      if ( was_dirty )
	ATOMIC_SUB(&GD->clauses.dirty, deleted);
    }
    if ( added && !deleted && !isSignalledGCThread(SIG_CLAUSE_GC) )
      signalGCThread(SIG_CLAUSE_GC);	/* to unregister it soon */
  }

  if ( ison(def, P_RELOADING) )		/* also if nothing changed */
  { clear(def, P_RELOADING);
    hselDefinitionCleaned(def);
  }
}


		 /*******************************
		 *	  META PREDICATE	*
		 *******************************/

/** meta_predicate :HeadList is det.

Declaration for meta-predicates. The  declaration   fills  the meta_info
field of a definition as well  as   the  P_META and P_TRANSPARENT flags.
P_META indicates that meta_info is   valid. P_TRANSPARENT indicates that
the declaration contains at least one meta-argument (: or 0..9).

@param HeadList	Comma separated list of predicates heads, where each
		predicate head has arguments 0..9, :,^,//,+,-,?
*/

bool
isTransparentMetamask(Definition def, const arg_info *args)
{ size_t i, arity = def->functor->arity;
  bool transparent = false;

  for(i=0; i<arity && !transparent; i++)
  { int ma = args[i].meta;
    if ( MA_NEEDS_TRANSPARENT(ma) )
    { transparent = true;
      break;
    }
  }

  return transparent;
}


/* setMetapredicateMask() sets the meta  or mode declaration.  If this
 * changes which  arguments have mode `-`, we must  reset the supervisor
 * and  reconsider the  indexes,  as both  ignore  such arguments  (see
 * mode_arg_is_unbound()).
 */

void
setMetapredicateMask(Definition def, const arg_info *args)
{ size_t i, arity = def->functor->arity;
  bool unbound_changed = false;

  for(i=0; i<arity; i++)
  { if ( (def->impl.any.args[i].meta == MA_VAR) != (args[i].meta == MA_VAR) )
      unbound_changed = true;
    def->impl.any.args[i].meta = args[i].meta;
  }

  if ( isTransparentMetamask(def, args) )
    set(def, P_TRANSPARENT);
  else
    clear(def, P_TRANSPARENT);
  set(def, P_META);

  if ( unbound_changed )
  { reconsiderIndexes(def);
    freeCodesDefinition(def, true);	/* reset to S_VIRGIN */
  }
}


#define meta_declaration(spec, ismeta) LDFUNC(meta_declaration, spec, ismeta)

static bool
meta_declaration(DECL_LD term_t spec, bool ismeta)
{ term_t head = PL_new_term_ref();
  term_t arg = PL_new_term_ref();
  Procedure proc;
  atom_t name;
  size_t i, arity;

  if ( !get_procedure(spec, &proc, head, GP_DEFINE) ||
       !PL_get_name_arity(head, &name, &arity) )
    return false;

#ifdef _MSC_VER
  arg_info *args = alloca(arity*sizeof(*args));
#else
  arg_info args[arity];			/* GCC dynamic allocation */
#endif

  for(i=0; i<arity; i++)
  { atom_t ma;

    _PL_get_arg(i+1, head, arg);

    if ( ismeta && PL_is_integer(arg) )
    { unsigned int e;

      if ( !PL_cvt_i_uint(arg, &e) )
	return false;
      if ( e > 9 )
	return PL_domain_error("meta_argument_specifier", arg);
      args[i].meta = e&0xf;
    } else if ( PL_get_atom(arg, &ma) )
    { unsigned int m;

      if      ( ma == ATOM_plus )          m = MA_NONVAR;
      else if ( ma == ATOM_minus )         m = MA_VAR;
      else if ( ma == ATOM_question_mark ) m = MA_ANY;
      else if ( !ismeta ) return PL_domain_error("mode", arg);
      else if ( ma == ATOM_star )	   m = MA_ANY; /* `*` mapped to ? */
      else if ( ma == ATOM_colon )         m = MA_META;
      else if ( ma == ATOM_hat )           m = MA_HAT;
      else if ( ma == ATOM_gdiv )          m = MA_DCG;
      else return PL_domain_error("meta_argument_specifier", arg);

      args[i].meta = m&0xf;
    } else if ( ismeta )
    { return PL_type_error("meta_argument_specifier", arg);
    } else
    { return PL_type_error("mode", arg);
    }
  }

  bool rc;
  if ( ReadingSource )
  { SourceFile sf = lookupSourceFile(source_file_name, true);
    rc = setMetapredicateSource(sf, proc, args);
    releaseSourceFile(sf);
  } else
  { setMetapredicateMask(proc->definition, args);
    rc = true;
  }
  PL_reset_term_refs(head);

  return rc;
}

#define meta_predicate(spec, ismeta) LDFUNC(meta_predicate, spec, ismeta)

static bool
meta_predicate(DECL_LD term_t spec, bool ismeta)
{ term_t tail = PL_copy_term_ref(spec);
  term_t head = PL_new_term_ref();

  while ( PL_is_functor(tail, FUNCTOR_comma2) )
  { _PL_get_arg(1, tail, head);
    if ( !meta_declaration(head, ismeta) )
      return false;
    _PL_get_arg(2, tail, tail);
  }

  if ( !meta_declaration(tail, ismeta) )
    return false;

  return true;
}

static
PRED_IMPL("meta_predicate", 1, meta_predicate, PL_FA_TRANSPARENT)
{ PRED_LD

  return meta_predicate(A1, true);
}

static
PRED_IMPL("mode", 1, mode, PL_FA_TRANSPARENT)
{ PRED_LD

  return meta_predicate(A1, false);
}

#define unify_meta_argument(head, def, i) LDFUNC(unify_meta_argument, head, def, i)
static bool
unify_meta_argument(DECL_LD term_t head, Definition def, size_t i)
{ term_t arg = PL_new_term_ref();
  int m = def->impl.any.args[i].meta;

  _PL_get_arg(i+1, head, arg);
  if ( m < 10 )
  { return PL_unify_integer(arg, m);
  } else
  { atom_t a;

    switch(m)
    { case MA_META:	a = ATOM_colon; break;
      case MA_VAR:	a = ATOM_minus; break;
      case MA_ANY:	a = ATOM_question_mark; break;
      case MA_NONVAR:	a = ATOM_plus; break;
      case MA_HAT:	a = ATOM_hat; break;
      case MA_DCG:	a = ATOM_gdiv; break;
      default:		a = NULL_ATOM; assert(0);
    }

    return PL_unify_atom(arg, a);
  }
}


static bool
unify_meta_pattern(Procedure proc, term_t head)
{ GET_LD
  Definition def = proc->definition;

  if ( PL_unify_functor(head, def->functor->functor) )
  { size_t arity = def->functor->arity;
    size_t i;

    for(i=0; i<arity; i++)
    { if ( !unify_meta_argument(head, def, i) )
	return false;
    }

    return true;
  }

  return false;
}


bool
PL_meta_predicate(predicate_t proc, const char *spec_s)
{ Definition def = proc->definition;
  size_t arity = def->functor->arity;
  size_t i;
  int transparent = false;
  const unsigned char *s = (const unsigned char*)spec_s;

  for(i=0; i<arity; i++, s++)
  { int spec_c = *s;
    unsigned int spec;

    switch(spec_c)
    { case '+':
	spec = MA_NONVAR;
	break;
      case '-':
	spec = MA_VAR;
	break;
      case '?':
	spec = MA_ANY;
	break;
      case ':':
	spec = MA_META;
	break;
      case '^':
	spec = MA_HAT;
	break;
      case '/':
	if ( s[1] == '/' )
	{ spec = MA_DCG;
	  s++;
	  break;
	} else
	{ goto invalid;
	}
      default:
	if ( spec_c >= '0' && spec_c <= '9' )
	{ spec = spec_c - '0';
	  break;
	}
      invalid:
	fatalError("Invalid meta-argument for %s: %s\n", procedureName(proc), spec_s);
	return false;
    }

    def->impl.any.args[i].meta = spec&0xf;
    if ( MA_NEEDS_TRANSPARENT(spec) )
      transparent = true;
  }

  if ( transparent )
    set(def, P_TRANSPARENT);
  else
    clear(def, P_TRANSPARENT);
  set(def, P_META);

  return true;
}


void
clear_meta_declaration(Definition def)
{ size_t i;

  for(i=0; i<def->functor->arity; i++)
    def->impl.any.args[i].meta = MA_ANY;

  clear(def, P_META|P_TRANSPARENT);
}

#ifdef O_CLAUSEGC
		 /*******************************
		 *	     CLAUSE-GC		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Retracted clauses are  reclaimed  using   the  clause  garbage collector
(CGC). Retract itself merely sets the   erased  generation of the clause
and marks related clause indexes as `dirty'.   CGC  needs to run both to
reclaim the memory and to remove ClauseRef   objects  that point to dead
clauses and thus slow down the  search   for  clauses.  This logic is in
considerClauseGC().

CGC builds on the following components and invariants:

  - Dynamic predicates and static predicates with removed clauses are
    in the table GD->procedures.dirty.
  - CGC does:
    - Set the dirty generation of all dirty predicates to GEN_MAX
    - markPredicatesInEnvironments() finds all referenced predicates
      from frames and pushed explicitly by pushPredicateAccess()
    - Remove all ClauseRefs pointing at clauses removed before the
      oldest active generation from the clause list.  Keep them using
      lingerClauseRef() as someone may be traversing the clause list.
    - Call gcClauseRefs(), which
      - Finds all predicates whose clause-list is being traversed as
	monitored using acquire_def()/release_ref().
      - Call freeClauseRef() for each clause-ref associated with a
	not-being-traversed predicate.  Re-add the others to the
	lingering clause reference list.
      - If freeClauseRef() lowers the clause reference count to zero,
	destroy the clause.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define considerClauseGC(_) LDFUNC(considerClauseGC, _)
static bool
considerClauseGC(DECL_LD)
{ size_t pending  = GD->clauses.erased_size - GD->clauses.erased_size_last;
  size_t codesize = GD->statistics.codes*sizeof(code);
  cgc_stats stats = {0};

  if ( GD->clauses.cgc_space_factor > 0 &&
       pending > codesize/GD->clauses.cgc_space_factor &&
       GD->halt.cleaning == CLN_NORMAL )
  { DEBUG(MSG_CGC_CONSIDER,
	  Sdprintf("CGC? too much garbage: %lld bytes in %lld clauses\n",
		   (int64_t)GD->clauses.erased_size,
		   (int64_t)GD->clauses.erased));
    return true;
  }

  if ( LD->statistics.inferences > LD->clauses.cgc_inferences )
  { bool rgc;

    LD->clauses.cgc_inferences = LD->statistics.inferences + 500;

    stats.dirty_pred_clauses = GD->clauses.dirty;
    if ( stats.dirty_pred_clauses == (size_t)-1 )
      return false;			/* already kicked in */

    if ( !cgc_thread_stats(&stats) )
      return false;

    rgc =  ( (double)stats.erased_skipped >
	     (double)stats.local_size*GD->clauses.cgc_stack_factor +
	     (double)stats.dirty_pred_clauses*GD->clauses.cgc_clause_factor );
    rgc = rgc && (GD->halt.cleaning == CLN_NORMAL);
    DEBUG(MSG_CGC_CONSIDER,
	  Sdprintf("GCG? [%s] %lld skipped; lsize=%zd; clauses=%zd\n",
		   rgc ? "Y" : " ",
		   (long long)stats.erased_skipped,
		   stats.local_size,
		   stats.dirty_pred_clauses));

    return rgc;
  }

  return false;
}

/** '$cgc_params'(-OldSpace, -OldStack, -OldClause,
 *		  +NewSpace, +NewStack, +NewClause)
 *
 * Query and set the clause GC parameters.
 */

static
PRED_IMPL("$cgc_params", 6, cgc_params, 0)
{ PRED_LD

  return ( PL_unify_integer(A1, GD->clauses.cgc_space_factor) &&
	   PL_unify_float(A2, GD->clauses.cgc_stack_factor) &&
	   PL_unify_float(A3, GD->clauses.cgc_clause_factor) &&
	   PL_get_integer_ex(A4, &GD->clauses.cgc_space_factor) &&
	   PL_get_float_ex(A5, &GD->clauses.cgc_stack_factor) &&
	   PL_get_float_ex(A6, &GD->clauses.cgc_clause_factor) );
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Dirty Definition Info handling.  This should respect

  - If a predicate is registered dirty after the preparation step
    calling ddi_reset(), none of its clauses may be collected.
  - If a DDI has seen ddi_reset(), the DDI info is valid and can be
    used to safely reclaim clauses.

ddi_add_access_gen() adds access  generations  to   the  dirty  def.  We
maintain two strategies:

  - Upto PROC_DIRTY_GENS, we simply add the predicates to the array.
  - Above, the array is an array of intervals (generation pairs)


A clause can be collected if it is invisible in all registered access
generations.

TBD: Use multiple intervals.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef O_DEBUG
static char *
ddi_generation_name(DirtyDefInfo ddi)
{ char s[1024];
  char *o = s;
  *o++ = '{';

  if ( isoff(ddi, DDI_INTERVALS) )
  { int i;

    for(i=0; i<ddi->count; i++)
    { Ssprintf(o, "%s%s", i==0?"":" ", generationName(ddi->access[i]));
      o += strlen(o);
    }
  } else
  { int i;

    for(i=0; i<ddi->count; i++)
    { gen_t f = ddi->access[i++];
      gen_t t = ddi->access[i++];

      Ssprintf(o, "%s%s-%s", i==2?"":" ", generationName(f), generationName(t));
      o += strlen(o);
    }
  }
  *o++ = '}';
  *o = EOS;

  return buffer_string(s, BUF_DISCARDABLE);
}
#endif /*O_DEBUG*/

static DirtyDefInfo
ddi_new(Definition def)
{ DirtyDefInfo ddi = PL_malloc(sizeof(*ddi));

  ddi->predicate = def;
  ddi->flags = 0;
  return ddi;
}

static void
ddi_reset(DirtyDefInfo ddi)
{ ddi->count = 0;
  ddi->flags = DDI_MARKING;
}

bool
ddi_contains_gen(DirtyDefInfo ddi, gen_t access)
{ if ( isoff(ddi, DDI_INTERVALS) )
  { int i;

    for(i=0; i<ddi->count; i++)
    { if ( ddi->access[i] == access )
	return true;
    }
  } else
  { int i;

    for(i=0; i<ddi->count; )
    { if ( access >= ddi->access[i++] &&
	   access <= ddi->access[i++] )
	return true;
    }
  }

  return false;
}


static void
ddi_to_intervals(DirtyDefInfo ddi, gen_t access)
{ gen_t min = access;
  gen_t max = access;
  int i;

  DEBUG(MSG_CGC_GENERATION,
	Sdprintf("DDI for %s to interval: %s\n",
		 predicateName(ddi->predicate),
		 ddi_generation_name(ddi)));

  for(i=0; i<ddi->count; i++)
  { gen_t a = ddi->access[i];

    if ( a < min ) min = a;
    if ( a > max ) max = a;
  }

  ddi->access[0] = min;
  ddi->access[1] = max;
  ddi->count = 2;
  set(ddi, DDI_INTERVALS);
}


static void
ddi_interval_add_access_gen(DirtyDefInfo ddi, gen_t access)
{ if ( access < ddi->access[0] ) ddi->access[0] = access;
  if ( access > ddi->access[1] ) ddi->access[1] = access;
}


void
ddi_add_access_gen(DirtyDefInfo ddi, gen_t access)
{ if ( ison(ddi, DDI_MARKING) )
  { PL_LOCK(L_CGCGEN);
    if ( !ddi_contains_gen(ddi, access) )
    { if ( isoff(ddi, DDI_INTERVALS) )
      { if ( ddi->count < PROC_DIRTY_GENS )
	  ddi->access[ddi->count++] = access;
	else
	  ddi_to_intervals(ddi, access);
      } else
      { ddi_interval_add_access_gen(ddi, access);
      }
    }
    PL_UNLOCK(L_CGCGEN);
  }
}

/* ddi_keep_all() is used for a goal whose generation is unknown (see
   generationFrame()).  Such a goal may access any clause of the
   predicate, so we keep all of them.
*/

void
ddi_keep_all(DirtyDefInfo ddi)
{ if ( ison(ddi, DDI_MARKING) && isoff(ddi, DDI_KEEP_ALL) )
  { PL_LOCK(L_CGCGEN);
    set(ddi, DDI_KEEP_ALL);
    PL_UNLOCK(L_CGCGEN);
  }
}

bool
ddi_is_garbage(DirtyDefInfo ddi, gen_t start, Buffer tr_starts, Clause cl)
{ assert(ison(ddi, DDI_MARKING));
  if ( ison(ddi, DDI_KEEP_ALL) )
    return false;
				/* A clause erased at `start` is invisible */
				/* at `start` (GLOBALLY_VISIBLE_CLAUSE()) */
  if ( cl->generation.erased > start )
  { if ( cl->generation.erased >= GEN_TRANSACTION_BASE &&
	 tr_starts && !isEmptyBuffer(tr_starts) )
    { gen_t *g0  = baseBuffer(tr_starts, gen_t);
      gen_t *top = topBuffer(tr_starts, gen_t);

      for(; g0<top; g0++)
      { if ( cl->generation.erased >= *g0 &&
	     cl->generation.erased < GEN_TRMAX(*g0) )
	  return false;
      }
    } else
    { return false;
    }
  }

  if ( isoff(ddi, DDI_INTERVALS) )
  { for(int i=0; i<ddi->count; i++)
    { if ( GLOBALLY_VISIBLE_CLAUSE(cl, ddi->access[i]) )
	return false;
    }
  } else
  { assert(ddi->count == 2);

    for(int i=0; i<ddi->count; )
    { gen_t f = ddi->access[i++];
      gen_t t = ddi->access[i++];

      if ( !(cl->generation.erased  < f ||
	     cl->generation.created > t) )
	return false;
    }
  }

  return true;
}

static gen_t
ddi_oldest_generation(DirtyDefInfo ddi)
{ gen_t oldest = GEN_MAX;

  if ( ison(ddi, DDI_KEEP_ALL) )
    return 0;

  if ( isoff(ddi, DDI_INTERVALS) )
  { int i;

    for(i=0; i<ddi->count; i++)
    { if ( ddi->access[i] < oldest )
	oldest = ddi->access[i];
    }
  } else
  { int i;

    for(i=0; i<ddi->count; i += 2)
    { gen_t f = ddi->access[i];

      if ( f < oldest )
	oldest = f;
    }
  }

  return oldest;
}

#ifdef O_DEBUG
/* Several threads may protect the same clause reference, so the count
   is updated under a lock.  L_CGCGEN is only held for short updates
   that call nothing else.
*/

static TablePW protectedCRefs = NULL;

static void
protectCRef(ClauseRef cref)
{ GET_LD
  table_value_t k;

  PL_LOCK(L_CGCGEN);
  if ( !protectedCRefs )
    protectedCRefs = newHTablePW(64);

  if ( (k=lookupHTablePW(protectedCRefs, cref)) )
  { k = k+1;
    updateHTablePW(protectedCRefs, cref, k);
    // Sdprintf("Protect %p --> %zd\n", cref, (intptr_t)k);
  } else
  { addNewHTablePW(protectedCRefs, cref, 1);
    // Sdprintf("Protect %p\n", cref);
  }
  PL_UNLOCK(L_CGCGEN);
}

static void
unprotectCRef(ClauseRef cref)
{ GET_LD
  table_value_t k;

  PL_LOCK(L_CGCGEN);
  if ( (k=lookupHTablePW(protectedCRefs, cref)) )
  { k = k-1;
    if ( k )
    { updateHTablePW(protectedCRefs, cref, k);
      // Sdprintf("UnProtect %p --> %zd\n", cref, (intptr_t)k);
    } else
    { deleteHTablePW(protectedCRefs, cref);
      // Sdprintf("UnProtect %p\n", cref);
    }
  } else
  { assert(0);
  }
  PL_UNLOCK(L_CGCGEN);
}

static bool
isProtectedCRef(ClauseRef cref)
{ GET_LD
  int rc;

  PL_LOCK(L_CGCGEN);
  rc = ( protectedCRefs &&
	 lookupHTablePW(protectedCRefs, cref) );
  PL_UNLOCK(L_CGCGEN);

  return rc;
}
#endif /*O_DEBUG*/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) We set the initial oldest_generation to "very old" (0). This ensures
that if a predicate is  registered   dirty  before clause-gc starts, the
oldest generation is 0 and thus no clause reference will be collected.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
registerDirtyDefinition(DECL_LD Definition def)
{ if ( unlikely(GD->halt.cleaning == CLN_DATA) )
    return;

  if ( isoff(def, P_DIRTYREG) )
  { DirtyDefInfo ddi = ddi_new(def);

    if ( addHTablePP(GD->procedures.dirty, def, ddi) == ddi )
    { set(def, P_DIRTYREG);
      ATOMIC_ADD(&GD->clauses.dirty, def->impl.clauses.number_of_clauses);
    } else
    { PL_free(ddi);			/* someone else did this */
    }
  }
  if ( !isSignalledGCThread(SIG_CLAUSE_GC) &&	/* already asked for */
       !GD->clauses.cgc_active &&	/* currently running */
       considerClauseGC() )
  { signalGCThread(SIG_CLAUSE_GC);
  }
}

/* Called after dropping a fact table that has been used.  Clause GC must
   free it.  We advance the generation because goals at the current
   generation may use the table, while new goals do not. */

void
registerDroppedFacts(Definition def)
{ GET_LD

  next_generation(NULL);
  registerDirtyDefinition(def);
}

static void
unregisterDirtyDefinition(Definition def)
{ GET_LD
  DirtyDefInfo ddi;

  if ( (ddi=deleteHTablePP(GD->procedures.dirty, def)) )
  { PL_free(ddi);
    clear(def, P_DIRTYREG);
    ATOMIC_SUB(&GD->clauses.dirty, def->impl.clauses.number_of_clauses);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) We need to lock to avoid  a race with removeClausesPredicate() which
may leave this predicate as non-dirty while it is dirty.

  Us				Them
  ----------------------------------------------------------------
  Decide to unregister
				def->impl.clauses.erased_clauses++
				registerDirtyDefinition()
  unregisterDirtyDefinition()

The generation test is repeated under the lock for the same reason: a
reload of a static predicate sets last_modified and registers the
predicate under the lock after it published the new clauses, so we
either see the new last_modified, or we unregister before the reload
registers it again, while it is still reloading.  Unregistering it after
the reload while a goal runs at an older generation would let that goal
skip the generation tests and see the new clauses (see
is_clean_definition()).  A predicate that was registered after we reset
the marks (ddi_reset()) is not marked in this run: its goals are not
known, so it stays registered until the next run.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
no_older_goal(Definition def, DirtyDefInfo ddi)
{ return ( ison(ddi, DDI_MARKING) &&
	   ddi_oldest_generation(ddi) > def->last_modified );
}

static void
maybeUnregisterDirtyDefinition(Definition def, DirtyDefInfo ddi)
{ if ( ison(def, P_DIRTYREG) &&
       !mustCleanDefinition(def) &&
       ( ison(def, P_DYNAMIC) || no_older_goal(def, ddi) ) )
  { LOCKDEF(def);			/* See (*) */
    if ( ison(def, P_DIRTYREG) &&
	 !mustCleanDefinition(def) &&
	 ( ison(def, P_DYNAMIC) || no_older_goal(def, ddi) ) )
      unregisterDirtyDefinition(def);
    UNLOCKDEF(def);
    hselDefinitionCleaned(def);
  }

  if ( ison(def, P_ERASED) )
    delayedDestroyDefinition(def);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Local clause GC

Only the owner can access the clauses of its thread-local predicates
(see foreignLocalClause()).  So, rather than registering such a
definition as dirty for the global clause GC, which marks the stacks of
all threads, the owner reclaims its erased clauses itself: it marks the
generations at which its own frames and C iterations access these
definitions and calls cleanDefinition() for them.  Unlinked clause
references need not linger: we run at a safe point, skipping a
definition this thread is walking from C
(LD->thread.info->access.predicate), and other threads only walk the
clause list holding a lock (see sync_local_definitions()).

registerErasedClauses() counts the erased clauses.  If the count reaches
the threshold, we signal SIG_CLAUSE_GC, which calls localClauseGC() at
the next safe point.  As localClauseGC() walks the clause lists of the
dirty definitions and scans the local stack, the next threshold depends
on the clauses left and the size of the stack.  Definitions that are
registered globally (P_DIRTYREG), e.g., destroyed ones, are left to the
global clause GC.  So are clauses erased in a transaction: we do not run
while a transaction is active.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define LOCAL_CGC_MIN		1024	/* erased clauses */
#define LOCAL_CGC_SCAN_RATIO	16	/* stack words scanned per clause */

static void
registerErasedClauses(DECL_LD Definition def, size_t n)
{ if ( ison(def, P_LOCALISED) && isoff(def, P_DIRTYREG) )
  { if ( !LD->clauses.local.threshold )
      LD->clauses.local.threshold = LOCAL_CGC_MIN;
    LD->clauses.local.erased += n;
    if ( LD->clauses.local.erased >= LD->clauses.local.threshold )
      raiseSignal(LD, SIG_CLAUSE_GC);	/* handled by cgc_handler() */
  } else
  { registerDirtyDefinition(def);
  }
}


bool
localClauseGCDue(DECL_LD)
{ return ( LD->clauses.local.threshold &&
	   LD->clauses.local.erased >= LD->clauses.local.threshold );
}


/* Postpone local clause GC until `n` more clauses are erased */

void
postponeLocalClauseGC(DECL_LD)
{ LD->clauses.local.threshold = LD->clauses.local.erased*2;
}


static inline bool
is_pointer_like_def(void *ptr)
{ return ptr && ((intptr_t)ptr&(sizeof(void*)-1)) == 0;
}

#define local_add_access_gen(ddis, def, gen) \
	LDFUNC(local_add_access_gen, ddis, def, gen)

static void
local_add_access_gen(DECL_LD TablePP ddis, Definition def, gen_t gen)
{ DirtyDefInfo ddi;

  if ( is_pointer_like_def(def) && (ddi=lookupHTablePP(ddis, def)) )
    ddi_add_access_gen(ddi, gen);
}

#define local_keep_all(ddis, def) LDFUNC(local_keep_all, ddis, def)
static void
local_keep_all(DECL_LD TablePP ddis, Definition def)
{ DirtyDefInfo ddi;

  if ( is_pointer_like_def(def) && (ddi=lookupHTablePP(ddis, def)) )
    ddi_keep_all(ddi);
}

#define markLocalPredicateAccess(ddis) \
	LDFUNC(markLocalPredicateAccess, ddis)

static void
markLocalPredicateAccess(DECL_LD TablePP ddis)
{ Word lbase = (Word)LD->stacks.local.base;
  Word lend  = (Word)LD->stacks.local.top;
  definition_refs *refs = &LD->predicate_references;

  for(Word current = lbase; current < lend; current++)
  { LocalFrame fr = (LocalFrame)current;

    if ( isFrame(fr) )
    { if ( ison(fr, FR_GEN) )
	local_add_access_gen(ddis, scannedDefinition(fr->predicate),
			     generationFrameVal(fr));
      else
	local_keep_all(ddis, scannedDefinition(fr->predicate));
					/* see generationFrame() */
    }
  }

  for(size_t i=1; i<=refs->top; i++)
  { definition_ref *dref = &refs->blocks[MSB(i)][i];

    local_add_access_gen(ddis, dref->predicate, dref->generation);
  }
}


/* Reclaim the erased clauses of our thread-local predicates.  Returns
 * the number of clauses removed.
 */

size_t
localClauseGC(DECL_LD)
{ size_t removed = 0;
  size_t left = 0, live = 0;
  bool rc = true;

  if ( transaction_start() || LD->clauses.local.active )
  { postponeLocalClauseGC();
    return 0;
  }

  TablePP ddis = newHTablePP(16);
  Definition walking = LD->thread.info->access.predicate;
  unsigned int tid = LD->thread.info->pl_tid;
  gen_t start = global_generation();

  for(DefinitionChain ch = LD->thread.local_definitions; ch; ch = ch->next)
  { Definition master = ch->definition;
    Definition def;

    if ( master &&
	 (def=getProcDefinitionForThread(master, tid)) &&
	 isoff(def, P_DIRTYREG|P_ERASED) &&
	 def->impl.clauses.erased_clauses > 0 )
    { if ( def == walking )
      { left += def->impl.clauses.erased_clauses;
      } else
      { DirtyDefInfo ddi = ddi_new(def);

	ddi_reset(ddi);
	addNewHTablePP(ddis, def, ddi);
      }
    }
  }

  if ( ddis->size > 0 )
  { LD->clauses.local.active = true;
    markLocalPredicateAccess(ddis);

    FOR_TABLE(ddis, n, v)
    { Definition def = key2ptr(n);
      DirtyDefInfo ddi = val2ptr(v);

      removed += cleanDefinition(def, ddi, start, NULL, &rc);
      left += def->impl.clauses.erased_clauses;
      live += def->impl.clauses.number_of_clauses;
      PL_free(ddi);
    }
    LD->clauses.local.active = false;

#ifdef O_PLMT
    if ( LD->clauses.local.lingering )
      sync_local_definitions();		/* wait for remote walkers */
#endif
    ClauseRef next;
    for(ClauseRef cref = LD->clauses.local.lingering; cref; cref = next)
    { next = cref->d.gnext;
      freeClauseRef(cref);
    }
    LD->clauses.local.lingering = NULL;
  }
  destroyHTablePP(ddis);

  size_t words = usedStack(local)/sizeof(word);
  size_t threshold = left*2;
  if ( threshold < live/2 )
    threshold = live/2;
  if ( threshold < words/LOCAL_CGC_SCAN_RATIO )
    threshold = words/LOCAL_CGC_SCAN_RATIO;
  if ( threshold < LOCAL_CGC_MIN )
    threshold = LOCAL_CGC_MIN;
  LD->clauses.local.erased = left;
  LD->clauses.local.threshold = left + threshold;
  LD->clauses.local.collections++;
  LD->clauses.local.reclaimed += removed;
  (void)rc;			/* the event hook raised an exception */

  return removed;
}


/* Collection of volatile procedures.  See "PROCEDURE GC" above.

   The definition of an abolished procedure may still have lingering
   data (def->lingering), e.g., old clause indexes.  This is normally
   freed by clause GC, but clause GC no longer considers the definition
   after its clauses are gone.  As the collector verifies that no
   thread references the definition, unallocDefinition() may free it.
*/

static bool
isPristineStub(Definition def)
{ return ( !def->impl.any.defined &&
	   (def->flags&~(TRACE_ME|P_FUSED)) == 0 &&
	   def->shared == 1 &&
	   LOAD_SEQ_CST(def->clause_refs) <= 1 &&
	   !(def->events && def->events->head) &&
	   !def->tabling );
}

/* `marking` maps both the definition and the procedure of candidates
   to their ProcCandidate.  `ptr` is either.
*/

static inline void
keepVolatileProcedure(DECL_LD TablePP marking, void *ptr)
{ ProcCandidate c;

  if ( is_pointer_like_def(ptr) &&
       (c=lookupHTablePP(marking, ptr)) )
    ATOMIC_AND(&c->procedure->flags, ~PROC_DESTROY);
}

/* Clear PROC_DESTROY for the hazard and for the definitions referenced
   from the frames of `ld`.  The hazard must be scanned first.
*/

static void
markVolatileProcedures(PL_local_data_t *ld, void *ctx)
{ GET_LD
  TablePP marking = ctx;

  if ( !ld->magic )
    return;				/* thread is exiting */

  keepVolatileProcedure(marking, LOAD_SEQ_CST(ld->atoms.volatile_procedure));

  Word lbase = (Word)ld->stacks.local.base;
  Word lend  = (Word)ld->stacks.local.top;	/* see markPredicatesInEnvironments() */
  if ( (Word)ld->stacks.local.max - lend > 2*ARGOFFSET/(int)sizeof(word) )
    lend++;
  for(Word current = lbase; current < lend; current++)
  { LocalFrame fr = (LocalFrame)current;

    if ( isFrame(fr) )
      keepVolatileProcedure(marking, scannedDefinition(fr->predicate));
  }

  definition_refs *refs = &ld->predicate_references;
  for(size_t i=1; i<=refs->top; i++)
  { volatile definition_ref *drefp = &refs->blocks[MSB(i)][i];

    keepVolatileProcedure(marking, drefp->predicate);
  }
}

static void
destroyVolatileProcedure(DECL_LD Procedure proc)
{ Definition def = proc->definition;
  Module m = def->module;
  functor_t f = def->functor->functor;
  Procedure old = val2ptr(deleteHTableWP(m->procedures, f));

  assert(old == proc);
  (void)old;
  DEBUG(MSG_PROC_COUNT, Sdprintf("Collected %s at %p\n",
				 procedureName(proc), proc));
  ATOMIC_SUB(&m->code_size, SIZEOF_PROC);
  proc->definition = NULL;
  releaseDefinition(def);
  proc->source_no = (size_t)GD->procedures.gc.pending;
  GD->procedures.gc.pending = proc;
}

/* After setting PROC_DESTROY, check that no clause refers to `proc`.
   This pairs with volatileProcedure(), which increments the references
   before checking PROC_DESTROY.  If we keep it, clear PROC_DESTROY.
*/

static bool
keepReferencedProcedure(Procedure proc)
{ if ( LOAD_SEQ_CST(proc->references) > 0 )
  { ATOMIC_AND(&proc->flags, ~PROC_DESTROY);
    return true;
  }

  return false;
}

/* Called from pl_garbage_collect_clauses() while holding
   GD->clauses.cgc_active, so procedure GC is part of the clause GC
   pass.  Returns the number of collected procedures.
*/

size_t
collectVolatileProcedures(void)
{ GET_LD
  size_t collected = 0;
  ProcCandidate list, keep = NULL, keep_tail = NULL, marked = NULL, c, next;
  Procedure p;

  if ( !LOAD_SEQ_CST(GD->procedures.gc.candidates) ||
       !procedureGCEnabled() )
    return 0;

  tmp_buffer srcfiles;			/* source files to release */
  initBuffer(&srcfiles);

  simpleMutexLock(&GD->procedures.gc.mutex);
  STORE_SEQ_CST(GD->procedures.gc.created, 0);
  if ( (p=GD->procedures.gc.pending) )	/* make pending available */
  { Procedure tail = p;

    while( tail->source_no )
      tail = (Procedure)tail->source_no;
    GD->procedures.gc.pending = NULL;
    simpleMutexLock(&GD->procedures.gc.free_mutex);
    tail->source_no = (size_t)GD->procedures.gc.free;
    GD->procedures.gc.free = p;
    simpleMutexUnlock(&GD->procedures.gc.free_mutex);
  }

  list = takeProcedureCandidates();
  TablePP marking = newHTablePP(64);
  for(c=list; c; c=next)
  { Procedure proc = c->procedure;
    unsigned int flags = LOAD_SEQ_CST(proc->flags);

    next = c->next;
    if ( (flags&PROC_VOLATILE) &&
	 LOAD_SEQ_CST(proc->references) == 0 &&
	 isPristineStub(proc->definition) &&
	 COMPARE_AND_SWAP_UINT(&proc->flags, flags, flags|PROC_DESTROY) &&
	 !keepReferencedProcedure(proc) )
    { addNewHTablePP(marking, proc->definition, c);
      addNewHTablePP(marking, proc, c);
      c->next = marked;
      marked = c;
    } else if ( !((flags=LOAD_SEQ_CST(proc->flags))&PROC_VOLATILE) &&
		COMPARE_AND_SWAP_UINT(&proc->flags, flags,
				      flags&~PROC_CANDIDATE) )
    { freeHeap(c, sizeof(*c));		/* defined or pinned */
    } else
    { if ( !keep_tail ) keep_tail = c;
      c->next = keep;
      keep = c;
    }
  }

  if ( marking->size > 0 )
  { MEMORY_BARRIER();
    markVolatileProcedures(LD, marking);
#ifdef O_ENGINES
    forThreadLocalDataUnsuspended(markVolatileProcedures, marking);
#endif

    for(c=marked; c; c=next)
    { Procedure proc = c->procedure;

      next = c->next;
      if ( (LOAD_SEQ_CST(proc->flags)&PROC_DESTROY) )
      { if ( proc->source_no )		/* see destroyTemporaryModule() */
	  addBuffer(&srcfiles, proc->source_no, size_t);
	destroyVolatileProcedure(proc);
	freeHeap(c, sizeof(*c));
	collected++;
      } else
      { if ( !keep_tail ) keep_tail = c;
	c->next = keep;
	keep = c;
      }
    }
  }
  destroyHTablePP(marking);

  if ( keep )
    pushProcedureCandidates(keep, keep_tail);

  GD->procedures.gc.collected += collected;
  simpleMutexUnlock(&GD->procedures.gc.mutex);
					/* may call Prolog; see */
  for(size_t *sfp = baseBuffer(&srcfiles, size_t); /* clearSourceAdmin() */
      sfp < topBuffer(&srcfiles, size_t);
      sfp++)
    releaseSourceFileNo(*sfp);
  discardBuffer(&srcfiles);

  DEBUG(MSG_CGC, Sdprintf("Procedure GC: collected %zd\n", collected));

  return collected;
}

/* Called by unallocModule() before it frees the procedures of `m`:
   remove the candidates of `m`.
*/

void
purgeProcedureCandidates(Module m)
{ ProcCandidate list, keep = NULL, keep_tail = NULL, c, next;

  if ( !LOAD_SEQ_CST(GD->procedures.gc.candidates) )
    return;

  simpleMutexLock(&GD->procedures.gc.mutex);
  list = takeProcedureCandidates();
  for(c=list; c; c=next)
  { next = c->next;
    if ( c->module == m )
    { freeHeap(c, sizeof(*c));
    } else
    { if ( !keep_tail ) keep_tail = c;
      c->next = keep;
      keep = c;
    }
  }
  if ( keep )
    pushProcedureCandidates(keep, keep_tail);
  simpleMutexUnlock(&GD->procedures.gc.mutex);
}

/* The profile data of a thread refers to definitions.  As we cannot
   see these, procedure GC is disabled while any thread has profile
   data.  Procedures created or abolished meanwhile are pinned and are
   never collected.
*/

void
disableProcedureGC(void)
{ simpleMutexLock(&GD->procedures.gc.mutex);	/* wait for running GC */
  ATOMIC_INC(&GD->procedures.gc.disabled);
  simpleMutexUnlock(&GD->procedures.gc.mutex);
}

void
enableProcedureGC(void)
{ ATOMIC_DEC(&GD->procedures.gc.disabled);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) We set the initial generation to   GEN_MAX  to know which predicates
have been marked. We can only reclaim   clauses  that were erased at or
before the start generation of the clause garbage collector.  A clause
erased at generation G is not visible for a frame at generation G, so
a clause that is erased at the start generation is garbage.  Before,
the last clause erased before CGC was kept until some other database
update advanced the generation.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* One pass of clause GC.  Returns true if clauses were merged into fact
   tables. */

#define collectClauses(removed, rc) LDFUNC(collectClauses, removed, rc)
static bool
collectClauses(DECL_LD size_t *removed, bool *rc)
{ gen_t start_gen = global_generation();
  tmp_buffer tr_starts;
  bool merged = false;

  MEMORY_BARRIER();			/* see setTransactionStart() */
  DEBUG(MSG_CGC, Sdprintf("CGC @ %lld ... ", start_gen));
  DEBUG(MSG_CGC_STACK,
	{ Sdprintf("CGC @ %lld ... ", start_gen);
	  PL_backtrace(5,0);
	});

					/* sanity-check */
  FOR_TABLE(GD->procedures.dirty, n, v)
  { DirtyDefInfo ddi = val2ptr(v);

    DEBUG(CHK_SECURE,
	  { Definition def = key2ptr(n);
	    LOCKDEF(def);
	    checkDefinition(def);
	    UNLOCKDEF(def);
	  });
    ddi_reset(ddi);			/* see (*) */
  }

  initBuffer(&tr_starts);
  markPredicatesInEnvironments(LD, (Buffer)&tr_starts);
#ifdef O_ENGINES
  forThreadLocalDataUnsuspended(markPredicatesInEnvironments,
				(Buffer)&tr_starts);
#endif

  DEBUG(MSG_CGC, Sdprintf("(marking done)\n"));

  FOR_TABLE(GD->procedures.dirty, n, v)
  { Definition def = key2ptr(n);
    DirtyDefInfo ddi = val2ptr(v);

    if ( isoff(def, P_FOREIGN) &&
	 mustCleanDefinition(def) )
    { size_t del = cleanDefinition(def, ddi,
				   start_gen, (Buffer)&tr_starts,
				   rc);

      *removed += del;
      DEBUG(MSG_CGC_PRED,
	    Sdprintf("cleanDefinition(%s, %s): "
		     "%zd clauses (left %d)\n",
		     predicateName(def),
		     ddi_generation_name(ddi),
		     del,
		     (int)def->impl.clauses.erased_clauses));
    }

    if ( unlikely(ison(def, P_MERGE)) && ison(ddi, DDI_MARKING) )
    { gen_t oldest = ddi_oldest_generation(ddi);

      if ( mergeClauses(def, oldest < start_gen ? oldest : start_gen) )
	merged = true;
    }

    maybeUnregisterDirtyDefinition(def, ddi);
  }

  discardBuffer(&tr_starts);
  gcClauseRefs();

  return merged;
}


foreign_t
pl_garbage_collect_clauses(void)
{ GET_LD
  bool rc = true;

  if ( gcCodeLevel() == GC_CODE_FALSE )	/* flag gc_code */
    return true;

  if ( HAS_LD && LD->clauses.local.erased )
    localClauseGC();

  if ( GD->procedures.dirty->size > 0 &&
       COMPARE_AND_SWAP_INT(&GD->clauses.cgc_active, false, true) )
  { size_t removed = 0;
    size_t erased_pending = GD->clauses.erased_size;
    double gct, t0 = ThreadCPUTime(CPU_USER);
    int verbose = truePrologFlag(PLFLAG_TRACE_GC) && !LD->in_print_message;

    if ( verbose )
    { if ( (rc=printMessage(ATOM_informational,
			    PL_FUNCTOR_CHARS, "cgc", 1,
			      PL_CHARS, "start")) == false )
	goto out;
    }

    if ( collectClauses(&removed, &rc) )
      collectClauses(&removed, &rc);	/* discard the merged clauses */
    GD->clauses.cgc_count++;
    GD->clauses.cgc_reclaimed	+= removed;
    GD->clauses.cgc_time        += (gct=ThreadCPUTime(CPU_USER) - t0);
    GD->clauses.erased_size_last = GD->clauses.erased_size;

    DEBUG(MSG_CGC, Sdprintf("CGC: removed %ld clauses "
			    "(%ld bytes reclaimed, %ld pending) in %2f sec.\n",
			    (long)removed,
			    (long)erased_pending - GD->clauses.erased_size,
			    (long)GD->clauses.erased_size,
			    gct));

    if ( verbose )
      rc = printMessage(
	      ATOM_informational,
	      PL_FUNCTOR_CHARS, "cgc", 1,
		PL_FUNCTOR_CHARS, "done", 4,
		  PL_INT64,  (int64_t)removed,
		  PL_INT64,  (int64_t)(erased_pending - GD->clauses.erased_size),
		  PL_INT64,  (int64_t)GD->clauses.erased_size,
		  PL_DOUBLE, gct);

  out:
    collectVolatileProcedures();
    collectVolatileModules();
    GD->clauses.cgc_active = false;
  } else if ( ( LOAD_SEQ_CST(GD->procedures.gc.candidates) ||
		LOAD_SEQ_CST(GD->modules.gc.candidates) ) &&
	      COMPARE_AND_SWAP_INT(&GD->clauses.cgc_active, false, true) )
  { collectVolatileProcedures();
    collectVolatileModules();
    GD->clauses.cgc_active = false;
  }

  return rc;
}

#endif /*O_CLAUSEGC*/

#ifdef O_DEBUG
		 /*******************************
		 *	    CHECKING		*
		 *******************************/

foreign_t
pl_check_definition(term_t spec)
{ GET_LD
  Procedure proc;
  Definition def;
  int nclauses = 0;
  int nerased = 0;
  int nindexable = 0;
  ClauseRef cref;

  if ( !get_procedure(spec, &proc, 0, GP_FIND) )
    return Sdprintf("$check_definition/1: can't find definition");
  def = getProcDefinition(proc);

  if ( ison(def, P_FOREIGN) )
    succeed;

  acquire_def(def);
  for(cref = def->impl.clauses.first_clause; cref; cref = cref->next)
  { Clause clause = cref->value.clause;

    if ( cref->d.key == 0 )
      nindexable++;

    if ( isoff(clause, CL_ERASED) )
      nclauses++;
    else
      nerased++;
  }
  release_def(def);

  if ( nerased != def->impl.clauses.erased_clauses )
    Sdprintf("%s has %d erased clauses, claims %d\n",
	     predicateName(def), nerased, def->impl.clauses.erased_clauses);

  checkClauseIndexSizes(def, nindexable);

  if ( def->impl.clauses.number_of_clauses != nclauses )
    Sdprintf("%s has inconsistent number_of_clauses (%d, should be %d)",
	     predicateName(def), def->impl.clauses.number_of_clauses, nclauses);

  succeed;
}
#endif /*O_DEBUG*/

		/********************************
		*     UNDEFINED PROCEDURES      *
		*********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A dynamic call to `f' in `m' has to be made (via call/1 or from C). This
procedure returns the procedure to be run.   If no such procedure exists
an undefined procedure is created and returned. In this case interpret()
will later call trapUndefined() to generate   an  error message (or link
the procedure from the library via autoload).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Procedure
resolveProcedure(DECL_LD functor_t f, Module module)
{ Procedure proc;

  if ( (proc = visibleProcedure(f, module)) )
    return proc;

  return lookupProcedure(f, module);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
autoImport() tries to autoimport  f  into   module  `m'  and returns the
definition if this is possible.

PROBLEM: I'm not entirely  sure  it  is  save  to  deallocated  the  old
definition  structure  in  all  cases.   It  is  not  member of any heap
structure, thus sofar everything  is  alright.   After  a  dynamic  link
interpret()  picks up the new definition pointer, thus this should be ok
as well.  Any other C-code that  does  nasty  things  (non-deterministic
code  perhaps,  calls  indirect via C? (I do recall once conciously have
decided its not save, but can't recall why ...)

Its definitely not safe in MT context as   others  may be racing for the
definition.  How  do  we  get   this    working   without   locking  the
proc->definition fetch?

(*) Another thread may define the procedure concurrently, e.g., assert/1
makes it dynamic using implicitDynamicProcedure() and adds a clause.
Both happen under LOCKDEF() of its definition.  We therefore check that
the procedure is still undefined while holding LOCKDEF() of the old
definition.  If it was defined, we leave it alone.  See also
assertDefinition_().  We do not call Prolog while holding the locks.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Definition
autoImport(functor_t f, Module m)
{ GET_LD
  Procedure proc;
  Definition def, odef;
  ListCell c;
					/* Defined: no problem */
  if ( (proc = isCurrentProcedure(f, m)) )
  { if ( isDefinedProcedure(proc) )
      return proc->definition;
    if ( ison(proc->definition, P_AUTOLOAD) )
      return NULL;
  }

  for(c=m->supers; c; c=c->next)
  { Module s = c->value;

    if ( (def = autoImport(f, s)) )
      goto found;
  }
  return NULL;

found:
  if ( proc == NULL )			/* Create header if not there */
  { if ( !(proc = lookupProcedure(f, m)) )
      return NULL;
  }
					/* Now, take the lock also used */
					/* by lookupProcedure().  Note */
					/* that another thread may have */
					/* done the job for us. */
  LOCKMODULE(m);
  if ( (odef=proc->definition) != def )	/* Nope, we must link the def */
  { LOCKDEF(odef);			/* See (*) */
    if ( proc->definition != odef || isDefinedProcedure(proc) )
    { def = proc->definition;		/* defined concurrently */
      UNLOCKDEF(odef);
      UNLOCKMODULE(m);
      return def;
    }
    shareDefinition(def);
    proc->definition = def;
    MCALL_CACHE_INVALIDATE();		/* `proc` is now defined */
    UNLOCKDEF(odef);

    if ( unshareDefinition(odef) == 0 )
    {
#ifdef O_PLMT
      PL_LOCK(L_THREAD);
      if ( (GD->statistics.threads_created -
	    GD->statistics.threads_finished) == 1 )
      { DEBUG(MSG_PROC_COUNT, Sdprintf("Unalloc %s\n", predicateName(odef)));
	unregisterDirtyDefinition(odef);
	unallocDefinition(odef);
      } else
      { DEBUG(MSG_PROC, Sdprintf("autoImport(%s,%s): Linger %s (%p)\n",
				 functorName(f), PL_atom_chars(m->name),
				 predicateName(odef), odef));
	lingerDefinition(odef);
      }
      PL_UNLOCK(L_THREAD);
#else
      unallocDefinition(odef);
#endif
    }
  }
  UNLOCKMODULE(m);

  return def;
}


#define test_autoload_loop(def) LDFUNC(test_autoload_loop, def)
static bool
test_autoload_loop(DECL_LD Definition def)
{ DefinitionChain ch;

  for(ch=LD->autoload.nesting; ch; ch=ch->next)
  { if ( ch->definition == def )
    { LD->autoload.loop = def;

      Sdprintf("ERROR: autoload loop:\n");
      Sdprintf("ERROR:   %s\n", predicateName(def));

      for(ch=LD->autoload.nesting; ch; ch=ch->next)
      { Sdprintf("ERROR:   %s\n", predicateName(ch->definition));
	if ( ch->definition == def )
	  break;
      }

      return false;
    }
  }

  return true;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Call the autoloader for the given definition.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static atom_t
autoLoader(Definition def)
{ GET_LD
  fid_t  cid;
  term_t argv;
  qid_t qid;
  atom_t answer = ATOM_nil;
  struct definition_chain cell;

  if ( !GD->procedures.undefinterc4 )
    GD->procedures.undefinterc4 = PL_pred(FUNCTOR_undefinterc4,
					  MODULE_system);

  if ( !(cid  = PL_open_foreign_frame()) ||
       !(argv = PL_new_term_refs(4)) )
    return answer;

  PL_put_atom(    argv+0, def->module->name);
  PL_put_atom(    argv+1, def->functor->name);
  PL_put_integer( argv+2, def->functor->arity);

  push_input_context(ATOM_autoload);
  cell.definition = def;
  cell.next = LD->autoload.nesting;
  LD->autoload.nesting = &cell;
  SUSPEND_RECORDING();
  if ( (qid = PL_open_query(MODULE_system, PL_Q_NODEBUG|PL_Q_PASS_EXCEPTION,
			    GD->procedures.undefinterc4, argv)) )
  { if ( PL_next_solution(qid) )
      PL_get_atom(argv+3, &answer);
    PL_close_query(qid);
  } else if ( PL_exception(0) )
  { PL_clear_exception();
  }
  RESUME_RECORDING();
  LD->autoload.nesting = LD->autoload.nesting->next;
  pop_input_context();
  PL_discard_foreign_frame(cid);

  return answer;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
According to Paulo Moura, predicates defined either dynamic, multifile or
discontiguous should not cause an undefined predicate warning.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* trapUndefined() resolves a call to an undefined predicate.  If no
   one defines it, the definition gets the S_UNDEF supervisor, which
   handles further calls without trapping again.

   (*) If the autoloader raised an exception, e.g., the thread was
   aborted while loading the library, we return the definition as is
   and leave the exception to the caller.  The next call traps again.
   Caching that the predicate is undefined would make it undefined in
   all threads, also after the library is loaded.
*/

Definition
trapUndefined(DECL_LD Definition def)
{ int retry_times = 0;
  Definition newdef;
  Module module = def->module;
  FunctorDef functor = def->functor;

  retry:
					/* Auto import */
  if ( (newdef = autoImport(functor->functor, module)) )
    return newdef;
					/* Pred/Module does not want to trap */
  if ( ison(def, PROC_DEFINED) ||
       getUnknownModule(module) == UNKNOWN_FAIL )
    return def;

  DEBUG(MSG_AUTOLOAD, Sdprintf("[%d] trapUndefined(%s)\n",
			       PL_thread_self(), predicateName(def)));

					/* Trap via exception/3 */
  if ( truePrologFlag(PLFLAG_AUTOLOAD) && !GD->bootsession )
  { if ( !test_autoload_loop(def) )
    { return def;
    } else
    { atom_t answer = autoLoader(def);
      Procedure proc = lookupHTableWP(module->procedures, functor->functor);

      if ( !proc || proc->definition != def ||
	   !isVolatileProcedure(proc) )	/* else still our volatile stub */
	def = lookupDefinition(functor->functor, module);

      if ( answer == ATOM_nil && exception_term )
      { return def;			/* see (*) */
      } else if ( answer == ATOM_fail )
      { return def;
      } else if ( answer == ATOM_error )
      { goto error;
      } else if ( answer == ATOM_retry )
      { if ( retry_times++ )
	{ warning("[Thread %d]: exception handler failed to define %s\n",
		  PL_thread_self(),
		  predicateName(def));
	  return def;
	}
	goto retry;
      }
    }
  }
				/* No one wants to intercept */
error:
  if ( GD->bootsession )
  { sysError("Undefined predicate: %s", predicateName(def));
  } else
  { createUndefSupervisor(def);
  }

  return def;
}


		 /*******************************
		 *	  REQUIRE SUPPORT	*
		 *******************************/

foreign_t
pl_require(term_t pred)
{ Procedure proc;

  if ( !get_procedure(pred, &proc, 0, GP_RESOLVE) )
    return get_procedure(pred, &proc, 0, GP_DEFINE);

  succeed;
}


		/********************************
		*            RETRACT            *
		*********************************/

typedef struct
{ Definition def;
  struct clause_choice chp;
  int flags;			/* RETRACT_* */
  FactTable facts;		/* retracting rows of a segment */
  size_t row;			/* next row of `facts` */
} retract_context;

#define RETRACT_ALLOCATED 0x1	/* by alloc_retract_context() */
#define RETRACT_MOVED	  0x2	/* a second access object, see (*) */

static retract_context *
alloc_retract_context(retract_context *ctx0)
{ retract_context *ctx = allocForeignState(sizeof(*ctx));

  *ctx = *ctx0;
  ctx->flags |= RETRACT_ALLOCATED;

  return ctx;
}

#define free_retract_context(ctx) LDFUNC(free_retract_context, ctx)
static void
free_retract_context(DECL_LD retract_context *ctx)
{ popPredicateAccess(ctx->def);
  leaveDefinition(ctx->def);

  if ( ctx->flags )
  { if ( (ctx->flags&RETRACT_MOVED) )
      popPredicateAccess(ctx->def);
    if ( (ctx->flags&RETRACT_ALLOCATED) )
      freeForeignState(ctx, sizeof(*ctx));
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Unifying a clause with a pattern whose variables carry constraints only
schedules the constraint goals.  A clause is removed only if it unifies
with the pattern, constraints included.

retract/1 does not run these goals itself:  they are normal goals that
may leave choicepoints.   Instead, retract_after_wakeup() appends
'$retract'(ClauseRef, false) to the scheduled goals.   The clause is
erased by uhook/3 in boot/attvar.pl, after the constraint goals
succeeded.  Backtracking into these goals finds the clause erased by us
and succeeds again.  If they fail, the clause is not erased and
retract/1 continues with the next clause.  This is compatible with
SICStus Prolog.

retractall/1 is deterministic and uses the constraints as a filter.
CONSTRAINTS_HOLD() runs the goals with the implicit cut of foreignWakeup()
before the clause is erased.  Without pending goals it is a single test.
clause_constraints_run() fails if the goals fail or raise; an exception
is left pending.  The goals may shift the stacks, as decompile() may
already, so the head arguments are taken again afterwards
(head_arguments()).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define WAKEUP_PENDING() \
	( unlikely(LD->alerted & ALERT_WAKEUP) && *valTermRef(LD->attvar.head) )
#define retract_after_wakeup(clause) LDFUNC(retract_after_wakeup, clause)

static COLD bool
retract_after_wakeup(DECL_LD Clause clause)
{ term_t ref, state;

  return ( (ref=PL_new_term_ref()) &&
	   (state=PL_new_term_ref()) &&
	   PL_unify_clref(ref, clause) &&
	   PL_unify_term(state,
			 PL_FUNCTOR, FUNCTOR_dretract2,
			   PL_TERM, ref,
			   PL_ATOM, ATOM_false) &&
	   appendWakeupHook(ATOM_dretract, state) );
}

#define CONSTRAINTS_HOLD(_) \
	( !WAKEUP_PENDING() || clause_constraints_run() )
#define clause_constraints_run(_) LDFUNC(clause_constraints_run, _)

static COLD bool
clause_constraints_run(DECL_LD)
{ term_t ex = PL_new_term_ref();
  bool rc = ex && foreignWakeup(ex);

  if ( !rc && ex && !PL_is_variable(ex) )
    PL_raise_exception(ex);

  return rc && !PL_exception(0);
}


/* head_arguments() returns a pointer to the arguments of the clause
   head `head` or NULL if the head is an atom.  The pointer is only
   valid until the stacks are shifted or garbage collected.
*/

#define head_arguments(head) LDFUNC(head_arguments, head)
static Word
head_arguments(DECL_LD term_t head)
{ Word p = valTermRef(head);

  deRef(p);
  return isTerm(*p) ? argTermP(*p, 0) : NULL;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) Clause GC keeps what is visible at the generations it marks: those of
the frames running a predicate and those of the predicate access objects
(pushPredicateAccessObj()).  The frame of retract/1 runs retract/1, so
only its access objects protect what retract/1 uses: the clause it
erases, and ctx->chp, the next candidate, which it keeps until it is
called again.  ctx->chp may point into a clause index that a resize
replaced since; the old index is freed once every generation clause GC
marks is after its replacement (free_lingering() in cleanDefinition()).
`dref` therefore keeps the generation at which firstClause() chose the
index until retract/1 is done.

If another thread erased the first candidate (or an update event refused
to erase it), retract/1 continues at the current generation.  The clauses
that nextClause() then selects are known to be visible only at that
generation, so a second access object publishes it first and stays until
retract/1 is done.  If this happens again, a third access object
publishes the newer generation, the second takes it and the third goes.
Clause GC marks the access objects of another thread under that thread's
scan_lock, so this last step holds it: a scan sees the newer generation
in one of the two.

At the current generation, the candidates are the clauses after the one
retract/1 lost, and ctx->chp does not suffice to find them: it was chosen
at the older generation, so it skips a clause that only the current
generation sees, is NULL if the lost clause was the last candidate, and
may be in a clause index that was replaced or deleted since, which lacks
the clauses added after that.  retract/1 therefore walks again from
firstClause() to the lost clause, at the generation at which it found it,
and continues from that clause at the current generation.  firstClause()
only uses the current indexes, which receive every new clause.  If this
walk does not reach the lost clause (the index it chose was filled after
the clause was erased, or the predicate has no clauses left that are not
erased), retract/1 continues in the clause list, which has every clause.
The lost clause is visible at a generation that an access object
publishes, so its clause reference stays linked until nextClause() has
moved on.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Position ctx->chp at `lost`, which is visible at the generation of the
 * environment frame, in a walk that has every clause added since.
 */

#define retract_find_lost(ctx, lost, argv) \
	LDFUNC(retract_find_lost, ctx, lost, argv)

static void
retract_find_lost(DECL_LD retract_context *ctx, Clause lost, Word argv)
{ Definition def = ctx->def;
  Clause segment = ctx->facts ? factTableSegment(ctx->facts) : NULL;
  struct clause_choice chp;
  ClauseRef c;

  for(c = firstClause(argv, environment_frame, def, &chp);
      c;
      c = nextClause(&chp, argv, environment_frame, def))
  { if ( c->value.clause == lost || c->value.clause == segment )
    { ctx->chp.cref = c;
      ctx->chp.key  = chp.key;
      return;
    }
  }

  acquire_def(def);
  for(c = def->impl.clauses.first_clause; c; c = c->next)
  { if ( c->value.clause == lost || c->value.clause == segment )
    { ctx->chp.cref = c;
      ctx->chp.key  = argv ? index_of_word(argv[def->impl.clauses.primary_index])
			   : 0;
      break;
    }
  }
  release_def(def);
}

#define retract_move_generation(ctx, lost, lost_row, head, fid) \
	LDFUNC(retract_move_generation, ctx, lost, lost_row, head, fid)

#ifdef __GNUC__				/* keep its frame out of retract/1 */
#define RETRACT_NOINLINE __attribute__((noinline))
#else
#define RETRACT_NOINLINE
#endif

static COLD RETRACT_NOINLINE ClauseRef
retract_move_generation(DECL_LD retract_context *ctx, Clause lost,
			size_t lost_row, term_t head, fid_t fid)
{ definition_ref *moved = ( (ctx->flags&RETRACT_MOVED) ?
			     findPredicateAccessObj(ctx->def) : NULL );
  definition_ref *now = pushPredicateAccessObj(ctx->def);
  ClauseRef cref;
  Word argv;

  if ( !now )
    return NULL;			/* exception ends retract/1 */
  PL_rewind_foreign_frame(fid);
  argv = head_arguments(head);		/* decompile() may have shifted */
  retract_find_lost(ctx, lost, argv);
  setGenerationFrameVal(environment_frame, now->generation);
  DEBUG(MSG_CGC_RETRACT,
	Sdprintf("Retract: first clause deleted; set gen to %lld\n",
		 generationFrame(environment_frame)));
  cref = nextClause(&ctx->chp, argv, environment_frame, ctx->def);
  if ( cref && ctx->facts &&		/* continue after the lost row */
       cref->value.clause == factTableSegment(ctx->facts) )
  { ctx->row = findFactRow(ctx->facts, argv, lost_row, now->generation);
    if ( ctx->row == NO_ROW )
    { ctx->facts = NULL;
      cref = nextClause(&ctx->chp, argv, environment_frame, ctx->def);
    }
  } else
  { ctx->facts = NULL;
    if ( cref && cref->value.clause == lost )	/* an event refused to erase */
      cref = nextClause(&ctx->chp, argv, environment_frame, ctx->def);
  }
  if ( moved )
  { simpleMutexLock(&LD->thread.scan_lock);
    moved->generation = now->generation;
    popPredicateAccess(ctx->def);
    simpleMutexUnlock(&LD->thread.scan_lock);
  } else
  { ctx->flags |= RETRACT_MOVED;
  }

  return cref;
}


/* Unify head and body of the clause to retract with the next matching row of
   the segment ctx->facts and return the clause for the row.  Returns NULL
   if there is no such row or an exception was raised.  If this is the last
   row, ctx->facts is set to NULL. */

#define retract_row(ctx, head, body, rowp) \
	LDFUNC(retract_row, ctx, head, body, rowp)
static Clause
retract_row(DECL_LD retract_context *ctx, term_t head, term_t body,
	    size_t *rowp)
{ size_t arity = ctx->def->functor->arity;
  term_t av = PL_new_term_refs(arity);
  FactTable ft = ctx->facts;
  size_t next;

  if ( !av )
    return NULL;
  for(size_t i=0; i<arity; i++)
    _PL_get_arg(i+1, head, av+i);
  *rowp = ctx->row;
  if ( !PL_unify_atom(body, ATOM_true) ||
       !solveFacts(ft, av, 0, 0, rowp, &next,
		   generationFrame(environment_frame)) )
    return NULL;
  ctx->row = next;

  return updateFactRow(ft, *rowp);
}


static
PRED_IMPL("retract", 1, retract,
	  PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC|PL_FA_ISO)
{ PRED_LD
  term_t term = A1;
  retract_context ctxbuf;
  retract_context *ctx;
  ClauseRef cref;

  if ( CTX_CNTRL == FRG_CUTTED )
  { ctx = CTX_PTR;

    if ( ctx->chp.cref )
      unprotectCRef(ctx->chp.cref);
    free_retract_context(ctx);

    return true;
  } else
  { Module m = NULL, mref;
    term_t cl = PL_new_term_ref();
    term_t head = PL_new_term_ref();
    term_t body = PL_new_term_ref();
    Word argv;
    atom_t b;
    fid_t fid;
    definition_ref *dref = NULL;
    int rc;
    int flags = 0;

    if ( !PL_strip_module_ex_ref(term, &m, cl, &mref) )
      return false;
    if ( !get_head_and_body_clause(cl, head, body, &m, &flags) )
    { releaseModuleRef(mref);
      return false;
    }
    if ( CTX_CNTRL != FRG_FIRST_CALL )
      releaseModuleRef(mref);		/* only needed to find proc */
    if ( !(flags&CLAUSE_SSU_FLAGS) && PL_get_atom(body, &b) && b == ATOM_true )
      rc = PL_put_term(cl, head);
    else
      rc = PL_cons_functor(cl, clause_functor(flags), head, body);
    if ( !rc )
    { if ( CTX_CNTRL == FRG_FIRST_CALL )
	releaseModuleRef(mref);
      return false;
    }

    argv = head_arguments(head);

    if ( CTX_CNTRL == FRG_FIRST_CALL )
    { functor_t fd;
      Procedure proc;
      Definition def;

      if ( !PL_get_functor(head, &fd) )
      { releaseModuleRef(mref);
	return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_callable, head);
      }
      proc = isCurrentProcedureRef(fd, m);
      releaseModuleRef(mref);		/* see module GC */
      if ( !proc )
      { checkModifySystemProc(fd);
	fail;
      }

      def = getProcDefinition(proc);

      if ( ison(def, P_FOREIGN) )
      { rc = PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, proc);
	releaseProcedureRef(proc);
	return rc;
      }
      if ( isoff(def, P_DYNAMIC) )
      { (void)implicitDynamicProcedure(proc); /* fails or raises error */
	releaseProcedureRef(proc);
	return false;			/* no clauses */
      }

      enterDefinition(def);			/* reference the predicate */
      dref = pushPredicateAccessObj(def);
      releaseProcedureRef(proc);	/* def is now accessed */
      if ( !dref )
      { leaveDefinition(def);
	return false;
      }
      setGenerationFrameVal(environment_frame, dref->generation);
      cref = firstClause(argv, environment_frame, def, &ctxbuf.chp);
      DEBUG(MSG_CGC_RETRACT,
	    Sdprintf("Started retract from %s at gen = %s\n",
		     predicateName(def),
		     generationName(generationFrame(environment_frame))));
      if ( !cref )
      { popPredicateAccess(def);
	leaveDefinition(def);
	fail;
      }

      ctx = &ctxbuf;
      ctx->def = def;
      ctx->flags = 0;
      ctx->facts = NULL;
    } else
    { ctx  = CTX_PTR;
      DEBUG(MSG_CGC_RETRACT,
	    Sdprintf("Retry retract from %s at gen = %lld\n",
		     predicateName(ctx->def),
		     generationFrame(environment_frame)));
      if ( ctx->chp.cref )
	unprotectCRef(ctx->chp.cref);
      if ( ctx->facts )
	cref = NULL;
      else
	cref = nextClause(&ctx->chp, argv, environment_frame, ctx->def);
    }

    if ( !(fid = PL_open_foreign_frame()) )
    { free_retract_context(ctx);
      return false;
    }

    while( cref || ctx->facts )
    { Clause clause;
      size_t row = NO_ROW;
      bool match;

      if ( cref && !ctx->facts && ison(cref->value.clause, CL_SEGMENT) )
      { ctx->facts = segmentTable(cref->value.clause);
	ctx->row   = FACTS_FIRST;
      }
      if ( ctx->facts )
      { clause = ( (flags&CLAUSE_SSU_FLAGS) == 0
		   ? retract_row(ctx, head, body, &row) : NULL );
	match = clause != NULL;
      } else
      { clause = cref->value.clause;
	match = ( (clause->flags&CLAUSE_SSU_FLAGS) ==
		  (flags&CLAUSE_SSU_FLAGS) &&
		  decompile(clause, cl, 0) );
      }

      if ( match )
      { bool erased;

	if ( WAKEUP_PENDING() )		/* erase after the constraints */
	{ if ( !retract_after_wakeup(clause) )
	    break;			/* exception */
	  erased = true;
	} else
	{ erased = retractClauseDefinition(ctx->def, clause, true);
	}

	if ( erased || CTX_CNTRL != FRG_FIRST_CALL )
	{ if ( ctx->facts && ctx->row == NO_ROW )
	    ctx->facts = NULL;
	  if ( !ctx->chp.cref && !ctx->facts )	/* deterministic last one */
	  { free_retract_context(ctx);
	    PL_close_foreign_frame(fid);
	    return true;
	  }

	  if ( ctx == &ctxbuf )		/* non-determinisic; save state */
	    ctx = alloc_retract_context(ctx);

	  DEBUG(0,
		assert(!ctx->chp.cref ||
		       visibleClause(
			   ctx->chp.cref->value.clause,
			   generationFrame(environment_frame))));
	  if ( ctx->chp.cref )
	    protectCRef(ctx->chp.cref);

	  PL_close_foreign_frame(fid);
	  ForeignRedoPtr(ctx);
	} else if ( !PL_exception(0) )
	{ /* The clause was not erased, usually because another thread
	     erased it first: continue at the current generation.  See
	     (*) above. */
	  cref = retract_move_generation(ctx, clause, row, head, fid);
	  continue;
	}
      }

      if ( PL_exception(0) )
	break;

      PL_rewind_foreign_frame(fid);
      argv = head_arguments(head);	/* decompile() may have shifted */
      ctx->facts = NULL;		/* no more rows */
      cref = nextClause(&ctx->chp, argv, environment_frame, ctx->def);
    }

    PL_close_foreign_frame(fid);
    free_retract_context(ctx);
    return false;
  }
}


#define allVars(argc, argv) LDFUNC(allVars, argc, argv)
static bool
allVars(DECL_LD size_t argc, Word argv)
{ size_t i, r;
  bool allvars = true;
  Word *reset = alloca(argc*sizeof(Word));

  for(i=0; i<argc; i++)
  { Word p2;

    deRef2(argv+i, p2);
    if ( isVar(*p2) )
    { reset[i] = p2;
      *p2 = ATOM_nil;
    } else
    { allvars = false;
      break;
    }
  }

  for(r=0; r<i; r++)
    setVar(*reset[r]);

  return allvars;
}


/* Retract the rows of a segment that are visible at `gen`.  If we do not
   have to retract them individually, erase the segment.  Returns false if
   there is an exception. */

#define retractall_segment(def, clause, gen) \
	LDFUNC(retractall_segment, def, clause, gen)
static bool
retractall_segment(DECL_LD Definition def, Clause clause, gen_t gen)
{ FactTable ft = segmentTable(clause);
  size_t row = 0;

  if ( !def->events && !(def->tabling && ison(def->tabling, TP_INCREMENTAL)) &&
       !(LD->transaction.generation && ison(def, P_TRANSACT)) &&
       eraseSegment(def, clause, true) )
    return true;

  for(; (row=nthVisibleFact(ft, row, 0, gen)) != NO_ROW; row++)
  { Clause rclause = updateFactRow(ft, row);

    if ( !rclause ||
	 (!retractClauseDefinition(def, rclause, true) && PL_exception(0)) )
      return false;
  }

  return true;
}

/* Retract the rows that unify with `head` */

#define retractall_rows(ft, head) LDFUNC(retractall_rows, ft, head)
static bool
retractall_rows(DECL_LD FactTable ft, term_t head)
{ gen_t gen = generationFrame(environment_frame);
  fid_t fid = PL_open_foreign_frame();
  size_t row = FACTS_FIRST, next = NO_ROW;
  size_t arity;
  term_t av;
  bool rc = true;

  if ( !fid )
    return false;
  if ( !PL_get_name_arity(head, NULL, &arity) ||
       !(av=PL_new_term_refs(arity)) )
  { PL_close_foreign_frame(fid);
    return false;
  }
  for(size_t i=0; i<arity; i++)
    _PL_get_arg(i+1, head, av+i);

  for(;;)
  { fid_t fid2 = PL_open_foreign_frame();
    bool found = fid2 && solveFacts(ft, av, 0, 0, &row, &next, gen);

    if ( found && CONSTRAINTS_HOLD() )
    { Clause clause = updateFactRow(ft, row);

      if ( clause )
	(void)retractClauseDefinition(clause->predicate, clause, true);
    }
    if ( !fid2 || PL_exception(0) )
    { rc = false;
      break;
    }
    PL_discard_foreign_frame(fid2);
    if ( !found || next == NO_ROW )
      break;
    row = next;
  }
  PL_close_foreign_frame(fid);

  return rc;
}


static
PRED_IMPL("retractall", 1, retractall, PL_FA_NONDETERMINISTIC|PL_FA_ISO)
{ GET_LD
  term_t head = A1;
  term_t thehead = PL_new_term_ref();
  Procedure proc;
  Definition def;
  definition_ref *dref;
  ClauseRef cref;
  Word argv;
  bool allvars = true;
  fid_t fid;
  bool rc = true;

  if ( !get_procedure(head, &proc, thehead, GP_CREATE|GP_REF) )
    return false;

  def = getProcDefinition(proc);
  if ( ison(def, P_FOREIGN) )
  { rc = PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, proc);
    releaseProcedureRef(proc);
    return rc;
  }
  if ( isoff(def, P_DYNAMIC) )
  { rc = implicitDynamicProcedure(proc); /* nothing to retract */
    releaseProcedureRef(proc);
    return rc;
  }

  if ( !retractall_event(def, thehead, FUNCTOR_start1) ||
       !(dref=pushPredicateAccessObj(def)) )
  { releaseProcedureRef(proc);
    return false;
  }
  releaseProcedureRef(proc);		/* def is now accessed */
  argv = valTermRef(thehead);
  deRef(argv);
  if ( isTerm(*argv) )
  { size_t arity = arityTerm(*argv);
    argv = argTermP(*argv, 0);

    allvars = allVars(arity, argv);
  } else
  { allvars = true;
    argv = NULL;
  }

  setGenerationFrameVal(environment_frame, dref->generation);
  enterDefinition(def);
  fid = PL_open_foreign_frame();

  DEBUG(CHK_SECURE,
	LOCKDEF(def);
	checkDefinition(def);
	UNLOCKDEF(def));
  if ( allvars )
  { gen_t gen = generationFrame(environment_frame);

    acquire_def(def);
    for(cref = def->impl.clauses.first_clause; cref; cref = cref->next)
    { if ( visibleClauseCNT(cref->value.clause, gen) )
      { if ( unlikely(ison(cref->value.clause, CL_SEGMENT)) )
	{ if ( !(rc=retractall_segment(def, cref->value.clause, gen)) )
	    break;
	} else if ( !(rc=retractClauseDefinition(def, cref->value.clause,
						 true)) )
	{ if ( PL_exception(0) )
	    break;
	}
      }
    }
    release_def(def);
    if ( !PL_exception(0) )
      rc = true;			/* ignore plain failures, but keep a
					   pending exception (e.g., the
					   incremental tabling guard) */
  } else
  { struct clause_choice chp;

    argv = head_arguments(thehead);	/* PL_open_foreign_frame() may shift */
    cref = firstClause(argv, environment_frame, def, &chp);

    while( cref )
    { if ( unlikely(ison(cref->value.clause, CL_SEGMENT)) )
      { if ( !(rc=retractall_rows(segmentTable(cref->value.clause),
				  thehead)) )
	  break;
      } else if ( decompileHead(cref->value.clause, thehead) &&
	   CONSTRAINTS_HOLD() )
      { if ( !(rc=retractClauseDefinition(def, cref->value.clause, true)) )
	{ if ( PL_exception(0) )
	    break;
	}
      } else
      { if ( PL_exception(0) )
	{ rc = false;
	  break;
	}
      }

      PL_rewind_foreign_frame(fid);
      rc = true;

      if ( !chp.cref )			/* this was the last candidate */
	break;

      argv = head_arguments(thehead);	/* may be shifted */

      cref = nextClause(&chp, argv, environment_frame, def);
    }
  }
  DEBUG(CHK_SECURE,
	LOCKDEF(def);
	checkDefinition(def);
	UNLOCKDEF(def));

  if ( rc )				/* before we release `def` */
    rc = retractall_event(def, thehead, FUNCTOR_end1);

  popPredicateAccess(def);
  leaveDefinition(def);

  return rc;
}

		/********************************
		*       PROLOG PREDICATES       *
		*********************************/

static foreign_t
do_abolish(Module m, term_t atom, term_t arity)
{ GET_LD
  functor_t f;
  Procedure proc;
  atom_t name;
  int a = 0;

  if ( !PL_get_atom_ex(atom, &name) ||
       !get_arity(arity, 0, MAXARITY, &a) )
    fail;

  if ( !(f = isCurrentFunctor(name, a)) )
    succeed;
  if ( !checkModifySystemProc(f) )
    fail;
  if ( !(proc = isCurrentProcedureRef(f, m)) )
    succeed;

  bool rc;
  if ( truePrologFlag(PLFLAG_ISO) && isoff(proc->definition, P_DYNAMIC) )
    rc = PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, proc);
  else
    rc = abolishProcedure(proc, m);
  releaseProcedureRef(proc);

  return rc;
}


foreign_t
pl_abolish(term_t name, term_t arity)	/* Name, Arity */
{ GET_LD
  Module m = NULL, mref;
  bool rc;

  if ( !PL_strip_module_ref(name, &m, name, &mref, 0) )
    return false;
  rc = do_abolish(m, name, arity);
  releaseModuleRef(mref);		/* see module GC */

  return rc;
}


foreign_t
pl_abolish1(term_t spec)		/* Name/Arity */
{ GET_LD
  term_t name  = PL_new_term_ref();
  term_t arity = PL_new_term_ref();
  Module m = NULL, mref;
  bool rc;

  if ( !PL_strip_module_ref(spec, &m, spec, &mref, 0) )
    return false;

  if ( !PL_is_functor(spec, FUNCTOR_divide2) )
  { rc = PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_predicate_indicator, spec);
  } else
  { _PL_get_arg(1, spec, name);
    _PL_get_arg(2, spec, arity);
    rc = do_abolish(m, name, arity);
  }
  releaseModuleRef(mref);		/* see module GC */

  return rc;
}


typedef struct patt_mask
{ atom_t	key;
  uint64_t      mask;
} patt_mask;

static const patt_mask patt_masks[] =
{ { ATOM_dynamic,	   P_DYNAMIC },
  { ATOM_transact,	   P_TRANSACT },
  { ATOM_multifile,	   P_MULTIFILE },
  { ATOM_locked,	   P_LOCKED },
  { ATOM_system,	   P_LOCKED },		/* compatibility */
  { ATOM_spy,		   SPY_ME },
  { ATOM_trace,		   TRACE_ME },
  { ATOM_hide_childs,	   HIDE_CHILDS },
  { ATOM_transparent,	   P_TRANSPARENT },
  { ATOM_discontiguous,	   P_DISCONTIGUOUS },
  { ATOM_volatile,	   P_VOLATILE },
  { ATOM_thread_local,	   P_THREAD_LOCAL },
  { ATOM_noprofile,	   P_NOPROFILE },
  { ATOM_iso,		   P_ISO },
  { ATOM_public,	   P_PUBLIC },
  { ATOM_non_terminal,	   P_NON_TERMINAL },
  { ATOM_quasi_quotation_syntax, P_QUASI_QUOTATION_SYNTAX },
  { ATOM_clausable,	   P_CLAUSABLE },
  { ATOM_autoload,	   P_AUTOLOAD },
  { ATOM_ssu,		   P_SSU_DET },
  { ATOM_det,		   P_DET },
  { ATOM_sig_atomic,	   P_SIG_ATOMIC },
  { ATOM_shift_barrier,	   P_SHIFT_BARRIER },
  { ATOM_hazard_database,  P_HAZARD_DATABASE },
  { ATOM_hazard_global,	   P_HAZARD_GLOBAL },
  { ATOM_hazard_input,	   P_HAZARD_INPUT },
  { ATOM_hazard_output,	   P_HAZARD_OUTPUT },
  { ATOM_hazard_external,  P_HAZARD_EXTERNAL },
  { ATOM_hazard_random,	   P_HAZARD_RANDOM },
  { ATOM_hazard_unstable,  P_HAZARD_UNSTABLE },
  { (atom_t)0,		   0 }
};

static uint64_t
attribute_mask(atom_t key)
{ const patt_mask *p;

  for(p=patt_masks; p->key; p++)
  { if ( p->key == key )
      return p->mask;
  }

  { GET_LD
    term_t t;

    return ( (t = PL_new_term_ref()) &&
	     PL_put_atom(t, key) &&
	     PL_domain_error("predicate_property", t)
	   );
  }
}


#define num_visible_clauses(def, key, gen) LDFUNC(num_visible_clauses, def, key, gen)
static size_t
num_visible_clauses(DECL_LD Definition def, atom_t key, gen_t gen)
{ size_t count;

  if ( key == ATOM_number_of_clauses )
    count = def->impl.clauses.number_of_clauses;
  else
    count = def->impl.clauses.number_of_rules;

  if ( count > 0 &&
       (LD->reload.generation != GEN_INVALID || ison(def, P_DYNAMIC)) )
  { ClauseRef c;

    if ( !gen )
      gen = current_generation(def);

    count = 0;
    acquire_def(def);
    for(c = def->impl.clauses.first_clause; c; c = c->next)
    { Clause cl = c->value.clause;
      if ( key == ATOM_number_of_rules && ison(cl, UNIT_CLAUSE) )
	continue;
      if ( visibleClause(cl, gen) )
	count += clauseFacts(cl, gen);
    }
    release_def(def);
  }

  return count;
}


size_t
sizeof_predicate(Definition def)
{
#if O_PLMT
  GET_LD
#endif
  size_t size = sizeof(*def);

  size += sizeof_supervisor(def->codes);

  if ( isoff(def, P_FOREIGN) )
  { ClauseRef c;

    acquire_def(def);
    for(c = def->impl.clauses.first_clause; c; c = c->next)
    { Clause cl = c->value.clause;

      size += sizeofClause(cl->code_size);
      size += SIZEOF_CREF_CLAUSE;
      if ( ison(cl, CL_SEGMENT) )
	size += factTableSize(segmentTable(cl));
    }
    release_def(def);

    size += sizeofClauseIndexes(def);
  }

  return size;
}


/* Memory used by the clauses of def that are erased, but not yet
 * reclaimed by clause garbage collection.  These are part of
 * sizeof_predicate().
 */

static size_t
sizeof_erased_clauses(Definition def)
{
#if O_PLMT
  GET_LD
#endif
  size_t size = 0;
  ClauseRef c;

  acquire_def(def);
  for(c = def->impl.clauses.first_clause; c; c = c->next)
  { Clause cl = c->value.clause;

    if ( ison(cl, CL_ERASED) )
    { size += clauseMemory(cl);
    }
  }
  release_def(def);

  return size;
}


#define get_predicate_attribute(module, proc, what, value) \
	LDFUNC(get_predicate_attribute, module, proc, what, value)

static bool
get_predicate_attribute(DECL_LD Module module, Procedure proc,
			term_t what, term_t value)
{ Definition def;
  atom_t key;
  uint64_t att;

  def = proc->definition;

  if ( !PL_get_atom(what, &key) )
    return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_atom, what);

  if ( ison(def, P_QLF_PENDING) )
  { if ( key == ATOM_number_of_clauses )
    { size_t count = pendingClauses(def);
      if ( count )
	return PL_unify_int64(value, count);
    } else if ( key == ATOM_number_of_rules || key == ATOM_line_count ||
		key == ATOM_file || key == ATOM_size ||
		key == ATOM_indexed || key == ATOM_primary_index ||
		key == ATOM_ssu )
    { if ( pendingFacts(def) )
	return factsProperty(def, key, value);
      if ( !loadPendingClauses(def) )
	return false;
    }
  }

  if ( key == ATOM_fact_table )
    return PL_unify_bool(value, pendingFacts(def) ||
				!!ison(def, P_SEGMENTS));
  if ( key == ATOM_qlf_pending )
    return PL_unify_bool(value, !!ison(def, P_QLF_PENDING));

  if ( key == ATOM_imported )
  { if ( module == def->module )
      return false;
    return PL_unify_atom(value, def->module->name);
  } else if ( key == ATOM_indexed )
  { return unify_index_pattern(proc, value);
  } else if ( key == ATOM_meta_predicate )
  { if ( isoff(def, P_META) )
      return false;
    return unify_meta_pattern(proc, value);
  } else if ( key == ATOM_exported )
  { return PL_unify_integer(value, isPublicModule(module, proc));
  } else if ( key == ATOM_defined )
  { int d;

    if ( isDefinedProcedure(proc) )
      d = 1;
    else
      d = 0;

    return PL_unify_integer(value, d);
  } else if ( key == ATOM_line_count || key == ATOM_file )
  { int line;
    Clause clause;
    int rc = false;

    if ( isoff(def, P_FOREIGN|P_THREAD_LOCAL) )
    { acquire_def(def);
      if ( def->impl.clauses.first_clause &&
	   (clause = def->impl.clauses.first_clause->value.clause) &&
	   (line=clause->line_no) )
      { if ( key == ATOM_line_count )
	{ rc = PL_unify_integer(value, line);
	} else
	{ SourceFile sf = indexToSourceFile(clause->source_no);

	  if ( sf )
	    rc = PL_unify_atom(value, sf->name);
	}
      }
      release_def(def);
    }

    return rc;
  } else if ( key == ATOM_foreign )
  { return PL_unify_integer(value, ison(def, P_FOREIGN) ? 1 : 0);
  } else if ( key == ATOM_number_of_clauses )
  { size_t num_clauses;
    if ( def->flags & P_FOREIGN )
      return false;

    def = getProcDefinition(proc);
    num_clauses = num_visible_clauses(def, key, 0);
    if ( num_clauses == 0 && isoff(def, P_DYNAMIC) )
      return false;
    return PL_unify_int64(value, num_clauses);
  } else if ( key == ATOM_last_modified_generation )
  { gen_t g;

    if ( def->flags & P_FOREIGN )
      return false;
    def = getProcDefinition(proc);
    if ( ison(def, P_TRANSACT) && LD->transaction.generation )
      g = transaction_last_modified_predicate(def);
    else
      g = def->last_modified;

    return PL_unify_int64(value, g);
  } else if ( key == ATOM_number_of_rules )
  { if ( def->flags & P_FOREIGN )
      return false;

    def = getProcDefinition(proc);
    if ( def->impl.clauses.number_of_clauses == 0 && isoff(def, P_DYNAMIC) )
      return false;
    return PL_unify_integer(value, num_visible_clauses(def, key, 0));
  } else if ( key == ATOM_size )
  { def = getProcDefinition(proc);
    return PL_unify_integer(value, sizeof_predicate(def));
  } else if ( key == ATOM_erased_clauses ||
	      key == ATOM_erased_clause_space )
  { if ( ison(def, P_FOREIGN) )
      return false;
    def = getProcDefinition(proc);
    if ( def->impl.clauses.erased_clauses == 0 )
      return false;
    if ( key == ATOM_erased_clauses )
      return PL_unify_int64(value, def->impl.clauses.erased_clauses);
    return PL_unify_int64(value, sizeof_erased_clauses(def));
  } else if ( key == ATOM_primary_index )
  { const ClauseList clist = &def->impl.clauses;
    if ( !clist->pindex_verified )
    { LOCKDEF(def);
      update_primary_index(def);
      UNLOCKDEF(def);
    }
    if ( !clist->unindexed )
      return PL_unify_integer(value, (int)clist->primary_index+1);
    return false;
  } else if ( tbl_is_predicate_attribute(key) )
  { return tbl_get_predicate_attribute(def, key, value);
  } else if ( (att = attribute_mask(key)) )
  { return PL_unify_integer(value, (def->flags & att) ? 1 : 0);
  } else
  { return false;
  }
}


/** '$global_generation'(-Generation)
 *
 * Unify Generation with the current global generation.  Predicates
 * modified after this have a last_modified_generation above it.
 */

static
PRED_IMPL("$global_generation", 1, current_global_generation, 0)
{ PRED_LD

  return PL_unify_int64(A1, global_generation());
}


/* '$get_predicate_attribute'(:Head, +Key, -Value) is used by the
   autoloader, the error handling of undefined predicates and
   predicate_property/2, so we do not pin the module or, if the module
   is not pinned, the procedure (see procedure and module GC).
*/

static
PRED_IMPL("$get_predicate_attribute", 3, get_predicate_attribute,
	  PL_FA_TRANSPARENT)
{ PRED_LD
  Module module = NULL, ref;
  term_t head = PL_new_term_ref();
  bool rc;

  functor_t fd;
  Procedure proc;

  if ( !PL_strip_module_ref(A1, &module, head, &ref, 0) ||
       !PL_get_functor(head, &fd) )
    return false;

  if ( !ref )				/* pinned module: avoid refs */
  { if ( (proc = visibleProcedure(fd, module)) ||
	 (proc = isCurrentProcedure(fd, module)) )
      return get_predicate_attribute(module, proc, A2, A3);
    return false;
  }

  if ( (proc = visibleProcedureRef(fd, module)) ||
       (proc = isCurrentProcedureRef(fd, module)) )
  { rc = get_predicate_attribute(module, proc, A2, A3);
    releaseProcedureRef(proc);
  } else
    rc = false;
  releaseModuleRef(ref);

  return rc;
}


static bool
setDetDefinition(Definition def, bool isdet)
{ if ( ( isdet &&  ison(def, P_DET)) ||
       (!isdet && isoff(def, P_DET)) )
    return true;

  if ( isdet )				/* nondet --> det */
  { set(def, P_DET);
    freeCodesDefinition(def, true);	/* reset to S_VIRGIN */
  } else				/* det --> nondet */
  { clear(def, P_DET);
    freeCodesDefinition(def, true);	/* reset to S_VIRGIN */
  }

  return true;
}


/* (*) Goals skip the generation test for a static predicate that is
   not registered as dirty (see is_clean_definition()).  So, a static
   predicate with erased clauses must be registered.  For a dynamic
   predicate, the thread that erases a clause registers it after
   releasing the predicate lock (see retract_clause()).  If we make the
   predicate static in between, e.g., abolish/1 on a predicate whose
   last clause is being retracted, a running goal may use the erased
   clause while clause GC reclaims it.  We hold the predicate lock, so
   erased_clauses is up-to-date.  We register before clearing P_DYNAMIC
   such that a goal sees at least one of the two.
*/

static bool
setDynamicDefinition_unlocked(Definition def, bool isdyn)
{ GET_LD

  if ( ( isdyn &&  ison(def, P_DYNAMIC)) ||
       (!isdyn && isoff(def, P_DYNAMIC)) )
    return true;

  if ( isdyn )				/* static --> dynamic */
  { if ( truePrologFlag(PLFLAG_PROTECT_STATIC_CODE) &&
	 hasClausesDefinition(def) )
      return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PREDICATE, def);

    set(def, P_DYNAMIC|P_TRANSACT);
    MCALL_CACHE_INVALIDATE();
    freeCodesDefinition(def, true);	/* reset to S_VIRGIN */
  } else				/* dynamic --> static */
  { if ( def->impl.clauses.erased_clauses )
      registerDirtyDefinition(def);	/* see (*) */
    clear(def, P_DYNAMIC|P_TRANSACT);
    freeCodesDefinition(def, true);	/* reset to S_VIRGIN */
  }

  return true;
}


/* assert/1, retract/1 and retractall/1 make an undefined predicate
   dynamic and raise a permission error on a static one.  We decide
   holding the lock that abolish/1 and assert/1 use.  Otherwise, a
   concurrent assert/1 may make the predicate dynamic after we found it
   static, after which isDefinedProcedure() is true and we would raise
   the permission error for a dynamic predicate.
*/

bool
implicitDynamicProcedure(Procedure proc)
{ GET_LD
  Definition def = proc->definition;
  bool rc = true;

  LOCKDEF(def);
  if ( isoff(def, P_DYNAMIC) )
  { if ( isDefinedProcedure(proc) )
      rc = false;
    else if ( !setDynamicDefinition_unlocked(def, true) )
    { UNLOCKDEF(def);
      return false;
    }
  }
  UNLOCKDEF(def);

  if ( !rc )
    return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, proc);

  return true;
}


bool
setDynamicDefinition(Definition def, bool isdyn)
{ bool rc;
  bool to_static = !isdyn && ison(def, P_DYNAMIC);

  if ( to_static )
    disableMergeFacts(def);
  if ( (rc = (isdyn || isoff(def, P_SEGMENTS) || expandSegments(def))) )
  { LOCKDEF(def);
    rc = setDynamicDefinition_unlocked(def, isdyn);
    UNLOCKDEF(def);
  }
  if ( to_static )
    enableMergeFacts();

  return rc;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
setThreadLocalDefinition() implements thread_local/1.  It changes `def`
in place.  The vector of local definitions (impl.local.local) is stored
where a normal predicate keeps its first clause.  So, no thread may use
`def` as a normal predicate at this moment:

  - (*) If `def` has a supervisor, it was called and other threads may
    be running it or walking its clauses.  We raise a permission error.
    Declaring a predicate dynamic resets its supervisor to S_VIRGIN.
  - (**) If `def` only has erased clauses, e.g., after abolish/1, these
    may still be running and clause GC unlinks them from the clause
    list.  This is the same situation, so we raise the same error until
    clause GC has reclaimed them.
  - A thread that got `def` before we made it thread-local and adds a
    clause finds P_THREAD_LOCAL holding LOCKDEF() and raises a
    permission error (see assertDefinition_()).
  - A thread that calls `def` for the first time runs S_VIRGIN.  If it
    finds `def` defined, but not (yet) P_THREAD_LOCAL, it continues in
    setDefaultSupervisor(), which creates the supervisor holding the
    lock we hold here.  createSupervisor() then finds P_THREAD_LOCAL.
    Otherwise it runs `def->codes`, which is S_VIRGIN or S_THREAD_LOCAL.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
setThreadLocalDefinition(Definition def, bool val)
{
#ifdef O_ENGINES
  LOCKDEF(def);
  if ( (val && ison(def, P_THREAD_LOCAL)) ||
       (!val && isoff(def, P_THREAD_LOCAL)) )
  { UNLOCKDEF(def);
    return true;
  }

  if ( val )				/* static --> local */
  { if ( def->impl.clauses.first_clause &&
	 def->impl.clauses.number_of_clauses > 0 )
    { UNLOCKDEF(def);
      return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PREDICATE, def);
    }
    if ( def->impl.clauses.first_clause ||	/* see (**) */
	 def->codes != SUPERVISOR(virgin) )	/* see (*) */
    { UNLOCKDEF(def);
      return PL_error(NULL, 0, "predicate is in use",
		      ERR_PERMISSION_DEF, ATOM_modify, ATOM_procedure, def);
    }

    def->impl.local.local = new_ldef_vector();
    MEMORY_RELEASE();
    set(def, P_DYNAMIC|P_TRANSACT|P_VOLATILE|P_THREAD_LOCAL);
    MCALL_CACHE_INVALIDATE();
    def->codes = SUPERVISOR(thread_local_pred);

    UNLOCKDEF(def);
    return true;
  } else				/* local --> static */
  { UNLOCKDEF(def);
    return PL_error(NULL, 0, "predicate is thread-local",
		    ERR_MODIFY_STATIC_PREDICATE, def);
  }
#else
  setDynamicDefinition(def, val);

  if ( val )
    set(def, P_VOLATILE|P_THREAD_LOCAL);
  else
    clear(def, P_VOLATILE|P_THREAD_LOCAL);

  return true;
#endif
}


static bool
setClausableDefinition(Definition def, int val)
{ GET_LD

  if ( val )
  { if ( truePrologFlag(PLFLAG_PROTECT_STATIC_CODE) &&
	 hasClausesDefinition(def) )
      return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PREDICATE, def);
    set(def, P_CLAUSABLE);
  } else
  { clear(def, P_CLAUSABLE);
  }

  return true;
}

bool
setAttrDefinition(Definition def, uint64_t attr, bool val)
{ bool rc;

  if ( attr == P_DYNAMIC )
  { rc = setDynamicDefinition(def, val);
  } else if ( attr == P_THREAD_LOCAL )
  { rc = setThreadLocalDefinition(def, val);
  } else if ( attr == P_CLAUSABLE )
  { rc = setClausableDefinition(def, val);
  } else if ( attr == P_DET )
  { rc = setDetDefinition(def, val);
  } else
  { if ( !val )
    { clear(def, attr);
    } else
    { set(def, attr);
    }

    rc = true;
  }
  MCALL_CACHE_INVALIDATE();		/* may make it defined */

  return rc;
}


#define get_bool_or_int_ex(t, val) LDFUNC(get_bool_or_int_ex, t, val)
static bool
get_bool_or_int_ex(DECL_LD term_t t, int *val)
{ if ( PL_get_bool(t, val) )
    return true;
  if ( PL_get_integer(t, val) && !(*val & ~1) )
    return true;			/* accept 0 and 1 */
  return PL_get_bool_ex(t, val);	/* generate an error */
}


static
PRED_IMPL("$set_predicate_attribute", 3, set_predicate_attribute,
	  PL_FA_TRANSPARENT)
{ PRED_LD
  term_t pred  = A1;
  term_t what  = A2;
  term_t value = A3;
  Procedure proc;
  Definition def;
  atom_t key;
  int val;
  uint64_t att;

  if ( !PL_get_atom_ex(what, &key) )
    return false;
  if ( tbl_is_predicate_attribute(key) )
  { if ( get_procedure(pred, &proc, 0, GP_DEFINE|GP_NAMEARITY) )
      return tbl_set_predicate_attribute(proc->definition, key, value);

    return false;
  }

  if ( !get_bool_or_int_ex(value, &val) ||
       !(att = attribute_mask(key)) )
    return false;

  if ( (att&SPY_ME) )
  { if ( !get_procedure(pred, &proc, 0, GP_RESOLVE|GP_REF) )
      return false;
  } else
  { if ( !get_procedure(pred, &proc, 0, GP_DEFINE|GP_NAMEARITY|GP_REF) )
      return false;
  }
  def = proc->definition;

  bool rc;
  if ( ReadingSource && MODULE_parse == def->module )
  { SourceFile sf = lookupSourceFile(source_file_name, true);
    pinProcedureRef(proc);		/* source administration keeps it */
    rc = setAttrProcedureSource(sf, proc, att, val);
    releaseSourceFile(sf);
  } else
  { rc = setAttrDefinition(def, att, val);
  }
  releaseProcedureRef(proc);

  return rc;
}


static
PRED_IMPL("$default_predicate", 2, default_predicate, PL_FA_TRANSPARENT)
{ Procedure p1, p2;

  if ( get_procedure(A1, &p1, 0, GP_FIND) &&
       get_procedure(A2, &p2, 0, GP_FIND) )
  { if ( p1->definition == p2->definition || !isDefinedProcedure(p1) )
      return true;
  }

  return false;
}


static
PRED_IMPL("$get_clause_attribute", 3, get_clause_attribute, 0)
{ GET_LD
  Clause clause;
  atom_t a;

  term_t ref   = A1;
  term_t att   = A2;
  term_t value = A3;

  int rc;
  if ( !(rc=PL_get_clref(ref, &clause)) ||
       !PL_get_atom_ex(att, &a) )
    return false;

  if ( rc < 0 &&			/* erased; predicate may be destroyed */
       ( a == ATOM_predicate_indicator || a == ATOM_module ) &&
       foreignLocalClause(clause) )
    return false;

  if ( a == ATOM_line_count )
  { if ( clause->line_no )
      return PL_unify_integer(value, clause->line_no);
  } else if ( a == ATOM_file )
  { SourceFile sf = indexToSourceFile(clause->source_no);

    if ( sf )
      return PL_unify_atom(value, sf->name);
  } else if ( a == ATOM_owner )
  { SourceFile sf = indexToSourceFile(clause->owner_no);

    if ( sf )
      return PL_unify_atom(value, sf->name);
  } else if ( a == ATOM_size )
  { size_t size = sizeofClause(clause->code_size);

    return PL_unify_int64(value, size);
  } else if ( a == ATOM_fact )
  { return PL_unify_atom(value,
			 ison(clause, UNIT_CLAUSE) ? ATOM_true
						   : ATOM_false);
  } else if ( a == ATOM_erased )
  { atom_t erased;

    if ( visibleClause(clause, generationFrame(environment_frame)) )
      erased = ATOM_false;
    else
      erased = ATOM_true;

    return PL_unify_atom(value, erased);
  } else if ( a == ATOM_predicate_indicator )
  { if ( unify_definition(MODULE_user, value,
			  clause->predicate, 0,
			  GP_QUALIFY|GP_NAMEARITY) )
      return true;
  } else if ( a == ATOM_module )
  { return PL_unify_atom(value, clauseBodyContext(clause)->name);
  }

  fail;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
redefineProcedure() is called when a procedure   needs to be defined and
it seems to have a definition.

Sf is the `owning' source-file

(*) occurs if this is actually false. This   happens if a file holding a
running predicate is reloaded because the clauses cannot be wiped.
(**) there is a definition, but we are reloading and we have not yet
seen this predicate, so it isn't there.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
redefineProcedure(Procedure proc, SourceFile sf, unsigned int suppress)
{ GET_LD
  Definition def = proc->definition;

  if ( ison(def, P_FOREIGN) )
  {			/* first call printMessage() */
			/* so we can provide info about the old definition */
    if ( !printMessage(ATOM_warning,
		       PL_FUNCTOR_CHARS, "redefined_procedure", 2,
			 PL_CHARS, "foreign",
			 _PL_PREDICATE_INDICATOR, proc) )
      return false;
			/* ... then abolish */
    return abolishProcedure(proc, def->module);
  } else if ( isoff(def, P_MULTIFILE) )
  { ClauseRef first;

    def = getLocalProcDefinition(def);
    if ( !(first = hasClausesDefinition(def)) )
      return true;				/* (*) see above */

    size_t owner = first->value.clause->owner_no;
    if ( owner == sf->index )
    { if ( sf->reload && !reloadHasClauses(sf, proc) )
	return true;				/* (**) see above */

      if ( ((debugstatus.styleCheck & ~suppress) & DISCONTIGUOUS_STYLE) &&
	   isoff(def, P_DISCONTIGUOUS) &&
	   sf->current_procedure )
      { if ( !printMessage(ATOM_warning,
			   PL_FUNCTOR_CHARS, "discontiguous", 2,
			     _PL_PREDICATE_INDICATOR, proc,
			     _PL_PREDICATE_INDICATOR, sf->current_procedure) )
	  return false;
      }
    } else if ( !hasProcedureSourceFile(sf, proc) )
    { if ( ison(def, P_THREAD_LOCAL) )
	return PL_error(NULL, 0, NULL, ERR_MODIFY_THREAD_LOCAL_PROC, def);

      if ( first )
      { if ( !printMessage(ATOM_warning,
			   PL_FUNCTOR_CHARS, "redefined_procedure", 2,
			     PL_CHARS, "static",
			     _PL_PREDICATE_INDICATOR, proc) )
	  return false;
      }
			/* again, _after_ the printMessage() */
      unlinkRedefinedProcedure(proc, owner);
      if ( proc->source_no != owner )
	unlinkRedefinedProcedure(proc, proc->source_no);
      return abolishProcedure(proc, def->module);
    }
  }

  return true;
}



/** copy_predicate(From:predicate_indicator, To:predicate_indicator) is det.

Copy all clauses of From into To. To is created as a dynamic predicate.
*/

static void
remoduleClause(Clause cl, Module old, Module new)
{ Code PC, end;
  int in_body = false;

  if ( ison(cl, UNIT_CLAUSE) )
    return;

  PC  = cl->codes;
  end = &PC[cl->code_size];
  for( ; PC < end; PC = stepPC(PC) )
  { code op = fetchop(PC);

    if ( in_body )
    { const char *ats = VM_ARGTYPES(&codeTable[op]);
      int an;

      for(an=0; ats[an]; an++)
      { switch(ats[an])
	{ case CA1_PROC:
	  case CA1_LPROC:
	  { Procedure op = code2ptr(Procedure, PC[an+1]);

	    if ( op->definition->module != MODULE_system )
	    { functor_t f = op->definition->functor->functor;

	      PC[an+1] = ptr2code(lookupProcedure(f, new));
	    }
	    break;
	  }
	  case CA1_MODULE:
	  { if ( old == code2ptr(Module, PC[an+1]) )
	      PC[an+1] = ptr2code(new);
	  }
	}
      }
    } else if ( op == I_ENTER )
    { in_body = true;
    }
  }
}


static foreign_t
copyPredicateClauses(term_t PL__t0, size_t PL__ac, control_t PL__ctx)
{ PRED_LD
  Procedure from, to;
  Definition def, copy_def;
  ClauseRef cref;
  gen_t generation;
  tmp_buffer copies;

  if ( !get_procedure(A1, &from, 0, GP_NAMEARITY|GP_RESOLVE) )
    fail;
  if ( !isDefinedProcedure(from) )
    trapUndefined(getProcDefinition(from));
  def = getProcDefinition(from);
  if ( !ensureClauses(def) )
    return false;
  generation = global_generation();		/* take a consistent snapshot */

  if ( ison(def, P_FOREIGN) )
    return PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
		    ATOM_access, ATOM_private_procedure, from);

  if ( !get_procedure(A2, &to, 0, GP_NAMEARITY|GP_CREATE) )
    return false;

  copy_def = getProcDefinition(to);
  if ( !ensureClauses(copy_def) )
    return false;
  if ( ison(copy_def, P_FOREIGN) )
    return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, to);
  if ( isoff(copy_def, P_DYNAMIC) )
  { if ( isDefinedProcedure(to) )
      return PL_error(NULL, 0, NULL, ERR_MODIFY_STATIC_PROC, to);
    if ( !setDynamicDefinition(copy_def, true) )
      fail;
  }

  /* (*) We must not add the copy while we walk the clauses of `def`:
     assertDefinition_() announces that it accesses the target
     predicate, after which we no longer announce `def`.  So we first
     copy the clauses and add the copies after we are done with `def`.
     A copy is not (yet) erased, referenced or counted in its predicate.
  */

  initBuffer(&copies);
  enterDefinition(def);
  acquire_def(def);
  for( cref = def->impl.clauses.first_clause; cref; cref = cref->next )
  { Clause cl = cref->value.clause;

    if ( visibleClause(cl, generation) )
    { Clause copy = dupClause(cl);

      copy->flags &= ~(CL_DEF_REF|CL_ERASED|CL_ROW|CL_MERGED|
		       DBREF_CLAUSE|DBREF_ERASED_CLAUSE);
      copy->references = 0;
      copy->tr_erased_no = 0;
      countNewClause(copy);
      copy->predicate = copy_def;
      if ( def->module != copy_def->module )
	remoduleClause(copy, def->module, copy_def->module);
      forAtomsAndFunctorsInClause(copy,
				  ison(copy_def, P_LOCALISED)
					? register_local_atom_clause
					: register_atom_clause,
				  NULL, acquireFunctor, acquireProcedureRef,
				  acquireModulePtr);
      addBuffer(&copies, copy, Clause);	/* see (*) */
    }
  }
  release_def(def);
  leaveDefinition(def);

  Clause *cp = baseBuffer(&copies, Clause);
  Clause *ep = topBuffer(&copies, Clause);
  bool rc = true;

  for( ; cp < ep; cp++ )
  { if ( rc )
    { Clause copy = *cp;
					/* see retract_clause() */
      ATOMIC_ADD(&copy_def->module->code_size,
		 sizeofClause(copy->code_size) + SIZEOF_CREF_CLAUSE);
      rc = !!assertProcedure(to, copy, CL_END);
    } else
    { freeClause(*cp);
    }
  }
  discardBuffer(&copies);

  return rc;
}

static
PRED_IMPL("copy_predicate_clauses", 2, copy_predicate_clauses, PL_FA_TRANSPARENT)
{ foreign_t rc;

  disableMergeFacts(NULL);		/* we need the real clauses */
  rc = copyPredicateClauses(PL__t0, PL__ac, PL__ctx);
  enableMergeFacts();

  return rc;
}

/** '$foreign_predicate_source'(:Pred, -Description:string) is semidet.

True when Description is the `addr2line`  description for the address of
the implementing function Pred.  Fails silently if Pred is not a foreign
predicate, there is no support to fetch   the description or there is no
symbol table in the foreign library that holds the function.
*/

static
PRED_IMPL("$foreign_predicate_source", 2, foreign_predicate_source,
	  PL_FA_TRANSPARENT)
{ PRED_LD
  term_t pred  = A1;
  Module module = (Module) NULL;
  term_t head = PL_new_term_ref();
  functor_t fd;
  Procedure proc;

  if ( !PL_strip_module(pred, &module, head) ||
       !PL_get_functor(head, &fd) ||
       !(proc = visibleProcedure(fd, module)) )
    return false;

  Definition def = getProcDefinition(proc);
  if ( ison(def, P_FOREIGN) )
  { Func f = def->impl.foreign.function;
    char buf[1024];

    if ( addr2line(f, buf, sizeof(buf)) )
      return PL_unify_chars(A2, PL_STRING|REP_MB, (size_t)-1, buf);
  }

  return false;
}

static
PRED_IMPL("$addr2line", 2, addr2line, 0)
{ size_t addr;

  if ( PL_get_size_ex(A1, &addr) )
  { char buf[1024];
    Func f = (Func)(void*)addr;

    if ( addr2line(f, buf, sizeof(buf)) )
      return PL_unify_chars(A2, PL_STRING|REP_MB, (size_t)-1, buf);
  }

  return false;
}


#ifdef O_ENGINES
static
PRED_IMPL("$local_definitions", 2, local_definitions, PL_FA_TRANSPARENT)
{ PRED_LD
  Module module = (Module) NULL;
  Procedure proc;
  Definition def;
  functor_t fd;
  term_t head = PL_new_term_ref();

  if ( !PL_strip_module(A1, &module, head) ||
       !PL_get_functor(head, &fd) ||
       ( !(proc = visibleProcedure(fd, module)) &&
	 !(proc = isCurrentProcedure(fd, module)) ) )
    return false;

  def = proc->definition;
  if ( !ison(def, P_THREAD_LOCAL) )
    return false;

  term_t tit  = PL_new_term_ref();
  term_t pair = PL_new_term_ref();
  term_t list = PL_copy_term_ref(A2);

  LocalDefinitions ldefs = def->impl.local.local;
  for(int b=0; b<MAX_BLOCKS; b++)
  { Definition *d0 = ldefs->blocks[b];

    if ( d0 )
    { size_t bs = (size_t)1<<b;
      size_t tid = bs;
      size_t end = tid+bs;

      for(tid=bs; tid<end; tid++)
      { if (  d0[tid] )
	{ Definition ldef;
	  bool rc = true;

	  PL_LOCK(L_THREAD);
	  if ( (ldef = d0[tid]) )
	  { int cc = ldef->impl.clauses.number_of_clauses;
	    if ( cc && (rc=PL_unify_list(list, pair, list)) )
	    { PL_thread_info_t *info = GD->thread.threads[tid];

	      rc = ( PL_put_variable(tit) &&
		     unify_thread_id(tit, info) &&
		     PL_unify_term(pair, PL_FUNCTOR, FUNCTOR_minus2,
                                             PL_TERM, tit,
					     PL_INT, cc) );
	    }
	  }
	  PL_UNLOCK(L_THREAD);
	  if ( !rc )
	    return false;
	}
      }
    }
  }

  return PL_unify_nil(list);
}
#endif

#if defined(O_MAINTENANCE) || defined(O_DEBUG)

		 /*******************************
		 *	INTERNAL DEBUGGING	*
		 *******************************/


static void
listGenerations(Definition def)
{ GET_LD
  gen_t gen = generationFrame(environment_frame);
  ClauseRef cref;
  int i;

  Sdprintf("%s has %d clauses at generation %ld\n",
	   predicateName(def),
	   def->impl.clauses.number_of_clauses, gen);

  acquire_def(def);
  for(i=1,cref=def->impl.clauses.first_clause; cref; cref=cref->next, i++)
  { Clause clause = cref->value.clause;

    Sdprintf("%p: [%2d] %8s-%10s%s%s%s\n",
	     clause, i,
	     generationName(clause->generation.created),
	     generationName(clause->generation.erased),
	     ison(clause, CL_ERASED) ? " erased" : "",
	     visibleClause(clause, gen) ? " v " : " X ",
	     keyName(cref->d.key));
  }
  release_def(def);

  listIndexGenerations(def, gen);
}


void
checkDefinition(Definition def)
{
#if O_PLMT
  GET_LD
#endif
  unsigned int nc;
  ClauseRef cref;
  unsigned int erased = 0;
  Definition old;

						/* check basic clause list */
  acquire_def2(def, old);
  for(nc=0, cref = def->impl.clauses.first_clause; cref; cref=cref->next)
  { Clause clause = cref->value.clause;

    if ( isoff(clause, CL_ERASED) )
    { nc++;
    } else
    { erased++;
    }
  }
  release_def2(def, old);

  assert(nc == def->impl.clauses.number_of_clauses);
  assert(erased == def->impl.clauses.erased_clauses);

  checkClauseIndexes(def);
}


foreign_t
pl_check_procedure(term_t desc)
{ GET_LD
  Procedure proc;
  Definition def;

  if ( !get_procedure(desc, &proc, 0, GP_FIND|GP_NAMEARITY) )
    fail;
  def = getProcDefinition(proc);

  if ( ison(def, P_FOREIGN) )
    fail;

  LOCKDEF(def);
  checkDefinition(def);
  UNLOCKDEF(def);

  succeed;
}


foreign_t
pl_list_generations(term_t desc)
{ GET_LD
  Procedure proc;
  Definition def;

  if ( !get_procedure(desc, &proc, 0, GP_FIND|GP_NAMEARITY) )
    fail;
  def = getProcDefinition(proc);

  if ( ison(def, P_FOREIGN) )
    fail;				/* permission error */

  listGenerations(def);

  succeed;
}


#endif /*O_MAINTENANCE*/


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

/** '$local_clauses'(+Key, -Value)
 *
 * Statistics on the local clause GC of this thread (see localClauseGC()),
 * for testing.  Key is one of `erased`, `threshold`, `collections` or
 * `reclaimed`.
 */

static
PRED_IMPL("$local_clauses", 2, local_clauses, 0)
{ PRED_LD
  char *key;
  size_t v;

  if ( !PL_get_chars(A1, &key, CVT_ATOM|CVT_EXCEPTION) )
    return false;
  if ( streq(key, "erased") )
    v = LD->clauses.local.erased;
  else if ( streq(key, "threshold") )
    v = LD->clauses.local.threshold;
  else if ( streq(key, "collections") )
    v = LD->clauses.local.collections;
  else if ( streq(key, "reclaimed") )
    v = LD->clauses.local.reclaimed;
  else
    return PL_domain_error("local_clauses_key", A1);

  return PL_unify_int64(A2, v);
}


BeginPredDefs(proc)
  PRED_DEF("$local_clauses", 2, local_clauses, 0)
  PRED_DEF("retractall", 1, retractall, PL_FA_NONDETERMINISTIC|PL_FA_ISO)
  PRED_DEF("$set_predicate_attribute", 3, set_predicate_attribute,
	   PL_FA_TRANSPARENT)
  PRED_DEF("$global_generation", 1, current_global_generation, 0)
  PRED_DEF("$get_predicate_attribute", 3, get_predicate_attribute,
	   PL_FA_TRANSPARENT)
  PRED_DEF("$default_predicate", 2, default_predicate, PL_FA_TRANSPARENT)
  PRED_DEF("meta_predicate", 1, meta_predicate, PL_FA_TRANSPARENT)
  PRED_DEF("mode", 1, mode, PL_FA_TRANSPARENT)
  PRED_DEF("$get_clause_attribute", 3, get_clause_attribute, 0)
  PRED_DEF("retract", 1, retract,
	   PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC|PL_FA_ISO)
  PRED_DEF("current_predicate", 1, current_predicate,
	   PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC|PL_FA_ISO)
  PRED_DEF("copy_predicate_clauses", 2, copy_predicate_clauses, PL_FA_TRANSPARENT)
  PRED_DEF("$cgc_params", 6, cgc_params, 0)
  PRED_DEF("$foreign_predicate_source", 2, foreign_predicate_source,
	   PL_FA_TRANSPARENT)
  PRED_DEF("$addr2line", 2, addr2line, 0)
#ifdef O_ENGINES
  PRED_DEF("$local_definitions", 2, local_definitions, PL_FA_TRANSPARENT)
#endif
EndPredDefs
