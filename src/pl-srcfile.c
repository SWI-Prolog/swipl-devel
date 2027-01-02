/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2014-2026, VU University Amsterdam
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
#include "pl-srcfile.h"
#include "pl-facts.h"
#include "pl-transaction.h"
#include "pl-headsel.h"
#include "pl-comp.h"
#include "pl-dbref.h"
#include "pl-event.h"
#include "pl-tabling.h"
#include "pl-setup.h"
#include "pl-util.h"
#include "pl-proc.h"
#include "pl-fli.h"
#include "pl-modul.h"
#include "pl-supervisor.h"
#include "pl-wam.h"
#include "pl-qlf.h"

static void	fix_ssu(p_reload *r, Clause clause);

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Source administration. The core object is  SourceFile, which keeps track
of procedures that are defined by it.  Source files are identified by an
unsigned int, which is registered with clauses and procedures.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#undef LD
#define LD LOCAL_LD

static inline void
LOCKSRCFILE(SourceFile sf)
{ acquireSourceFile(sf);
#ifdef O_PLMT
  countingMutexLock((sf)->mutex);
#endif
}

static inline void
UNLOCKSRCFILE(SourceFile sf)
{
#ifdef O_PLMT
  countingMutexUnlock((sf)->mutex);
#endif
  releaseSourceFile(sf);
}

static void
putSourceFileArray(size_t where, SourceFile sf)
{ int idx = MSB(where);

  if ( !GD->files.array.blocks[idx] )
  { PL_LOCK(L_MISC);
    if ( !GD->files.array.blocks[idx] )
    { size_t bs = (size_t)1<<idx;
      SourceFile *newblock;

      if ( !(newblock=PL_malloc_uncollectable(bs*sizeof(SourceFile))) )
	outOfCore();

      memset(newblock, 0, bs*sizeof(SourceFile));
      GD->files.array.blocks[idx] = newblock-bs;
    }
    PL_UNLOCK(L_MISC);
  }

  GD->files.array.blocks[idx][where] = sf;
}


static void
registerSourceFile(SourceFile sf)	/* locked by lookupSourceFile() */
{ size_t index;
  int i;
  int last = false;

  if ( GD->files.no_hole_before == 0 )
    GD->files.no_hole_before = 1;

  for(index=GD->files.no_hole_before, i=MSB(index); !last; i++)
  { size_t upto = (size_t)2<<i;
    SourceFile *b = GD->files.array.blocks[i];

    if ( upto >= GD->files.highest )
    { upto = GD->files.highest;
      last = true;
    }

    for(; index<upto; index++)
    { if ( b[index] == NULL )
      { sf->index = (srcindex_t)index;
	b[index] = sf;
	GD->files.no_hole_before = index+1;

	return;
      }
    }
  }

  GD->files.no_hole_before = index+1;
  sf->index = (srcindex_t)index;
  if ( sf->index != index )
    fatalError("Too many (%zd) source files", (size_t)index);
  putSourceFileArray(index, sf);
  GD->files.highest = index+1;
}


size_t
highSourceFileIndex(void)
{ return GD->files.highest;
}


SourceFile
indexToSourceFile(size_t index)
{ if ( index > 0 && index < GD->files.highest )
  { int idx = MSB(index);

    return GD->files.array.blocks[idx][index];
  }

  return NULL;
}


static void
freeList(ListCell *lp)
{ ListCell c;

  if ( (c=*lp) )
  { ListCell n;

    *lp = NULL;
    for( ; c; c=n )
    { n = c->next;

      freeHeap(c, sizeof(*c));
    }
  }
}


static void
unallocSourceFile(SourceFile sf)
{ if ( sf->magic == SF_MAGIC_DESTROYING )
  { sf->magic = 0;
    freeList(&sf->procedures);
    freeList(&sf->modules);
#ifdef O_PLMT
    if ( sf->mutex )
      freeSimpleMutex(sf->mutex);
#endif
    freeHeap(sf, sizeof(*sf));
  }
}


static void
freeSymbolSourceFile(table_key_t name, table_value_t value)
{ SourceFile sf = val2ptr(value);
  (void)name;

  if ( sf->magic == SF_MAGIC )
    sf->magic = SF_MAGIC_DESTROYING;
  unallocSourceFile(sf);
}


static void
cleanupSourceFileArray(void)
{ int i;
  SourceFile *ap0;

  GD->files.highest = 0;
  for(i=0; (ap0=GD->files.array.blocks[i]); i++)
  { size_t bs = (size_t)1<<i;

    ap0 += bs;
    GD->files.array.blocks[i] = NULL;
    PL_free(ap0);
  }
}


void
cleanupSourceFiles(void)
{ TableWP t;

  if ( (t=GD->files.table) )
  { GD->files.table = NULL;

    destroyHTableWP(t);
  }

  cleanupSourceFileArray();
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This updates the dynamic predicates that  maintain the source admin. The
callback is rather dubious as it is   completely unclear what we must do
with exceptions in various conditions.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
clearSourceAdmin(atom_t sf_name)
{ GET_LD
  int rc = false;
  fid_t fid;
  predicate_t pred;

  if ( GD->halt.cleaning == CLN_DATA )
    return true;

  pred = _PL_predicate("$clear_source_admin", 1, "system",
		       &GD->procedures.clear_source_admin1);

  if ( (fid=PL_open_foreign_frame()) )
  { term_t name = PL_new_term_ref();

    PL_put_atom(name, sf_name);
    startCritical();			/* block signals */
    rc = PL_call_predicate(MODULE_system, PL_Q_NODEBUG, pred, name);
    rc = endCritical() && rc;

    PL_discard_foreign_frame(fid);
  }

  return rc;
}


static atom_t
destroySourceFile(SourceFile sf)
{ if ( sf->magic == SF_MAGIC )
  { GET_LD

    atom_t name;
    SourceFile f;

    sf->magic = SF_MAGIC_DESTROYING;
    f = deleteHTableWP(GD->files.table, sf->name);
    assert(f);
    (void)f;
    name = sf->name;
    putSourceFileArray(sf->index, NULL);
    if ( GD->files.no_hole_before > sf->index )
      GD->files.no_hole_before = sf->index;
    unallocSourceFile(sf);

    return name;
  }

  return 0;
}


static SourceFile
lookupSourceFile_unlocked(atom_t name, bool create)
{ GET_LD
  SourceFile file;

  if ( !GD->files.table )
  { GD->files.table = newHTableWP(32);
    GD->files.table->free_symbol = freeSymbolSourceFile;
    GD->files.no_hole_before = 1;
  }

  if ( !(file=lookupHTableWP(GD->files.table, name)) &&
       create )
  { file = allocHeapOrHalt(sizeof(*file));
    memset(file, 0, sizeof(*file));

    file->mtime	     = 0.0;
    file->ltime	     = 0.0;
    file->name       = name;
    file->system     = GD->bootsession&1;
    file->from_state = GD->bootsession&1;
    file->resource   = GD->bootsession&1;
#ifdef O_PLMT
    file->mutex    = allocSimpleMutex(PL_atom_chars(name));
#endif
    file->magic    = SF_MAGIC;
    PL_register_atom(file->name);
    registerSourceFile(file);

    addNewHTableWP(GD->files.table, name, file);
  }

  return file;
}


SourceFile
lookupSourceFile(atom_t name, bool create)
{ SourceFile sf;

  PL_LOCK(L_SRCFILE);
  sf = lookupSourceFile_unlocked(name, create);
  if ( sf )
    acquireSourceFile(sf);
  PL_UNLOCK(L_SRCFILE);

  return sf;
}


void
#ifdef O_DEBUG
acquireSourceFile_d(SourceFile sf, const char *file, unsigned int line)
#else
acquireSourceFile(SourceFile sf)
#endif
{ ATOMIC_INC(&sf->references);
  DEBUG(MSG_SRCFILE_REF,
	{ Sdprintf("%d: acquireSourceFile(%s) at %s:%d --> %d\n",
		   PL_thread_self(), PL_atom_chars(sf->name), file, line, sf->references);
	});
}


void
acquireSourceFileNo(size_t index)
{ SourceFile sf;

  if ( (sf = indexToSourceFile(index)) )
    acquireSourceFile(sf);
}


/* Get the source file at `index` with a reference, or NULL.  Unlike
   indexToSourceFile(), this is safe if we do not already hold a
   reference: releaseSourceFile() destroys a file under L_SRCFILE.
   The caller must call releaseSourceFile().
*/

SourceFile
acquireIndexSourceFile(size_t index)
{ SourceFile sf;

  PL_LOCK(L_SRCFILE);
  if ( (sf = indexToSourceFile(index)) && sf->magic == SF_MAGIC )
    acquireSourceFile(sf);
  else
    sf = NULL;
  PL_UNLOCK(L_SRCFILE);

  return sf;
}


bool
#ifdef O_DEBUG
releaseSourceFile_d(SourceFile sf, const char *file, unsigned int line)
#else
releaseSourceFile(SourceFile sf)
#endif
{ DEBUG(MSG_SRCFILE_REF,
	Sdprintf("%d: releaseSourceFile(%s) at %s:%d --> %d\n",
		 PL_thread_self(),
		 PL_atom_chars(sf->name),
		 file, line,
		 sf->references-1));

  for(;;)			/* drop a reference that is not the last */
  { unsigned int refs = LOAD_SEQ_CST(sf->references);

    if ( refs == 0 )
    { Sdprintf("Oops: 0 references for source file %s\n",
	       PL_atom_chars(sf->name));
      sf->references = 0x4000000;
    } else if ( refs == 1 )
    { break;
    } else if ( COMPARE_AND_SWAP_UINT(&sf->references, refs, refs-1) )
    { return true;
    }
  }

  atom_t name = 0;		/* the last: destroy under L_SRCFILE, */
				/* see acquireIndexSourceFile() */
  PL_LOCK(L_SRCFILE);
  if ( ATOMIC_DEC(&sf->references) == 0 &&
       !sf->system &&
       !sf->current_procedure &&
       !sf->procedures &&
       !sf->modules )
  { DEBUG(MSG_DESTROY_MODULE,
	  Sdprintf("Destroying empty source file %s\n",
		   PL_atom_chars(sf->name)));
    name = destroySourceFile(sf);
  }
  PL_UNLOCK(L_SRCFILE);

  if ( name )
  { bool rc = clearSourceAdmin(name);
    PL_unregister_atom(name);

    return rc;
  }

  return true;
}

bool
releaseSourceFileNo(size_t index)
{ SourceFile sf;

  if ( (sf = indexToSourceFile(index)) )
    return releaseSourceFile(sf);

  return true;
}

bool
hasProcedureSourceFile(SourceFile sf, Procedure proc)
{ ListCell cell;

  if ( ison(proc->definition, FILE_ASSIGNED) )
  { for(cell=sf->procedures; cell; cell = cell->next)
    { if ( cell->value == proc )
	return true;
    }
  }

  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
addProcedureSourceFile(SourceFile, Procedure) associates a  procedure to
a source file. Note that  a  procedure   may  be  associated to multiple
source files.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
addProcedureSourceFile(SourceFile sf, Procedure proc)
{ if ( !(sf->index == proc->source_no && !sf->reload) )
  { LOCKSRCFILE(sf);
    if ( !hasProcedureSourceFile(sf, proc) )
    { ListCell cell;

      cell = allocHeapOrHalt(sizeof(struct list_cell));
      cell->value = proc;
      cell->next = sf->procedures;
      sf->procedures = cell;
      set(proc->definition, FILE_ASSIGNED);
      if ( COMPARE_AND_SWAP_SIZE(&proc->source_no, 0, sf->index) )
	acquireSourceFile(sf);
      else
	set(proc, PROC_MULTISOURCE);
    }
    UNLOCKSRCFILE(sf);
  }
}


/* An outdated file is partially loaded because it was (re)loaded in a
   transaction that was rolled back.  See transaction_changed_source(). */

void
setOutdatedSourceFile(SourceFile sf, bool outdated)
{ LOCKSRCFILE(sf);
  sf->outdated = outdated;
  UNLOCKSRCFILE(sf);
}


/* Drop the back-reference acquired by addProcedureSourceFile().  An
   unloaded procedure may be defined again by a different file. Leaving
   its old index here reports the wrong source and can skip registration
   on a subsequent load. The caller holds a reference to sf. */
static void
unlinkProcedureSource(SourceFile sf, Procedure proc)
{ if ( isoff(proc->definition, P_MULTIFILE) &&
       COMPARE_AND_SWAP_SIZE(&proc->source_no, sf->index, 0) )
    releaseSourceFile(sf);
}


/* proc is about to be abolished because another file redefines it.
   Remove it from the file with the given index. Otherwise unloading or
   reloading that file wipes the new definition. */

void
unlinkRedefinedProcedure(Procedure proc, size_t index)
{
#ifdef O_PLMT
  GET_LD
#endif
  SourceFile sf;

  if ( index && (sf=acquireIndexSourceFile(index)) )
  { Definition def = proc->definition;
    size_t count = 0;

    LOCKSRCFILE(sf);
    for(ListCell *cp = &sf->procedures; *cp; cp = &(*cp)->next)
    { ListCell cell = *cp;

      if ( cell->value == proc )
      { *cp = cell->next;
	freeHeap(cell, sizeof(*cell));
	break;
      }
    }

    if ( !sf->reload )			/* else set by endReconsult() */
    { count = pendingClauses(def);
      acquire_def(def);
      for(ClauseRef c=def->impl.clauses.first_clause; c; c=c->next)
      { Clause cl = c->value.clause;

	if ( cl->owner_no == index && isoff(cl, CL_ERASED) )
	  count++;
      }
      release_def(def);
      if ( count > sf->number_of_clauses )
	count = sf->number_of_clauses;
      sf->number_of_clauses -= count;
    }
    UNLOCKSRCFILE(sf);

    unlinkProcedureSource(sf, proc);
    releaseSourceFile(sf);
  }
}


/* Add a module to the source file.  Note that we must add additional
   modules at the end because '$already_loaded'/4 assumes that the first
   module is the primary module of the file.
*/

bool
addModuleSourceFile(SourceFile sf, Module m)
{ ListCell *cp, c2;
  bool rc = true;

  LOCKSRCFILE(sf);
  for(cp=&sf->modules; *cp; cp = &(*cp)->next)
  { ListCell cell = *cp;

    if ( cell->value == m )
      goto out;
  }

  if ( !(c2 = allocHeap(sizeof(struct list_cell))) )
  { rc = false;			/* no memory */
    goto out;
  }
  c2->value = m;
  c2->next = NULL;
  *cp = c2;
  ATOMIC_INC(&m->source_refs);		/* see module GC */

out:
  UNLOCKSRCFILE(sf);
  return rc;
}


static bool
delModuleSourceFile(SourceFile sf, Module m)
{ ListCell *cp, c;
  bool rc = false;

  LOCKSRCFILE(sf);
  for(cp=&sf->modules; (c=*cp); cp=&c->next)
  { if ( c->value == m )
    { *cp = c->next;
      freeHeap(c, sizeof(*c));
      ATOMIC_DEC(&m->source_refs);

      rc = true;
      break;
    }
  }
  UNLOCKSRCFILE(sf);

  return rc;
}


static void				/* requires LOCKSRCFILE(sf) */
delAllModulesSourceFile__unlocked(SourceFile sf)
{ ListCell c = sf->modules, n;

  sf->modules = NULL;

  for(; c; c = n)
  { Module m = c->value;

    n = c->next;
    ATOMIC_DEC(&m->source_refs);
    if ( m->file == sf )
    { PL_LOCK(L_MODULE);
      m->file = NULL;
      m->line_no = 0;
      clearHTableWP(m->public);
      PL_UNLOCK(L_MODULE);
    }

    freeHeap(c, sizeof(*c));
  }
}


/* True if `def` has a clause from `sf` that is not erased.  The caller
   holds LOCKSRCFILE(sf).
*/

#define hasClausesFromSourceFile(def, sf) \
	LDFUNC(hasClausesFromSourceFile, def, sf)
static bool
hasClausesFromSourceFile(DECL_LD Definition def, SourceFile sf)
{ bool rc = false;

  if ( ison(def, P_FOREIGN|P_THREAD_LOCAL) )
    return false;
  if ( ison(def, P_QLF_PENDING) )
    return true;

  acquire_def(def);
  for(ClauseRef c = def->impl.clauses.first_clause; c; c = c->next)
  { Clause cl = c->value.clause;

    if ( cl->owner_no == sf->index && isoff(cl, CL_ERASED) )
    { rc = true;
      break;
    }
  }
  release_def(def);

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Remove all links from sf to  m  module:  the procedures of m and m from
the modules of sf.  If sf no longer belongs to any module, we also drop
the links to procedures of other modules for which sf no longer has
clauses, e.g., the system:'$load_context_module'/3 clause that is
retracted when a temporary module is destroyed.  Otherwise these links
would keep sf.  If sf becomes empty, it is deleted when it is released
for the last time.

(*) Although the system:$init_goal/3 clauses belong   to the file, we'll
consider a file holding only initialization goals empty.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
unlinkSourceFileModule(SourceFile sf, Module m)
{ GET_LD
  ListCell cell, next, prev = NULL;
  ListCell *cp, c;

  LOCKSRCFILE(sf);

  DEBUG(MSG_DESTROY_MODULE,
	Sdprintf("Cleaning %s\n", PL_atom_chars(sf->name)));

  for(cp=&sf->modules; (c=*cp); cp=&c->next)
  { if ( c->value == m )
    { *cp = c->next;
      freeHeap(c, sizeof(*c));
      ATOMIC_DEC(&m->source_refs);	/* see module GC */
      break;
    }
  }

  for(cell=sf->procedures; cell; cell=next)
  { Procedure proc;
    Definition def;

    next = cell->next;
    proc = cell->value;
    def  = proc->definition;

    if ( lookupHTableWP(m->procedures, def->functor->functor) == proc ||
	 PROCEDURE_dinit_goal->definition == def ||	/* see (*) */
	 ( !sf->modules && !hasClausesFromSourceFile(def, sf) ) )
    { if ( sf->current_procedure == proc )
	sf->current_procedure = NULL;

      if ( prev )
	prev->next = cell->next;
      else
	sf->procedures = cell->next;
      freeHeap(cell, sizeof(*cell));
    } else
    { DEBUG(MSG_DESTROY_MODULE,
	    Sdprintf("  Keeping %s\n", procedureName(proc)));
      prev = cell;
    }
  }

  UNLOCKSRCFILE(sf);
}


/** '$source_file'(:Head, -File) is semidet.
*/

static
PRED_IMPL("$source_file", 2, source_file, PL_FA_TRANSPARENT)
{ PRED_LD
  Procedure proc;
  SourceFile sf;

  term_t descr = A1;
  term_t file  = A2;

  if ( get_procedure(descr, &proc, 0, GP_FINDHERE) && isDefinedProcedure(proc) )
  { size_t index = LOAD_SEQ_CST(proc->source_no);
    if ( index && (sf=acquireIndexSourceFile(index)) )
    { bool rc = ( LOAD_SEQ_CST(proc->source_no) == index &&
		  sf->count > 0 && PL_unify_atom(file, sf->name) );
      releaseSourceFile(sf);
      return rc;
    }
  }

  return false;
}

/** '$source_file_predicates'(+File, -Heads:list(callable)) is semidet.
*/

static
PRED_IMPL("$source_file_predicates", 2, source_file_predicates, 0)
{ PRED_LD
  atom_t name;
  int rc = false;
  SourceFile sf;

  term_t file = A1;

  if ( PL_get_atom_ex(file, &name) &&
       (sf = lookupSourceFile(name, false)) )
  { if ( sf->count > 0 )
    { term_t tail = PL_copy_term_ref(A2);
      term_t head = PL_new_term_ref();
      ListCell cell;
      rc = true;

      LOCKSRCFILE(sf);
      for(cell=sf->procedures; rc && cell; cell = cell->next )
      { Procedure proc = cell->value;
	Definition def = proc->definition;

	rc = ( PL_unify_list(tail, head, tail) &&
	       unify_definition(MODULE_user, head, def, 0, GP_QUALIFY)
	     );
      }
      rc = (rc && PL_unify_nil(tail));
      UNLOCKSRCFILE(sf);
    }

    releaseSourceFile(sf);
  }

  return rc;
}


#define unify_src_file_time(t, f) LDFUNC(unify_src_file_time, t, f)

static bool
unify_src_file_time(DECL_LD term_t t, const SourceFile f)
{ if ( f->isfile )
    return PL_unify_float(t, f->mtime);

  return PL_unify_integer(t, 0);
}

static
PRED_IMPL("$time_source_file", 3, time_source_file, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  int index;
  size_t mx = highSourceFileIndex();
  term_t file = A1;
  term_t time = A2;
  term_t type = A3;			/* user or system */
  fid_t fid;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
      index = 0;
      break;
    case FRG_REDO:
      index = (int)CTX_INT;
      break;
    case FRG_CUTTED:
    default:
      succeed;
  }

  fid = PL_open_foreign_frame();
  for(; index < mx; index++)
  { SourceFile f = acquireIndexSourceFile(index);

    if ( f == NULL )
      continue;

    bool rc = ( f->count > 0 &&
		PL_unify_atom(file, f->name) &&
		unify_src_file_time(time, f) &&
		PL_unify_atom(type, f->system ? ATOM_system : ATOM_user) );
    releaseSourceFile(f);
    if ( rc )
    { PL_close_foreign_frame(fid);
      ForeignRedoInt(index+1);
    }

    PL_rewind_foreign_frame(fid);
  }

  PL_close_foreign_frame(fid);
  fail;
}


/* After a transactional reconsult the loader's count may include
   rolled-back clauses or omit clauses still visible to another engine.
   Only these files need to count by view, until the next regular load. */
#define source_clause_count(sf) LDFUNC(source_clause_count, sf)
static size_t
source_clause_count(DECL_LD SourceFile sf)
{ if ( !sf->recount )
    return sf->number_of_clauses;

  size_t count = 0;
  LOCKSRCFILE(sf);
  for(ListCell cell=sf->procedures; cell; cell=cell->next)
  { Procedure proc = cell->value;
    Definition def = proc->definition;

    if ( isoff(def, P_FOREIGN|P_THREAD_LOCAL) )
    { gen_t gen = current_generation(def);
      count += pendingClauses(def);
      acquire_def(def);
      for(ClauseRef c=def->impl.clauses.first_clause; c; c=c->next)
      { Clause cl = c->value.clause;
	if ( cl->owner_no == sf->index && visibleClause(cl, gen) )
	  count += clauseFacts(cl, gen);
      }
      release_def(def);
    }
  }
  UNLOCKSRCFILE(sf);
  return count;
}

/** '$source_file_property'(+SrcFile, +Property, -Value) is semidet.
*/

static
PRED_IMPL("$source_file_property", 3, source_file_property, 0)
{ PRED_LD
  atom_t filename, property;

  if ( PL_get_atom_ex(A1, &filename) &&
       PL_get_atom_ex(A2, &property) )
  { SourceFile sf = lookupSourceFile(filename, false);
    bool rc;

    if ( property == ATOM_load_count )
      rc = PL_unify_integer(A3, sf ? sf->count : 0);
    else if ( property == ATOM_reloading )
      rc = PL_unify_bool(A3, sf ? sf->reload != NULL : 0);
    else if ( property == ATOM_outdated )
      rc = PL_unify_bool(A3, sf ? sf->outdated : false);
    else if ( property == ATOM_number_of_clauses )
      rc = PL_unify_int64(A3, sf ? source_clause_count(sf) : 0);
    else if ( property == ATOM_resource )
      rc = PL_unify_bool(A3, sf ? sf->resource : false);
    else if ( property == ATOM_from_state )
      rc = PL_unify_bool(A3, sf ? sf->from_state : false);
    else if ( property == ATOM_loaded )
      rc = sf && sf->ltime != 0.0 ? PL_unify_float(A3, sf->ltime) : false;
    else
      rc = PL_domain_error("source_file_property", A2);

    if ( sf )
      releaseSourceFile(sf);

    return rc;
  }

  return false;
}

static
PRED_IMPL("$set_source_file", 3, set_source_file, 0)
{ PRED_LD
  atom_t filename, property;
  SourceFile sf;

  if ( !PL_get_atom_ex(A1, &filename) ||
       !PL_get_atom_ex(A2, &property) )
    return false;

  if ( (sf = lookupSourceFile(filename, false)) )
  { int rc;

    if ( property == ATOM_resource )
    { int v;

      if ( PL_get_bool_ex(A3, &v) )
      { sf->resource = (unsigned)v&0x1;
	rc = true;
      } else
	rc = false;
    } else
      rc = PL_domain_error("source_file_property", A2);

    releaseSourceFile(sf);
    return rc;
  } else
    return PL_existence_error("source_file", A1);

}

static
PRED_IMPL("$set_source_files", 1, set_source_files, 0)
{ PRED_LD
  atom_t prop;

  if ( !PL_get_atom_ex(A1, &prop) )
    return false;
  if ( prop == ATOM_system || prop == ATOM_from_state )
  { size_t i, n;

    PL_LOCK(L_SRCFILE);
    n = highSourceFileIndex();
    for(i=1; i<n; i++)
    { SourceFile f = indexToSourceFile(i);

      if ( f )
      { if ( prop == ATOM_system )
	  f->system = true;
	f->from_state = true;
      }
    }
    PL_UNLOCK(L_SRCFILE);

    return true;
  } else
    return PL_domain_error("source_property", A1);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
unloadFile(SourceFile sf)
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
unloadFile(SourceFile sf)
{ ListCell cell;
  size_t deleted = 0;

  delayEvents();
  LOCKSRCFILE(sf);
				      /* remove the clauses */
  for(cell = sf->procedures; cell; cell = cell->next)
  { Procedure proc = cell->value;
    Definition def = proc->definition;

    if ( isoff(def, P_FOREIGN|P_THREAD_LOCAL) )
    { LOCKDEF(def);
      deleted += removeClausesPredicate(
		     def, ison(def, P_MULTIFILE) ? sf->index : 0, true);
      UNLOCKDEF(def);
    }

    DEBUG(MSG_UNLOAD,
	  if ( isoff(def, P_MULTIFILE) && def->impl.clauses.number_of_clauses )
	    Sdprintf("%s: %d clauses after unload\n",
		     predicateName(def), def->impl.clauses.number_of_clauses));

    if ( isoff(def, P_MULTIFILE) )
    { unlinkProcedureSource(sf, proc);
      clear(def, FILE_ASSIGNED);
      clear_meta_declaration(def);
    }
  }
  if ( sf->recount )			/* the cached count may be smaller */
  { sf->number_of_clauses = 0;
    sf->recount = false;
  } else
    sf->number_of_clauses -= deleted;

  DEBUG(MSG_UNLOAD, Sdprintf("Removed %zd clauses\n", deleted));

  freeList(&sf->procedures);
  delAllModulesSourceFile__unlocked(sf);
  sf->isfile = false;
  UNLOCKSRCFILE(sf);

  return sendDelayedEvents(true) >= 0;
}


/** '$unload_file'(+Name) is det.

Remove all traces of a loaded file.
*/

static
PRED_IMPL("$unload_file", 1, unload_file, 0)
{ PRED_LD
  SourceFile sf;
  atom_t name;

  if ( !PL_get_atom_ex(A1, &name) )
    return false;

  if ( (sf = lookupSourceFile(name, false)) )
  { ListCell mc, mcn;
    int rc;

    if ( sf->system )
    { rc = PL_error(NULL, 0, NULL, ERR_PERMISSION,
		    ATOM_unload, ATOM_file, A1);
    } else
    { if ( unloadFile(sf) )
      { for(mc=sf->modules; mc; mc=mcn)
	{ Module m = mc->value;

	  mcn = mc->next;
	  LOCKMODULE(m);
	  m->file = NULL;
	  m->line_no = 0;
	  delModuleSourceFile(sf, m);
	  clearHTableWP(m->public);
	  setSuperModule(m, MODULE_user);
	  UNLOCKMODULE(m);
	}
	rc = true;
      } else
	rc = false;
    }

    releaseSourceFile(sf);
    return rc;
  }

  return true;
}


		 /*******************************
		 *	    RECONSULT		*
		 *******************************/

static void	fix_metapredicate(p_reload *r);
static void	fix_det(p_reload *r);

#ifdef O_PLMT
#define GEN_RELOAD (GEN_MAX-PL_thread_self())
#else
#define GEN_RELOAD (GEN_MAX-1)
#endif

/* A reconsult normally sets the erased generation of the old clauses
   to GEN_RELOAD and publishes the changes at endReconsult().  For a
   transactional predicate this would commit the deletions even on
   rollback, while the assertions are in the transaction's undo log.

   Hide just this file's clauses in the reloading engine instead.  The
   transaction pins its own view, which may include clauses no longer
   globally visible or added in an enclosing transaction. */
#define transactional_reload(def) \
  (LD->transaction.generation && ison(def, P_TRANSACT) && \
   isoff(def, P_FOREIGN|P_THREAD_LOCAL))

#define hide_transaction_clauses(sf, def) LDFUNC(hide_transaction_clauses, sf, def)
static void
hide_transaction_clauses(DECL_LD SourceFile sf, Definition def)
{ acquire_def(def);
  for(ClauseRef c=def->impl.clauses.first_clause; c; c=c->next)
  { Clause cl = c->value.clause;

    if ( cl->owner_no == sf->index && visibleClause(cl, LD->transaction.generation) )
    { if ( !LD->reload.pending )
	LD->reload.pending = newHTablePP(16);
      addNewHTablePP(LD->reload.pending, cl, sf);
    }
  }
  release_def(def);
}

static bool
startReconsultFile(SourceFile sf)
{ GET_LD
  sf_reload *r;

  DEBUG(MSG_RECONSULT, Sdprintf("Reconsult %s ...\n", sourceFileName(sf)));

  if ( (r = allocHeap(sizeof(*sf->reload))) )
  { ListCell cell;

    memset(r, 0, sizeof(*r));
    r->procedures        = newHTablePP(16);
    r->reload_gen        = GEN_RELOAD;
    r->pred_access_count = popNPredicateAccess(0);
    sf->reload = r;
    disableMergeFacts(NULL);

    LD->reload.generation = r->reload_gen;
    LD->reload.nesting++;

    for(cell = sf->procedures; cell; cell = cell->next)
    { Procedure proc = cell->value;
      Definition def = proc->definition;
      ClauseRef c;

      if ( !ensureClauses(def) )
	PL_clear_exception();

      if ( transactional_reload(def) )
      { hide_transaction_clauses(sf, def);
      } else if ( isoff(def, P_FOREIGN|P_THREAD_LOCAL) )
      { acquire_def(def);
	for(c = def->impl.clauses.first_clause; c; c = c->next)
	{ Clause cl = c->value.clause;

	  if ( !GLOBALLY_VISIBLE_CLAUSE(cl, global_generation()) ||
	       ison(cl, CL_ERASED) )
	    continue;
	  if ( ison(def, P_MULTIFILE) && cl->owner_no != sf->index )
	    continue;
	  if ( ison(def, P_DYNAMIC) && cl->owner_no == 0 )
	    continue;

	  cl->generation.erased = r->reload_gen;
	}
	release_def(def);
	set(def, P_RELOADING);
	clear(def, P_DISCONTIGUOUS);		/* will be reinstantiated */
	/* The thread reloading no longer sees the old clauses, but
	   S_TRUSTME, S_LIST(_FF) and the head selection tree run their
	   clauses without checking */
	if ( isoff(def, P_DYNAMIC|P_LOCKED_SUPERVISOR) )
	  freeCodesDefinition(def, true);
      }
      if ( ison(def, P_AUTOLOAD) )
      { clear(def, P_AUTOLOAD);			/* should be be more selective? */
      }
    }

    return true;
  }

  return PL_no_memory();
}


#define reload_candidate(sf, cl, gen) LDFUNC(reload_candidate, sf, cl, gen)
static inline bool
reload_candidate(DECL_LD SourceFile sf, Clause cl, gen_t gen)
{ if ( unlikely(gen >= GEN_TRANSACTION_BASE) )
    return LD->reload.pending && lookupHTablePP(LD->reload.pending, cl) == sf;

  return GLOBALLY_VISIBLE_CLAUSE(cl, gen) && isoff(cl, CL_ERASED);
}

#define find_clause(sf, cref, gen, after) LDFUNC(find_clause, sf, cref, gen, after)
static ClauseRef
find_clause(DECL_LD SourceFile sf, ClauseRef cref, gen_t generation, bool after)
{ for(; cref; cref = cref->next)
  { Clause cl = cref->value.clause;
    if ( reload_candidate(sf, cl, generation) )
      break;
    /* Once in the file's run, retain a following assertz/1 clause as
       the insertion point, never as a candidate for replacement. */
    if ( after && generation >= GEN_TRANSACTION_BASE && visibleClause(cl, generation) )
      break;
  }

  return cref;
}


static void
copy_clause_source(Clause dest, Clause src)
{ if ( dest->line_no != src->line_no )
    dest->line_no = src->line_no;
  if ( dest->source_no != src->source_no ||
       dest->owner_no  != src->owner_no )
  { acquireSourceFileNo(src->owner_no);
    if ( src->source_no != src->owner_no )
      acquireSourceFileNo(src->source_no);
    releaseSourceFileNo(dest->owner_no);
    if ( dest->source_no != dest->owner_no )
      releaseSourceFileNo(dest->source_no);
    dest->source_no = src->source_no;
    dest->owner_no  = src->owner_no;
  }
}


/* Add a clause from sf, recording that sf must be reloaded if we are in
   a transaction that is rolled back. */
#define assert_source_clause(sf, proc, clause, where) \
	LDFUNC(assert_source_clause, sf, proc, clause, where)
static ClauseRef
assert_source_clause(DECL_LD SourceFile sf, Procedure proc, Clause clause,
		     ClauseRef where)
{ if ( sf && transactional_reload(proc->definition) )
    transaction_changed_source(sf);

  return assertProcedure(proc, clause, where);
}


#define keep_clause(sf, r, clause) LDFUNC(keep_clause, sf, r, clause)
static ClauseRef
keep_clause(DECL_LD SourceFile sf, p_reload *r, Clause clause)
{ ClauseRef cref = r->current_clause;
  Clause keep = cref->value.clause;

  acquire_def(r->predicate);
  r->current_clause = find_clause(sf, cref->next, r->generation, true);
  release_def(r->predicate);

  if ( unlikely(r->generation >= GEN_TRANSACTION_BASE) )
  { /* A line or include change must not mutate the original clause
       while the transaction can still be rolled back. */
    if ( keep->line_no != clause->line_no || keep->source_no != clause->source_no )
      return assert_source_clause(sf, sf->current_procedure, clause, cref);
    deleteHTablePP(LD->reload.pending, keep);
  } else
    keep->generation.erased = GEN_MAX;
  copy_clause_source(keep, clause);
  /* The compiler or QLF reader charged for the new copy, but this
     clause never enters the predicate and will not be retracted. */
  ATOMIC_SUB(&r->predicate->module->code_size,
	     sizeofClause(clause->code_size) + SIZEOF_CREF_CLAUSE);
  freeClause(clause);

  return cref;
}


#ifdef O_VMI_FUSE
/* Compare VM code while ignoring fusion.  Fusion rewrites opcodes in
 * place on the first call of a predicate; a newly compiled clause is
 * still unfused.  The instruction layout and arguments stay the same,
 * so decode()/fetchop() see the original program.
 */

static bool
equal_clause_codes(Clause cl1, Clause cl2)
{ Code pc1  = cl1->codes;
  Code pc2  = cl2->codes;
  Code end1 = pc1 + cl1->code_size;
  Code end2 = pc2 + cl2->code_size;

  while ( pc1 < end1 && pc2 < end2 )
  { Code next1 = stepPC(pc1);
    Code next2 = stepPC(pc2);
    size_t n1 = next1 - pc1;
    size_t n2 = next2 - pc2;

    if ( n1 != n2 ||
	 fetchop(pc1) != fetchop(pc2) ||
	 ( n1 > 1 &&
	   memcmp(pc1+1, pc2+1, (n1-1)*sizeof(code)) != 0 ) )
      return false;

    pc1 = next1;
    pc2 = next2;
  }

  return pc1 == end1 && pc2 == end2;
}
#endif


static bool
equal_clause(Clause cl1, Clause cl2)
{ if ( cl1->code_size == cl2->code_size )
  { size_t bytes = (size_t)cl1->code_size * sizeof(code);

    if ( memcmp(cl1->codes, cl2->codes, bytes) == 0 )
      return true;
#ifdef O_VMI_FUSE
    return equal_clause_codes(cl1, cl2);
#else
    return false;
#endif
  }

  return false;
}


bool
reloadHasClauses(DECL_LD SourceFile sf, Procedure proc)
{ p_reload *reload;

  if ( sf->reload &&
       (reload=lookupHTablePP(sf->reload->procedures, proc)) )
    return reload->number_of_clauses > 0;

  return false;
}


/* True if `proc` has at least one globally visible clause */

#define isRedefinedProcedure(proc, gen) \
	LDFUNC(isRedefinedProcedure, proc, gen)

static bool
isRedefinedProcedure(DECL_LD const Procedure proc, gen_t gen)
{ Definition def = proc->definition;
  ClauseRef c;
  bool rc = false;

  acquire_def(def);
  for(c = def->impl.clauses.first_clause; c; c = c->next)
  { Clause cl = c->value.clause;
    if ( GLOBALLY_VISIBLE_CLAUSE(cl, gen) )
    { rc = true;
      break;
    }
  }
  release_def(def);

  return rc;
}


#define reloadContext(sf, proc) LDFUNC(reloadContext, sf, proc)
static p_reload *
reloadContext(DECL_LD SourceFile sf, Procedure proc)
{ p_reload *reload;

  if ( !(reload = lookupHTablePP(sf->reload->procedures, proc)) )
  { Definition def = proc->definition;

    if ( !(reload = allocHeap(sizeof(*reload))) )
    { PL_no_memory();
      return NULL;
    }
    memset(reload, 0, sizeof(*reload));
    reload->predicate = def;
    if ( ison(def, P_THREAD_LOCAL|P_FOREIGN) )
    { set(reload, P_NO_CLAUSES);
    } else if ( transactional_reload(def) ||
		isRedefinedProcedure(proc, global_generation()) )
    { definition_ref *dref = pushPredicateAccessObj(def);

      if ( !dref )
      { freeHeap(reload, sizeof(*reload));
	return NULL;
      }
      reload->generation = dref->generation;
      acquire_def(def);
      reload->current_clause = find_clause(sf, def->impl.clauses.first_clause,
					   reload->generation, false);
      release_def(def);
    } else
    { set(reload, P_NEW);
    }
    addNewHTablePP(sf->reload->procedures, proc, reload);
    DEBUG(MSG_RECONSULT_PRED,
	  Sdprintf("%s %s ...\n",
		   ison(reload, P_NEW)        ? "New"   :
		   ison(reload, P_NO_CLAUSES) ? "Alien" :
						"Reload",
		   predicateName(def)));
  }

  return reload;
}


ClauseRef
assertProcedureSource(DECL_LD SourceFile sf, Procedure proc, Clause clause)
{ if ( sf && sf->reload )
  { p_reload *reload;
    Definition def = proc->definition;
    ClauseRef cref;

    assert(proc == sf->current_procedure);

    sf->reload->number_of_clauses++;

    if ( !(reload = reloadContext(sf, proc)) )
    { freeClause(clause);
      return NULL;
    }

    if ( reload->number_of_clauses++ == 0 )
    { fix_det(reload);
      fix_ssu(reload, clause);
    }

    if ( ison(reload, P_NEW|P_NO_CLAUSES) )
      return assert_source_clause(sf, proc, clause, CL_END);

    if ( (cref = reload->current_clause) )
    { ClauseRef cref2;

      if ( reload_candidate(sf, cref->value.clause, reload->generation) &&
	   equal_clause(cref->value.clause, clause) )
      { DEBUG(MSG_RECONSULT_CLAUSE,
	      Sdprintf("  Keeping clause %d\n",
		       clauseNo(cref->value.clause, reload->generation)));
	return keep_clause(sf, reload, clause);
      }

      set(reload, P_MODIFIED);

      acquire_def(def);
      for(cref2 = cref->next; cref2; cref2 = cref2->next)
      { Clause c2 = cref2->value.clause;

	if ( !reload_candidate(sf, c2, reload->generation) )
	  continue;
	if ( ison(def, P_MULTIFILE) && c2->owner_no != sf->index )
	  continue;

	if ( equal_clause(c2, clause) )
	{ ClauseRef del;

	  for(del = cref; del != cref2; del = del->next)
	  { Clause c = del->value.clause;

	    if ( !reload_candidate(sf, c, reload->generation) )
	      continue;
	    if ( ison(def, P_MULTIFILE) && c->owner_no != sf->index )
	      continue;

	    DEBUG(MSG_RECONSULT_CLAUSE,
		  Sdprintf("  Deleted clause %d\n",
			   clauseNo(c, reload->generation)));
	  }
	  release_def(def);

	  reload->current_clause = cref2;
	  DEBUG(MSG_RECONSULT_CLAUSE,
		Sdprintf("  Keeping clause %d\n",
			 clauseNo(cref2->value.clause, reload->generation)));
	  return keep_clause(sf, reload, clause);
	}
      }
      release_def(def);

      DEBUG(MSG_RECONSULT_CLAUSE,
	    Sdprintf("  Inserted before clause %d\n",
		     clauseNo(cref->value.clause, reload->generation)));
    } else
    { DEBUG(MSG_RECONSULT_CLAUSE, Sdprintf("  Added at the end\n"));
      cref = CL_END;
      set(reload, P_MODIFIED);
    }

    /* assertProcedure() already assigned a transaction generation and
       recorded the new clause. Only ordinary reloads need a fixup. */
    if ( (cref=assert_source_clause(sf, proc, clause, cref)) &&
	 reload->generation < GEN_TRANSACTION_BASE )
      cref->value.clause->generation.created = sf->reload->reload_gen;
    return cref;
  } else if ( sf )
  { sf->number_of_clauses++;
  }

  return assert_source_clause(sf, proc, clause, CL_END);
}


static void
associateSource(SourceFile sf, Procedure proc)
{ Definition def = proc->definition;

  if ( isoff(def, FILE_ASSIGNED) )
  { GET_LD

    DEBUG(2, Sdprintf("Associating %s to %s (%p)\n",
		      predicateName(def), PL_atom_chars(source_file_name),
		      def));
    addProcedureSourceFile(sf, proc);

    if ( SYSTEM_MODE )
    { set(def, P_LOCKED|HIDE_CHILDS);
    } else
    { if ( truePrologFlag(PLFLAG_DEBUGINFO) )
	clear(def, HIDE_CHILDS);
      else
	set(def, HIDE_CHILDS);
    }
  }
}


#define P_ATEND	(P_VOLATILE|P_PUBLIC|P_ISO|P_NOPROFILE|P_NON_TERMINAL)

bool
setAttrProcedureSource(DECL_LD SourceFile sf, Procedure proc,
		       uint64_t attr, bool val)
{ if ( val && (attr&PROC_DEFINED) )
    associateSource(sf, proc);

  if ( sf->reload )
  { p_reload *reload;

    if ( !(reload = reloadContext(sf, proc)) )
      return false;

    if ( val )
      set(reload, attr);
    else
      clear(reload, attr);

    if ( (attr&(P_ATEND|P_TRANSPARENT)) )
      return true;
  }

  return setAttrDefinition(proc->definition, attr, val);
}

static void
check_ssu(p_reload *r)
{
#ifdef O_PLMT
  GET_LD
#endif
  Definition def = r->predicate;
  ClauseRef cref;
  int errors = 0;

  acquire_def(def);
  for(cref=def->impl.clauses.first_clause; cref && !errors; cref=cref->next)
  { Clause cl = cref->value.clause;

    if ( isoff(cl, CL_ERASED) )
    { if ( ison(def, P_SSU_DET) &&
	   isoff(cl, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
	errors++;
      if ( isoff(def, P_SSU_DET) &&
	   ison(cl, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
	errors++;
    }
  }
  release_def(def);

  /* TBD: print_message/2.  Not easy as we cannot print.  So, we have
   * to use the delayed event mechanism.
   */
  if ( errors )
    Sdprintf("ERROR: Mixed SSU (=> and :-) clauses in %s\n",
	     predicateName(def));
}


#define fix_attributes(sf, def, r) LDFUNC(fix_attributes, sf, def, r)
static void
fix_attributes(DECL_LD SourceFile sf, Definition def, p_reload *r)
{ if ( isoff(def, P_MULTIFILE) )
    def->flags = (def->flags & ~P_ATEND) | (r->flags & P_ATEND);
  else
    def->flags |= (r->flags&P_ATEND);

  fix_metapredicate(r);
}


static void
fix_det(p_reload *r)
{ Definition def = r->predicate;

  if ( ison(def, P_DET) && isoff(r, P_DET) )
  { clear(def, P_DET);
    freeCodesDefinition(def, true);
  }
}


static void
fix_ssu(p_reload *r, Clause clause)
{ Definition def = r->predicate;

  if ( isoff(def, P_DYNAMIC|P_MULTIFILE) )
  { if ( ison(clause, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
    { if ( isoff(def, P_SSU_DET) )
      { set(def, P_SSU_DET);
	set(r, P_CHECK_SSU);
      }
    } else
    { if ( ison(def, P_SSU_DET) )
      { clear(def, P_SSU_DET);
	set(r, P_CHECK_SSU);
      }
    }
  }
}


bool
setMetapredicateSource(DECL_LD SourceFile sf, Procedure proc,
		       const arg_info *args)
{ associateSource(sf, proc);

  if ( sf->reload )
  { p_reload *reload;
    size_t i, arity = proc->definition->functor->arity;

    if ( !(reload = reloadContext(sf, proc)) )
      return false;

    if ( !reload->args )
      reload->args = allocHeapOrHalt(sizeof(*reload->args)*arity);
    for(i=0; i<arity; i++)
      reload->args[i].meta = args[i].meta;

    if ( isTransparentMetamask(proc->definition, args) )
      set(reload, P_TRANSPARENT);
    else
      clear(reload, P_TRANSPARENT);
    set(reload, P_META);
  } else
  { setMetapredicateMask(proc->definition, args);
  }

  return true;
}


static bool
equal_meta(Definition def, const arg_info *args)
{ if ( def->impl.any.args && args )
  { size_t i, arity = def->functor->arity;

    for(i=0; i<arity; i++)
    { if ( def->impl.any.args[i].meta != args[i].meta )
	return false;
    }

    return true;
  }

  return false;
}

static void
fix_metapredicate(p_reload *r)
{ Definition def = r->predicate;

  if ( isoff(def, P_MULTIFILE) )
  { int mfmask = (P_META|P_TRANSPARENT);

    if ( (def->flags&mfmask) != (r->flags&mfmask) ||
	 !equal_meta(def, r->args) )
    { if ( ison(def, P_META) && isoff(r, P_META) )
	clear_meta_declaration(def);
      else if ( ison(r, P_META) )
	setMetapredicateMask(def, r->args);
      clear(def, P_TRANSPARENT);
      set(def, r->flags&P_TRANSPARENT);

      freeCodesDefinition(def, true);
    }
  } else if ( ison(r, P_META) )
  { setMetapredicateMask(def, r->args);
    freeCodesDefinition(def, true);
  } else if ( ison(r, P_TRANSPARENT) )
  { set(def, P_TRANSPARENT);
  }
}


/* Set the attributes of a predicate that had no clauses before the reload.
   This only adds attributes: the predicate may be a hook that is declared
   in another file. */

static void
set_new_attributes(p_reload *r)
{ Definition def = r->predicate;

  set(def, r->flags&(P_ATEND|P_TRANSPARENT));
  if ( ison(r, P_META) )
  { setMetapredicateMask(def, r->args);
    freeCodesDefinition(def, true);
  }
}


void
registerReloadModule(SourceFile sf, Module module)
{ GET_LD
  m_reload *r;

  if ( sf->reload )
  { TablePP mt;

    if ( !(mt=sf->reload->modules) )
      mt = sf->reload->modules = newHTablePP(8);

    if ( !(r=lookupHTablePP(mt, module)) )
    { r = allocHeapOrHalt(sizeof(*r));
      memset(r, 0, sizeof(*r));
      addNewHTablePP(mt, module, r);
    }
  }
}


bool
exportProcedureSource(DECL_LD SourceFile sf, Module module, Procedure proc)
{ m_reload *r;

  if ( sf->reload && sf->reload->modules &&
       (r = lookupHTablePP(sf->reload->modules, module)) )
  { if ( !r->public )
      r->public = newHTableWP(8);
    updateHTableWP(r->public, proc->definition->functor->functor, proc);
  }

  return exportProcedure(module, proc);
}


static void
fix_module(Module m, m_reload *r)
{ GET_LD

  LOCKMODULE(m);
  FOR_TABLE(m->public, n, v)
  { if ( !r->public ||
	 !lookupHTableWP(r->public, n) )
    { DEBUG(MSG_RECONSULT_MODULE,
	    Sdprintf("Delete export %s\n", procedureName(val2ptr(v))));
      deleteHTableWP(m->public, n);
    }
  };
  UNLOCKMODULE(m);
}


static void
delete_old_predicate(SourceFile sf, Procedure proc)
{ Definition def = proc->definition;
  size_t deleted;

  if ( def->functor->functor == FUNCTOR_dtabled2 )
  {
#ifdef O_PLMT
    GET_LD
#endif
    ClauseRef c;

    acquire_def(def);
    for(c = def->impl.clauses.first_clause; c; c = c->next)
    { Clause cl = c->value.clause;

      if ( isoff(cl, CL_ERASED) &&
	   GLOBALLY_VISIBLE_CLAUSE(cl, global_generation()) )
	untable_from_clause(cl);
    }
    release_def(def);
  }

  LOCKDEF(def);
  deleted = removeClausesPredicate(
		def,
		ison(def, P_MULTIFILE) ? sf->index : 0,
		true);
  UNLOCKDEF(def);

  if ( isoff(def, P_MULTIFILE) )
  { clear(def, FILE_ASSIGNED);
    clear_meta_declaration(def);
    freeCodesDefinition(def, true);
  }

  DEBUG(MSG_RECONSULT_PRED,
	Sdprintf("Deleted %ld clauses from predicate %s\n",
		 (long)deleted, predicateName(def)));

  (void)deleted;
}


static void
delete_old_predicates(SourceFile sf)
{ GET_LD
  ListCell cell, prev = NULL, next;

  for(cell = sf->procedures; cell; cell = next)
  { Procedure proc = cell->value;

    next = cell->next;

    /* An omitted dynamic predicate may regain all its clauses on
       rollback. Keep its source link so later reloads can find them. */
    if ( isoff(proc->definition, P_FOREIGN) &&
	 !transactional_reload(proc->definition) &&
	 !lookupHTablePP(sf->reload->procedures, proc) )
    { delete_old_predicate(sf, proc);

      if ( prev )
	prev->next = cell->next;
      else
	sf->procedures = cell->next;

      unlinkProcedureSource(sf, proc);
      freeHeap(cell, sizeof(*cell));
    } else
    { prev = cell;
    }
  }
}


/* keep_clause() removed the unchanged clauses from the pending set.
   Retract the remainder through the normal transaction machinery,
   including any predicate that disappeared entirely. Nested consults
   share the set, so only finish clauses owned by this file. */
#define retract_pending(sf, def) LDFUNC(retract_pending, sf, def)
static bool
retract_pending(DECL_LD SourceFile sf, Definition def)
{ TablePP pending = LD->reload.pending;
  bool rc = true;

  if ( pending && pending->size )
  { FOR_TABLE(pending, k, v)
    { Clause cl = key2ptr(k);

      if ( val2ptr(v) == sf && (!def || cl->predicate == def) )
      { deleteHTablePP(pending, cl);
	transaction_changed_source(sf);
	if ( rc && !retractClauseDefinition(cl->predicate, cl, true) )
	  rc = false;
      }
    }
  }

  return rc;
}


#define delete_pending_clauses(sf, def, r) LDFUNC(delete_pending_clauses, sf, def, r)
static void
delete_pending_clauses(DECL_LD SourceFile sf, Definition def, p_reload *r)
{ ClauseRef cref;
  sf_reload *rl = sf->reload;

  acquire_def(def);
  for(cref = r->current_clause; cref; cref = cref->next)
  { Clause c = cref->value.clause;

    if ( !GLOBALLY_VISIBLE_CLAUSE(c, r->generation) ||
	 ison(c, CL_ERASED) )
      continue;
    if ( ison(r->predicate, P_MULTIFILE|P_DYNAMIC) && c->owner_no != sf->index )
      continue;

    if ( def->functor->functor == FUNCTOR_dtabled2 )
      untable_from_clause(c);

    set(r, P_MODIFIED);
    c->generation.erased = rl->reload_gen;
    DEBUG(MSG_RECONSULT_CLAUSE,
	  Sdprintf("  %s: deleted clause %d\n",
		   predicateName(def),
		   clauseNo(c, r->generation)));
  }
  release_def(def);
}


#define end_reconsult_proc(sf, proc, r) LDFUNC(end_reconsult_proc, sf, proc, r)
static size_t
end_reconsult_proc(DECL_LD SourceFile sf, Procedure proc, p_reload *r)
{ size_t dropped_access = 0;

  DEBUG(MSG_RECONSULT_CLAUSE,
	Sdprintf("Fixup %s\n", predicateName(proc->definition)));

  if ( isoff(r, P_NEW|P_NO_CLAUSES) )
  { Definition def = proc->definition;

    if ( r->generation < GEN_TRANSACTION_BASE )
      delete_pending_clauses(sf, def, r);
    fix_attributes(sf, def, r);
    if ( r->generation < GEN_TRANSACTION_BASE )
      reconsultFinalizePredicate(sf->reload, def, r);
    if ( ison(r, P_CHECK_SSU) )
      check_ssu(r);
  } else
  { dropped_access++;
    if ( ison(r, P_NO_CLAUSES) )
    { Definition def = proc->definition;
      fix_attributes(sf, def, r);
    } else
    { set_new_attributes(r);
    }
  }
  if ( r->args )
    freeHeap(r->args, 0);
  freeHeap(r, sizeof(*r));

  return dropped_access;
}

/* Finish up a _reconsult_.  During  a reconsult the compiler adds and
   removes clauses to static predicates using the `reload` generation:
   - The reloading thread sees the file as empty at start and sees
     the clauses being added as a first load.
   - Other threads see no change during the reload and an _atomic_
     change to the new state during the execution of endReconsult().
 */

#define endReconsult(sf) LDFUNC(endReconsult, sf)

static bool
endReconsult(DECL_LD SourceFile sf)
{ sf_reload *reload;
  bool rc = true;

  if ( (reload=sf->reload) )
  { rc = retract_pending(sf, NULL);
    size_t accessed_preds = reload->procedures->size;

    delayEvents();
    delete_old_predicates(sf);

    FOR_TABLE(reload->procedures, n, v)
    { Procedure proc = key2ptr(n);
      p_reload *r = val2ptr(v);

      accessed_preds -= end_reconsult_proc(sf, proc, r);
    }

    popNPredicateAccess(accessed_preds);
    assert(reload->pred_access_count == popNPredicateAccess(0));
    destroyHTablePP(reload->procedures);

    if ( reload->modules )
    { FOR_TABLE(reload->modules, n, v)
      { Module m = key2ptr(n);
	m_reload *r = val2ptr(v);

	fix_module(m, r);
	if ( r->public )
	  destroyHTableWP(r->public);
	freeHeap(r, sizeof(*r));
      }
      destroyHTablePP(reload->modules);
    }

    sf->number_of_clauses = sf->reload->number_of_clauses;
    sf->recount = LD->transaction.generation != 0;
    sf->reload = NULL;
    freeHeap(reload, sizeof(*reload));
    enableMergeFacts();

    if ( --LD->reload.nesting == 0 )
    { LD->reload.generation = GEN_INVALID;
      if ( LD->reload.pending )
      { assert(LD->reload.pending->size == 0);
	destroyHTablePP(LD->reload.pending);
	LD->reload.pending = NULL;
      }
    }
    MCALL_CACHE_INVALIDATE();		/* new clauses become visible */

    pl_garbage_collect_clauses();
    if ( sendDelayedEvents(true) < 0 )
      return false;
  }

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Flush the definition of proc in the   context  of (reloading) the source
file sf.  This performs the following steps:

  - If we have not seen the predicate, remove all clauses we may have
    for it and add as P_NEW.
  - If we have seen the predicate, perform the generation sync we would
    normally do at the end of the file and mark the predicate reload
    context as P_NEW.

`proc` is a predicate indicator. If it  is not qualified, it is resolved
against M in prolog_load_context(module, M).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
flush_procedure(SourceFile sf, Procedure proc)
{ GET_LD
  sf_reload *reload;

  if ( (reload=sf->reload) )
  { p_reload *r;

    if ( transactional_reload(proc->definition) )
    { if ( (r=lookupHTablePP(reload->procedures, proc)) )
	r->current_clause = NULL;
      return retract_pending(sf, proc->definition);
    }
    if ( (r=lookupHTablePP(sf->reload->procedures, proc)) )
    { if ( isoff(r, P_NEW|P_NO_CLAUSES) )
      { Definition def = proc->definition;

	delete_pending_clauses(sf, def, r);
	fix_attributes(sf, def, r);
	reconsultFinalizePredicate(reload, def, r);
      }
    } else
    { delete_old_predicate(sf, proc);
      (void)reloadContext(sf, proc);
    }
  }

  return true;
}


		 /*******************************
		 *	      CONSULT		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
startConsult(SourceFile sf)

This function is called when starting the consult a file. Its task is to
remove all clauses that come from this   file  if this is a *reconsult*.
There are two options.

    * Immediately remove the clauses from any non-referenced predicate.
    This saves space, but if there are multiple threads it may cause
    other threads to trap an undefined predicate.

    * Delay until garbage_collect_clauses/0
    This way other threads can happily keep running.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
startConsult(SourceFile sf)
{ acquireSourceFile(sf);
  sf->ltime = WallTime();
  setOutdatedSourceFile(sf, false);
  if ( sf->count++ > 0 )		/* This is a re-consult */
  { if ( !startReconsultFile(sf) )
    { releaseSourceFile(sf);
      return false;
    }
  }

  sf->current_procedure = NULL;
  return true;
}


/** '$start_consult'(+Id, +Modified) is det.
*/

static
PRED_IMPL("$start_consult", 2, start_consult, 0)
{ PRED_LD
  atom_t name;
  term_t file = A1;
  term_t modified = A2;

  if ( PL_get_atom_ex(file, &name) )
  { bool isfile;
    int i;
    double mtime;

    if ( PL_get_integer(modified, &i) && i == 0 )
    { isfile = false;
      mtime = 0.0;
    } else if ( PL_get_float_ex(modified, &mtime) )
    { isfile = true;
    } else
      return false;

    SourceFile sf = lookupSourceFile(name, true);

    sf->mtime = mtime;
    sf->isfile = isfile;
    startConsult(sf);
    releaseSourceFile(sf);

    return true;
  }

  return false;
}


/** '$first_load'(+File, -Start) is semidet.
 *
 * True if loading File is not a reconsult.  Start is the current
 * generation.
 */

static
PRED_IMPL("$first_load", 2, first_load, 0)
{ PRED_LD
  atom_t name;
  SourceFile sf;
  bool first = true;

  if ( !PL_get_atom_ex(A1, &name) )
    return false;
  if ( (sf = lookupSourceFile(name, false)) )
  { first = ( sf->count == 0 ||		/* or unloaded */
	      (!sf->procedures && !sf->modules) );
    releaseSourceFile(sf);
  }

  return first && PL_unify_int64(A2, global_generation());
}


/* Set def->loaded if proc is a transactional predicate that has been
   created by the load that started at `start`.  If it had clauses at that
   time, it existed before and the normal transaction isolation applies. */

#define set_loaded_procedure(proc, start, now) \
	LDFUNC(set_loaded_procedure, proc, start, now)
static void
set_loaded_procedure(DECL_LD Procedure proc, gen_t start, gen_t now)
{ Definition def = proc->definition;
  bool isnew = true;

  if ( isoff(def, P_TRANSACT) || ison(def, P_FOREIGN|P_THREAD_LOCAL) )
    return;

  acquire_def(def);
  for(ClauseRef c=def->impl.clauses.first_clause; c; c=c->next)
  { Clause cl = c->value.clause;

    if ( GLOBALLY_VISIBLE_CLAUSE(cl, start) )
    { isnew = false;
      break;
    }
  }
  release_def(def);

  if ( isnew )
    STORE_RELEASE(def->loaded, now);
}

/** '$source_loaded'(+File, +Start) is det.
 *
 * Called after File was loaded for the first time, including running
 * its initialization goals.  Makes transactions that are already active
 * see the dynamic predicates of File.  See pl-transaction.c.
 */

static
PRED_IMPL("$source_loaded", 2, source_loaded, 0)
{ PRED_LD
  atom_t name;
  int64_t start;
  SourceFile sf;

  if ( !PL_get_atom_ex(A1, &name) ||
       !PL_get_int64_ex(A2, &start) )
    return false;

  if ( (sf = lookupSourceFile(name, false)) )
  { gen_t now = global_generation();

    LOCKSRCFILE(sf);
    for(ListCell cell=sf->procedures; cell; cell=cell->next)
    { Procedure proc = cell->value;
      Definition def = proc->definition;

      if ( isoff(def, P_MULTIFILE) || def->module->file == sf )
	set_loaded_procedure(proc, start, now);
    }
    for(ListCell cell=sf->modules; cell; cell=cell->next)
    { Module m = cell->value;
      TableEnum e = newTableEnumWP(m->procedures);
      table_key_t k;
      table_value_t v;

      while( advanceTableEnum(e, &k, &v) )
      { Procedure proc = val2ptr(v);

	if ( acquireTableProcedure(m, (functor_t)k, proc) )
	{ if ( proc->definition->module == m )
	    set_loaded_procedure(proc, start, now);
	  releaseProcedureRef(proc);
	}
      }
      freeTableEnum(e);
    }
    UNLOCKSRCFILE(sf);
    releaseSourceFile(sf);
  }

  return true;
}


bool
endConsult(DECL_LD SourceFile sf)
{ bool rc;

  sf->current_procedure = NULL;
  rc = endReconsult(sf);
  releaseSourceFile(sf);

  return rc;
}


static
PRED_IMPL("$fixup_reconsult", 1, fixup_reconsult, 0)
{ PRED_LD
  atom_t name;
  int rc = false;

  if ( PL_get_atom_ex(A1, &name) )
  { SourceFile sf;

    if ( (sf=lookupSourceFile(name, false)) )
    { rc = endReconsult(sf);
      releaseSourceFile(sf);
      sf->current_procedure = NULL;
    }
  }

  return rc;
}


static
PRED_IMPL("$end_consult", 1, end_consult, 0)
{ PRED_LD
  atom_t name;
  int rc = false;

  if ( PL_get_atom_ex(A1, &name) )
  { SourceFile sf;

    if ( (sf=lookupSourceFile(name, false)) )
    { rc = endConsult(sf);
      releaseSourceFile(sf);
    }
  }

  return rc;
}



/** '$clause_from_source'(+Owner, +File, +Line, -Clauses) is semidet.

True when Clause is the clause that contains  Line in File. Owner is the
source file owning Clause. For normal  files,   Owner  and  File are the
same. This predicate can find a clause in an included file by specifying
the main file as Owner and the included file as File.
*/

static
PRED_IMPL("$clause_from_source", 4, clause_from_source, 0)
{ PRED_LD
  atom_t owner_name;
  atom_t file_name;
  SourceFile of=NULL, sf=NULL;		/* owner file, source file */
  size_t source_no;
  int ln;
  ListCell cell;
  Clause c = NULL;
  int rc = false;
  tmp_buffer buf;

  term_t owner   = A1;
  term_t file    = A2;
  term_t line    = A3;
  term_t clauses = A4;

  if ( !PL_get_atom_ex(owner, &owner_name) ||
       !PL_get_atom_ex(file, &file_name) ||
       !PL_get_integer_ex(line, &ln) ||
       !(of = lookupSourceFile(owner_name, false)) )
    return false;

  initBuffer(&buf);

  if ( file_name == owner_name ) {
    source_no = of->index;
  } else {
    if ( !(sf=lookupSourceFile(file_name, false)) )
      goto out;
    source_no = sf->index;
  }

  LOCKSRCFILE(of);
  for(cell = of->procedures; cell; cell = cell->next)
  { Procedure proc = cell->value;
    Definition def = getProcDefinition(proc);

    if ( def && isoff(def, P_FOREIGN) )
    { ClauseRef cref;

      acquire_def(def);
      for(cref = def->impl.clauses.first_clause; cref; cref = cref->next )
      { Clause cl = cref->value.clause;

	if ( cl->source_no == source_no && isoff(cl, CL_SEGMENT) )
	{ if ( ln >= (int)cl->line_no )
	  { if ( !c || c->line_no < cl->line_no )
	    { c = cl;
	      emptyBuffer(&buf, 512);
	      addBuffer(&buf, cl, Clause);
	    } else if ( c && c->line_no == cl->line_no )
	    { addBuffer(&buf, cl, Clause);
	    }
	  }
	}
      }
      release_def(def);
    }
  }
  UNLOCKSRCFILE(of);

					/* TBD: leaves clauses unreferenced */
  if ( !isEmptyBuffer(&buf) )
  { term_t tail = PL_copy_term_ref(clauses);
    term_t head = PL_new_term_ref();
    Clause *clp = baseBuffer(&buf, Clause);
    Clause *elp = topBuffer(&buf, Clause);

    for(; clp < elp; clp++)
    { if ( !PL_unify_list(tail, head, tail) ||
	   !PL_unify_clref(head, *clp) )
      { rc = false;
	break;
      }
    }
    rc = PL_unify_nil(tail);
  }

out:
  discardBuffer(&buf);
  if ( of ) releaseSourceFile(of);
  if ( sf ) releaseSourceFile(sf);

  return rc;
}

/** '$flush_predicate'(+Predicate, +File) is det.
 *
 * Finalize the definition of Predicate wrt. File. After this,
 * subsequent changes to the predicate are _immediate_.
 */

#define flush_predicate(pred) LDFUNC(flush_predicate, pred)
static int
flush_predicate(DECL_LD term_t pred)
{ SourceFile sf;
  Procedure proc;
  Module m = LD->modules.source;
  functor_t fdef;
  int rc = false;

  if ( ReadingSource )
    sf = lookupSourceFile(source_file_name, true);
  else
    return true;			/* not reading source; nothing to flush */

  if ( get_functor(pred, &fdef, &m, 0, GF_PROCEDURE) )
  { if ( (proc=isCurrentProcedure(fdef,m)) )
      rc = flush_procedure(sf, proc);
  }
  releaseSourceFile(sf);

  return rc;
}


static
PRED_IMPL("$flush_predicate", 1, flush_predicate, 0)
{ PRED_LD

  return flush_predicate(A1);
}


/** '$flushed_predicate'(:Head) is semidet.
 *
 * True when the finalized definition of Goal is defined.
 */

static
PRED_IMPL("$flushed_predicate", 1, flushed_predicate, 0)
{ PRED_LD
  SourceFile sf;
  term_t head = PL_new_term_ref();
  Module m = LD->modules.source;
  functor_t fdef;
  Procedure proc;
  int rc;

  if ( !PL_strip_module(A1, &m, head) )
    return false;
  if ( !PL_get_functor(head, &fdef) )
    return PL_type_error("callable", A1);
  if ( !(proc=isCurrentProcedure(fdef, m)) )
    return false;

  if ( ReadingSource )
    sf = lookupSourceFile(source_file_name, true);
  else
    return isDefinedProcedure(proc);

  flush_procedure(sf, proc);
  rc = isDefinedProcedure(proc);
  releaseSourceFile(sf);

  return rc;
}


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

#define  PL_FA_NONDET PL_FA_NONDETERMINISTIC

BeginPredDefs(srcfile)
  PRED_DEF("$source_file",		2, source_file,		     0)
  PRED_DEF("$source_file_predicates",	2, source_file_predicates,   0)
  PRED_DEF("$time_source_file",		3, time_source_file,    PL_FA_NONDET)
  PRED_DEF("$source_file_property",	3, source_file_property,     0)
  PRED_DEF("$set_source_file",          3, set_source_file,          0)
  PRED_DEF("$clause_from_source",	4, clause_from_source,	     0)
  PRED_DEF("$unload_file",		1, unload_file,		     0)
  PRED_DEF("$start_consult",		2, start_consult,	     0)
  PRED_DEF("$end_consult",		1, end_consult,		     0)
  PRED_DEF("$first_load",		2, first_load,		     0)
  PRED_DEF("$source_loaded",		2, source_loaded,	     0)
  PRED_DEF("$fixup_reconsult",		1, fixup_reconsult,          0)
  PRED_DEF("$set_source_files",		1, set_source_files,	     0)
  PRED_DEF("$flush_predicate",		1, flush_predicate,          0)
  PRED_DEF("$flushed_predicate",	1, flushed_predicate,	     0)
EndPredDefs
