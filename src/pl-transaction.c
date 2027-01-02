/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2020-2024, University of Amsterdam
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
#include "pl-transaction.h"
#include "pl-srcfile.h"
#include "pl-event.h"
#include "pl-dbref.h"
#include "pl-tabling.h"
#include "pl-proc.h"
#include "pl-util.h"
#include "pl-pro.h"
#include "pl-wam.h"

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This module implements _transactions_, notably _isolating_ transactions.
This reuses most of the visibility stuff we need anyway for the _logical
updates semantics_ that  dictate  that  a   running  goal  on  a dynamic
predicate does not see changes to the predicate.

Transactions take this a step further:

  - The generation space 1..GEN_TRANSACTION_BASE is used for _globally_
    visible data.
  - The remainder is separated in 2^31 segments of 2^32 generations, as
    defined by GEN_TRANSACTION_SIZE (2^32).
  - A thread starting a transaction reserves as space starting at
    GEN_TRANSACTION_BASE+TID*GEN_TRANSACTION_SIZE and sets its
    LD->transaction.generation to the base.
  - setGenerationFrame() sets the frame generation to the transaction
    (if active) or the global generation.

Clause updates are handles as follows inside a transaction:

  - The clause is added to the LD->transaction.clauses table, where
    the value is GEN_ASSERTA or GEN_ASSERTZ or the local offset of the
    deleted generation (gen-LD->transaction.gen_base). - If the clause
    was retracted, clause.tr_erased_no is incremented.

A clause is visible iff

  - Its it is visible in the frame.generation.  In a transaction, this
    means it is created inside the transaction.
  - If we are in a transaction (gen >= GEN_TRANSACTION_BASE) and the
    clause was visible in the transaction start generation *and* the
    clause was not retracted in this transaction, it is visible.  The
    latter is the case if `clause.tr_erased_no > 0`, the clause is in
    our LD->transaction.clauses table at a generation smaller than the
    current.

Loading files

Loading a file for the first time is not part of a transaction. If it
were, rolling back would discard the clauses for dynamic predicates,
while the file remains loaded.  So,

  - '$suspend_transaction'/1 runs the load outside the transaction.
  - After the load, '$source_loaded'/2 sets def->loaded for the dynamic
    predicates created by the load.  A transaction that started before
    this generation sees the predicate as of def->loaded instead of its
    start generation.  See transaction_view().

A transaction may be started while loading.  As the clauses of the
suspended transaction must remain invisible, it uses other generations:
the first transaction uses the lower half of the segment of the thread,
the next half of the remainder, etc.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */


typedef uintptr_t tr_gen_t;

/* Avoid conflict with HTABLE_TOMBSTONE and HTABLE_SENTINEL */
#define GEN_ASSERTA		((tr_gen_t)(void*)-3)
#define GEN_ASSERTZ		((tr_gen_t)(void*)-4)
#define GEN_NESTED_RETRACT	((tr_gen_t)(void*)-5)

#define IS_ASSERT_GEN(g) ((g)==GEN_ASSERTA||(g)==GEN_ASSERTZ)

typedef struct tr_stack
{ struct tr_stack  *parent;		/* parent transaction */
  gen_t		    gen_nest;		/* Saved nesting generation */
  gen_t             generation;		/* Parent generation */
  TablePW	    clauses;		/* Parent changed clauses */
  TablePW	    predicates;		/* Parent changed predicates */
  struct tbl_trail *table_trail;	/* Parent changes to tables */
  struct tr_source *sources;		/* Parent changed source files */
  term_t	    id;			/* Parent goal */
  unsigned int	    flags;		/* TR_* flags */
} tr_stack;

/* Loading a file inside a transaction updates static code and the
 * administration that the file is loaded globally, while its clauses for
 * dynamic predicates are part of the transaction.  If the transaction is
 * rolled back, the file is only partially loaded.  We keep track of the
 * files that changed dynamic predicates, such that we can mark them as
 * `outdated` on rollback and make/0 reloads them.
 */

typedef struct tr_source
{ SourceFile	    file;		/* File (referenced) */
  struct tr_source *next;
} tr_source;

void
transaction_changed_source(DECL_LD SourceFile sf)
{ for(tr_source *s = LD->transaction.sources; s; s = s->next)
  { if ( s->file == sf )
      return;
  }

  tr_source *s = allocHeapOrHalt(sizeof(*s));
  acquireSourceFile(sf);
  s->file = sf;
  s->next = LD->transaction.sources;
  LD->transaction.sources = s;
}

#define finish_sources(rollback) LDFUNC(finish_sources, rollback)
static void
finish_sources(DECL_LD bool rollback)
{ tr_source *s = LD->transaction.sources;

  LD->transaction.sources = NULL;
  while(s)
  { tr_source *next = s->next;

    if ( rollback )
      setOutdatedSourceFile(s->file, true);
    releaseSourceFile(s->file);
    freeHeap(s, sizeof(*s));
    s = next;
  }
}

static void
merge_sources(tr_stack *parent, tr_source *sources)
{ if ( sources )
  { tr_source *last = sources;

    while(last->next)
      last = last->next;
    last->next = parent->sources;
    parent->sources = sources;
  }
}

static void
tr_free_clause_symbol(table_key_t k, table_value_t v)
{ Clause cl = val2ptr(k);
  (void)v;

  release_clause(cl);
}

#define tr_clause_table(_) LDFUNC(tr_clause_table, _)
static TablePW
tr_clause_table(DECL_LD)
{ TablePW t;

  if ( !(t=LD->transaction.clauses) )
  { t = newHTablePW(16);
    t->free_symbol = tr_free_clause_symbol;
    LD->transaction.clauses = t;
  }

  return t;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This distinguishes three cases.

  - If we retract a globally visible clause we may need to commit and we
    need to know the generation at which we retracted the clause.

  - If the clause was added in an outer transaction we can update
    the generation and put it into our table such that we can undo
    the generation update (discard) or retract the clause (commit)

  - If we added the clause ourselves, we no longer have to commit it.
    Its visibility is guaranteed by the created and erased generations,
    so there is no need to keep it in our tables.

    (*) This is not true.  Commit/discard need to move the generations
    out of the transaction or later transactions will see this clause.
    We cannot do that now as the clause may be visible from a choice
    point in the transaction.  What to do?  I see two options:

    - Make clause CG set a flag and trigger us, so we can check the
      table and removed GCed clauses from it.
    - Scan here to see whether the clause is involved in a choicepoint.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

int
transaction_retract_clause(DECL_LD Clause clause)
{ if ( clause->generation.created < LD->transaction.gen_base )
  { tr_gen_t lgen = (tr_gen_t)( next_generation(clause->predicate) -
				LD->transaction.gen_base );

    acquire_clause(clause);
    ATOMIC_INC(&clause->tr_erased_no);
    addHTablePW(tr_clause_table(), clause, lgen);

    return true;
  } else if ( clause->generation.created <= LD->transaction.gen_nest )
  { gen_t egen = next_generation(clause->predicate);
    if ( !egen )
      return PL_representation_error("transaction_generations"),-1;
    clause->generation.erased = egen;
    acquire_clause(clause);
    addHTablePW(tr_clause_table(), clause, GEN_NESTED_RETRACT);

    return true;
#if 0					/* see (*) */
  } else if ( LD->transaction.clauses )
  { deleteHTablePW(LD->transaction.clauses, clause);
#endif
  }
  DEBUG(MSG_TRANSACTION,
	Sdprintf("Deleting locally asserted clause for %s %s..%s\n",
		 predicateName(clause->predicate),
		 generationName(clause->generation.created),
		 generationName(clause->generation.erased)));

  return false;
}

int
transaction_assert_clause(DECL_LD Clause clause, ClauseRef where)
{ uintptr_t lgen = (where == CL_START ? GEN_ASSERTA : GEN_ASSERTZ);

  acquire_clause(clause);
  addHTablePW(tr_clause_table(), clause, lgen);

  return true;
}


int
transaction_visible_clause(DECL_LD Clause cl, gen_t gen)
{ gen_t start = transaction_view(cl->predicate, LD->transaction.gen_start);

  if ( cl->generation.created <= start &&
       cl->generation.erased   > start )
  { if ( cl->tr_erased_no )
    { tr_stack s = { .clauses = LD->transaction.clauses,
                     .parent  = LD->transaction.stack
		   };
      tr_stack *stack;

      for(stack=&s; stack; stack=stack->parent)
      { tr_gen_t lgen;

	if ( stack->clauses &&
	     (lgen = (tr_gen_t)lookupHTablePW(stack->clauses, cl)) &&
	     !IS_ASSERT_GEN(lgen) )
	{ if ( lgen+LD->transaction.gen_base <= gen )
	    return false;
	}
      }
    }

    return true;
  }

  return false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Notion of last modified for a predicate   when  inside a transaction. If
the transaction did not modify the predicate  this should be at most our
global start transaction. If we did modify   we define the last modified
to be the global start plus the local offset. Alternatively we could use
the real transaction number, but that cannot  be represented as a 64-bit
signed integer and thus is either  negative (upsetting simple arithmetic
on modification stamps) or is a  GMP   number.  The latter is not always
present and in any case, using GMP is relatively costly.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define LGEN(gen)		  ((tr_gen_t)((gen)-LD->transaction.gen_base))
#define GGEN(lgen)		  ((lgen)+LD->transaction.gen_base)
#define LGEN_FLAGS_VAL(gen,flags) ((LGEN(gen)<<2)|flags)
#define VAL_LGEN(ptr)		  ((ptr)>>2)
#define VAL_GEN(ptr)		  GGEN(VAL_LGEN(ptr))
#define VAL_GEN_FLAGS(ptr)	  ((ptr)&0x3)
#define VAL_ADD_FLAGS(ptr, flags) ((ptr)|(flags))

gen_t
transaction_last_modified_predicate(DECL_LD Definition def)
{ TablePW table;

  if ( (table=LD->transaction.predicates) )
  { tr_gen_t lgen;

    if ( (lgen = (tr_gen_t)lookupHTablePW(table, def)) )
    { uintptr_t lmod = VAL_LGEN(lgen);
      return LD->transaction.gen_start + lmod;
    }
  }

  return def->last_modified > LD->transaction.gen_start
		? LD->transaction.gen_start
		: def->last_modified;
}

void
transaction_set_last_modified(Definition def, gen_t gen, int flags)
{ GET_LD
  tr_gen_t lgen0;
  int oflags;

  if ( !LD->transaction.predicates )
    LD->transaction.predicates = newHTablePW(16);

  lgen0  = (tr_gen_t)lookupHTablePW(LD->transaction.predicates, def);
  oflags = VAL_GEN_FLAGS(lgen0);

  updateHTablePW(LD->transaction.predicates, def,
		 LGEN_FLAGS_VAL(gen, oflags|flags));
}


#define set_modified(gen) LDFUNC(set_modified, gen)
static void
set_modified(DECL_LD gen_t gen)
{ if ( LD->transaction.predicates )
  { FOR_TABLE(LD->transaction.predicates, n, v)
    { Definition def = val2ptr(n);
      int flags = VAL_GEN_FLAGS(v);

      setLastModifiedPredicate(def, gen, flags);
    }

    destroyHTablePW(LD->transaction.predicates);
    LD->transaction.predicates = NULL;
  }
}

static void
retract_clause_gen(Clause clause, gen_t generation)
{ if ( clause->generation.erased > generation )
    clause->generation.erased = generation;
}

#ifdef O_PLMT
/* The committed updates of shared incremental and monotonic dynamic
 * predicates must be logged for the private tables of other threads
 * (see tbl_log_update()) and they must invalidate the affected shared
 * tables (see tbl_commit_shared()).  We skip retracts of clauses that
 * were erased by someone else before our commit: that update is
 * handled already.
 */

/* The update of cl to handle or -1 if there is nothing to handle */

static int
commit_action(Clause cl, tr_gen_t lgen, gen_t gen)
{ Definition def = cl->predicate;

  if ( !def || !tbl_tracked_update(def) )
    return -1;
  if ( IS_ASSERT_GEN(lgen) )
    return cl->generation.created == gen ? TBL_UPD_ASSERT
					 : -1; /* asserted and erased */
  if ( lgen != GEN_NESTED_RETRACT && cl->generation.erased == gen )
    return TBL_UPD_RETRACT;

  return -1;
}

/* Collect the committed updates in `updates` as tbl_commit_update.  If
 * more than TBL_UPD_COALESCE updates concern the same predicate, we
 * add a single TBL_UPD_PREDICATE update for them.  `counts` maps a
 * predicate to its number of updates.  When we have added the
 * predicate update we delete the predicate from `counts`.  Called
 * holding L_GENERATION, before publishing gen.
 */

#define commit_updates(gen, updates) LDFUNC(commit_updates, gen, updates)
static void
commit_updates(DECL_LD gen_t gen, Buffer updates)
{ Table counts = NULL;
  size_t count = 0;

  FOR_TABLE(LD->transaction.clauses, n, v)
  { if ( commit_action(val2ptr(n), (tr_gen_t)v, gen) >= 0 )
      count++;
  }
  if ( count == 0 )
    return;
  if ( count > TBL_UPD_COALESCE )
  { counts = newHTable(16);
    FOR_TABLE(LD->transaction.clauses, n, v)
    { Clause cl = val2ptr(n);

      if ( commit_action(cl, (tr_gen_t)v, gen) >= 0 )
      { table_key_t key = (table_key_t)cl->predicate;
	uintptr_t c = (uintptr_t)lookupHTable(counts, key);

	updateHTable(counts, key, (table_value_t)(c+1));
      }
    }
  }

  FOR_TABLE(LD->transaction.clauses, n, v)
  { Clause cl = val2ptr(n);
    int action = commit_action(cl, (tr_gen_t)v, gen);

    if ( action < 0 )
      continue;
    if ( counts )
    { table_key_t key = (table_key_t)cl->predicate;
      uintptr_t c = (uintptr_t)lookupHTable(counts, key);

      if ( c == 0 )
	continue;			/* predicate update is added */
      if ( c > TBL_UPD_COALESCE )
      { action = TBL_UPD_PREDICATE;
	deleteHTable(counts, key);
      }
    }

    tbl_commit_update u = { .clause = cl, .action = action };
    addBuffer(updates, u, tbl_commit_update);
  }

  if ( counts )
    destroyHTable(counts);
}

/* Handle the committed updates while holding L_GENERATION, before
 * publishing gen: log them if other threads subscribed and, if there
 * are shared tables, keep them in `shared` for tbl_commit_shared(),
 * which we must call after publishing gen.  Clauses of overwritten log
 * entries are added to `overwritten`.
 */

#define handle_commit(gen, shared, overwritten) \
	LDFUNC(handle_commit, gen, shared, overwritten)
static void
handle_commit(DECL_LD gen_t gen, Buffer shared, Buffer overwritten)
{ bool log = GD->tabling.update_log.subscribers > 0;
  bool tables = !!GD->tabling.variant_table;

  if ( !log && !tables )
    return;

  tmp_buffer buf;
  initBuffer(&buf);
  commit_updates(gen, (Buffer)&buf);

  tbl_commit_update *u = baseBuffer(&buf, tbl_commit_update);
  tbl_commit_update *e = topBuffer(&buf, tbl_commit_update);
  for(; u<e; u++)
  { if ( log )
    { Clause old;

      if ( (old = tbl_log_update(u->clause, u->action, gen)) )
	addBuffer(overwritten, old, Clause);
    }
    if ( tables )
    { acquire_clause(u->clause);
      addBuffer(shared, *u, tbl_commit_update);
    }
  }
  discardBuffer(&buf);
}

static void
release_overwritten(Buffer b)
{ Clause *cp = baseBuffer(b, Clause);
  Clause *ep = topBuffer(b, Clause);

  for(; cp < ep; cp++)
    release_clause(*cp);
  discardBuffer(b);
}
#endif

/* Commit the transaction.  If there are shared tables, the committed
 * updates of tracked predicates are added to `shared` for
 * tbl_commit_shared().
 */

#define transaction_commit(shared) LDFUNC(transaction_commit, shared)
static bool
transaction_commit(DECL_LD Buffer shared)
{ if ( LD->transaction.clauses )
  { gen_t gen_commit;

    MCALL_CACHE_INVALIDATE();		/* clauses become visible */

    PL_LOCK(L_GENERATION);
    gen_commit = global_generation()+1;

    FOR_TABLE(LD->transaction.clauses, n, v)
    { Clause cl = val2ptr(n);
      tr_gen_t lgen = (tr_gen_t)v;

      if ( IS_ASSERT_GEN(lgen) )
      { if ( isoff(cl, CL_ERASED) )
	{ cl->generation.erased  = GEN_MAX;
	  MEMORY_RELEASE();
	  cl->generation.created = gen_commit;
	  DEBUG(MSG_COMMIT,
	      Sdprintf("Commit added clause %p for %s\n",
		       cl, predicateName(cl->predicate)));
	} else
	{ DEBUG(MSG_COMMIT,
		Sdprintf("Discarded in-transaction clause %p for %s\n",
			 cl, predicateName(cl->predicate)));
	  cl->generation.erased  = GEN_TR_ASSERT_ERASE;
	  MEMORY_RELEASE();
	  cl->generation.created = GEN_TR_ASSERT_ERASE;
	}
      } else if ( lgen == GEN_NESTED_RETRACT )
      { retract_clause_gen(cl, gen_commit);
      } else
      { DEBUG(MSG_COMMIT,
	      Sdprintf("Commit erased clause %p for %s\n",
		       cl, predicateName(cl->predicate)));
	retract_clause_gen(cl, gen_commit); /* first, see startMergeFacts() */
	ATOMIC_DEC(&cl->tr_erased_no);
      }
    }
#ifdef O_PLMT
    tmp_buffer overwritten;
    initBuffer(&overwritten);
    handle_commit(gen_commit, shared, (Buffer)&overwritten);
#else
    (void)shared;
#endif
    MEMORY_RELEASE();
    GD->_generation = gen_commit;
    PL_UNLOCK(L_GENERATION);
#ifdef O_PLMT
    release_overwritten((Buffer)&overwritten);
#endif

    FOR_TABLE(LD->transaction.clauses, n, v)
    { Clause cl = val2ptr(n);
      tr_gen_t lgen = (tr_gen_t)v;

      if ( !IS_ASSERT_GEN(lgen) )
	retract_clause(cl, cl->generation.erased);
    }

    set_modified(gen_commit);
    destroyHTablePW(LD->transaction.clauses);
    LD->transaction.clauses = NULL;
  }

  return true;
}

#define transaction_discard(_) LDFUNC(transaction_discard, _)
static bool
transaction_discard(DECL_LD)
{ int rc = true;

  if ( LD->transaction.clauses )
  { FOR_TABLE(LD->transaction.clauses, n, v)
    { Clause cl = val2ptr(n);
      tr_gen_t lgen = (tr_gen_t)v;
      Definition def = cl->predicate;
      atom_t action = 0;

      if ( IS_ASSERT_GEN(lgen) )
      { if ( isoff(cl, CL_ERASED) )
	{ cl->generation.erased  = GEN_TR_DISCARD_ASSERT;
	  MEMORY_RELEASE();
	  cl->generation.created = GEN_TR_DISCARD_ASSERT;
	  retract_clause(cl, cl->generation.created);
	  DEBUG(MSG_COMMIT,
		Sdprintf("Discarded asserted clause %p for %s\n",
			 cl, predicateName(cl->predicate)));
	  action = (lgen==GEN_ASSERTA ? ATOM_asserta : ATOM_assertz);
	} else
	{ cl->generation.erased  = GEN_TR_DISCARD_ASSERT_ERASE;
	  MEMORY_RELEASE();
	  cl->generation.created = GEN_TR_DISCARD_ASSERT_ERASE;
	  DEBUG(MSG_COMMIT,
		Sdprintf("Discarded asserted&retracted "
			 "clause %p for %s\n",
			 cl, predicateName(cl->predicate)));
	}
      } else if ( lgen == GEN_NESTED_RETRACT )
      { cl->generation.erased = LD->transaction.gen_max;
	action = ATOM_retract;
      } else
      { ATOMIC_DEC(&cl->tr_erased_no);
	action = ATOM_retract;
      }

      if ( def && def->events && action &&
	   !(LD->transaction.flags&TR_BULK) )
      { if ( !predicate_update_event(def, action, cl,
				     P_EVENT_ROLLBACK) )
	  rc = false;
      }
    };
    destroyHTablePW(LD->transaction.clauses);
    LD->transaction.clauses = NULL;
    if ( LD->transaction.predicates )
    { destroyHTablePW(LD->transaction.predicates);
      LD->transaction.predicates = NULL;
    }
  }
  finish_sources(true);

  return rc;
}

#define merge_clause_tables(into, from) LDFUNC(merge_clause_tables, into, from)
static void
merge_clause_tables(DECL_LD TablePW into, TablePW from)
{ FOR_TABLE(from, n, v)
  { Clause cl = val2ptr(n);
    tr_gen_t old = (tr_gen_t)addHTablePW(into, cl, v);

    if ( old == v )
      acquire_clause(cl);		/* new in outer table */
    else if ( v == GEN_NESTED_RETRACT && IS_ASSERT_GEN(old) )
    { /* The parent both asserted and erased this clause. Keep its
	 assertion entry and finish the local erase as for retract/1.
	 Otherwise discarding the parent restores the clause's lifetime
	 and a later transaction may see it when generations are reused. */
      retract_clause(cl, cl->generation.erased);
    }
    else
      updateHTablePW(into, cl, v);	/* already in outer table */
  };
}

#define merge_pred_tables(into, from) LDFUNC(merge_pred_tables, into, from)
static void
merge_pred_tables(DECL_LD TablePW into, TablePW from)
{ FOR_TABLE(from, n, v)
  { Definition def = val2ptr(n);
    tr_gen_t lgen = (tr_gen_t)v;
    tr_gen_t lgen0 = (tr_gen_t)lookupHTablePW(into, def);
    int oflags = VAL_GEN_FLAGS(lgen0);

    updateHTablePW(into, def, VAL_ADD_FLAGS(lgen, oflags));
  };
}


		 /*******************************
		 *	      UPDATES		*
		 *******************************/

typedef struct tr_update
{ Clause    clause;
  functor_t update;
} tr_update;

static gen_t
update_gen(const tr_update *u)
{ return u->update == FUNCTOR_erased1 ?
		u->clause->generation.erased :
		u->clause->generation.created;
}

static int
cmp_updates(const void *ptr1, const void *ptr2)
{ const tr_update *u1 = ptr1;
  const tr_update *u2 = ptr2;
  gen_t g1 = update_gen(u1);
  gen_t g2 = update_gen(u2);

  return g1 < g2 ? -1 : g1 > g2 ? 1 : 0;
}


#define transaction_updates(b) LDFUNC(transaction_updates, b)
static int
transaction_updates(DECL_LD Buffer b)
{ if ( LD->transaction.clauses )
  { FOR_TABLE(LD->transaction.clauses, n, v)
    { Clause cl = val2ptr(n);
      tr_gen_t lgen = (tr_gen_t)v;

      if ( IS_ASSERT_GEN(lgen) )
      { if ( isoff(cl, CL_ERASED) )
	{ tr_update u;
	  u.clause = cl;
	  if ( lgen == GEN_ASSERTA )
	    u.update = FUNCTOR_asserta1;
	  else
	    u.update = FUNCTOR_assertz1;
	  addBuffer(b, u, tr_update);
	}
      } else if ( !is_trie_clause(cl) )
      { tr_update u;
	u.clause = cl;
	u.update = FUNCTOR_erased1;
	addBuffer(b, u, tr_update);
      }
    };
    qsort(baseBuffer(b, void),
	  entriesBuffer(b, tr_update), sizeof(tr_update),
	  cmp_updates);
  }

  return true;
}


#define announce_updates(updates) LDFUNC(announce_updates, updates)
static bool
announce_updates(DECL_LD Buffer updates)
{ tr_update *u, *e;

  u = baseBuffer(updates, tr_update);
  e = topBuffer(updates, tr_update);

  for(; u<e; u++)
  { Definition def = u->clause->predicate;
    atom_t action = ( u->update == FUNCTOR_erased1 ? ATOM_retract
						   : nameFunctor(u->update) );

    if ( !predicate_update_event(def, action, u->clause, 0) )
      return false;
  }

  return true;
}


		 /*******************************
		 *	PROLOG CONNECTION	*
		 *******************************/

/* The start generation of a transaction pins the global view of its
 * goal: clause GC marks it for every dirty predicate (see
 * markPredicatesInEnvironments()).  A clause GC that read the global
 * generation before our store became visible may not see the store
 * when it marks.  We therefore store, execute a full barrier and read
 * the global generation again until it is unchanged, which pairs with
 * the barrier clause GC executes after reading the start generation.
 */

#define setTransactionStart(_) LDFUNC(setTransactionStart, _)
static void
setTransactionStart(DECL_LD)
{ gen_t gen;

  do
  { gen = global_generation();
    LD->transaction.gen_start = gen;
    MEMORY_BARRIER();
  } while ( gen != global_generation() );
}

/* (*) Inside a transaction, the update events of incremental and
 * monotonic dynamic predicates leave the shared tables alone (see
 * '$tbl_update_variant_table'/1): other threads cannot see the updates
 * and the transaction itself uses private tables for these predicates.
 * After the commit we invalidate the affected shared tables.  We do so
 * after resetting the transaction, such that the shared tables are not
 * recorded as part of the transaction.
 */

/* Suspended transactions.  These are linked from LD->transaction.suspended
 * and live on the C-stack.  Clause GC may run in another thread and
 * accesses the list.  Therefore we change the list and the current
 * transaction holding L_GENERATION.
 */

#define MAX_SUSPENDED 16

#define suspended_transactions(_) LDFUNC(suspended_transactions, _)
static int
suspended_transactions(DECL_LD)
{ int count = 0;

  for(struct tr_state *s = LD->transaction.suspended; s; s = s->suspended)
    count++;

  return count;
}

/* Start of the oldest active or suspended transaction or 0 */

gen_t
transaction_start(DECL_LD)
{ gen_t start = LD->transaction.generation ? LD->transaction.gen_start : 0;

  for(struct tr_state *s = LD->transaction.suspended; s; s = s->suspended)
    start = s->gen_start;

  return start;
}

/* Add the start and current generation of all transactions of ld */

void
transaction_access_gens(PL_local_data_t *ld, Buffer starts, Buffer gens)
{ PL_LOCK(L_GENERATION);
  for(struct tr_state *s = &ld->transaction; s; s = s->suspended)
  { if ( s->gen_start )
    { addBuffer(starts, s->gen_start, gen_t);
      addBuffer(gens, s->generation, gen_t);
    }
  }
  PL_UNLOCK(L_GENERATION);
}

/** '$suspend_transaction'(:Goal) is semidet.
 *
 * Run Goal as once/1 outside the current transaction.  Used for loading
 * files.  If we have too many suspended transactions, Goal simply runs
 * in the transaction.
 */

static
PRED_IMPL("$suspend_transaction", 1, suspend_transaction, PL_FA_TRANSPARENT)
{ PRED_LD

  if ( !LD->transaction.generation ||
       suspended_transactions() >= MAX_SUSPENDED )
    return callProlog(NULL, A1, PL_Q_PASS_EXCEPTION, NULL);

  struct tr_state saved = LD->transaction;

  PL_LOCK(L_GENERATION);
  memset(&LD->transaction, 0, sizeof(LD->transaction));
  LD->transaction.gen_base  = GEN_INFINITE;
  LD->transaction.suspended = &saved;
  PL_UNLOCK(L_GENERATION);

  int rc = callProlog(NULL, A1, PL_Q_PASS_EXCEPTION, NULL);

  PL_LOCK(L_GENERATION);
  LD->transaction = saved;
  PL_UNLOCK(L_GENERATION);

  return rc;
}

#define transaction(goal, constraint, lock, flags) LDFUNC(transaction, goal, constraint, lock, flags)
static int
transaction(DECL_LD term_t goal, term_t constraint, term_t lock, int flags)
{ int rc;
  buffer updates;

  initBuffer(&updates);

  if ( LD->transaction.generation )	/* nested transaction */
  { tr_stack parent = { .generation  = LD->transaction.generation,
			.gen_nest    = LD->transaction.gen_nest,
			.clauses     = LD->transaction.clauses,
			.predicates  = LD->transaction.predicates,
			.table_trail = LD->transaction.table_trail,
			.sources     = LD->transaction.sources,
			.parent      = LD->transaction.stack,
			.id          = LD->transaction.id,
			.flags       = LD->transaction.flags
		      };

    LD->transaction.clauses     = NULL;
    LD->transaction.predicates  = NULL;
    LD->transaction.id          = goal;
    LD->transaction.stack       = &parent;
    LD->transaction.gen_nest    = LD->transaction.generation;
    LD->transaction.flags       = flags;
    LD->transaction.table_trail = NULL;
    LD->transaction.sources     = NULL;
    rc = callProlog(NULL, goal, PL_Q_PASS_EXCEPTION, NULL);
    if ( rc && constraint )
      rc = callProlog(NULL, constraint, PL_Q_PASS_EXCEPTION, NULL);
    if ( rc && (flags&TR_TRANSACTION) )
    { if ( LD->transaction.table_trail )
      { if ( parent.table_trail )
	{ merge_tabling_trail(parent.table_trail, LD->transaction.table_trail);
	} else
	{ parent.table_trail = LD->transaction.table_trail;
	}
      }

      if ( LD->transaction.clauses )
      {	if ( parent.clauses )
	{ if ( (flags&TR_BULK) )
	  { transaction_updates(&updates);
	    if ( !announce_updates(&updates) )
	      goto nested_discard;
	  }
	  merge_clause_tables(parent.clauses, LD->transaction.clauses);
	  destroyHTablePW(LD->transaction.clauses);
	} else
	{ parent.clauses = LD->transaction.clauses;
	}
      }

      /* Finishing a local erase above can update the predicate table. */
      if ( LD->transaction.predicates )
      { if ( parent.predicates )
	{ merge_pred_tables(parent.predicates,
			    LD->transaction.predicates);
	  destroyHTablePW(LD->transaction.predicates);
	} else
	{ parent.predicates = LD->transaction.predicates;
	}
      }

      merge_sources(&parent, LD->transaction.sources);
    } else
    { nested_discard:
      rc = transaction_discard() && rc;
      rc = transaction_rollback_tables() && rc;
      LD->transaction.generation = parent.generation;
    }
    LD->transaction.gen_nest    = parent.gen_nest;
    LD->transaction.clauses     = parent.clauses;
    LD->transaction.predicates  = parent.predicates;
    LD->transaction.table_trail = parent.table_trail;
    LD->transaction.sources     = parent.sources;
    LD->transaction.stack       = parent.parent;
    LD->transaction.id          = parent.id;
    LD->transaction.flags	= parent.flags;
  } else
  {
#ifdef O_PLMT
    int tid = PL_thread_self();
    pl_mutex *mutex = NULL;
    if ( lock && !get_mutex(lock, &mutex, true) )
      return false;
#define TR_LOCK() PL_mutex_lock(mutex)
#define TR_UNLOCK() PL_mutex_unlock(mutex)
#else
    int tid = 1;			/* without threads we get -2 */
#define TR_LOCK() true
#define TR_UNLOCK() (void)0
#endif

    tmp_buffer shared;			/* updates for shared tables */
    initBuffer(&shared);

    setTransactionStart();
    int depth = suspended_transactions();	/* see "Loading files" */
    LD->transaction.gen_base   = GEN_TRANSACTION_BASE + tid*GEN_TRANSACTION_SIZE +
      (GEN_TRANSACTION_SIZE - (GEN_TRANSACTION_SIZE>>depth));
    LD->transaction.gen_max    = LD->transaction.gen_base +
      (GEN_TRANSACTION_SIZE>>(depth+1)) - 6;
    LD->transaction.generation = LD->transaction.gen_base;
    LD->transaction.id         = goal;
    LD->transaction.flags      = flags;
    rc = callProlog(NULL, goal, PL_Q_PASS_EXCEPTION, NULL);
    if ( rc && (flags&TR_TRANSACTION) )
    { int locked = false;
      if ( constraint )
      { if ( (rc=TR_LOCK()) )
	{ locked = true;
	  setTransactionStart();
	  rc = callProlog(NULL, constraint, PL_Q_PASS_EXCEPTION, NULL);
	}
      }
      if ( rc && (flags&TR_BULK) )
      { transaction_updates(&updates);
	rc = announce_updates(&updates);
      }
      if ( rc )
      { rc = ( transaction_commit_tables() &&
	       transaction_commit((Buffer)&shared) );
	if ( locked ) TR_UNLOCK();
      } else
      { if ( locked ) TR_UNLOCK();
	LD->transaction.generation = 0;	/* avoid recording the rollback */
	transaction_discard();
	transaction_rollback_tables();
      }
    } else
    { LD->transaction.generation = 0;  /* avoid recording the rollback */
      rc = transaction_discard() && rc;
      rc = transaction_rollback_tables() && rc;
    }
    LD->transaction.id         = 0;
    LD->transaction.generation = 0;
    finish_sources(false);		/* committed */
    LD->transaction.gen_max    = 0;
    LD->transaction.gen_base   = GEN_INFINITE;
    LD->transaction.gen_start  = 0;
    LD->transaction.flags      = 0;
#ifdef O_PLMT
    LD->tabling.update_log.tx_limit = 0;
    if ( mutex )
      put_mutex(mutex);
    if ( !isEmptyBuffer(&shared) &&			/* see (*) */
	 !tbl_commit_shared((Buffer)&shared) )
      rc = false;
#endif
    discardBuffer(&shared);
  }

  if ( (flags&TR_BULK) )
    discardBuffer(&updates);

  return rc;
}

static const PL_option_t transaction_options[] =
{ { ATOM_bulk,		 OPT_BOOL },
  { NULL_ATOM,		 0 }
};

static
PRED_IMPL("$transaction", 2, transaction, PL_FA_TRANSPARENT)
{ PRED_LD
  int flags = TR_TRANSACTION;
  int bulk = false;

  if ( !PL_scan_options(A2, 0, "transaction_option",
			transaction_options, &bulk) )
    return false;
  if ( bulk )
    flags |= TR_BULK;

  return transaction(A1, 0, 0, flags);
}

static
PRED_IMPL("$transaction", 3, transaction, PL_FA_TRANSPARENT)
{ PRED_LD

  return transaction(A1, A2, A3, TR_TRANSACTION);
}

static
PRED_IMPL("$snapshot", 1, snapshot, PL_FA_TRANSPARENT)
{ PRED_LD

  return transaction(A1, 0, 0, TR_SNAPSHOT);
}

static
PRED_IMPL("current_transaction", 1, current_transaction, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  tr_stack *stack;
  term_t id0, id;
  Module m0 = contextModule(environment_frame);

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { if ( !LD->transaction.id )
	return false;
      id0 = LD->transaction.id;
      stack = LD->transaction.stack;
      break;
    }
    case FRG_REDO:
    { stack = CTX_PTR;
      id0 = stack->id;
      break;
    }
    default:
      return true;
  }

  id = PL_new_term_ref();
  Mark(fli_context->mark);
  for(;;)
  { Module m = NULL;
    int rc;

    if ( !PL_strip_module(id0, &m, id) )
      return false;
    if ( m == m0 )
      rc = PL_unify(A1, id);
    else
      rc = PL_unify(A1, id0);

    if ( rc )
    { if ( stack )
	ForeignRedoPtr(stack);
      else
	return true;
    }
    Undo(fli_context->mark);

    if ( stack )
    { id0 = stack->id;
      stack = stack->parent;
    } else
      return false;
  }
}

#define add_update(cl, action, tail, head, tmp) LDFUNC(add_update, cl, action, tail, head, tmp)
static bool
add_update(DECL_LD Clause cl, functor_t action,
	   term_t tail, term_t head, term_t tmp)
{ return ( PL_put_clref(tmp, cl) &&
	   PL_cons_functor(tmp, action, tmp) &&
	   PL_unify_list(tail, head, tail) &&
	   PL_unify(head, tmp)
	 );
}

static
PRED_IMPL("transaction_updates", 1, transaction_updates, 0)
{ PRED_LD

  if ( !LD->transaction.generation )
    return false;			/* error? */

  if ( LD->transaction.clauses )
  { tmp_buffer buf;
    tr_update *u, *e;
    term_t tail = PL_copy_term_ref(A1);
    term_t head = PL_new_term_ref();
    term_t tmp  = PL_new_term_ref();
    int rc = true;

    initBuffer(&buf);
    transaction_updates((Buffer)&buf);
    u = baseBuffer(&buf, tr_update);
    e = topBuffer(&buf, tr_update);

    for(; u<e; u++)
    { if ( !add_update(u->clause, u->update, tail, head, tmp) )
      { rc = false;
	break;
      }
    }
    discardBuffer(&buf);

    return rc && PL_unify_nil(tail);
  } else
  { return PL_unify_nil(A1);
  }
}

#ifdef O_DEBUG
static
PRED_IMPL("pred_generations", 1, pred_generations, PL_FA_TRANSPARENT)
{ PRED_LD
  Procedure proc;

  if ( get_procedure(A1, &proc, 0, GP_NAMEARITY) )
  { Definition def = getProcDefinition(proc);
    gen_t gen = current_generation(def);
    ClauseRef c;

    Sdprintf("Clauses for %s at %s (gen_start = %s)\n",
	     predicateName(def), generationName(gen),
	     generationName(LD->transaction.gen_start));

    acquire_def(def);
    for(c = def->impl.clauses.first_clause; c; c = c->next)
    { Clause cl = c->value.clause;

      Sdprintf("  %s %p %s..%s%s\n",
	       visibleClause(cl, gen) ? "V" : "i",
	       cl,
	       generationName(cl->generation.created),
	       generationName(cl->generation.erased),
	       ison(cl, CL_ERASED) ? " (erased)" : "");
    }
    release_def(def);

    return true;
  }

  return false;
}
#endif


#define META PL_FA_TRANSPARENT
#define NDET PL_FA_NONDETERMINISTIC

BeginPredDefs(transaction)
  PRED_DEF("$transaction",        2, transaction,         META)
  PRED_DEF("$transaction",        3, transaction,         META)
  PRED_DEF("$snapshot",           1, snapshot,            META)
  PRED_DEF("$suspend_transaction", 1, suspend_transaction, META)
  PRED_DEF("current_transaction", 1, current_transaction, NDET|META)
  PRED_DEF("transaction_updates", 1, transaction_updates, 0)
#ifdef O_DEBUG
  PRED_DEF("pred_generations",    1, pred_generations,    META)
#endif
EndPredDefs
