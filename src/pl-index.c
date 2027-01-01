/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1985-2025, University of Amsterdam
			      VU University Amsterdam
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

#include "pl-index.h"
#include "pl-qlf.h"
#include "pl-comp.h"
#include "pl-rsort.h"
#include "pl-util.h"
#include "pl-proc.h"
#include "os/pl-prologflag.h"
#include "pl-fli.h"
#include "pl-wam.h"
#include <math.h>

#undef LD
#define LD LOCAL_LD

		 /*******************************
		 *           FEATURES           *
		 *******************************/

#define O_INDEX_QUICK_TEST 1
/* O_INDEX_STATIC is defined in pl-index.h */

		 /*******************************
		 *	     PARAMETERS		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
  - MAX_LOOKAHEAD (pl-index.h)
    Maximum number of clauses we look ahead on indexed clauses for an
    alternative clause. If the choice is committed this is lost effort,
    if it reaches the end of the clause list without finding one the
    call is deterministic.
  - MIN_SPEEDUP
    Do not create an index if the speedup is less
  - MAX_VAR_FRAC
    Do not create an index if the fraction of clauses with a variable
    in the target position exceeds this threshold.
  - MIN_CLAUSES_FOR_INDEX (pl-index.h)
    Create an index if there are more than this number of clauses
  - MIN_SPEEDUP_RATIO
    Need at least this ratio of #clauses/speedup for creating an index
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define MIN_SPEEDUP           (GD->clause_index.min_speedup)
#define MAX_VAR_FRAC          (GD->clause_index.max_var_fraction)
#define MIN_SPEEDUP_RATIO     (GD->clause_index.min_speedup_ratio)


		 /*******************************
		 *	       TYPES		*
		 *******************************/

static const struct clause_index dead_index = {0}; /* 0 for MSVC broken C11 */
#define DEAD_INDEX   ((ClauseIndex)(&dead_index))
#define ISDEADCI(ci) ((ci) == DEAD_INDEX)
/* Dead, or invalid and waiting for retireIndex() */
#define UNUSABLECI(ci) (ISDEADCI(ci) || (ci)->invalid)

typedef struct hash_hints
{ float		speedup;		/* Expected speedup */
  unsigned	list : 1;		/* Use a list per key */
  unsigned	ln_buckets : 5;		/* Lg2 of #buckets to use */
  iarg_t	args[MAX_MULTI_INDEX];	/* Hash these arguments */
} hash_hints;

typedef struct index_context
{ gen_t		generation;		/* Current generation */
  Definition	predicate;		/* Current predicate */
  ClauseChoice	chp;			/* Clause choice point */
  int		depth;			/* current depth (0..) */
  iarg_t	position[MAXINDEXDEPTH+1]; /* Keep track of argument position */
} index_context, *IndexContext;

#if USE_LD_MACROS
#define	bestHash(av, ac, clist, better_than, hints, ctx) \
	LDFUNC(bestHash, av, ac, clist, better_than, hints, ctx)
#define	setClauseChoice(cref, ctx) \
	LDFUNC(setClauseChoice, cref, ctx)
#define	first_clause_guarded(argv, argc, clist, ctx) \
	LDFUNC(first_clause_guarded, argv, argc, clist, ctx)
#define find_multi_argument_hash(ac, clist, args, ke, inst, ninst, bthan, \
				 hints, ctx) \
	LDFUNC(find_multi_argument_hash, ac, clist, args, ke, inst, ninst, \
	       bthan, hints, ctx)
#define erased_args_unindexable(argc, clist, ci, ctx) \
	LDFUNC(erased_args_unindexable, argc, clist, ci, ctx)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool	bestHash(Word av, size_t ac, ClauseList clist,
			 ClauseIndex better_than, hash_hints *hints,
			 IndexContext ctx);
static ClauseIndex hashDefinition(ClauseList clist, hash_hints *h,
				  IndexContext ctx);
static void	replaceIndex(Definition def, ClauseList cl,
			     ClauseIndex *cip, ClauseIndex ci);
static void	deleteIndexP(Definition def, ClauseList cl, ClauseIndex *cip);
static void	deleteIndex(Definition def, ClauseList cl, ClauseIndex ci);
static void	retireIndex(Definition def, ClauseList cl, ClauseIndex ci);
static void	start_index_fill(Definition def);
static void	done_index_fill(Definition def);
static void	insertIndex(Definition def, ClauseList clist, ClauseIndex ci);
static void	setClauseChoice(ClauseRef cref, const IndexContext ctx);
static bool	addClauseToIndex(ClauseIndex ci, Clause cl, ClauseRef where);
static void	addClauseToListIndexes(Definition def, ClauseList cl,
				       Clause clause, ClauseRef where);
static void	insertIntoSparseList(ClauseRef cref,
				     ClauseRef *headp, ClauseRef *tailp,
				     ClauseRef where);
static HOT ClauseRef first_clause_guarded(const Word argv, size_t argc,
				      ClauseList clist,
				      const IndexContext ctx);
static Code	skipToTerm(Clause clause, const iarg_t *position,
			   ssize_t *in_hvoid);
static void	unalloc_index_array(void *p);
static void	wait_for_index(ClauseIndex ci, ClauseList clist,
			       IndexContext ctx);
static void	completed_index(ClauseIndex ci);
static bool	realize_clause_index(ClauseIndex ci);
static ClauseIndex fill_clause_index(ClauseIndex ci, ClauseList clist,
				     IndexContext ctx);
static bool	find_multi_argument_hash(iarg_t ac, ClauseList clist,
					 arg_info *args, bool keep_erased,
					 iarg_t *inst, int ninst,
					 ClauseIndex better_than,
					 hash_hints *hints, IndexContext ctx);
static bool	erased_args_unindexable(size_t argc, ClauseList clist,
					ClauseIndex ci, IndexContext ctx);
static bool	set_candidate_indexes(Definition def, ClauseList clist,
				      int max, bool lock);
#undef LDFUNC_DECLARATIONS

/* We are reloading static code */
#define STATIC_RELOADING(pred) (LD->reload.generation && \
				isoff(pred, P_DYNAMIC))

/* True if we do not need to check the generation.  See also
   cref_matches() in pl-index.h */
#define is_clean_predicate(def) is_clean_definition(def)

/* Map  a word  to  a hash  bucket offset.   This  now uses  Fibonacci
   hashing.  See https://en.wikipedia.org/wiki/Hash_function

   Possibly we should store the shift with the ClauseIndex?
 */

static inline unsigned int
hashIndex(word key, unsigned int buckets)
{ const int  key_bits = sizeof(key)*8;
  const word fib64 = 0x9E3779B97F4A7C15LL;
  const int  shift = key_bits-MSB(buckets);

  key >>= CELL_VAL_SHIFT;		/* consecutive values step by 1 */
  key ^= key >> shift;
  return (unsigned int) ((fib64*key) >> shift);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compute the index in the hash-array from   a machine word and the number
of buckets. This used to be simple, but now that our tag bits are on the
left side, simply masking will put most things on the same hash-entry as
it is very common for all clauses of   a predicate to have the same type
of object. Hence, we now use exclusive or of the real value part and the
tag-bits.

NOTE: this function must be kept  consistent with argKey() in pl-comp.c!
NOTE: This function returns 0 on non-indexable   fields, which is why we
guarantee that the value is non-0 for indexable values.
NOTE: Indirects should not collide  with   functor_t  to  allow for deep
indexing.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static inline bool
canIndex(word w)
{ for(;;)
  { switch(tag(w))
    { case TAG_VAR:
      case TAG_ATTVAR:
	return false;
      case TAG_REFERENCE:
	w = *unRef(w);
	continue;
      default:
	return true;
    }
  }
}

static inline word
indexOfWord(word w)
{ for(;;)
  { switch(tag(w))
    { case TAG_VAR:
      case TAG_ATTVAR:
	return 0;
      case TAG_ATOM:
	break;				/* atom_t */
      case TAG_INTEGER:
	if ( likely(isInlineInt(w)) )
	  break;
#if O_BIGNUM
	return bignum_index(addressIndirect(w));
#else
	assert(0);
#endif
      case TAG_STRING:		/* TODO: Only consider part of a long string */
      case TAG_FLOAT:
      { Word p = addressIndirect(w);
	size_t n = wsizeofInd(*p);

	return murmur_key(p+1, n*sizeof(*p));
      }
      case TAG_COMPOUND:
	w = *valPtr(w);			/* functor_t */
	break;
      case TAG_REFERENCE:
	w = *unRef(w);
	continue;
    }

    return w;
  }
}

word				/* non-inlined version used in tabling */
index_of_word(word w)
{ return indexOfWord(w);
}

word
getIndexOfTerm(DECL_LD term_t t)
{ word w = *valTermRef(t);

  return indexOfWord(w);
}


#define	next_clause_unindexed(ctx) \
	LDFUNC(next_clause_unindexed, ctx)

static ClauseRef
next_clause_unindexed(DECL_LD const IndexContext ctx)
{
#if O_INDEX_STATIC
  if ( is_clean_predicate(ctx->predicate) )
  { ClauseRef cref = ctx->chp->cref;
    if ( cref )
    { ctx->chp->key = 0;
      ctx->chp->cref = cref->next;
    }
    return cref;
  } else
#endif
  { for(ClauseRef cref=ctx->chp->cref; cref; cref = cref->next)
    { if ( visibleClauseCNT(cref->value.clause, ctx->generation) )
      { ctx->chp->key = 0;
	setClauseChoice(cref->next, ctx);
	return cref;
      }
    }
    return NULL;
  }
}

#define next_clause_primary_index(ctx) \
	LDFUNC(next_clause_primary_index, ctx)

static inline ClauseRef
next_clause_primary_index(DECL_LD const IndexContext ctx)
{ word key = ctx->chp->key;

#if O_INDEX_STATIC
  if ( is_clean_predicate(ctx->predicate) )
  { ClauseRef next;
    ClauseRef cref = matching_clause(ctx->chp->cref, key, &next);

    if ( cref )
      ctx->chp->cref = next;
    return cref;
  } else
#endif /*O_INDEX_STATIC*/
  { for(ClauseRef cref = ctx->chp->cref; cref; cref = cref->next)
    { if ( cref_matches(cref, key) &&
	   visibleClauseCNT(cref->value.clause, ctx->generation))
      { ClauseRef result = cref;
	int maxsearch = MAX_LOOKAHEAD;

	for( cref = cref->next; cref; cref = cref->next )
	{ if ( cref_matches(cref, key) )
	  { if ( visibleClauseCNT(cref->value.clause, ctx->generation) )
	    { ctx->chp->cref = cref;
	      return result;
	    }
	  }
	  if ( --maxsearch == 0 )
	  { setClauseChoice(cref, ctx);
	    return result;
	  }
	}
	ctx->chp->cref = NULL;

	return result;
      }
    }
  }

  return NULL;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
nextClauseFromBucket()

If we search for a functor there  are   two  options: we have a list for
this functor, in which case we can use   this or we don't. In the latter
case we must still perform the traditional   search as clauses without a
key may match.

(*) We gave up indexed search due to  exceeding depth. We should set key
to  0  to  avoid  using  the    first   argument  key  in  nextClause().
Alternatively we'd have to  reset  the   argv  to  the  appropriate deep
argument inside nextClause, but  unfortunately  we   do  not  know which
argument we are processing.

TBD: Keep a flag telling whether there are non-indexable clauses.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define nextClauseFromList(ci, argv, ctx) \
	LDFUNC(nextClauseFromList, ci, argv, ctx)

static ClauseRef
nextClauseFromList(DECL_LD ClauseIndex ci, Word argv, IndexContext ctx)
{ word key = ctx->chp->key;

  DEBUG(MSG_INDEX_FIND, Sdprintf("Searching for %s\n", keyName(key)));
  DEBUG(0, assert(ci->is_list));
  DEBUG(0, assert(ci->args[1] == 0));

  for(ClauseRef cref = ctx->chp->cref; cref; cref = cref->next)
  { if ( cref->d.key == key )
    { ClauseList cl = &cref->value.clauses;

      DEBUG(MSG_INDEX_DEEP, Sdprintf("Deep index for %s\n", keyName(key)));

      if ( isFunctor(cref->d.key) && ctx->depth < MAXINDEXDEPTH )
      { iarg_t an = ci->args[0]-1;
	Word a = argv+an;
	Functor at;
	size_t argc;

	deRef(a);
	DEBUG(0, assert(isTerm(*a)));
	at = valueTerm(*a);
	argv = at->arguments;
	argc = arityFunctor(at->definition);

	ctx->position[ctx->depth++] = an;
	ctx->position[ctx->depth]   = END_INDEX_POS;

	DEBUG(MSG_INDEX_DEEP,
	      Sdprintf("Recursive index for %s at level %d\n",
		       keyName(cref->d.key), ctx->depth));
	return first_clause_guarded(argv, argc, cl, ctx);
      }

      ctx->chp->key = 0;		/* See (*) */
      ctx->chp->cref = cl->first_clause;
      return next_clause_unindexed(ctx);
    }
  }

  if ( key )
  { ctx->chp->key = 0;
    DEBUG(MSG_INDEX_FIND, Sdprintf("Not found; trying variables\n"));
    for(ClauseRef cref = ctx->chp->cref; cref; cref = cref->next)
    { if ( !cref->d.key )
      { ClauseList cl = &cref->value.clauses;
	ctx->chp->cref = cl->first_clause;
	return next_clause_unindexed(ctx);
      }
    }
  } else
  { DEBUG(MSG_INDEX_FIND, Sdprintf("Not found\n"));
  }

  return NULL;
}

#define nextClauseFromBucket(ci, argv, ctx) \
	LDFUNC(nextClauseFromBucket, ci, argv, ctx)

static ClauseRef
nextClauseFromBucket(DECL_LD ClauseIndex ci, Word argv, IndexContext ctx)
{ if ( unlikely(ci->is_list) )
    return nextClauseFromList(ci, argv, ctx);

  return next_clause_primary_index(ctx);
}

/* Make sure the ClauseChoice contains a pointer to a clause that
   is still visible in generation.  This garantees that the clause will
   not be destroyed. Note that we do not have to perform the full
   visibility test, just avoid we end up at a clause reference that
   is free for CGC.
*/

static inline void
setClauseChoice(DECL_LD ClauseRef cref, const IndexContext ctx)
{
#if O_INDEX_STATIC
  if ( !is_clean_predicate(ctx->predicate) )
#endif
  { while ( cref &&
	    !visibleClauseCNT(cref->value.clause, ctx->generation) )
      cref = cref->next;
  }

  ctx->chp->cref = cref;
}


static inline word
join_multi_arg_keys(const word *key, unsigned int len)
{ word k = MurmurHashAligned2(key, sizeof(word)*len, MURMUR_SEED);
  return clean_index_key(k);
}

static inline word
indexKeyFromArgv(ClauseIndex ci, Word argv)
{ if ( likely(ci->args[1] == 0) )
  { return indexOfWord(argv[ci->args[0]-1]);
  } else
  { word key[MAX_MULTI_INDEX];
    unsigned int harg;

    for(harg=0; ci->args[harg]; harg++)
    { if ( !(key[harg] = indexOfWord(argv[ci->args[harg]-1])) )
	return 0;
    }

    return join_multi_arg_keys(key, harg);
  }
}

#ifdef O_INDEX_QUICK_TEST
/* Perform  a  quick  test  whether  a virtual  clause  index  can  be
 * activated.
 *
 * is_var() is optimized on the fact  that in most cases a variable is
 * a  one-step  reference  and  this  function  is  mostly  called  on
 * variables.
 */

static inline bool
is_var(Word p)
{ if ( likely(isRef(*p)) )
    p = unRef(*p);

  for(;;)
  { if ( canBind(*p) )
      return true;
    if ( unlikely(isRef(*p)) )
      p = unRef(*p);
    else
      return false;
  }
}

static inline bool
is_satifies_index(const ClauseIndex ci, const Word argv)
{ iarg_t a0 = ci->args[0];

  if ( a0 == 0 || is_var(&argv[a0-1]) )
    return false;		/* DEAD_INDEX and var first arg */

  for(int i=1; i<MAX_MULTI_INDEX && (a0=ci->args[i]); i++)
  { if ( is_var(&argv[a0-1]) )
      return false;
  }
  return true;
}
#else
#define is_satifies_index(ci,argv) true
#endif


#if defined(O_DEBUG) || defined(O_MAINTENANCE)
static char *
iargsName(const iarg_t args[MAX_MULTI_INDEX], char *buf)
{ static char sbuf[64];
  char *s;
  int i;

  if ( !buf )
    buf = sbuf;

  s = buf;
  *s++ = '[';
  for(i=0; args[i]; i++)
  { if ( i > 0 )
      *s++ = ',';
    Ssprintf(s, "%d", args[i]);
    s += strlen(s);
  }
  *s++ = ']';
  *s = EOS;

  return buf;
}
#endif

/* Given an index  with speedup for nclauses, should  we always accept
 * this or should we see whether there might be a better one?
 *
 * Reliance on  `MIN_CLAUSES_FOR_INDEX` seems  dubious as this  is not
 * about using the simple primary index or not.  It also seems dubious
 * to use `MIN_SPEEDUP_RATIO` rather than simply `MIN_SPEEDUP`.
 *
 * In  most cases  it seems  we should  explore all  options and  then
 * decide.
 */

static inline bool
consider_better_index(float speedup, unsigned int nclauses)
{ return ( nclauses > MIN_CLAUSES_FOR_INDEX &&
	   (float)nclauses/speedup > MIN_SPEEDUP_RATIO );
}

static ClauseIndex
existing_hash(ClauseIndex *cip, const Word argv, Word keyp)
{ for(; *cip; cip++)
  { ClauseIndex ci = *cip;
    word k;

    if ( ci->entries || is_satifies_index(ci, argv) )
    { if ( (k=indexKeyFromArgv(ci, argv)) )
      { *keyp = k;
	return ci;
      }
    }
  }

  return NULL;
}

/* Add a new index  to the clause list if it provides  a speedup of at
 * least `min_speedup`.  This is called if the best index is "poor" or
 * linear primary  clause index scanning  does not work  because there
 * are too many clauses or the argument is not instantiated.
 *
 * We  call  bestHash()  to  find  the  best  possible  index.   Next,
 * hashDefinition() first checks whether this index already exists and
 * creates it otherwise.
 *
 * @param better_than is an optional clause index.  When present
 * we are trying to improve on that index.
 * @return:
 *   - CI_RETRY
 *     Someone invalidated the index while we were building it or
 *     waiting for a thread to complete it.
 *   - NULL
 *     There is no better index possible
 *   - A ClauseIndex
 *     All went fine
 */

#define CI_RETRY ((ClauseIndex)1)

#define	createIndex(av, ac, clist, better_than, ctx) \
	LDFUNC(createIndex, av, ac, clist, better_than, ctx)

static ClauseIndex
createIndex(DECL_LD Word argv, size_t argc, const ClauseList clist,
	    ClauseIndex better_than, IndexContext ctx)
{ hash_hints hints;

  if ( bestHash(argv, argc, clist, better_than, &hints, ctx) )
  { ClauseIndex ci;

    if ( (ci=hashDefinition(clist, &hints, ctx)) )
    { while ( ci->incomplete )
	wait_for_index(ci, clist, ctx);
      MEMORY_ACQUIRE();			/* sync with completed_index() */
      if ( ci->invalid )
	return CI_RETRY;

      return ci;
    }

    return CI_RETRY;
  }

  return NULL;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
firstClause() finds the first applicable   clause  and leave information
for finding the next clause in chp.

TBD:
  - non-indexable predicates must use a different supervisor
  - Predicates needing reindexing should use a different supervisor
  - When to select best table?
  - When to ignore the best and try again?
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
An erased clause that is still in the clause list is visible to goals
of an older generation: a goal that started before the clause was
erased and all goals of a transaction or snapshot that started before.
We call this an old goal.  An old goal finds the clause if it scans the
clause list or uses an index that was created before the clause was
erased.  An index that is created later is filled from the clauses that
are not erased and thus misses clauses the old goal must see.  The same
holds for concluding that a predicate has no clauses from the number of
clauses that are not erased.

  - sees_erased() tells whether a goal may see an erased clause of the
    predicate.  It compares the generation of the goal to
    `def->last_erased`, see setLastErased() in pl-proc.c.
  - An index that is created for a goal that does not see erased
    clauses is filled as before.  If erased clauses are skipped, the
    index records `def->last_erased` in `ci->skipped_erased`.  An old
    goal only uses such an index if index_covers().
  - If the old goal cannot use the index, the index is replaced by one
    that also holds the erased clauses (`ci->keeps_erased`).  This is
    the index we would have if it was created before these clauses
    were erased.  It is assessed and dimensioned for all clauses in the
    clause list.  This is only done for a plain index at the outermost
    level of a dynamic predicate, see fill_erased_clause().  In all
    other cases the old goal scans the clause list.
  - Old goals keep their assessments of the arguments apart from those
    of the other goals, see erased_arg_info().  They are reset where the
    assessments of the other goals are.  If they show that the argument
    of an index cannot be indexed when the erased clauses are included,
    the index is left to the other goals and the old goal tries the
    next index, or creates one on another argument.

A clause that is both created and erased inside a running transaction
has generations that are local to this transaction.  It is only visible
to goals of this transaction that are older than the erase, i.e., goals
that started before the erase and search for their first clause after
it.  `ci->skipped_tr` tells that such a clause is not in the index.  We
do not know when it was erased and thus only use the index for goals of
the current transaction generation.

`ci->good_from` replaces the `good` flag of an index.  A goal uses the
index without any further test if its generation is not older.  It is
GOOD_NEVER until the index is complete and if we should look for a
better one, GOOD_ALWAYS if no clause was skipped and otherwise the
generation from which no goal sees a skipped clause.  Generations are
compared as signed integers, which makes goals in a transaction older
than any generation except for GOOD_ALWAYS.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define GOOD_ALWAYS	INT64_MIN
#define GOOD_NEVER	INT64_MAX

/* An index is published before it is filled, and goals that take the fast
 * path do not test `incomplete`.  fill_clause_index() therefore sets
 * good_from last, with release semantics, and goals read it with acquire
 * semantics before they read the index.  The atomic access also keeps
 * good_from whole on 32-bit systems; compilers without the GCC atomics use
 * an atomic read-modify-write.
 */

static inline int64_t
index_good_from(const struct clause_index *ci)
{
#ifdef __GNUC__
  return __atomic_load_n(&ci->good_from, __ATOMIC_ACQUIRE);
#else
  return ATOMIC_ADD((int64_t *)&ci->good_from, 0);
#endif
}

static inline void
set_index_good_from(ClauseIndex ci, int64_t good_from)
{
#ifdef __GNUC__
  __atomic_store_n(&ci->good_from, good_from, __ATOMIC_RELEASE);
#else
  int64_t old;

  do
  { old = ci->good_from;		/* the swap checks it */
  } while( !COMPARE_AND_SWAP_INT64(&ci->good_from, old, good_from) );
#endif
}

#define sees_erased(ctx) LDFUNC(sees_erased, ctx)
static inline bool
sees_erased(DECL_LD const IndexContext ctx)
{ gen_t gen = ctx->generation;

  if ( unlikely(gen >= GEN_TRANSACTION_BASE) )
  { if ( gen < LD->transaction.generation ) /* older than our last change */
      return true;
    gen = LD->transaction.gen_start;
  }

  return gen < ctx->predicate->last_erased;
}

/* True if an index that is created for this goal must hold the erased
 * clauses that are still in the clause list.
 */

#define index_keeps_erased(ctx) LDFUNC(index_keeps_erased, ctx)
static inline bool
index_keeps_erased(DECL_LD const IndexContext ctx)
{ return ( ctx->depth == 0 &&
	   ison(ctx->predicate, P_DYNAMIC) &&
	   sees_erased(ctx) );
}

/* The number of clauses arguments are assessed for */

static inline size_t
assessed_clauses(const ClauseList clist, bool keep_erased)
{ if ( unlikely(keep_erased) )
    return clist->number_of_clauses + clist->erased_clauses;

  return clist->number_of_clauses;
}

/* Old goals that see erased clauses assess arguments for an index that
 * holds all clauses in the clause list.  They keep these assessments in
 * `def->erased_args`, apart from those of the other goals, so neither
 * kind of goal uses or replaces the assessments of the other.  The
 * array is allocated when an old goal first assesses an argument.
 */

static arg_info *
erased_arg_info(Definition def)
{ if ( !def->erased_args )
  { size_t bytes = sizeof(arg_info)*def->functor->arity;
    arg_info *ai = allocHeapOrHalt(bytes);

    memset(ai, 0, bytes);
    if ( !COMPARE_AND_SWAP_PTR(&def->erased_args, NULL, ai) )
      freeHeap(ai, bytes);
  }

  return def->erased_args;
}

static void
clear_erased_assessments(Definition def)
{ arg_info *ea = def->erased_args;

  if ( ea )
  { size_t arity = def->functor->arity;

    for(size_t i=0; i<arity; i++)
      ea[i].assessed = false;
  }
}

/* The number of clauses `ci` was assessed for */

static inline size_t
indexed_clauses(const ClauseIndex ci, const ClauseList clist)
{ if ( unlikely(ci->keeps_erased) )
    return clist->number_of_clauses + clist->erased_clauses;

  return clist->number_of_clauses;
}

/* True if the goal sees no clause of a clause list in which all
 * clauses are erased.  The functions that erase a clause update
 * `def->last_erased` and the number of erased clauses before they
 * decrement the number of clauses.
 */

#define no_visible_clause(clist, ctx) LDFUNC(no_visible_clause, clist, ctx)
static inline bool
no_visible_clause(DECL_LD const ClauseList clist, const IndexContext ctx)
{ MEMORY_ACQUIRE();			/* sync with setLastErased() */

  return likely(clist->erased_clauses == 0) || !sees_erased(ctx);
}

/* True if no clause that was skipped when filling `ci` is visible to
 * the goal.
 */

#define index_covers(ci, ctx) LDFUNC(index_covers, ci, ctx)
static inline bool
index_covers(DECL_LD const ClauseIndex ci, const IndexContext ctx)
{ if ( likely(!ci->skipped_erased && !ci->skipped_tr) )
  { return true;
  } else
  { gen_t gen = ctx->generation;

    if ( gen >= GEN_TRANSACTION_BASE )
    { if ( ci->skipped_tr && gen < LD->transaction.generation )
	return false;
      gen = LD->transaction.gen_start;
    }

    return gen >= ci->skipped_erased;
  }
}

/* For a goal that cannot use the index it found, see index_covers().
 * Kept apart so that the common path does not pay for them.
 */

#ifdef __GNUC__
#define SCAN_NOINLINE __attribute__((noinline))
#else
#define SCAN_NOINLINE
#endif

/* The indexes after `ci` in the current array of indexes, or NULL if
 * `ci` is not in this array.
 */

static COLD SCAN_NOINLINE ClauseIndex *
index_after(ClauseList clist, ClauseIndex ci)
{ ClauseIndex *cip;

  if ( (cip=clist->clause_indexes) )
  { for(; *cip; cip++)
    { if ( *cip == ci )
	return cip+1;
    }
  }

  return NULL;
}

/* Scan the clause list, as first_clause_guarded() does at its end */

#define first_clause_scan(argv, clist, ctx) \
	LDFUNC(first_clause_scan, argv, clist, ctx)

static COLD SCAN_NOINLINE ClauseRef
first_clause_scan(DECL_LD const Word argv, ClauseList clist,
		  const IndexContext ctx)
{ ClauseChoice chp = ctx->chp;

  chp->key  = indexOfWord(argv[clist->primary_index]);
  chp->cref = clist->first_clause;
  if ( chp->key )
    return next_clause_primary_index(ctx);
  else
    return next_clause_unindexed(ctx);
}

static ClauseRef
first_clause_guarded(DECL_LD const Word argv, size_t argc, ClauseList clist,
		     const IndexContext ctx)
{ ClauseRef cref;
  ClauseIndex *cip;
  ClauseChoice chp = ctx->chp;
  iarg_t pindex;
  word pkey;

  /* If `clist->unindexed`, no primary index is possible. */

  if ( clist->unindexed || argc == 0 )
  { chp->cref = clist->first_clause;
    return next_clause_unindexed(ctx);
  }

retry:
  cref = NULL;

  if ( unlikely(clist->number_of_clauses == 0) )
  { if ( no_visible_clause(clist, ctx) )
      return NULL;
				/* an old goal and only erased clauses: */
				/* do not scan them all in the fast path */
    pkey = indexOfWord(argv[clist->primary_index]);
    goto hashes;
  }

  pindex = clist->primary_index;
  pkey = indexOfWord(argv[pindex]);

  /* Fast path (#1386): at the outermost call, if the primary-index
   * argument is bound and the predicate is small, try the primary
   * index before probing candidate hash indexes.  This prevents a
   * candidate list index whose shallow key does not discriminate
   * (e.g. all clauses share the same functor at the hashed arg)
   * from preempting a deterministic primary dispatch.  When the
   * primary key does not discriminate (duplicate keys) or is not
   * available, we fall through to the hash lookup.
   */

  if ( pkey &&
       ctx->depth == 0 &&
       ( clist->number_of_clauses <= MIN_CLAUSES_FOR_INDEX ||
	 STATIC_RELOADING(ctx->predicate) ) )
  { chp->key  = pkey;
    chp->cref = clist->first_clause;
    cref = next_clause_primary_index(ctx);
    if ( !cref ||
	 !(chp->cref && chp->cref->d.key == pkey &&
	   cref->d.key == pkey) )
      return cref;
    /* else duplicate primary key: fall through to try hash */
  }

hashes:
  /* Deal with possible hashes */
  if ( (cip=clist->clause_indexes) )
  { ClauseIndex best_index;

  next_index:
    best_index = existing_hash(cip, argv, &chp->key);

    if ( best_index )
    { int64_t good_from = index_good_from(best_index);

      if ( unlikely((int64_t)ctx->generation < good_from) )
      { if ( good_from == GOOD_NEVER )
	{ if ( !clist->fixed_indexes &&
	       !STATIC_RELOADING(ctx->predicate) &&
	       consider_better_index(best_index->speedup,
				     indexed_clauses(best_index, clist)) )
	  { ClauseIndex ci;

	    DEBUG(MSG_JIT_POOR,
		  Sdprintf("Poor index %s of %s (trying to find better)\n",
			   iargsName(best_index->args, NULL),
			   predicateName(ctx->predicate)));

	    if ( (ci=createIndex(argv, argc, clist, best_index, ctx)) )
	    { if ( unlikely(ci == CI_RETRY) )
		goto retry;

	      chp->key = indexKeyFromArgv(ci, argv);
	      assert(chp->key);
	      best_index = ci;
	    }
	  }

	  if ( best_index->incomplete || best_index->invalid )
	  { wait_for_index(best_index, clist, ctx); /* see retireIndex() */
	    goto retry;
	  }
	  MEMORY_ACQUIRE();		/* sync with completed_index() */
	}

	if ( unlikely(!index_covers(best_index, ctx)) )
	{ if ( !best_index->keeps_erased &&
	       !best_index->is_list &&
	       index_keeps_erased(ctx) )
	  { if ( !erased_args_unindexable(argc, clist, best_index, ctx) )
	    { DEBUG(MSG_JIT,
		    Sdprintf("Index %s of %s lacks erased clauses; replacing\n",
			     iargsName(best_index->args, NULL),
			     predicateName(ctx->predicate)));
	      retireIndex(ctx->predicate, clist, best_index);
	      goto retry;		/* create one that has them */
	    }
	    if ( (cip=index_after(clist, best_index)) )
	      goto next_index;		/* try the next one */
	  }
	  return first_clause_scan(argv, clist, ctx);
	}
      }

      unsigned int hi = hashIndex(chp->key, best_index->buckets);
      const ClauseBucket bkt = &best_index->entries[hi];
				/* read once: an assert may reset it to 0 */
      word bkey = ((volatile const struct clause_bucket *)bkt)->key;
      if ( bkey && chp->key != bkey )
	return NULL;
      chp->cref = bkt->head;
      return nextClauseFromBucket(best_index, argv, ctx);
    }
  }

  chp->key = pkey;		/* existing_hash may have overwritten it */

  if ( clist->fixed_indexes )	/* set_candidate_indexes() has been run */
  { chp->cref = clist->first_clause;
    if ( chp->key )
      return next_clause_primary_index(ctx);
    else
      return next_clause_unindexed(ctx);
  }

  if ( isoff(ctx->predicate,
	     P_DYNAMIC|P_MULTIFILE|P_THREAD_LOCAL|P_FOREIGN) &&
       ctx->depth == 0 )
  { set_candidate_indexes(ctx->predicate, clist, 10, true);
    goto retry;
  }

  if ( !STATIC_RELOADING(ctx->predicate) )
  { ClauseIndex ci;

    if ( (ci=createIndex(argv, argc, clist, NULL, ctx)) )
    { if ( unlikely(ci == CI_RETRY) )
	goto retry;

      chp->key = indexKeyFromArgv(ci, argv);
      assert(chp->key);
      if ( likely(index_covers(ci, ctx)) )
      { unsigned int hi = hashIndex(chp->key, ci->buckets);

	chp->cref = ci->entries[hi].head;
	return nextClauseFromBucket(ci, argv, ctx);
      }
      chp->key = pkey;			/* filled for another goal */
    }
  }

  if ( cref )			/* from primary-first fast-path fallthrough */
    return cref;

  chp->cref = clist->first_clause;
  if ( chp->key )
    return next_clause_primary_index(ctx);
  else
    return next_clause_unindexed(ctx);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
first_clause_search() finds the first applicable clause and leaves
information for finding the next clause in chp.  The common cases for a
clean static predicate are handled by first_clause_static() in
pl-index.h; callers use firstClause() which tries that path first.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

ClauseRef
first_clause_search(DECL_LD Word argv, LocalFrame fr, Definition def,
		    ClauseChoice chp)
{ ClauseRef cref;
  index_context ctx =
    { .generation  = generationFrame(fr),
      .predicate   = def,
      .chp         = chp,
      .depth       = 0,
      .position[0] = END_INDEX_POS
    };

  if ( ison(def, P_DYNAMIC) )
    MEMORY_ACQUIRE();			/* sync with retract_clause() */
  acquire_def_lookup(def);
  cref = first_clause_guarded(argv,
			      def->functor->arity,
			      &def->impl.clauses,
			      &ctx);
#define CHK_STATIC_RELOADING() (LD->reload.generation && isoff(def, P_DYNAMIC))
  DEBUG(CHK_SECURE, assert(!cref || !chp->cref ||
			   visibleClause(chp->cref->value.clause,
					 generationFrame(fr)) ||
			   CHK_STATIC_RELOADING()));
  release_def(def);

  return cref;
}


ClauseRef
next_clause_search(DECL_LD const ClauseChoice chp, const Word argv,
		   const LocalFrame fr, const Definition def)
{ ClauseRef cref;

  (void)argv;				/* we want to use these later */

  MEMORY_ACQUIRE();
  acquire_def_lookup(def);
  index_context ctx;
  ctx.chp = chp;
  ctx.predicate = def;
  ctx.generation = generationFrame(fr);

  if ( !chp->key )			/* not indexed */
  { cref = next_clause_unindexed(&ctx);
  } else
  { cref = next_clause_primary_index(&ctx);
    if ( chp->cref )
      prefetch_clause(chp->cref);
  }
  release_def(def);

  DEBUG(CHK_SECURE,
	assert(!cref || !chp->cref ||
	       visibleClause(chp->cref->value.clause, ctx.generation)));

  return cref;
}


		 /*******************************
		 *	   HASH SUPPORT		*
		 *******************************/

static int
cmp_iarg(const void *p1, const void *p2)
{ const iarg_t *u1 = p1;
  const iarg_t *u2 = p2;

  return *u1 < *u2 ? -1 : *u1 > *u2 ? 1 : 0;
}

static void
canonicalHap(iarg_t *hap)
{ int i;

  for(i=0; i<MAX_MULTI_INDEX; i++)
  { if ( !hap[i] )
    { int j;

      for(j=i; j<MAX_MULTI_INDEX; j++)
	hap[j] = 0;
      break;
    }
  }

  qsort(hap, i, sizeof(*hap), cmp_iarg);
}


static void
copytpos(iarg_t *to, const iarg_t *from)
{ iarg_t p;

  do
  { *to++ = p = *from++;
  } while ( p != END_INDEX_POS );
}


static bool
realize_clause_index(ClauseIndex ci)
{ size_t bytes = sizeof(struct clause_bucket) * ci->buckets;
  ClauseBucket buckets = allocHeapOrHalt(bytes);
  memset(buckets, 0, bytes);
  bool rc = COMPARE_AND_SWAP_PTR(&ci->entries, NULL, buckets);
  if ( rc )
    ATOMIC_INC(&GD->statistics.indexes.created);
  return rc;
}

static ClauseIndex
newClauseIndexTable(hash_hints *hints, bool realised, IndexContext ctx)
{ ClauseIndex ci = allocHeapOrHalt(sizeof(struct clause_index));

  memset(ci, 0, sizeof(*ci));
  static_assertion(sizeof(ci->args) == sizeof(hints->args));
  memcpy(ci->args, hints->args, sizeof(ci->args));
  ci->buckets	 = 2<<hints->ln_buckets;
  ci->is_list	 = hints->list;
  ci->incomplete = true;
  ci->good_from	 = GOOD_NEVER;
  ci->speedup	 = hints->speedup;
  copytpos(ci->position, ctx->position);
  if ( realised )
    realize_clause_index(ci);

  return ci;
}


static void
freeClauseListRef(ClauseRef cref)
{ ClauseList cl = &cref->value.clauses;
  ClauseRef cr, next;

  deleteIndexes(NULL, cl, true);

  for(cr=cl->first_clause; cr; cr=next)
  { next = cr->next;
    lingerClauseRef(cr);
  }

  if ( cl->args )
  { assert(isFunctor(cref->d.key));

    freeHeap(cl->args, arityFunctor(cref->d.key)*sizeof(*cl->args));
  }
  freeHeap(cref, SIZEOF_CREF_LIST);
}


static void
vfree_clause_list_ref(void *cref)
{ freeClauseListRef(cref);
}


static void
lingerClauseListRef(Definition def, ClauseRef cref)
{ linger_always(&def->lingering, vfree_clause_list_ref, cref);
}


static void
unallocClauseIndexTableEntries(ClauseIndex ci)
{ ClauseBucket cb;
  int i;

  for(cb=ci->entries,i=ci->buckets; --i>=0; cb++)
  { ClauseRef cr, next;

    for(cr = cb->head; cr; cr = next)
    { next = cr->next;
      if ( ci->is_list )
	freeClauseListRef(cr);
      else
	lingerClauseRef(cr);
    }
  }

  freeHeap(ci->entries, ci->buckets * sizeof(struct clause_bucket));
}


void
unallocClauseIndexTable(ClauseIndex ci)
{ if ( ci->entries )
  { unallocClauseIndexTableEntries(ci);
    ATOMIC_INC(&GD->statistics.indexes.destroyed);
  }
  freeHeap(ci, sizeof(struct clause_index));
}


static ClauseRef
newClauseListRef(word key)
{ ClauseRef cref = allocHeapOrHalt(SIZEOF_CREF_LIST);

  memset(cref, 0, SIZEOF_CREF_LIST);
  cref->d.key = key;

  return cref;
}


static void
addToClauseList(ClauseRef cref, Clause clause, word key, ClauseRef where)
{ Definition def = clause->predicate;
  ClauseList cl = &cref->value.clauses;
  ClauseRef cr = newClauseRef(clause, key);

  if ( cl->first_clause )
  { if ( where == CL_END )
    { cl->last_clause->next = cr;
      cl->last_clause = cr;
    } else if ( where == CL_START )
    { cr->next = cl->first_clause;
      cl->first_clause = cr;
    } else
    { insertIntoSparseList(cr, &cl->first_clause, &cl->last_clause, where);
    }
    cl->number_of_clauses++;
  } else
  { cl->first_clause = cl->last_clause = cr;
    cl->number_of_clauses = 1;
  }

  addClauseToListIndexes(def, cl, clause, where);
}


static void
addClauseToListIndexes(Definition def, ClauseList cl, Clause clause,
		       ClauseRef where)
{ ClauseIndex *cip;

  if ( (cip=cl->clause_indexes) )
  { for(; *cip; cip++)
    { ClauseIndex ci = *cip;

      if ( UNUSABLECI(ci) || !ci->entries )
	continue;

      while ( ci->incomplete )
	wait_for_index(ci, cl, NULL);
      if ( ci->invalid )
	continue;

      if ( ci->size >= ci->resize_above ||
	   !addClauseToIndex(ci, clause, where) )
	deleteIndexP(def, cl, cip);
    }
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This linked list *headp *tailp is a sparse (filtered) list of the
clauses.  Insert cref into this list.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static inline void
insertIntoSparseList(ClauseRef cref,
		     ClauseRef *headp, ClauseRef *tailp,
		     ClauseRef where)
{ if ( !(*headp) )			/* readers walk buckets unlocked */
  { *tailp = cref;
    STORE_RELEASE(*headp, cref);
  } else if ( where == CL_END )
  { STORE_RELEASE((*tailp)->next, cref);
    *tailp = cref;
  } else if ( where == CL_START )
  { cref->next = *headp;
    STORE_RELEASE(*headp, cref);
  } else
  { Clause clause = cref->value.clause;
    ClauseRef pred_cref = clause->predicate->impl.clauses.first_clause;
    ClauseRef ci_cref = *headp;
    ClauseRef ci_prev = NULL;

    for(; pred_cref; pred_cref=pred_cref->next)
    { if ( pred_cref == where || ci_prev == *tailp )
      { if ( ci_cref == *headp )
	{ cref->next = *headp;
	  STORE_RELEASE(*headp, cref);
	} else if ( ci_prev == *tailp )
	{ STORE_RELEASE((*tailp)->next, cref);
	  *tailp = cref;
	} else
	{ cref->next = ci_cref;
	  STORE_RELEASE(ci_prev->next, cref);
	}

	return;
      }

      if ( pred_cref->value.clause == ci_cref->value.clause )
      { ci_prev = ci_cref;
	ci_cref = ci_cref->next;
      }
    }
  }
}



/* Add a clause reference to a bucket of a plain (not `is_list`) index */

static inline void
addClauseRefToBucket(ClauseBucket ch, ClauseRef cref, ClauseRef where)
{ word key = cref->d.key;

  if ( !ch->head )
    ch->key = key;
  else if ( ch->key != key )
    ch->key = 0;			/* collision */
  insertIntoSparseList(cref, &ch->head, &ch->tail, where);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Add a clause to a bucket.  There are some special cases:

  - If the key denotes a functor, create or extend a clause-list for
    this functor.
  - If the key is non-indexable, add the clause both to the bucket
    chain and to all functor clause-lists (*). The latter also implies
    that if we create a functor clause-list we must add all
    non-indexable clauses to it (**).

Return how many indexable entries have been added to the bucket.

The non-indexable clauses are added to an   entry with key=0. This entry
must be used if none of the indexes matches.

Where is one of
  - CL_START (asserta)
  - CL_END   (assertz)
  - The clause reference before which the clause must be inserted.
    This is used by reconsult.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int
addClauseBucket(ClauseBucket ch, Clause cl,
		word key, word arg1key, ClauseRef where, int is_list)
{ ClauseRef cr;

  if ( is_list )
  { ClauseRef cref;
    ClauseList vars = NULL;

    if ( key )
    { for(cref=ch->head; cref; cref=cref->next)
      { if ( cref->d.key == key )
	{ addToClauseList(cref, cl, arg1key, where);
	  DEBUG(MSG_INDEX_UPDATE,
		Sdprintf("Adding to existing %s\n", keyName(key)));
	  return 0;
	} else if ( !cref->d.key )
	{ vars = &cref->value.clauses;
	}
      }
    } else
    { for(cref=ch->head; cref; cref=cref->next)
      { if ( !cref->d.key )
	  vars = &cref->value.clauses;
	addToClauseList(cref, cl, arg1key, where);
      }
      if ( vars )
	return 0;
    }

    DEBUG(MSG_INDEX_UPDATE, Sdprintf("Adding new %s\n", keyName(key)));
    cr = newClauseListRef(key);
    if ( vars )				/* (**) */
    { for(cref=vars->first_clause; cref; cref=cref->next)
      { addToClauseList(cr, cref->value.clause, arg1key, CL_END);
	if ( ison(cref->value.clause, CL_ERASED) )	/* or do not add? */
	{ cr->value.clauses.number_of_clauses--;
	  cr->value.clauses.erased_clauses++;
	}
	DEBUG(MSG_INDEX_UPDATE, Sdprintf("Preparing var to clause-list for %s\n",
					 keyName(key)));
      }
      if ( cr->value.clauses.erased_clauses )
	ch->dirty++;
    }
    addToClauseList(cr, cl, arg1key, where);
  } else
  { addClauseRefToBucket(ch, newClauseRef(cl, key), where);
    return key ? 1 : 0;
  }

				/* doesn't matter where we insert */
  insertIntoSparseList(cr, &ch->head, &ch->tail, CL_START);

  return key ? 1 : 0;
}


static void
deleteClauseList(ClauseList cl, Clause clause)
{ ClauseRef cr, prev=NULL;

  for(cr=cl->first_clause; cr; prev=cr, cr=cr->next)
  { if ( cr->value.clause == clause )
    { if ( !prev )
      { cl->first_clause = cr->next;
	if ( !cr->next )
	  cl->last_clause = NULL;
      } else
      { prev->next = cr->next;
	if ( !cr->next )
	  cl->last_clause = prev;
      }

      cl->number_of_clauses--;
      return;
    }
  }

  assert(0);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
deleteClauseBucket() returns number of deleted   indexable  values. Note
that deleting with key=0  can  still   delete  indexable  values  if the
var-key is the only clause of an indexed clause-list.

TBD: We can delete clause-lists  that   are  indexable  but only contain
non-indexed clauses. This probably requires  us   to  keep  track of the
number of such clauses.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int
deleteClauseBucket(ClauseBucket ch, Clause clause, word key, int is_list)
{ ClauseRef prev = NULL;
  ClauseRef c;

  if ( is_list )
  { if ( key )
    { for(c = ch->head; c; prev = c, c = c->next)
      { if ( c->d.key == key )
	{ ClauseList cl = &c->value.clauses;

	  deleteClauseList(cl, clause);
	  if ( !cl->first_clause )
	    goto delete;		/* will return 1 */
	}
      }

      return 0;
    } else
    { int deleted = 0;

      for(c = ch->head; c;)
      { ClauseList cl = &c->value.clauses;

	deleteClauseList(cl, clause);
	if ( !cl->first_clause )
	{ ClauseRef d;

	  d = c;
	  c = c->next;
	  if ( !prev )
	  { ch->head = d->next;
	    if ( !d->next )
	      ch->tail = NULL;
	  } else
	  { prev->next = d->next;
	    if ( !d->next)
	      ch->tail = prev;
	  }
	  if ( d->d.key )
	    deleted++;
	  freeClauseListRef(d);
	  continue;
	}
	prev = c;
	c = c->next;
      }

      return deleted;
    }
  } else
  { for(c = ch->head; c; prev = c, c = c->next)
    { if ( c->value.clause == clause )
      {
      delete:
	if ( !prev )
	{ ch->head = c->next;
	  if ( !c->next )
	    ch->tail = NULL;
	} else
	{ prev->next = c->next;
	  if ( !c->next)
	    ch->tail = prev;
	}
	if ( is_list )
	  freeClauseListRef(c);
	else
	  lingerClauseRef(c);
	return 1;
      }
    }

    assert(0);
    return 0;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) The  clause  list   may   have   been   marked    as   "dirty"   by
deleteActiveClauseFromBucket()  even though  it  does  not  contain the
clause being deleted. We reset the count when we have finished scanning
the list to the number of erased clauses remaining in the list.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
gcClauseList(ClauseList clist, DirtyDefInfo ddi, gen_t start, Buffer tr_starts)
{ ClauseRef cref=clist->first_clause, prev = NULL;
  size_t left = 0;

  while(cref && clist->erased_clauses)
  { Clause cl = cref->value.clause;

    if ( ison(cl, CL_ERASED) )
    { if ( ddi_is_garbage(ddi, start, tr_starts, cl) )
      { ClauseRef c = cref;

	clist->erased_clauses--;

	cref = cref->next;
	if ( !prev )
	{ clist->first_clause = c->next;
	  if ( !c->next )
	    clist->last_clause = NULL;
	} else
	{ prev->next = c->next;
	  if ( c->next == NULL)
	    clist->last_clause = prev;
	}

	lingerClauseRef(c);
	continue;
      } else
      { left++;
      }
    }

    prev = cref;
    cref = cref->next;
  }

  clist->erased_clauses = left; /* see (*) */
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
gcClauseBucket() removes all erased clauses from  the bucket and returns
the number of indexable entries that have been removed from the bucket.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int
gcClauseBucket(Definition def, ClauseBucket ch,
	       unsigned int dirty, int is_list, DirtyDefInfo ddi,
	       gen_t start, Buffer tr_starts, Buffer agenda)
{ ClauseRef cref = ch->head, prev = NULL;
  int deleted = 0;

  while( cref && dirty )
  { if ( is_list )
    { ClauseList cl = &cref->value.clauses;

      if ( cl->erased_clauses )
      { gcClauseList(cl, ddi, start, tr_starts);
	if ( !cl->erased_clauses )
	  dirty--;

	if ( cl->first_clause == NULL )
	  goto delete;
	if ( cl->clause_indexes )	/* deep indexes */
	  addBuffer(agenda, cl, ClauseList);
      }
    } else
    { Clause cl = cref->value.clause;

      if ( ison(cl, CL_ERASED) && ddi_is_garbage(ddi, start, tr_starts, cl) )
      { ClauseRef c;

	dirty--;

      delete:
	c = cref;
	if ( cref->d.key )
	  deleted++;			/* only reduce size by indexed */

	cref = cref->next;
	if ( !prev )
	{ ch->head = c->next;
	  if ( !c->next )
	    ch->tail = NULL;
	} else
	{ prev->next = c->next;
	  if ( c->next == NULL)
	    ch->tail = prev;
	}

	if ( is_list )
	  lingerClauseListRef(def, c);
	else
	  lingerClauseRef(c);

	continue;
      }
    }

    prev = cref;
    cref = cref->next;
  }

  DEBUG(CHK_SECURE,
	{ if ( !is_list )
	  { for(cref=ch->head; cref; cref=cref->next)
	    { Clause cl = cref->value.clause;
	      assert( isoff(cl, CL_ERASED) ||
		      !ddi_is_garbage(ddi, start, tr_starts, cl)
		    );
	    }
	  }
	});

  ch->dirty = dirty;

  return deleted;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
See also deleteActiveClauseFromIndexes() comment
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
cleanClauseIndex(Definition def, ClauseList cl, ClauseIndex ci,
		 DirtyDefInfo ddi, gen_t start, Buffer tr_starts,
		 Buffer agenda)
{ if ( cl->number_of_clauses < ci->resize_below ||
       ( ci->keeps_erased &&		/* dimensioned for erased clauses */
	 ci->buckets > 64 &&
	 cl->number_of_clauses + cl->erased_clauses < ci->buckets/8 ) )
  { deleteIndex(def, cl, ci);
  } else
  { if ( ci->dirty )
    { ClauseBucket ch = ci->entries;
      int n = ci->buckets;

      for(; n; n--, ch++)
      { if ( ch->dirty )
	{ ci->size -= gcClauseBucket(def, ch, ch->dirty, ci->is_list,
				     ddi, start, tr_starts, agenda);
	  if ( !ch->dirty && --ci->dirty == 0 )
	    break;
	}
      }
    }

    assert((int)ci->size >= 0);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
cleanClauseIndexes() is called from cleanDefinition()   to remove clause
references erased before generation `active` from the indexes.  This
includes the indexes  of the clause lists  of list indexes (deep
indexing), which are processed using an agenda.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
cleanClauseIndexes(Definition def, ClauseList cl, DirtyDefInfo ddi,
		   gen_t start, Buffer tr_starts)
{ tmp_buffer agenda;

  if ( cl == &def->impl.clauses )	/* old goals counted the removed */
    clear_erased_assessments(def);	/* clauses */

  initBuffer(&agenda);
  for(;;)
  { ClauseIndex *cip;

    if ( (cip=cl->clause_indexes) )
    { for(; *cip; cip++)
      { ClauseIndex ci = *cip;

	if ( UNUSABLECI(ci) )
	  continue;
	cleanClauseIndex(def, cl, ci, ddi, start, tr_starts,
			 (Buffer)&agenda);
      }
    }
    if ( isEmptyBuffer(&agenda) )
      break;
    cl = popBuffer(&agenda, ClauseList);
  }
  discardBuffer(&agenda);
}


void
clearTriedIndexes(Definition def)
{ size_t arity = def->functor->arity;
  size_t i;

  for(i=0; i<arity; i++)
  { arg_info *ainfo = &def->impl.clauses.args[i];

    ainfo->assessed = false;
  }
  clear_erased_assessments(def);

  def->impl.clauses.jiti_tried = 0;
}


/* Reset the JIT  indexing decisions  cached on `def`.  Called from the
 * supervisor  machinery when  the  supervisor actually  changes: that
 * signals  that the  predicate's  clause shape  (number of  clauses,
 * dynamic/multifile flags, undef vs.  defined) has changed enough that
 * memoized  indexing  verdicts (per-arg  assessments,  primary-index
 * decision, `unindexed`/`fixed_indexes`) may  no longer be optimal.
 * The clause-index  tables themselves are kept;  they remain valid as
 * long as the clauses they reference are valid.
 */

void
reconsiderIndexes(Definition def)
{ ClauseList clist;

  if ( ison(def, P_FOREIGN) )
    return;

  clist = &def->impl.clauses;

  if ( clist->args )
  { size_t arity = def->functor->arity;

    for(size_t i=0; i<arity; i++)
      clist->args[i].assessed = false;
  }
  clear_erased_assessments(def);

  clist->jiti_tried       = 0;
  clist->pindex_verified  = false;
  clist->fixed_indexes    = false;
  clist->unindexed        = false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Clear the ->tried_index  vector  occasionally   for  dynamic  predicates
because evaluation may change. We  do  this   if  the  number of clauses
reaches the next  power  of  two.   We  use  P_SHRUNKPOW2  to inttroduce
histerases into the system, such that asserting/retracting around a pow2
boundery  does  not  lead  to  repeated    re-evaluation  of  the  index
capabilities.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
has_pow2_clauses(Definition def)
{ unsigned int nc = def->impl.clauses.number_of_clauses;

  return nc > 0 && 1<<MSB(nc) == nc;
}


static void
reconsider_index(Definition def)
{ if ( ison(def, P_DYNAMIC) )
  { if ( has_pow2_clauses(def) )
    { if ( ison(def, P_SHRUNKPOW2) )
      { clear(def, P_SHRUNKPOW2);
      } else
      { clearTriedIndexes(def);
      }
    }
  }
}


static void
shrunkpow2(Definition def)
{ if ( ison(def, P_DYNAMIC) )
  { if ( isoff(def, P_SHRUNKPOW2) && has_pow2_clauses(def) )
      set(def, P_SHRUNKPOW2);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
deleteActiveClauseFromBucket() maintains dirty  count   on  the  bucket,
which expresses the number of clause-references  in the chain that needs
updating. All clause-references are clause-lists   and thus we increment
the erased_clauses count thereof.  A clause list  may have indexes of its
own (deep indexing).  Such lists are pushed onto `agenda`, such that the
caller can update their indexes too.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
deleteActiveClauseFromBucket(ClauseBucket cb, word key, Buffer agenda)
{ if ( !key )
  { ClauseRef cref;

    for(cref=cb->head; cref; cref=cref->next)
    { ClauseList cl = &cref->value.clauses;

      if ( cl->erased_clauses++ == 0 )
	cb->dirty++;
      MEMORY_RELEASE();			/* see no_visible_clause() */
      cl->number_of_clauses--;
      if ( cl->clause_indexes )
	addBuffer(agenda, cl, ClauseList);
    }
  } else
  { ClauseRef cref;

    for(cref=cb->head; cref; cref=cref->next)
    { if ( cref->d.key == key )
      { ClauseList cl = &cref->value.clauses;

	if ( cl->erased_clauses++ == 0 )
	  cb->dirty++;
	MEMORY_RELEASE();		/* see no_visible_clause() */
	cl->number_of_clauses--;

#ifdef O_DEBUG
	if ( DEBUGGING(CHK_SECURE) )
	{ ClauseRef cr;
	  unsigned int erased = 0;
	  unsigned int count = 0;

	  for(cr=cl->first_clause; cr; cr=cr->next)
	  { if ( ison(cr->value.clause, CL_ERASED) )
	      erased++;
	    else
	      count++;
	  }

	  assert(erased == cl->erased_clauses);
	  assert(count  == cl->number_of_clauses);
	}
#endif
	if ( cl->clause_indexes )
	  addBuffer(agenda, cl, ClauseList);
	return;
      }
    }
    assert(0);
  }
}


static inline word
indexKeyFromClause(ClauseIndex ci, Clause cl, Code *end)
{ ssize_t h_void = 0;
  Code PC = skipToTerm(cl, ci->position, &h_void);

  if ( likely(ci->args[1] == 0) )
  { int arg = ci->args[0] - 1;
    word key;

    if ( arg > 0 )
      PC = skipArgs(PC, arg, &h_void);
    if ( end )
      *end = PC;
    if ( argKey(PC, 0, &key) )
      return key;
    return 0;
  } else
  { word key[MAX_MULTI_INDEX];
    int  pcarg = 1;
    int  harg;

    DEBUG(CHK_SECURE, if ( end ) *end = NULL);

    for(harg=0; ci->args[harg]; harg++)
    { if ( ci->args[harg] > pcarg )
	PC = skipArgs(PC, ci->args[harg]-pcarg, &h_void);
      pcarg = ci->args[harg];
      if ( !argKey(PC, 0, &key[harg]) )
	return 0;
    }

    return join_multi_arg_keys(key, harg);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Deal with deletion of an active  clause   from  the indexes. This clause
cannot really be deleted as it might  still   be  alive  for goals of an
older generation. The task of   this deleteActiveClauseFromIndex() is to
maintain administration that makes it  easy   to  actually  clean up the
index if this is need. The actual cleanup is done by cleanClauseIndex().

On the clause index, it maintains a   `dirty' that indicates how many of
the buckets contain erased clauses. Each  bucket maintains a dirty count
that indicates the number  of  references   to  erased  clauses  in that
bucket.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
deleteActiveClauseFromIndex(ClauseIndex ci, Clause cl, Buffer agenda)
{ word key = indexKeyFromClause(ci, cl, NULL);

  if ( key == 0 )			/* not indexed */
  { int i;
    ClauseBucket cb;

    for(i=ci->buckets, cb = ci->entries; --i>=0; cb++)
    { if ( cb->dirty == 0 )
	ci->dirty++;
      if ( ci->is_list )
	deleteActiveClauseFromBucket(cb, key, agenda);
      else
	cb->dirty++;
    }
    assert(ci->dirty == ci->buckets);
  } else
  { int hi = hashIndex(key, ci->buckets);
    ClauseBucket cb = &ci->entries[hi];

    if ( cb->dirty == 0 )
      ci->dirty++;
    if ( ci->is_list )
      deleteActiveClauseFromBucket(cb, key, agenda);
    else
      cb->dirty++;
    assert(cb->dirty>0);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
deleteActiveClauseFromIndexes() is called on a   retract  from a dynamic
predicate that is referenced or has too many clauses to justify a costly
update   of   its   clause   lists.    It     is    also   called   from
removeClausesPredicate(), which is called when reloading a source file.

For dynamic predicates, the predicate is  locked. L_PREDICATE is held if
def is static.

The clause lists of a list index may have indexes  of their own.  These
are updated as well, using an agenda rather than recursion.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
deleteActiveClauseFromListIndexes(Definition def, ClauseList clist,
				  Clause cl, Buffer agenda)
{ ClauseIndex *cip;

  if ( (cip=clist->clause_indexes) )
  { for(; *cip; cip++)
    { ClauseIndex ci = *cip;

      if ( UNUSABLECI(ci) || !ci->entries )
	continue;

      while( ci->incomplete )
	wait_for_index(ci, NULL, NULL);
      if ( ci->invalid )
	continue;

      if ( ison(def, P_DYNAMIC) )
      { if ( clist->number_of_clauses < ci->resize_below )
	{ DEBUG(MSG_JIT_DELINDEX,
		Sdprintf("Deleted index %d from %s (shrunk too much)\n",
			 (int)ci->args[0], predicateName(def)));
	  deleteIndexP(def, clist, cip);
	} else
	{ deleteActiveClauseFromIndex(ci, cl, agenda);
	}
      } else
      { deleteIndexP(def, clist, cip);
      }
    }
  }
}

void
deleteActiveClauseFromIndexes(Definition def, Clause cl)
{ ClauseList clist = &def->impl.clauses;
  tmp_buffer agenda;

  shrunkpow2(def);

  initBuffer(&agenda);
  for(;;)
  { deleteActiveClauseFromListIndexes(def, clist, cl, (Buffer)&agenda);
    if ( isEmptyBuffer(&agenda) )
      break;
    clist = popBuffer(&agenda, ClauseList);
  }
  discardBuffer(&agenda);
}



void
deleteIndexes(Definition def, ClauseList clist, bool isnew)
{ ClauseIndex *cip0;

  if ( isnew )
  { if ( (cip0=clist->clause_indexes) )
    { ClauseIndex *cip;

      for(cip = cip0; *cip; cip++)
      { ClauseIndex ci = *cip;

	if ( ISDEADCI(ci) )
	  continue;

	unallocClauseIndexTable(ci);
      }

      unalloc_index_array(cip0);
      clist->clause_indexes = NULL;
    }
  } else
  { if ( (cip0=clist->clause_indexes) )
    { ClauseIndex *cip;

      for(cip = cip0; *cip; cip++)
      { ClauseIndex ci = *cip;

	if ( ISDEADCI(ci) )
	  continue;
	deleteIndexP(def, clist, cip);
      }
    }
  }
}


/* Called when it is safe to reclaim all indexes.  I.e.,
   - When terminating and Prolog is stopped
   - If it is a thread-local definition and we cleanup the thread
   - If it is a temporary module that we are cleaning
*/

void
deleteIndexesDefinition(Definition def)
{ ClauseList clist = &def->impl.clauses;
  ClauseIndex *cip0;

  assert(GD->halt.cleaning != CLN_NORMAL ||
	 ison(def, P_LOCALISED) ||
	 !def->module ||
	 def->module->class == ATOM_temporary);

  if ( (cip0=clist->clause_indexes) )
  { clist->clause_indexes = NULL;
    for(ClauseIndex *cip = cip0; *cip; cip++)
    { ClauseIndex ci = *cip;

      if ( ISDEADCI(ci) )
	continue;

      unallocClauseIndexTable(ci);
    }

    freeHeap(cip0, 0);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Add a clause to an index.  If   the  clause cannot be indexed (typically
because it has a variable at the  argument location), the clause must be
added to all indexes.

ClauseIndex->size maintains the number of elements  in the list that are
indexed. This is needed for resizing the index.

TBD: Merge compound detection with skipToTerm()
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
addClauseToIndex(ClauseIndex ci, Clause cl, ClauseRef where)
{ Code pc = NULL;
  ClauseBucket ch = ci->entries;
  word arg1key = 0;

  if ( !ch )
    return true;

  word key = indexKeyFromClause(ci, cl, &pc);
  if ( ci->is_list )			/* find first argument key for term */
  { if ( key == 0 )
      return false;
    switch(decode(*pc))
    { case H_FUNCTOR:
      case H_LIST:
      case H_RFUNCTOR:
      case H_RLIST:
	pc = stepPC(pc);
	argKey(pc, 0, &arg1key);
    }
  }

  if ( key == 0 )			/* a non-indexable field */
  { int n = ci->buckets;

    for(; n; n--, ch++)
      addClauseBucket(ch, cl, key, arg1key, where, ci->is_list);
  } else
  { unsigned int hi = hashIndex(key, ci->buckets);

    DEBUG(MSG_INDEX_UPDATE, Sdprintf("Storing in bucket %d\n", hi));
    ci->size += addClauseBucket(&ch[hi], cl, key, arg1key, where, ci->is_list);
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
addClauseToIndexes() is called (only) by   assertProcedure(),  which has
the definition locked.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

int
addClauseToIndexes(Definition def, Clause clause, ClauseRef where)
{ addClauseToListIndexes(def, &def->impl.clauses, clause, where);
  reconsider_index(def);

  DEBUG(CHK_SECURE, checkDefinition(def));
  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Called from unlinkClause(), which is called for retracting a clause from
a dynamic predicate which is not  referenced   and  has  few clauses. In
other cases, deleteActiveClauseFromIndex() is called.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
delClauseFromIndex(Definition def, Clause cl)
{ ClauseIndex *cip;

  shrunkpow2(def);

  for(cip=def->impl.clauses.clause_indexes; *cip; cip++)
  { ClauseIndex ci = *cip;
    ClauseBucket ch;
    word key;

    if ( UNUSABLECI(ci) || !ci->entries )
      continue;

    ch  = ci->entries;
    key = indexKeyFromClause(ci, cl, NULL);

    if ( key == 0 )			/* a non-indexable field */
    { int n = ci->buckets;

      for(; n; n--, ch++)
	deleteClauseBucket(ch, cl, key, ci->is_list);
    } else
    { int hi = hashIndex(key, ci->buckets);

      ci->size -= deleteClauseBucket(&ch[hi], cl, key, ci->is_list);
    }
  }
}


static bool
index_in_clist(ClauseList clist, ClauseIndex ci)
{ ClauseIndex *cip;

  if ( (cip=clist->clause_indexes) )
  { for(; *cip; cip++)
    { if ( *cip == ci )
	return true;
    }
  }

  return false;
}

static void
wait_for_index(const ClauseIndex ci, ClauseList clist, IndexContext ctx)
{ if ( !ci->entries && !ci->invalid && ctx )
  { Definition def = ctx->predicate;
    bool mine = false;

    LOCKDEF(def);			/* as hashDefinition() */
    if ( !ci->entries && !ci->invalid )
    { if ( !index_in_clist(clist, ci) )
      { ci->invalid = true;		/* deleted: nobody will fill it */
	completed_index(ci);
      } else if ( realize_clause_index(ci) )
      { start_index_fill(def);
	mine = true;
      }
    }
    UNLOCKDEF(def);

    if ( mine )
    { ClauseIndex filled;

      DEBUG(MSG_JIT,
	    { char an[64];
	      Sdprintf("[%d] realising index %s for %s\n",
		       PL_thread_self(), iargsName(ci->args, an),
		       predicateName(def)); });

      filled = fill_clause_index(ci, clist, ctx);
      done_index_fill(def);
      if ( !filled )
      { retireIndex(def, clist, ci);
	completed_index(ci);
      }
      return;
    }
  }

#ifdef O_PLMT
  DEBUG(MSG_JIT, Sdprintf("[%d] waiting for index %p ...\n",
			  PL_thread_self(), ci));
  pthread_mutex_lock(&GD->thread.index.mutex);
  if ( ci->incomplete )
    pthread_cond_wait(&GD->thread.index.cond, &GD->thread.index.mutex);
  pthread_mutex_unlock(&GD->thread.index.mutex);
  DEBUG(MSG_JIT, Sdprintf("[%d] index %p %sready\n",
			  PL_thread_self(), ci, ci->incomplete ? "not " : ""));
#endif
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
hashDefinition() fills a new index from the clause list without holding
the predicate lock.  If a clause is added or erased while the list is
being scanned, the thread doing so cannot know whether the scan has seen
its change:

  - A clause that is linked while the scan runs and that is seen by the
    scan is added to the index by the scan and again by the thread that
    asserts it.
  - A clause that is marked erased while the scan runs and that is
    skipped by the scan is not in the index when the erasing thread
    updates the index for it.

Therefore `def->filling` counts the indexes of `def` that are being
filled and threads that add or erase a clause call waitIndexFills()
before they change the clause list or the erased flag.  These are
assertDefinition_(), retract_clause(), removeClausesPredicate() and
reconsultFinalizePredicate().  They hold the predicate lock, which is
also needed to start filling a new index, so
`def->filling` remains zero until they are done.  A thread that reads
zero must also see what the filling thread wrote into the index: the
decrement in done_index_fill() is a full barrier and waitIndexFills()
reads `def->filling` with acquire semantics.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
start_index_fill(Definition def)	/* def is locked */
{ ATOMIC_INC(&def->filling);
}

static void
done_index_fill(Definition def)
{
#ifdef O_PLMT
  pthread_mutex_lock(&GD->thread.index.mutex);
  ATOMIC_DEC(&def->filling);
  pthread_cond_broadcast(&GD->thread.index.cond);
  pthread_mutex_unlock(&GD->thread.index.mutex);
#else
  def->filling--;
#endif
}

void
waitForIndexFills(Definition def)	/* see waitIndexFills() */
{
#ifdef O_PLMT
  pthread_mutex_lock(&GD->thread.index.mutex);
  while( def->filling )
    pthread_cond_wait(&GD->thread.index.cond, &GD->thread.index.mutex);
  pthread_mutex_unlock(&GD->thread.index.mutex);
#else
  (void)def;
#endif
}

static void
completed_index(ClauseIndex ci)
{
#ifdef O_PLMT
  pthread_mutex_lock(&GD->thread.index.mutex);
  MEMORY_RELEASE();			/* publish the index and `invalid` */
  ci->incomplete = false;
  pthread_cond_broadcast(&GD->thread.index.cond);
  pthread_mutex_unlock(&GD->thread.index.mutex);
  DEBUG(MSG_JIT, Sdprintf("[%d] index %p completed\n",
			  PL_thread_self(), ci));
#else
  ci->incomplete = false;
#endif
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Create a hash-index on def  for  arg.   We  compute  the  hash unlocked,
checking at the end that nobody  messed   with  the clause list. If that
happened anyway, we retry. At the end,   we  lock the definition and add
the new index to the indexes of the predicate.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
fill_erased_clause() is called by fill_clause_index() for a clause that
is erased.

(*) The goal we fill the index for may see erased clauses.  We add the
clause and leave the index as if the clause was erased after the index
was created: the clause is in its bucket and the bucket is dirty.  A
clause without a key is in all buckets.  This is only done for a plain
index on a dynamic predicate, where clause GC cleans the index and all
threads that erase a clause wait for us, see waitIndexFills().  If
clause GC removes most of these clauses, cleanClauseIndex() deletes the
index.

(**) Otherwise the clause is skipped.  It was erased no later than
`def->last_erased`: this is set when a clause is marked erased and no
clause is marked while we fill.  See index_covers().  Goals that do not
see erased clauses use the index as they use any other index, see
`ci->good_from`.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct erased_fill
{ bool		skipped;		/* skipped an erased clause */
  bool		skipped_tr;		/* idem, erased in a transaction */
  unsigned int	kept;			/* # indexable clauses added */
} erased_fill;

static COLD void
fill_erased_clause(ClauseIndex ci, Clause cl, bool keep, erased_fill *ef)
{ if ( keep )				/* (*) */
  { word key = indexKeyFromClause(ci, cl, NULL);

    if ( key )
    { ClauseBucket cb = &ci->entries[hashIndex(key, ci->buckets)];
      unsigned int added = addClauseBucket(cb, cl, key, 0, CL_END, false);

      ci->size += added;
      ef->kept += added;
      if ( cb->dirty++ == 0 )
	ci->dirty++;
    } else
    { ClauseBucket cb = ci->entries;

      for(unsigned int n = ci->buckets; n; n--, cb++)
      { addClauseBucket(cb, cl, key, 0, CL_END, false);
	if ( cb->dirty++ == 0 )
	  ci->dirty++;
      }
    }
  } else if ( cl->generation.erased >= GEN_TRANSACTION_BASE )
  { ef->skipped_tr = true;		/* (**) */
  } else
  { ef->skipped = true;
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
fill_by_bucket() fills a plain index bucket by bucket.  Adding the
clauses in the order of the clause list scatters the clause references of
a bucket over the memory.  If there are many clauses with the same key,
enumerating them is dominated by cache misses that we cannot avoid by
prefetching because we must follow the list.  Here we allocate the clause
references for a bucket one after the other.

Returns false without changing the index if this is not worthwhile, there
is no memory or not all clauses are simply added to one bucket: erased
clauses and clauses without a key.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define FILL_BY_BUCKET_MIN 1024		/* min #clauses */

typedef struct fill_clause
{ Clause	clause;
  word		key;
} fill_clause;

static bool
fill_by_bucket(ClauseIndex ci, ClauseList clist)
{ size_t count = clist->number_of_clauses;
  size_t buckets = ci->buckets;
  size_t n = 0;

  if ( ci->is_list || count < FILL_BY_BUCKET_MIN || count < buckets*2 )
    return false;

  fill_clause *todo = malloc(count*2*sizeof(*todo));
  size_t *offset = calloc(buckets+1, sizeof(*offset));
  if ( !todo || !offset )
    goto failed;

  for(ClauseRef cref = clist->first_clause; cref; cref = cref->next)
  { Clause cl = cref->value.clause;
    word key;

    if ( n == count || ison(cl, CL_ERASED) ||
	 !(key=indexKeyFromClause(ci, cl, NULL)) )
      goto failed;
    acquire_clause(cl);			/* it is in our cache now */
    todo[n].clause = cl;
    todo[n].key    = key;
    n++;
    offset[hashIndex(key, ci->buckets)+1]++;
  }

  for(size_t i=1; i<=buckets; i++)
    offset[i] += offset[i-1];

  fill_clause *sorted = todo+count;
  for(size_t i=0; i<n; i++)
    sorted[offset[hashIndex(todo[i].key, ci->buckets)]++] = todo[i];

  for(size_t i=0; i<n; i++)
  { word key = sorted[i].key;
    ClauseBucket ch = &ci->entries[hashIndex(key, ci->buckets)];
    ClauseRef cref = allocHeapOrHalt(SIZEOF_CREF_CLAUSE);

    cref->next         = NULL;
    cref->d.key        = key;
    cref->value.clause = sorted[i].clause;
    addClauseRefToBucket(ch, cref, CL_END);
  }
  ci->size += (unsigned int)n;

  free(offset);
  free(todo);
  return true;

failed:
  while( n > 0 )			/* still referenced from clist */
    release_clause(todo[--n].clause);
  free(offset);
  free(todo);
  return false;
}

static ClauseIndex
fill_clause_index(ClauseIndex ci, ClauseList clist, IndexContext ctx)
{ GET_LD
  erased_fill erased = {0};
  bool keep_erased = ( !ci->is_list && index_keeps_erased(ctx) );
  ClauseRef cref = fill_by_bucket(ci, clist) ? NULL : clist->first_clause;

  for(; cref; cref = cref->next)
  { Clause cl = cref->value.clause;

    if ( isoff(cl, CL_ERASED) )
    { if ( !addClauseToIndex(ci, cl, CL_END) )
      { ci->invalid = true;		/* caller retires, then completes */
	return NULL;
      }
    } else
    { fill_erased_clause(ci, cl, keep_erased, &erased);
    }
  }

  ci->keeps_erased = keep_erased;
  ci->skipped_erased = erased.skipped ? ctx->predicate->last_erased : 0;
  ci->skipped_tr = erased.skipped_tr;
  ci->resize_above = ci->size*2;
  ci->resize_below = (ci->size-erased.kept)/4;

  completed_index(ci);
  if ( !consider_better_index(ci->speedup, indexed_clauses(ci, clist)) )
  { if ( ci->skipped_erased )
      set_index_good_from(ci, (int64_t)ci->skipped_erased);
    else if ( erased.skipped_tr )
      set_index_good_from(ci, 1);	/* not for goals in a transaction */
    else
      set_index_good_from(ci, GOOD_ALWAYS);
  }

  return ci;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
fill_clause_index() fails if a clause cannot be added to the index.  The
index is then `invalid` and must be removed from the predicate.  As for
any change to the array of indexes, this requires the predicate lock.
The thread that filled the index can only take this lock after it called
done_index_fill(), as a thread that holds the lock may be waiting for
us in waitIndexFills().  The index is marked complete only after it is
removed.  A goal that finds it incomplete waits and looks again.  A
goal that finds it complete and invalid looked at the old array of
indexes and looks again.  Threads that update the indexes hold the
predicate lock and skip an invalid index without waiting for it, as
completing it needs their lock.  retireIndex() does nothing if the
index was already removed.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
retireIndex(Definition def, ClauseList clist, ClauseIndex ci)
{ ClauseIndex *cip;

  LOCKDEF(def);
  if ( (cip=clist->clause_indexes) )
  { for(; *cip; cip++)
    { if ( *cip == ci )
      { deleteIndexP(def, clist, cip);
	break;
      }
    }
  }
  UNLOCKDEF(def);
}

static ClauseIndex
hashDefinition(ClauseList clist, hash_hints *hints, IndexContext ctx)
{ ClauseIndex ci;
  ClauseIndex *cip;

  DEBUG(MSG_JIT, Sdprintf("[%d] hashDefinition(%s, %s, %d) (%s)\n",
			  PL_thread_self(),
			  predicateName(ctx->predicate),
			  iargsName(hints->args, NULL), 2<<hints->ln_buckets,
			  hints->list ? "lists" : "clauses"));

#if defined(O_PLMT) && defined(O_DEBUG)
{ GET_LD
  assert(LD->thread.info->access.predicate == ctx->predicate);
}
#endif

  canonicalHap(hints->args);
  LOCKDEF(ctx->predicate);
  if ( (cip=clist->clause_indexes) )
  { for(; *cip; cip++)
    { ClauseIndex cio = *cip;

      if ( ISDEADCI(cio) )
	continue;

      if ( memcmp(cio->args, hints->args, sizeof(cio->args)) == 0 )
      { UNLOCKDEF(ctx->predicate);
	DEBUG(MSG_JIT, Sdprintf("[%d] already created\n", PL_thread_self()));
	return cio;
      }
    }
  }
  ci = newClauseIndexTable(hints, true, ctx);
  insertIndex(ctx->predicate, clist, ci);
  start_index_fill(ctx->predicate);
  UNLOCKDEF(ctx->predicate);

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Adding a pause here used to create a window where other threads could
mark clauses as erased (CL_ERASED), such that they were not added to the
just-created index while retract_clause() updated this index for them.
See the test_cgc_1 test case in tests/GC/test_cgc_1.pl.  This window is
closed by waitIndexFills(), which is called by all functions that erase
a clause.

  usleep(1000);
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  if ( !fill_clause_index(ci, clist, ctx) )
  { done_index_fill(ctx->predicate);
    retireIndex(ctx->predicate, clist, ci);
    completed_index(ci);
    return NULL;
  }
  done_index_fill(ctx->predicate);

  return ci;
}


/* create a copy of an array of clause indexes, optionally inserting
 * `add` ordered by `speedup`.
 */

static ClauseIndex *
copyIndex(ClauseIndex *org, ClauseIndex add)
{ ClauseIndex *ncip;
  int size = add ? 1 : 0;

  if ( org )
  { ClauseIndex *cip;

    for(cip=org; *cip; cip++)
    { ClauseIndex ci = *cip;
      if ( !ISDEADCI(ci) )
	size++;
    }
  }

  if ( size )
  { ClauseIndex *ncipo;

    ncipo = ncip = allocHeapOrHalt((size+1)*sizeof(*ncip));
    if ( org )
    { ClauseIndex *cip;

      for(cip=org; *cip; cip++)
      { ClauseIndex ci = *cip;
	if ( !ISDEADCI(ci) )
	{ if ( add && add->speedup >= ci->speedup )
	  { *ncipo++ = add;
	    add = NULL;
	  }
	  *ncipo++ = ci;
	}
      }
    }
    if ( add )
      *ncipo++ = add;
    assert(ncipo-ncip == size);
    *ncipo = NULL;
  } else
    ncip = NULL;

  return ncip;
}


static int
cmp_indexes(const void *p1, const void *p2)
{ const ClauseIndex* const cip1 = p1;
  const ClauseIndex* const cip2 = p2;
  const ClauseIndex ci1 = *cip1;
  const ClauseIndex ci2 = *cip2;

  if ( ISDEADCI(ci1) )
  { if ( ISDEADCI(ci2) )
      return 0;
    return 1;
  } else if ( ISDEADCI(ci2) )
    return -1;

  return ci1->speedup < ci2->speedup ?  1 :
	 ci1->speedup > ci2->speedup ? -1 : 0;
}


static void
sortIndexes(ClauseIndex *cip)
{ if ( cip )
  { int i;

    for(i=0; cip[i]; i++)
      ;

    qsort(cip, i, sizeof(*cip), cmp_indexes);
  }
}


static bool
isSortedIndexes(ClauseIndex *cip)
{ if ( cip )
  { float speedup = (float)PLMAXINT;

    for( ; *cip; cip++)
    { ClauseIndex ci = *cip;

      if ( ISDEADCI(ci) )
	continue;
      if ( speedup < ci->speedup )
	return false;
      speedup = ci->speedup;
    }
  }

  return true;
}


static void
unalloc_index_array(void *p)
{ freeHeap(p, 0);
}

static void
setIndexes(Definition def, ClauseList cl, ClauseIndex *cip)
{ ClauseIndex *cipo = cl->clause_indexes;

  MEMORY_BARRIER();
  cl->clause_indexes = cip;
  if ( cipo )
    linger_always(&def->lingering, unalloc_index_array, cipo);
}


/* Caller must have the predicate locked */

static void
unalloc_ci(void *p)
{ DEBUG(MSG_JIT, Sdprintf("unallocClauseIndexTable(%p)\n", p));
  unallocClauseIndexTable(p);
}

static void				/* definition must be locked */
replaceIndex(Definition def, ClauseList cl, ClauseIndex *cip, ClauseIndex ci)
{ ClauseIndex old = *cip;

  *cip = ci;
  DEBUG(MSG_JIT, Sdprintf("[%d] replaceIndex(%s) %p-->%p (gen=%lld)\n",
			  PL_thread_self(),
			  predicateName(def),
			  old, ci, global_generation()));

  if ( !ISDEADCI(old) )
  { int i;
					/* delete corresponding assessments */
    for(i=0; i<MAX_MULTI_INDEX; i++)
    { unsigned int a;

      if ( (a=old->args[i]) )
      { arg_info *ai = &cl->args[a-1];

	ai->assessed = false;
	if ( cl == &def->impl.clauses && def->erased_args )
	  def->erased_args[a-1].assessed = false;
      }
    }

    linger_always(&def->lingering, unalloc_ci, old);
  }

  if ( !isSortedIndexes(cl->clause_indexes) )
  { cip = copyIndex(cl->clause_indexes, NULL);
    sortIndexes(cip);
    setIndexes(def, cl, cip);
  }
}


static void
deleteIndexP(Definition def, ClauseList cl, ClauseIndex *cip)
{ replaceIndex(def, cl, cip, DEAD_INDEX);
}


static void
deleteIndex(Definition def, ClauseList clist, ClauseIndex ci)
{ ClauseIndex *cip;

  if ( (cip=clist->clause_indexes) )
  { for(; *cip; cip++)
    { if ( *cip == ci )
      { deleteIndexP(def, clist, cip);
	return;
      }
    }
  }

  assert(0);
}

/* Insert ci into clist->clause_indexes.  This is called while holding
 * LOCKDEF(def).
 */

static ClauseIndex
next_clause_index(ClauseIndex *cip)
{ for(; *cip; cip++)
  { ClauseIndex ci = *cip;
    if ( !ISDEADCI(ci) )
      return ci;
  }

  return NULL;
}

static void
insertIndex(Definition def, ClauseList clist, ClauseIndex add)
{ ClauseIndex *ocip;

  if ( (ocip=clist->clause_indexes) )
  { ClauseIndex prev = NULL;
    for(ClauseIndex *cip = ocip; *cip; cip++)
    { ClauseIndex ci = *cip;

      if ( ISDEADCI(ci) )
      { ClauseIndex next = next_clause_index(cip+1);
	if ( (!prev || prev->speedup >= add->speedup) &&
	     (!next || next->speedup <= add->speedup) )
	{ *cip = add;
	  return;
	}
      } else
      { prev = ci;
      }
    }

    DEBUG(0, assert(isSortedIndexes(ocip)));
    ClauseIndex *ncip = copyIndex(ocip, add);
    setIndexes(def, clist, ncip);
  } else
  { ClauseIndex *cip = allocHeapOrHalt(2*sizeof(*cip));

    cip[0] = add;
    cip[1] = NULL;
    clist->clause_indexes = cip;
  }
}


#if defined(O_MAINTENANCE) || defined(O_DEBUG)

		 /*******************************
		 *	     CHECKING		*
		 *******************************/

int
checkClauseIndexSizes(Definition def, int nindexable)
{ ClauseIndex *cip;
  int rc = true;

  if ( (cip=def->impl.clauses.clause_indexes) )
  { for( ; *cip; cip++ )
    { ClauseIndex ci = *cip;

      if ( UNUSABLECI(ci) || ci->incomplete )
	continue;

      if ( ci->size != nindexable )
      { Sdprintf("%s has inconsistent clause index->size",
		 predicateName(def));
	rc = false;
      }
    }
  }

  return rc;
}


void
checkClauseIndexes(Definition def)
{ ClauseIndex *cip;

  if ( (cip=def->impl.clauses.clause_indexes)  )
  {
#if O_PLMT
    GET_LD
#endif

    for(; *cip; cip++ )
    { ClauseIndex ci = *cip;
      unsigned int i;
      ClauseBucket cb;
      unsigned int ci_dirty = 0;	/* # dirty buckets */
      unsigned int ci_size = 0;		/* # indexable values in table */

      if ( UNUSABLECI(ci) )
	continue;
      if ( ci->incomplete )		/* building async; stats may be wrong */
	continue;

      for(i=0,cb=ci->entries; i<ci->buckets; i++,cb++)
      { ClauseRef cref;
	unsigned int dirty = 0;
	Definition old;

	acquire_def2(def, old);
	for(cref=cb->head; cref; cref=cref->next)
	{ if ( cref->d.key )
	    ci_size++;

	  if ( ci->is_list )
	  { ClauseList cl = &cref->value.clauses;
	    ClauseRef cr;
	    unsigned int erased = 0;
	    unsigned int count = 0;

	    for(cr=cl->first_clause; cr; cr=cr->next)
	    { if ( ison(cr->value.clause, CL_ERASED) )
		erased++;
	      else
		count++;
	    }
	    assert(erased == cl->erased_clauses);
	    assert(count  == cl->number_of_clauses);
	    if ( erased )
	      dirty++;
	  } else
	  { Clause clause = cref->value.clause;

	    if ( ison(clause, CL_ERASED) )
	      dirty++;
	  }
	}
	release_def2(def, old);

	assert(cb->dirty == dirty);
	if ( cb->dirty )
	  ci_dirty++;
      }

      assert(ci->dirty == ci_dirty);
      assert(ci->size  == ci_size);
    }
  }
}



void
listIndexGenerations(Definition def, gen_t gen)
{ ClauseIndex *cip;

  if ( (cip=def->impl.clauses.clause_indexes) )
  { GET_LD

    for(; *cip; cip++)
    { ClauseIndex ci = *cip;
      unsigned int i;

      if ( ISDEADCI(ci) )
	continue;

      Sdprintf("\nHash %sindex for %s (%d dirty)\n",
	       ci->is_list ? "list-" : "", iargsName(ci->args, NULL), ci->dirty);

      for(i=0; i<ci->buckets; i++)
      { ClauseRef cref;

	if ( !ci->entries[i].head &&
	     !ci->entries[i].dirty )
	  continue;

	Sdprintf("\nEntries at i = %d, dirty = %d:\n",
		 i, ci->entries[i].dirty);

	acquire_def(def);
	for(cref=ci->entries[i].head; cref; cref=cref->next)
	{ if ( ci->is_list )
	  { ClauseList cl = &cref->value.clauses;
	    ClauseRef cr;

	    Sdprintf("List count=%d, erased=%d (%s)\n",
		     cl->number_of_clauses, cl->erased_clauses,
		     keyName(cref->d.key));

	    for(cr=cl->first_clause; cr; cr=cr->next)
	    { Clause clause = cr->value.clause;

	      Sdprintf("  %p: [%2d] %8s-%10s%s%s\n",
		       clause,
		       clauseNo(clause, 0),
		       generationName(clause->generation.created),
		       generationName(clause->generation.erased),
		       ison(clause, CL_ERASED) ? " erased" : "",
		       visibleClause(clause, gen) ? " v" : " X");
	    }
	  } else
	  { Clause clause = cref->value.clause;

	    Sdprintf("%p: [%2d] %8s-%10s%s%s%s\n",
		     clause,
		     clauseNo(clause, 0),
		     generationName(clause->generation.created),
		     generationName(clause->generation.erased),
		     ison(clause, CL_ERASED) ? " erased" : "",
		     visibleClause(clause, gen) ? " v " : " X ",
		     keyName(cref->d.key));
	  }
	}
	release_def(def);
      }
    }
  }
}


#endif /*O_MAINTENANCE||O_DEBUG*/


		 /*******************************
		 *	     ASSESSMENT		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
These functions access the index capabilities   for  a given key-set. It
establishes whether a hash makes  sense,   how  big  (#buckets) the hash
should be and whether to use a list of clauses or a list of clause-lists
as units in the hash. Lists of clauses are more compact and suitable for
arguments that have a good distribution (i.e.  few clauses match a key).
Lists of clause-lists are suitable  if   individual  keys  refer to many
clauses. In such cases we can create   secondary index to improve. There
are two cases for this:

  1. The keys are functors.  In that case we might be able to hash on
  one or more of the compound arguments.
  2. It can be profitable to create a secondary hash on another argument.
  Note that this can always be used, whether the key is a functor or
  not.

Even without secondary indices, lists can be   profitable  if a rare key
and a popular key collide on the same hash-bucket.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define ASSESS_BUFSIZE 10

typedef struct key_asm
{ word		key;
  unsigned int	count;
  unsigned int	nvcomp;		/* compound with arguments */
} key_asm;

typedef struct hash_assessment
{ iarg_t	args[MAX_MULTI_INDEX]; /* arg for which to assess */
  size_t	allocated;		/* allocated size of array */
  size_t	size;			/* keys in array */
  size_t	var_count;		/* # non-indexable cases */
  size_t	funct_count;		/* # functor cases */
  float		stdev;			/* Standard deviation */
  float		speedup;		/* Expected speedup */
  unsigned	list : 1;		/* Put lists in the buckets */
  size_t	space;			/* Space indication */
  key_asm      *keys;			/* tmp key-set */
} hash_assessment;


typedef struct assessment_set
{ hash_assessment *assessments;
  int		  count;
  int		  allocated;
  hash_assessment buf[ASSESS_BUFSIZE];
} assessment_set;


static void
init_assessment_set(assessment_set *as)
{ as->assessments = as->buf;
  as->count	  = 0;
  as->allocated   = ASSESS_BUFSIZE;
}

static void
free_keys_in_assessment_set(assessment_set *as)
{ int i;
  hash_assessment *a;
  for (i=0, a=as->assessments; i<as->count; i++, a++)
    if ( a->keys )
      free(a->keys);
}

static void
free_assessment_set(assessment_set *as)
{ if ( as->assessments != as->buf )
    free(as->assessments);
}

static hash_assessment *
alloc_assessment(assessment_set *as, iarg_t *ia)
{ hash_assessment *a;

  if ( as->count >= as->allocated )
  { size_t newbytes = sizeof(*as->assessments)*2*as->allocated;

    if ( as->assessments == as->buf )
    { void *mem = malloc(newbytes);
      if ( mem )
      { as->assessments = mem;
	memcpy(as->assessments, as->buf, sizeof(as->buf));
      } else
	return NULL;
    } else
    { void *mem = realloc(as->assessments, newbytes);
      if ( mem )
	as->assessments = mem;
      else
	return NULL;
    }
    as->allocated *= 2;
  }

  a = &as->assessments[as->count++];
  memset(a, 0, sizeof(*a));
  memcpy(a->args, ia, sizeof(a->args));
  canonicalHap(a->args);

  return a;
}


static int
best_hash_assessment(const void *p1, const void *p2, void *ctx)
{ const arg_info *args = ctx;
  const iarg_t *a1 = p1;
  const iarg_t *a2 = p2;
  const arg_info *i1 = &args[*a1];
  const arg_info *i2 = &args[*a2];

  return i1->speedup - i2->speedup > 0.0 ? -1 :
	 i1->speedup - i2->speedup < 0.0 ?  1 : 0;
}


/* Sort assessments, represented by their argument position in
 * `args` by decreasing speedup, i.e., best first.
 */

static void
sort_assessments(arg_info *args,
		 iarg_t *instantiated, int ninstantiated)
{ sort_r(instantiated, ninstantiated, sizeof(*instantiated),
	 best_hash_assessment, args);
}


static int
compar_keys(const void *p1, const void *p2)
{ const key_asm *k1 = p1;
  const key_asm *k2 = p2;

  return SCALAR_TO_CMP(k1->key, k2->key);
}


/* Sort keys by their `key`.  There may be millions of keys and qsort()
 * must call compar_keys() for each comparison.  As the keys are integers
 * we can use a radix sort (LSD, one byte at a time), skipping the bytes
 * that are the same for all keys.  Falls back to qsort() for few keys or
 * if we have no memory for the copy.
 */

#define RADIX_SORT_MIN 256

static void
sort_keys(key_asm *keys, size_t size)
{ size_t count[sizeof(word)][256];
  key_asm *tmp;

  if ( size < RADIX_SORT_MIN ||
       !(tmp = malloc(size*sizeof(*tmp))) )
  { qsort(keys, size, sizeof(*keys), compar_keys);
    return;
  }

  memset(count, 0, sizeof(count));
  for(size_t i=0; i<size; i++)
  { word k = keys[i].key;

    for(size_t b=0; b<sizeof(word); b++, k >>= 8)
      count[b][k&0xff]++;
  }

  key_asm *from = keys;
  key_asm *to   = tmp;
  for(size_t b=0; b<sizeof(word); b++)
  { size_t *c = count[b];
    unsigned int shift = (unsigned int)b*8;

    if ( c[(from[0].key>>shift)&0xff] == size )
      continue;				/* all the same */

    for(size_t i=0, offset=0; i<256; i++)
    { size_t n = c[i];
      c[i] = offset;
      offset += n;
    }
    for(size_t i=0; i<size; i++)
      to[c[(from[i].key>>shift)&0xff]++] = from[i];

    key_asm *t = from;
    from = to;
    to = t;
  }

  if ( from != keys )
    memcpy(keys, from, size*sizeof(*keys));
  free(tmp);
}


/* Figure out the minimum hash size to arrive at a perfect hash,
 * i.e., a hash without duplicates.  The hash assessment has an
 * array of a->size key_asm structs.
 */

static unsigned int
perfect_size(hash_assessment *a)
{ unsigned int ln_buckets = MSB(a->size)&0x1f;
  unsigned int buckets    = 2<<ln_buckets;

  for ( ; buckets <= 32; buckets *= 2, ln_buckets++ )
  { local_bitvector(filled, buckets);
    key_asm *kp = a->keys;
    key_asm *ke = &kp[a->size];

    for( ; kp < ke; kp++)
    { unsigned int i = hashIndex(kp->key, buckets);
      if ( !set_bit(filled, i) )
	break;
    }
    if ( kp == ke )
      return ln_buckets;
  }

  return ln_buckets;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Only the final call gets a clause_count > 0. Here we do the remainder of
the assessment. We could consider  for   a  separate  function to merely
reduce the set.

(*) Currently we cannot  combine  variables   with  functor  indexes  as
firstClause() deterministically goes into the matching functor and after
going into the recursive indexes  we  loose   the  context  to  find the
unbound clause.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
assess_remove_duplicates(hash_assessment *a, size_t clause_count)
{ a->speedup = 0.0;
  a->list    = false;

  if ( !a->keys )
    return false;

  key_asm *s = a->keys;
  key_asm *o = a->keys-1;
  key_asm *e = &s[a->size];
  word c = 0;				/* invalid key */
  size_t fc = 0;			/* #indexable compounds */
  size_t i  = 0;			/* #unique keys */
  float A=0.0, Q=0.0;

  sort_keys(a->keys, a->size);
  for( ; s<e; s++)
  { if ( s->key != c )
    { if ( i++ > 0 && clause_count )
      { float A0 = A;
	A = A+((float)o->count-A)/(float)(i-1);
	Q = Q+((float)o->count-A0)*((float)o->count-A);
	if ( o->nvcomp )
	  fc += o->nvcomp - 1;		/* no point if there is just one */
      }
      c = s->key;
      *++o = *s;
    } else
    { o->count  += s->count;
      o->nvcomp += s->nvcomp;
    }
  }
  if ( i > 0 && clause_count )
  { float A0 = A;
    A = A+((float)o->count-A)/(float)i;
    Q = Q+((float)o->count-A0)*((float)o->count-A);
    if ( o->nvcomp )
      fc += o->nvcomp - 1;
    a->funct_count = fc;
  }

  a->size        = i;
					/* assess quality */
  if ( clause_count )
  { a->stdev   = (float)sqrt(Q/(float)i);
    a->list    = false;

    if ( a->size == 1 )			/* Single value that is not compound */
    { if ( !isFunctor(a->keys[0].key) )
	return false;
    }

    a->speedup =            (float)(clause_count*a->size) /
	      (float)(clause_count - a->var_count + a->var_count*a->size);
					/* punish bad distributions */
    a->speedup /= (float)1.0 + a->stdev*(float)a->size/(float)clause_count;

    a->space = ( a->size * sizeof(struct clause_bucket) +
		 clause_count * SIZEOF_CREF_CLAUSE +
		 a->size * a->var_count * SIZEOF_CREF_CLAUSE );

    if ( a->speedup < (float)clause_count/MIN_SPEEDUP &&
	 a->funct_count > 0 &&
	 a->var_count == 0 )		/* See (*) */
    { a->list = true;
      a->space += a->size * SIZEOF_CREF_LIST;
    }

    /* Each clause with a variable is added to every bucket.  Avoid
     * this if they are too many, unless the space this takes is at
     * most that of the clauses, e.g., a catch-all clause at the end of
     * a small table.  The speedup computed above includes their cost.
     */
    if ( (float)a->var_count/(float)a->size > MAX_VAR_FRAC &&
	 (size_t)a->var_count*a->size > clause_count )
    { a->speedup = 0.0;
      return false;			/* not indexable */
    }
  }

  return true;
}


static bool
assessAddKey(hash_assessment *a, word key, int nvcomp)
{ if ( a->size > 0 && a->keys[a->size-1].key == key )
  { a->keys[a->size-1].count++;		/* TBD: Keep last-key? */
    if ( nvcomp )
      a->keys[a->size-1].nvcomp++;
  } else if ( a->size < a->allocated )
  {
  put_key:
    a->keys[a->size].key    = key;
    a->keys[a->size].count  = 1;
    a->keys[a->size].nvcomp = nvcomp;
    a->size++;
  } else
  { if ( a->allocated == 0 )
    { a->allocated = 512;
      if ( !(a->keys = malloc(a->allocated*sizeof(*a->keys))) )
	return false;
    } else
    { assess_remove_duplicates(a, 0);
      if ( a->size*2 > a->allocated )
      { key_asm *new = realloc(a->keys, a->allocated*2*sizeof(*a->keys));
	if ( !new )
	  return false;
	a->keys = new;
	a->allocated *= 2;
      }
    }
    goto put_key;
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Given an array of assessments, scan through   all  (life) clauses of the
predicate and add their key to the assessment.  To do this:

  - We first find all arguments involved in some index
  - Then, for each clause
    - We decompile adding placing the key of each argument involved in
      some index in the array `keys`.
    - Walk through the assessments and update them.

TBD: if some argument has too many   non-indexable  values we could stop
trying.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static Code
skipToTerm(Clause clause, const iarg_t *position, ssize_t *in_hvoid)
{ int an;
  Code pc = clause->codes;

  for(; (an = *position) != END_INDEX_POS; position++)
  { code c;

    DEBUG(MSG_INDEX_DEEP,
	  Sdprintf("Skipping to arg %d for clause %d of %s\n",
		   an, clauseNo(clause, 0), predicateName(clause->predicate)));

    if ( an > 0 )
      pc = skipArgs(pc, an, in_hvoid);
  again:
    c = decode(*pc);
    switch(c)
    { case H_FUNCTOR:
      case H_LIST:
      case H_RFUNCTOR:
      case H_RLIST:
	break;
      case H_LIST_FF:			/* FF1, FF2 */
      { static code var[2];		/* Create dummy code */
	var[0] = encode(H_VOID);
	var[1] = encode(H_VOID);
	return var;
      }
      case I_CHP:
	pc = stepPC(pc);
	goto again;
#if defined(O_DEBUG) || defined(O_MAINTENANCE)
      case H_FIRSTVAR:
      case H_VAR:
      case H_VOID:
      case H_VOID_N:
      case H_POP:
      case I_EXITCATCH:
      case I_EXITRESET:
      case I_EXITFACT:
      case I_FACTS:
      case I_EXIT:			/* fact */
      case I_ENTER:			/* fix H_VOID, H_VOID, I_ENTER */
	return pc;
      default:
        Sdprintf("Unexpected VM code %" PRIuPTR " at %p\n", c, pc);
	Sdprintf("\topcode=%s\n", codeTable[c].name);
	assert(0);
#else
      default:
	return pc;
#endif
    }
    pc = stepPC(pc);
  }

  return pc;
}


/* True if  the compound at `pc`  can be indexed.  This  is similar to
 * arg1Key(), but we keep it more  simple.
 *
 * As  we consider  a  compound  indexable, we  never  go into  nested
 * compounds.
 *
 * @param pc points at the term.
 */

static bool
indexableCompound(Code pc)
{ for(;; pc = stepPC(pc))
  { switch(decode(*pc))
    { case H_LIST_FF:
	return false;
      case I_CHP:
	continue;
      case H_FUNCTOR:
      case H_RFUNCTOR:
      case H_LIST:
      case H_RLIST:
	pc = stepPC(pc);				/* skip functor */
	for(;; pc = stepPC(pc))
	{ switch(decode(*pc))
	  { case H_FIRSTVAR:
	    case H_VAR:
	    case H_VOID:
	    case H_VOID_N:
	      continue;		/* Try next argument */
	    case H_POP:			/* End of argument list */
	    case I_EXITCATCH:		/* idem for an H_R* last argument */
	    case I_EXITRESET:
	    case I_EXITFACT:
	    case I_FACTS:
	    case I_EXIT:
	    case I_ENTER:
	    case I_SSU_COMMIT:
	    case I_SSU_CHOICE:
	      return false;
	    default:
	      return true;		/* Indexable */
	  }
	}
      default:
	assert(0);
	return false;
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Access a number of arguments on their suitability for a set of clauses.

@param ac is the highest argument considered.  This is max(arity,MAXINDEXARG)
@param hash_assessment holds the assessments we want to establish.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
assess_scan_clauses(ClauseList clist, iarg_t ac,
		    hash_assessment *assessments, int assess_count,
		    bool keep_erased, IndexContext ctx)
{ hash_assessment *a;
  ClauseRef cref;
  int i;
  bit_vector *ai = alloca(sizeof_bitvector(ac));
  int kp[MAXINDEXARG+1];			/* key-arg positions */
  int nk = 0;					/* number of key args */
  int *kpp;
  word keys[MAXINDEXARG];
  bool nvcomp[MAXINDEXARG];

  /* Find the arguments we must check.  Assessments may be for
     multiple arguments.
   */
  init_bitvector(ai, ac);
  for(i=0, a=assessments; i<assess_count; i++, a++)
  { int j;

    for(j=0; a->args[j]; j++)
      set_bit(ai, a->args[j]-1);
  }

  /* kp[] is an array of arguments we must check, ending in -1
   */
  for(i=0; i<ac; i++)
  { if ( true_bit(ai, i) )
      kp[nk++] = i;
  }
  kp[nk] = -1;

  /* Step through the clause list */
  for(cref=clist->first_clause; cref; cref=cref->next)
  { Clause cl = cref->value.clause;
    Code pc;
    int carg = 0;
    ssize_t h_void = 0;

    if ( ison(cl, CL_ERASED) && !keep_erased )
      continue;

    pc = skipToTerm(cl, ctx->position, &h_void);

    /* fill keys[i] with the value of arg kp[i] */
    for(kpp=kp; kpp[0] >= 0; kpp++)
    { if ( kpp[0] > carg )
	pc = skipArgs(pc, kpp[0]-carg, &h_void);
      carg = kpp[0];
      argKey(pc, 0, &keys[kpp[0]]);
      nvcomp[kpp[0]] = false;
						/* see whether this a compound */
      if ( isFunctor(keys[kpp[0]]) )		/* with nonvar args */
      { if ( indexableCompound(pc) )
	  nvcomp[kpp[0]] = true;
      }
    }

    for(i=0, a=assessments; i<assess_count; i++, a++)
    { if ( !a->args[1] )			/* single argument index */
      { word key;
	int an = a->args[0]-1;

	if ( (key=keys[an]) )
	  assessAddKey(a, key, nvcomp[an]);
	else
	  a->var_count++;
      } else					/* multi-argument index */
      { word key[MAX_MULTI_INDEX];
	int  harg;
	bool isvar = false;

	for(harg=0; a->args[harg]; harg++)
	{ if ( !(key[harg] = keys[a->args[harg]-1]) )
	  { isvar = true;
	    break;
	  }
	}
	if ( isvar )
	  a->var_count++;
	else
	  assessAddKey(a, join_multi_arg_keys(key, harg), false);
      }
    }
  }
}


static hash_assessment *
best_assessment(hash_assessment *assessments, int count, size_t clause_count)
{ int i;
  hash_assessment *a, *best = NULL;
  float minbest = MIN_SPEEDUP;

  for(i=0, a=assessments; i<count; i++, a++)
  { assess_remove_duplicates(a, clause_count);
    if ( a->speedup > minbest )
    { best = a;
      minbest = a->speedup;
    }
  }

  return best;
}

/* Update args[i] for each candidate index in `aset`.  This fills the
 * argument's `ainfo` struct with the speedup, size and whether or not a
 * "list" index should be created".  `args` is `clist->args` or, if
 * `keep_erased`, the assessments of old goals.
 */

static void
assess_candidate_indexes(iarg_t ac, ClauseList clist, arg_info *args,
			 bool keep_erased, assessment_set *aset,
			 IndexContext ctx)
{ hash_assessment *a;
  int i;

  assess_scan_clauses(clist, ac, aset->assessments, aset->count,
		      keep_erased, ctx);

  for(i=0, a=aset->assessments; i<aset->count; i++, a++)
  { arg_info *ainfo = &args[a->args[0]-1];

    if ( assess_remove_duplicates(a, assessed_clauses(clist, keep_erased)) )
    { DEBUG(MSG_JIT,
	    Sdprintf("Assess index %s of %s: speedup %f, stdev=%f\n",
		     iargsName(a->args, NULL),
		     predicateName(ctx->predicate),
		     a->speedup, a->stdev));

      ainfo->speedup    = a->speedup;
      ainfo->list       = a->list;
      ainfo->ln_buckets = perfect_size(a)&0x1f;
    } else
    { ainfo->speedup    = 0.0;
      ainfo->list       = false;
      ainfo->ln_buckets = 0;

      DEBUG(MSG_JIT, Sdprintf("Assess index %s of %s: not indexable\n",
			      iargsName(a->args, NULL),
			      predicateName(ctx->predicate)));
    }

    ainfo->assessed = true;

    if ( a->keys )
      free(a->keys);
  }
}

static arg_info *
ensure_arg_info(ClauseList clist, iarg_t ac)
{ if ( !clist->args )
  { arg_info *ai = allocHeapOrHalt(ac*sizeof(*ai));
    memset(ai, 0, ac*sizeof(*ai));
    if ( !COMPARE_AND_SWAP_PTR(&clist->args, NULL, ai) )
      freeHeap(ai, ac*sizeof(*ai));
  }

  return clist->args;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
bestHash() finds the best argument for creating a hash, given a concrete
argument vector and a list of  clauses.   To  do  so, it establishes the
following figures:

  - Total number of non-erased clauses in cref
  - For each indexable argument
    - The count of distinct values
    - The count of non-indexable clauses (i.e. clauses with a var
      at that argument)

Now, the hash-table has a space   that  is #clauses*(nvars+1), while the
expected speedup is

	       #clauses * #distinct
	----------------------------------
	#clauses - #var + #var * #distinct

@return `true` if a best hash was found.  Details on the best hash are in
*hints.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static inline bool
better_index(ClauseIndex better_than, float speedup, float min_speedup)
{ if ( better_than )
    return speedup > better_than->speedup*min_speedup;

  return true;
}

static void
cp_hints_from_arg_info(hash_hints *hints, iarg_t arg0, const arg_info *ai)
{ memset(hints, 0, sizeof(*hints));
  hints->args[0]    = (iarg_t)(arg0+1);
  hints->ln_buckets = ai->ln_buckets;
  hints->speedup    = ai->speedup;
  hints->list       = ai->list;
}

static void
cp_hints_from_assessment(hash_hints *hints, const hash_assessment *a)
{ memset(hints, 0, sizeof(*hints));
  memcpy(hints->args, a->args, sizeof(a->args));
  hints->ln_buckets = MSB(a->size)&0x1f;
  hints->speedup    = a->speedup;
  hints->list       = a->list;
}

static bool
bestHash(DECL_LD Word av, size_t argc,
	 ClauseList clist, ClauseIndex better_than,
	 hash_hints *hints, IndexContext ctx)
{ assessment_set aset;
  int best = -1;
  float best_speedup = 0.0;
  iarg_t ia[MAX_MULTI_INDEX] = {0};
  iarg_t *instantiated;
  int ninstantiated = 0;
  iarg_t ac = argc > MAXINDEXARG ? MAXINDEXARG : (iarg_t)argc;
  bool keep_erased;
  arg_info *args;

					/* Step 1: find instantiated args */
  instantiated = alloca(ac*sizeof(*instantiated));
  for(iarg_t i=0; i<ac; i++)
  { if ( canIndex(av[i]) )
      instantiated[ninstantiated++] = i;
  }

  if ( ninstantiated == 0 )
    return false;
  init_assessment_set(&aset);		/* Prepare for assessment */
  keep_erased = ( unlikely(clist->erased_clauses) &&
		  index_keeps_erased(ctx) );
  if ( unlikely(keep_erased) )
    args = erased_arg_info(ctx->predicate);
  else
    args = ensure_arg_info(clist, ac);

					/* Step 2: find new unassessed args*/
  for(int i=0; i<ninstantiated; i++)
  { iarg_t arg = instantiated[i];

    if ( !args[arg].assessed )
    { ia[0] = arg+1;
      alloc_assessment(&aset, ia);
    }
  }

  if ( aset.count )			/* Step 3: assess them */
  { assess_candidate_indexes(ac, clist, args, keep_erased, &aset, ctx);
    free_assessment_set(&aset);
  }

				/* Step 4: find the best (single) arg */
  for(int i=0; i<ninstantiated; i++)
  { iarg_t arg = instantiated[i];
    arg_info *ainfo = &args[arg];

    if ( ainfo->speedup > best_speedup )
    { best = arg;
      best_speedup = ainfo->speedup;
    }
  }

  if ( best >= 0 )		/* Found at least one index */
  { if ( consider_better_index(best_speedup,
			       assessed_clauses(clist, keep_erased)) &&
	 ninstantiated > 1 )	/* ... but not a real good one ... */
    { DEBUG(MSG_JIT, Sdprintf("%s: %zd clauses, index [%d]: speedup = %f"
			      "; trying multi-argument index\n",
			      predicateName(ctx->predicate),
			      clist->number_of_clauses,
			      best+1, best_speedup));

      if ( find_multi_argument_hash(ac, clist, args, keep_erased,
				    instantiated, ninstantiated,
				    better_than, hints, ctx) )
	return true;
    }

    if ( better_index(better_than, best_speedup, MIN_SPEEDUP) )
    { arg_info *ainfo = &args[best];

      cp_hints_from_arg_info(hints, (iarg_t) best, ainfo); /* dubious cast */

      return true;
    }
  }

  return false;
}

/* Try to find an index over multiple arguments if all single argument
 * indexes  provide poor  selectivity.   As is,  we  only combine  two
 * indexes,  although the  code  is  prepared to  combine  up to  with
 * `MAX_MULTI_INDEX` arguments in  a single index.
 *
 * @param instantiated contains the argument that are instantiated and
 * (thus) candidates for the multi-argument  index.  Note that none of
 * the indexes is  really good as in that case  we would have selected
 * this good one.
 */

static bool
find_multi_argument_hash(DECL_LD iarg_t ac, ClauseList clist,
			 arg_info *args, bool keep_erased,
			 iarg_t *instantiated, int ninstantiated,
			 ClauseIndex better_than,
			 hash_hints *hints, IndexContext ctx)
{ int ok, m, n;

  sort_assessments(args, instantiated, ninstantiated);
  for( ok=0;
       ok<ninstantiated &&
	 args[instantiated[ok]].speedup > MIN_SPEEDUP;
       ok++ )
    ;

  DEBUG(MSG_JIT, Sdprintf("  found %d candidate arguments\n", ok));

  if ( ok >= 2 && clist->jiti_tried <= ac )
  { assessment_set aset;
    iarg_t ia[MAX_MULTI_INDEX] = {0};
    hash_assessment *nbest;

    clist->jiti_tried++;
    init_assessment_set(&aset);
    for(m=1; m<ok; m++)
    { ia[1] = instantiated[m]+1;
      for(n=0; n<m; n++)
      { ia[0] = instantiated[n]+1;
	alloc_assessment(&aset, ia);
      }
    }

    assess_scan_clauses(clist, ac, aset.assessments, aset.count,
			keep_erased, ctx);
    nbest = best_assessment(aset.assessments, aset.count,
			    assessed_clauses(clist, keep_erased));
    if ( nbest && better_index(better_than, nbest->speedup, MIN_SPEEDUP) )
    { DEBUG(MSG_JIT, Sdprintf("%s: using index %s, speedup = %f\n",
			      predicateName(ctx->predicate),
			      iargsName(nbest->args, NULL),
			      nbest->speedup));
      memset(hints, 0, sizeof(*hints));
      memcpy(hints->args, nbest->args, sizeof(nbest->args));
      hints->ln_buckets = MSB(nbest->size) & 0x1F; /* dubious cast */
      hints->speedup    = nbest->speedup;

      free_keys_in_assessment_set(&aset);
      free_assessment_set(&aset);
      return true;
    }
    free_keys_in_assessment_set(&aset);
    free_assessment_set(&aset);
  }

  return false;
}

/* True if the argument of `ci` cannot be indexed if the erased clauses
 * are included, as assessed for old goals.  Replacing `ci` by an index
 * that holds these clauses would then only remove the index of the other
 * goals.
 */

static bool
erased_args_unindexable(DECL_LD size_t argc, ClauseList clist,
			ClauseIndex ci, IndexContext ctx)
{ if ( !ci->args[1] )
  { arg_info *ea = erased_arg_info(ctx->predicate);
    iarg_t arg = ci->args[0];

    if ( !ea[arg-1].assessed )
    { iarg_t ac = argc > MAXINDEXARG ? MAXINDEXARG : (iarg_t)argc;
      iarg_t ia[MAX_MULTI_INDEX] = {arg};
      assessment_set aset;

      init_assessment_set(&aset);
      alloc_assessment(&aset, ia);
      assess_candidate_indexes(ac, clist, ea, true, &aset, ctx);
      free_assessment_set(&aset);
    }

    return ea[arg-1].speedup == 0.0;
  }

  return false;
}

		 /*******************************
		 *    FIND CANDIDATE INDEXES    *
		 *******************************/

/* Find all candidate indexes.  A candidate index is one of
 *
 *   - A single argument index better than MIN_SPEEDUP
 *   - A multi argument index better than MIN_SPEEDUP times the best
 *     single argument index it is built from.  This implies that
 *     candidates are constructed from indexes of at least MIN_SPEEDUP
 *     and less than number_of_clauses/MIN_SPEEDUP.
 *
 * Arguments  with mode  `-` are  excluded from  the evaluation.   The
 * discovered indexes are sorted by quality.
 *
 * @param nphints is the size of  the hints structure on entry.  It is
 * updated to the number of candidates.  As we limit to 2 arguments at
 * the  moment,  given  N  candidate arguments,  there  are  maximally
 * N+N*(N-1) or simply N^2 possible indexes.  If the maximum is lower,
 * we only  compute the top.   If the max is  much lower, we  only use
 * heuristics to limit the number  of two-argument indexes and thus we
 * may not end up with the ideal.
 */

static int
cmp_assessment(const void *p1, const void *p2)
{ hash_assessment * const *a1 = p1;
  hash_assessment * const *a2 = p2;

  return SCALAR_TO_CMP((*a1)->speedup, (*a2)->speedup);
}

/* ensure clist->args[a] is filled for all arguments (<ac)
 */

static void
assess_all_arguments(iarg_t ac, ClauseList clist, const IndexContext ctx)
{ assessment_set aset;

  init_assessment_set(&aset);
  for(iarg_t i=0; i<ac; i++)
  { arg_info *ai;

    if ( ctx->depth == 0 && mode_arg_is_unbound(ctx->predicate, i) )
      continue;

    if ( !((ai = &clist->args[i]) && ai->assessed) )
    { iarg_t ia[MAX_MULTI_INDEX] = {i+1, 0};
      alloc_assessment(&aset, ia);
    }
  }
  assess_candidate_indexes(ac, clist, clist->args, false, &aset, ctx);
  free_assessment_set(&aset);
}

/* Create the "good" indexes.
 *
 * @param assessments is an array of 0-based arguments for clist.
 */

static int
create_good_indexes(const ClauseList clist,
		    const iarg_t *assessments, int nassessments,
		    hash_hints *hints, int *nphints, int max_hints)
{ int nhints = *nphints;
  int i;

  for(i=0; i<nassessments && nhints < max_hints ; i++)
  { iarg_t arg0 = assessments[i];
    const arg_info *ai = &clist->args[arg0];

    if ( (float)clist->number_of_clauses/ai->speedup < MIN_SPEEDUP )
    { if ( clist->number_of_clauses > MIN_CLAUSES_FOR_INDEX ||
	   clist->primary_index != arg0 )
	cp_hints_from_arg_info(&hints[nhints++], arg0, ai);
    } else
      break;
  }

  *nphints = nhints;
  return i;
}

/* Create the deep indexes and remove  bad indexes.  Note that a "bad"
 * list index may in be good after we realise the secondary indexes.
 */
static void
create_deep_indexes(const ClauseList clist,
		    iarg_t *assessments, int *npassessments,
		    hash_hints *hints, int *nphints, int max_hints)
{ int nhints = *nphints;
  int nassessments = *npassessments;
  iarg_t *keep = assessments;

  for(int i=0; i<nassessments; i++)
  { iarg_t arg0 = assessments[i];
    const arg_info *ai = &clist->args[arg0];

    if ( ai->list && nhints < max_hints )
      cp_hints_from_arg_info(&hints[nhints++], arg0, ai);
    else if ( ai->speedup > MIN_SPEEDUP )
      *keep++ = arg0;
  }

  *npassessments = (int) (keep-assessments); /* dubious cast */
  *nphints = nhints;
}



static bool
candidate_indexes(iarg_t ac, ClauseList clist, hash_hints *hints, int *nphints,
		  IndexContext ctx)
{ int max_hints = *nphints;
  int nhints = 0;
				/* Assess all non-yet-assessed arguments */
  assess_all_arguments(ac, clist, ctx);

				/* Sort by quality */
  iarg_t *assessments = alloca(sizeof(*assessments)*ac);
  int nassessments = 0;
  for(iarg_t i=0; i<ac; i++)
  { const arg_info *ai = &clist->args[i];
    if ( ai && ai->assessed &&
	 (ai->speedup > MIN_SPEEDUP || ai->list) )
      assessments[nassessments++] = i;
  }
  if ( nassessments == 0 )
  { *nphints = 0;
    return true;
  }
  sort_assessments(clist->args, assessments, nassessments);

  /* Create the good ones.  They are best and need not be combined */
  int good = create_good_indexes(clist,
				 assessments, nassessments,
				 hints, &nhints, max_hints);
  if ( nhints == max_hints )
  { *nphints = nhints;
    return true;
  }
  assessments += good;
  nassessments -= good;

  /* Create the poor deep indexes and remove the other poor ones */
  create_deep_indexes(clist, assessments, &nassessments,
		      hints, &nhints, max_hints);
  if ( nhints == max_hints )
  { *nphints = nhints;
    return true;
  }

  /* Assess combinations of two of the remaining arguments.  If there
   * are too many, only combine the middle ones as these are the most
   * promising.  We need at least two for a combination.
   */
  assessment_set aset;
  init_assessment_set(&aset);
  hash_assessment **alist = NULL;
  hash_assessment **ap = NULL;

  int f=0, t=nassessments;
  for(;;)
  { int l1 = t-f;

    if ( l1 < 2 )
      break;
    l1--;
    if ( l1*l1 > max_hints-nhints )
    { if ( f%2 == 0 )
	f++;
      else
	t--;
    } else
      break;
  }

  if ( t-f >= 2 )
  { iarg_t ia[MAX_MULTI_INDEX] = {0};

    for(int m=f+1; m<t; m++)
    { ia[1] = assessments[m]+1;
      for(int n=f; n<m; n++)
      { ia[0] = assessments[n]+1;
	alloc_assessment(&aset, ia);
      }
    }
    assess_scan_clauses(clist, ac, aset.assessments, aset.count, false, ctx);
    alist = alloca(sizeof(*alist)*aset.count);
    ap = alist;
    for(int i=0; i<aset.count; i++)
    { bool poor = false;
      hash_assessment *a = aset.assessments+i;

      assess_remove_duplicates(a, clist->number_of_clauses);
      for(int j=0; j<2; j++)
      { const arg_info *ai = &clist->args[a->args[j]-1];
	if ( a->speedup < ai->speedup*MIN_SPEEDUP )
	{ poor = true;
	  break;
	}
      }
      if ( !poor )
	*ap++ = a;
    }
    qsort(alist, ap-alist, sizeof(*alist), cmp_assessment);
  }

  /* Merge the remaining single argument indexes and the combinations by
   * speedup.  This must also be done if there is only one remaining
   * single argument index.
   */
  hash_assessment **a = alist;
  int single = 0;
  while( nhints < max_hints )
  { if ( single < nassessments )
    { iarg_t si = assessments[single];
				/* skip the primary index */
      if ( clist->number_of_clauses <= MIN_CLAUSES_FOR_INDEX &&
	   clist->primary_index == si )
      { single++;
	continue;
      }
      const arg_info *ai = &clist->args[si];
      if ( a < ap )
      { if ( (*a)->speedup > ai->speedup )
	{ cp_hints_from_assessment(&hints[nhints++], *a++);
	} else
	{ cp_hints_from_arg_info(&hints[nhints++], si, ai);
	  single++;
	}
      } else
      { cp_hints_from_arg_info(&hints[nhints++], si, ai);
	single++;
      }
    } else if ( a < ap )
    { cp_hints_from_assessment(&hints[nhints++], *a++);
    } else
      break;
  }

  free_keys_in_assessment_set(&aset);
  free_assessment_set(&aset);

  *nphints = nhints;
  return true;
}

/* Set the  candidate indexes  for a  predicate.  This  associates all
 * meaningful indexes with a predicate without realizing them.
 */

static ClauseIndex
get_existing_index(ClauseIndex *cip, const hash_hints *hints)
{ if ( cip )
  { for(; *cip; cip++)
    { ClauseIndex ci = *cip;
      if ( !UNUSABLECI(ci) )
      { if ( memcmp(ci->args, hints->args, sizeof(ci->args)) == 0 )
	  return ci;
      }
    }
  }

  return NULL;
}

/* Sort the indexes of set_candidate_indexes() by decreasing speedup.
 * candidate_indexes() returns the good ones first, then the deep
 * ones for poor arguments and then combinations, while existing_hash()
 * uses the first index that applies, so the array must be sorted (see
 * isSortedIndexes()).  The sort is stable, so equal ones keep the order
 * of candidate_indexes().  There are at most a few, so insertion sort
 * is fine.
 */

static void
sort_indexes(ClauseIndex *cip, int count)
{ for(int i=1; i<count; i++)
  { ClauseIndex ci = cip[i];
    int j = i;

    for(; j > 0 && cip[j-1]->speedup < ci->speedup; j--)
      cip[j] = cip[j-1];
    cip[j] = ci;
  }
}

static bool
set_candidate_indexes(Definition def, ClauseList clist, int max, bool lock)
{ hash_hints *hints = alloca(sizeof(*hints)*max);
  index_context ctx = { .predicate = def, .position[0] = END_INDEX_POS,
			.generation = global_generation() };
  iarg_t ac = def->functor->arity > MAXINDEXARG ? MAXINDEXARG
						: (iarg_t)def->functor->arity;

  candidate_indexes(ac, clist, hints, &max, &ctx);
  if ( max > 0 )
  { ClauseIndex *cip = allocHeapOrHalt((max+1)*sizeof(*cip));

    if ( lock )
      LOCKDEF(def);
    ClauseIndex *org = clist->clause_indexes;
    for(int i=0; i<max; i++)
    { ClauseIndex ei = get_existing_index(org, &hints[i]);
      if ( ei )
	cip[i] = ei;
      else
	cip[i] = newClauseIndexTable(&hints[i], false, &ctx);
    }
    sort_indexes(cip, max);
    cip[max] = NULL;
    DEBUG(0, assert(isSortedIndexes(cip)));
    setIndexes(def, clist, cip);
    clist->fixed_indexes = true;
    if ( lock )
      UNLOCKDEF(def);
  } else
  { clist->fixed_indexes = true;
  }

  return true;
}


		 /*******************************
		 *      PROLOG CONNECTION       *
		 *******************************/

static
PRED_IMPL("$set_candidate_indexes", 2, set_candidate_indexes,
	  PL_FA_TRANSPARENT)
{ Procedure proc;
  Definition def;
  int max;

  if ( !get_procedure(A1, &proc, 0, GP_RESOLVE|GP_NAMEARITY) )
    return false;
  def = proc->definition;
  if ( !ensureClauses(def) )
    return false;
  if ( !PL_get_integer_ex(A2, &max) )
    return false;
  if ( max < 0 )
    return PL_domain_error("not_less_than_zero", A3);

  return set_candidate_indexes(def, &def->impl.clauses, max, true);
}


static atom_t i_tag_arg_info;
static atom_t i_tag_hash_info;
static atom_t i_keys[4];

static void
init_dict_keys(void)
{ if ( !i_tag_arg_info )
  { i_keys[0] = PL_new_atom("speedup");
    i_keys[1] = PL_new_atom("ln_buckets");
    i_keys[2] = PL_new_atom("list");
    i_keys[3] = PL_new_atom("arguments");
    i_tag_hash_info = PL_new_atom("hash_info");
    i_tag_arg_info  = PL_new_atom("arg_info");
  }
}

#define put_args(t, args) LDFUNC(put_args, t, args)

static bool
put_args(DECL_LD term_t t, const iarg_t args[MAX_MULTI_INDEX])
{ const iarg_t *ep;

  for(ep=args; ep-args < MAX_MULTI_INDEX && *ep; ep++)
    ;
  PL_put_nil(t);
  term_t el = PL_new_term_ref();
  if ( !el )
    return false;
  while( ep > args )
  { ep--;
    if ( !PL_put_integer(el, *ep) ||
	 !PL_cons_list(t, el, t) )
      return false;
  }
  PL_reset_term_refs(el);

  return true;
}

#define put_hints(t, hints) LDFUNC(put_hints, t, hints)

static bool
put_hints(DECL_LD term_t t, const hash_hints *hints)
{ term_t values;

  init_dict_keys();
  bool rc = ( (values = PL_new_term_refs(4)) &&
	      PL_put_float(values+0, hints->speedup) &&
	      PL_put_integer(values+1, hints->ln_buckets) &&
	      PL_put_bool(values+2, hints->list) &&
	      put_args(values+3, hints->args) &&
	      PL_put_dict(t, i_tag_hash_info, 4, i_keys, values) );
  if ( rc )
    PL_reset_term_refs(values);

  return rc;
}


/** '$candidate_indexes'(+PI, -Indexes, +Max)
 */

static
PRED_IMPL("$candidate_indexes", 3, candidate_indexes, PL_FA_TRANSPARENT)
{ Procedure proc;
  int max;

  if ( !get_procedure(A1, &proc, 0, GP_RESOLVE|GP_NAMEARITY) ||
       !ensureLoaded(proc->definition) )
    return false;
  if ( !PL_get_integer_ex(A3, &max) )
    return false;
  if ( max < 0 )
    return PL_domain_error("not_less_than_zero", A3);

  hash_hints *hints = malloc(sizeof(*hints)*max);
  if ( !hints )
    return PL_no_memory();

  Definition def = proc->definition;
  size_t arity = def->functor->arity;
  iarg_t ac = arity < MAXINDEXARG ? (iarg_t)arity : MAXINDEXARG;
  index_context ctx = { .predicate = def, .position[0] = END_INDEX_POS,
			.generation = global_generation() };
  candidate_indexes(ac, &def->impl.clauses, hints, &max, &ctx);

  term_t tail = PL_copy_term_ref(A2);
  term_t head = PL_new_term_ref();
  term_t tmp  = PL_new_term_ref();

  bool rc = true;
  for(int i=0; i<max; i++)
  { if ( !put_hints(tmp, hints+i) ||
	 !PL_unify_list(tail, head, tail) ||
	 !PL_unify(head, tmp) )
    { rc = false;
      break;
    }
  }
  rc = rc && PL_unify_nil(tail);
  free(hints);

  return rc;
}

		 /*******************************
		 *      PRIMARY INDEX ARG       *
		 *******************************/

/* Find the 0-based argument on which to place the primary index.
 *
 * This  must be  an  argument for  which  argKey() returns  different
 * values.  Note  that non-var  is not  good as  there is  also little
 * point testing the same value over and over again.
 *
 * @return -1 if there is no meaningful primary index.
 */

#define PINDEX_POSSIBLE		(0)
#define PINDEX_IMPOSSIBLE	(-1)
#define PINDEX_MAYBEDEEP	(-2)

static int
can_be_primary_index(ClauseList clist, size_t arg0)
{ bool first = true;
  word key;

  for(ClauseRef cref = clist->first_clause; cref; cref = cref->next)
  { word clkey;

    if ( ison(cref->value.clause, CL_ERASED) )
      continue;

    argKey(cref->value.clause->codes, arg0, &clkey);
    if ( first )
    { first = false;
      key = clkey;
    } else if ( key != clkey )
      return PINDEX_POSSIBLE;
  }

  if ( !first && isFunctor(key) )
    return PINDEX_MAYBEDEEP;

  return PINDEX_IMPOSSIBLE;
}

/* Find the argument to use as primary index.  Returns one of
 *
 *   - An index (>=0)
 *   - PINDEX_IMPOSSIBLE: no meaningful indexing possible
 *   - PINDEX_MAYBEDEEP: some arg has all the same functor;
 *     maybe we can make a deep index.
 */

static int
preferred_primary_index(Definition def)
{ ClauseList clist = &def->impl.clauses;
  int rc = PINDEX_IMPOSSIBLE;

  /* is primary index ok? */
  if ( !mode_arg_is_unbound(def, clist->primary_index) )
  { bool first = true;
    word key = 0;		/* Keep compiler happy */
    for(ClauseRef cref = clist->first_clause; cref; cref = cref->next)
    { if ( ison(cref->value.clause, CL_ERASED) )
	continue;
      if ( first )
      { first = false;
	key = cref->d.key;
      } else if ( key != cref->d.key )
	return clist->primary_index;
    }
    if ( !first && isFunctor(key) )
      rc = PINDEX_MAYBEDEEP;
  }

  for(size_t a=0; a<def->functor->arity; a++)
  { if ( a != clist->primary_index &&
	 !mode_arg_is_unbound(def, a) )
    { int c = can_be_primary_index(clist, a);
      if ( c == PINDEX_POSSIBLE )
	return (int)a;
      if ( c == PINDEX_MAYBEDEEP )
	rc = PINDEX_MAYBEDEEP;
    }
  }

  return rc;
}

/* The primary index  argument is the clause argument  used to compute
 * the  `cref->d.key`  that is  used  for  the  fast linear  scan  for
 * clauses.  This  mechanism is used  instead of  a hash table  if the
 * primary  argument is  instantiated and  the predicate  has at  most
 * `MIN_CLAUSES_FOR_INDEX`.
 *
 * Note that  changing this is  not thread-safe.   One way to  make it
 * thread safe is to  set all keys to zero before,  so all clauses are
 * considered candidates.   Then we change  `clist->primary_index` and
 * finally we set all keys.   Alternatively, we can change this inside
 * setDefaultSupervisor(),   which  is   executed  before   the  first
 * execution of the predicate.
 */

static void
modify_primary_index_arg(Definition def, iarg_t an)
{ ClauseList clist = &def->impl.clauses;

  if ( clist->primary_index != an )
  { for(ClauseRef cref = clist->first_clause;
	cref;
	cref=cref->next)
    { Clause cl = cref->value.clause;

      argKey(cl->codes, an, &cref->d.key);
    }

    clist->primary_index = an;
    clist->unindexed = false;
  }
}

void
update_primary_index(DECL_LD Definition def)
{ ClauseList clist = &def->impl.clauses;

  if ( clist->pindex_verified )
    return;
  clist->pindex_verified = true;

  if ( def->functor->arity > 0 )
  { unsigned int noc = clist->number_of_clauses;

    if ( noc < MIN_CLAUSES_FOR_INDEX &&
	 isoff(def, P_DYNAMIC|P_MULTIFILE|P_THREAD_LOCAL|P_FOREIGN) &&
	 !STATIC_RELOADING(def) )
    { int arg0 = clist->primary_index;
      int argn = preferred_primary_index(def);
      if ( argn >= 0 )
      { if ( argn != arg0 )
	{ DEBUG(MSG_JIT_PRIMARY,
		Sdprintf("Set primary index for %s (%d clauses) to %d\n",
			 predicateName(def), noc, argn+1));
	  modify_primary_index_arg(def, (iarg_t) argn); /* dubious cast, but argn >= 0 */
	}
      } else
      { if ( argn == PINDEX_MAYBEDEEP )
	  set_candidate_indexes(def, clist, 10, false);
	clist->unindexed = clist->clause_indexes == NULL;
	DEBUG(MSG_JIT_PRIMARY,
	      if ( clist->unindexed )
		Sdprintf("No index for %s (%d clauses)\n",
		       predicateName(def), noc));
      }
    }
  } else
  { clist->unindexed = true;
  }
}

		 /*******************************
		 *  PREDICATE PROPERTY SUPPORT	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Index info is of the form

    Where - hash(Buckets, Speedup, SizeInBytes, IsList)

Where is one of

  - Simple index		single(ArgN)
  - Multi-argument index	multi([Arg1,Arg2,...])
  - Deep index			deep([Arg1,Arg2,...])

- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static size_t
sizeofClauseIndex(ClauseIndex ci)
{ size_t size = sizeof(*ci);

  if ( ci->entries )
  { size_t vars = 0;
    ClauseRef cref;
    size_t usize = ci->is_list ? SIZEOF_CREF_LIST : SIZEOF_CREF_CLAUSE;

    size += ci->buckets * sizeof(*ci->entries);
    size += ci->size * usize;

    for(cref=ci->entries[0].head; cref; cref=cref->next)
    { if ( cref->d.key == 0 )
	vars++;
    }
    size += vars * ci->buckets * usize;
  }

  return size;
}


size_t
sizeofClauseIndexes(Definition def)
{
#ifdef O_PLMT
  GET_LD
#endif
  ClauseIndex *cip;
  size_t size = 0;

  if ( (cip=def->impl.clauses.clause_indexes) )
  { size += sizeof(*cip);	/* terminating NULL */
    acquire_def(def);
    for(; *cip; cip++)
    { ClauseIndex ci = *cip;

      size += sizeof(ci);
      if ( ISDEADCI(ci) )
	continue;
      size += sizeofClauseIndex(ci);
    }
    release_def(def);
  }

  return size;
}

static size_t
collisionCount(const ClauseIndex ci)
{ size_t cc = 0;

  if ( ci->entries )
  { for(size_t i=0; i<ci->buckets; i++)
    { const ClauseBucket bkt = &ci->entries[i];
      if ( bkt->head && !bkt->key )
	cc++;
    }
  }

  return cc;
}

/* Unify `t` with a dict representing a (hash) index.  Keys are:
 *
 *   - arguments: list of arguments hashed.
 *   - position:  Argument nesting.  [] is a toplevel index.
 *     [1,2] is an index in the 2nd argument of the 1st argument
 *     of the predicate.
 *   - buckets: # buckets of the hash
 *   - speedup: Expected speedup (a float)
 *   - list: Has sub indexes
 *   - size: Bytes used for the index
 *   - realised: bool indicating whether the index is realised.
 *   - collisions: # buckets that represent multiple keys
 */

#define NUM_INDEX_KEYS 8
static atom_t i_tag_hash = 0;
static atom_t i_index_keys[NUM_INDEX_KEYS];

static void
init_index_keys(void)
{ if ( !i_tag_hash )
  { i_index_keys[0] = PL_new_atom("arguments");
    i_index_keys[1] = PL_new_atom("position");
    i_index_keys[2] = PL_new_atom("buckets");
    i_index_keys[3] = PL_new_atom("speedup");
    i_index_keys[4] = PL_new_atom("list");
    i_index_keys[5] = PL_new_atom("size");
    i_index_keys[6] = PL_new_atom("realised");
    i_index_keys[7] = PL_new_atom("collisions");
    // NUM_INDEX_KEYS = 8
    i_tag_hash = PL_new_atom("hash");
  }
}

#define unify_clause_index(t, ci) LDFUNC(unify_clause_index, t, ci)

static bool
unify_clause_index(DECL_LD term_t t, ClauseIndex ci)
{ term_t values, pos, tmp;

  if ( !(values=PL_new_term_refs(NUM_INDEX_KEYS)) ||
       !(tmp=PL_new_term_ref()) )
    return false;

  if ( !put_args(values+0, ci->args) )
    return false;

  pos = values+1;
  if ( !PL_put_nil(pos) )
    return false;

  iarg_t *ap = ci->position;
  while(*ap != END_INDEX_POS)
    ap++;
  for(--ap; ap >= ci->position; ap--)
  { if ( !PL_put_integer(tmp, (*ap)+1) ||
	 !PL_cons_list(pos, tmp, pos) )
      return false;
  }

  if ( !PL_unify_int64(values+2, ci->buckets) ||
       !PL_unify_float(values+3, ci->speedup) ||
       !PL_unify_bool(values+4,  ci->is_list) ||
       !PL_unify_int64(values+5, sizeofClauseIndex(ci)) ||
       !PL_unify_bool(values+6,  ci->entries != NULL) ||
       !PL_unify_int64(values+7, collisionCount(ci)) )
    return false;

  init_index_keys();

  bool rc = ( PL_put_dict(tmp, i_tag_hash, NUM_INDEX_KEYS, i_index_keys,
			  values) &&
	      PL_unify(t, tmp) );

  PL_reset_term_refs(values);

  return rc;
}


#define add_deep_indexes(ci, head, tail) \
	LDFUNC(add_deep_indexes, ci, head, tail)

static bool
add_deep_indexes(DECL_LD ClauseIndex ci, term_t head, term_t tail)
{ size_t i;

  if ( !ci->entries )
    return true;

  for(i=0; i<ci->buckets; i++)
  { ClauseRef cref = ci->entries[i].head;

    for(; cref; cref = cref->next)
    { if ( isFunctor(cref->d.key) )
      { ClauseList cl = &cref->value.clauses;
	ClauseIndex *cip;

	if ( (cip = cl->clause_indexes) )
	{ for(; *cip; cip++)
	  { ClauseIndex ci = *cip;

	    if ( UNUSABLECI(ci) )
	      continue;

	    if ( !PL_unify_list(tail, head, tail) ||
		 !unify_clause_index(head, ci) )
	      return false;
	    if ( ci->is_list &&
		 !add_deep_indexes(ci, head, tail) )
	      return false;
	  }
	}
      }
    }
  }

  return true;
}


bool
unify_index_pattern(Procedure proc, term_t value)
{ GET_LD
  Definition def = getProcDefinition(proc);
  ClauseIndex *cip;
  int rc = false;
  int found = 0;

  acquire_def(def);
  if ( (cip=def->impl.clauses.clause_indexes) )
  { term_t tail = PL_copy_term_ref(value);
    term_t head = PL_new_term_ref();

    for(; *cip; cip++)
    { ClauseIndex ci = *cip;

      if ( UNUSABLECI(ci) )
	continue;

      found++;
      if ( !PL_unify_list(tail, head, tail) ||
	   !unify_clause_index(head, ci) )
	goto out;
      if ( ci->is_list )
      { if ( !add_deep_indexes(ci, head, tail) )
	  goto out;
      }
    }

    rc = found && PL_unify_nil(tail);
  }
out:
  release_def(def);

  return rc;
}

		 /*******************************
		 *         PROLOG FLAGS         *
		 *******************************/

typedef struct ci_flag
{ const char  *name;
  atom_t       symbol;
  unsigned int type;
  union {
    float *f;
    int   *i;
  } ptr;
} ci_flag;

#define CI_FFLAG(conf) \
  { .name = "ci_" #conf, .type = FT_FLOAT, .ptr.f = &GD->clause_index.conf }
#define CI_IFLAG(conf) \
  { .name = "ci_" #conf, .type = FT_INTEGER, .ptr.i = &GD->clause_index.conf }

static ci_flag ciflags[] =
{ CI_FFLAG(min_speedup),
  CI_FFLAG(max_var_fraction),
  CI_FFLAG(min_speedup_ratio),
  CI_IFLAG(max_lookahead),
  CI_IFLAG(min_clauses),
  { .name = 0 }
};

bool
ci_is_flag(atom_t key)
{ for(ci_flag *f = ciflags; f->name; f++)
  { if ( !f->symbol )
      f->symbol = PL_new_atom(f->name);
    if ( f->symbol == key )
      return true;
  }

  return false;
}

bool
ci_set_flag(DECL_LD term_t t, atom_t key)
{ for(ci_flag *f = ciflags; f->name; f++)
  { if ( !f->symbol )
      f->symbol = PL_new_atom(f->name);
    if ( f->symbol == key )
    { if ( f->type == FT_FLOAT )
      { double d;
	if ( PL_get_float_ex(t, &d) )
	{ *f->ptr.f = (float) d; /* safe cast */
	  return true;
	}
	return false;
      } else
      { int i;
	if ( PL_get_integer_ex(t, &i) )
	{ *f->ptr.i = i;
	  return true;
	}
	return false;
      }
    }
  }

  assert(0);
  return false;
}

bool
ci_get_flag(DECL_LD term_t t, atom_t key)
{ for(ci_flag *f = ciflags; f->name; f++)
  { if ( !f->symbol )
      f->symbol = PL_new_atom(f->name);
    if ( f->symbol == key )
    { if ( f->type == FT_FLOAT )
	return PL_unify_float(t, *f->ptr.f);
      else
	return PL_unify_integer(t, *f->ptr.i);
    }
  }
  assert(0);
  return false;
}

		 /*******************************
		 *             INIT             *
		 *******************************/

#define CI_CONF(name) GD->clause_index.name

void
initClauseIndexing(void)
{ i_tag_arg_info = 0;
  i_tag_hash = 0;

  CI_CONF(min_speedup)       = 1.5f;
  CI_CONF(max_var_fraction)  = 0.1f;
  CI_CONF(min_speedup_ratio) = 3.0f;
  CI_CONF(max_lookahead)     = 100;
  CI_CONF(min_clauses)       = 10;

  for(ci_flag *f = ciflags; f->name; f++)
  { f->symbol = 0;		/* allow restarting */
    if ( f->type == FT_FLOAT )
      setPrologFlag(f->name, f->type, *f->ptr.f);
    else
      setPrologFlag(f->name, f->type, *f->ptr.i);
  }
}


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

#define META PL_FA_TRANSPARENT

BeginPredDefs(index)
  PRED_DEF("$candidate_indexes",     3, candidate_indexes,     META)
  PRED_DEF("$set_candidate_indexes", 2, set_candidate_indexes, META)
EndPredDefs
