/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2016-2026, VU University Amsterdam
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

#ifndef _PL_TABLING_H
#define _PL_TABLING_H
#include "pl-trie.h"
#include "pl-idgset.h"

typedef enum
{ CLUSTER_ANSWERS,
  CLUSTER_SUSPENSIONS
} cluster_type;

#define DELAY_MAGIC	0x67e9124d
#define WORKLIST_MAGIC	0x67e9124e
#define COMPONENT_MAGIC	0x67e9124f

#define TF_MONOTONIC_LAZY	0x0001


		 /*******************************
		 *     GLOBAL ENTRY POINTS	*
		 *******************************/

typedef struct worklist_set
{ buffer members;
} worklist_set;

typedef struct component_set
{ buffer members;
} component_set;

typedef enum
{ SCC_ACTIVE=0,
  SCC_MERGED,
  SCC_COMPLETED
} scc_status;

typedef enum
{ SCC_NEG_NONE=0,				/* no negative nodes */
  SCC_NEG_DELAY,
  SCC_NEG_SIMPLIFY
} scc_neg_status;

typedef struct tbl_component
{ int			magic;			/* COMPONENT_MAGIC */
  word		handle;			/* Prolog handle (integer) or 0 */
  struct PL_local_data *owner;			/* Thread that created me */
  scc_status		status;			/* SCC_* */
  scc_neg_status	neg_status;		/* SCC_NEG_* */
  size_t		simplifications;        /* # simplifications */
  struct tbl_component *parent;
  component_set        *children;		/* Child components */
  component_set        *merged;			/* Child components */
  worklist_set         *worklist;		/* Worklist of current query */
  worklist_set         *created_worklists;	/* Worklists created */
  worklist_set	       *delay_worklists;	/* Worklists in need for delays */
  trie		       *leader;			/* Leading variant */
  int64_t		inferences;		/* At creation; cost when complete */
  struct					/* Dropping intermediate tables */
  { atom_t		symbol;			/* Registered leader if droppable */
    size_t		size;			/* Memory of the table */
    uint64_t		gen_calls;		/* gen_call at completion */
    int64_t		recompute;		/* Cost to recompute if dropped */
  } drop;
} tbl_component;

typedef struct tbl_status
{ tbl_component *scc;				/* The SCC we are working on */
  struct tbl_status *prev;			/* Older saved status */
  int		 hsc;				/* We have an active SCC */
  int		 iac;				/* We are in answer completion */
  int		 iap;				/* We are in assert propagation */
  tbl_component *fresh;				/* Fresh, leader not running */
} tbl_status;

void save_tabling_status(tbl_status *stat);
void restore_tabling_status(tbl_status *stat);


		 /*******************************
		 *	   TABLE WORKLIST	*
		 *******************************/

typedef struct cluster
{ cluster_type type;
  struct cluster *next;
  struct cluster *prev;
  buffer members;
  struct sindex_table *sindex;		/* Suspensions by key paths, or NULL */
  size_t sindex_tried;			/* Size at which no key split them */
  bool paired;				/* Suspensions met an answer cluster */
} cluster;

typedef struct late_delay		/* See add_to_wl_late_delays() */
{ struct trie  *variant;		/* Table of the goal */
  trie_node    *answer;			/* Its answer or NULL (negative) */
  bool		instance;		/* Instance of an answer */
} late_delay;

typedef struct worklist
{ cluster      *head;			/* answer and dependency clusters */
  cluster      *tail;
  cluster      *riac;			/* rightmost inner answer cluster */
  cluster      *free_clusters;		/* clusters to reuse */
  int		magic;			/* WORKLIST_MAGIC */
  word		handle;			/* Prolog handle (integer) or 0 */
  struct PL_local_data *owner;		/* Thread completing my table */
  unsigned	ground : 1;		/* Ground call (early completion) */
  unsigned	executing : 1;		/* $tbl_wkl_work/7 in progress */
  unsigned	in_global_wl : 1;	/* already in global worklist */
  unsigned	negative : 1;		/* this is a suspended negation */
  unsigned	neg_delayed : 1;	/* Negative node was delayed */
  unsigned	has_answers : 1;	/* At least one unconditional answer */
  unsigned	answer_completed : 1;	/* Is answer completed */
  unsigned	depend_abolish : 1;	/* Scheduled for depending abolish */
  unsigned	needs_answer_gc : 1;	/* Contains garbage answers */
  size_t	undefined;		/* #undefined answers */

  tbl_component*component;		/* component I belong to */
  trie	       *table;			/* My answer table */
  struct wkl_step_state *step;		/* State of $tbl_wkl_work/7 */
  Definition	predicate;		/* Predicate we are associated with */

  buffer	delays;			/* Delayed answers */
  buffer	late_delays;		/* Propagate at completion (late_delay) */
} worklist;


		 /*******************************
		 *	    DELAY LISTS		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A `delay_list` represents a conjunction of conditions. Each condition is
either a negative literal <~L> or  a   positive  literal  with an answer
<L,A>.

Delay lists are associated with an answer. An   answer can have a set of
delay lists (`delay_list_set`) and are combined in a `delay_info` struct
that provides information  about  the  variant   for  which  this  is  a
condition.

A `worklist` points at  the  delay  list   elements  for  which  it is a
condition. After resolving a worklist (answer  for positive literals) we
should go over the places where  its   associated  variant  is used as a
condition and

  - Delete the condition from the delay list if the condition is
    satified. If all conditions are satified propagate using the
    resolved answer.
  - Delete the answer from the answer trie and propage that.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct delay_usage
{ buffer	     answers;		/* trie_node * to conditional answers */
} delay_usage;

typedef struct delay
{ trie		    *variant;		/* Answer trie */
  trie_node         *answer;		/* Answer in there (NULL for negative) */
} delay;

typedef struct delay_set
{ size_t	     offset;		/* offset in delays */
  size_t	     size;		/* size of the conjunction */
  unsigned	     active;		/* active members of conjunction */
} delay_set;

typedef struct delay_info
{ trie_node      *variant;		/* Variant trie node */
  unsigned	  has_share_records;	/* We have variable sharing records */
  buffer          delay_sets;		/* The disjunctive conditions */
  buffer	  delays;		/* Store for the delays */
} delay_info;


		 /*******************************
		 *	       IDG		*
		 *******************************/

#define IDG_NODE_MAGIC 0x347e54d2
#define IDG_MDEP_MAGIC 0x745af3b0
#define IDG_MDEP_DEAD  0x745af3b1	/* freed; see free_mdep() */

/* The edges child->parent are in child->affected and parent->dependent.
   For a monotonic dependency, child->mono->deps maps the parent to the
   chain of idg_mdep structures of the edge.  The chain ends in the
   child.  `concurrent` is set if other threads may modify the edge sets,
   i.e., the node is shared or has an edge to a shared node.  See
   pl-idgset.h.

   There is an idg_node for each incremental table and each call to an
   incremental dynamic predicate, so we keep it small: the fields for
   monotonic dependencies are in idg_mono, which only nodes that have
   monotonic dependencies allocate (idg_ensure_mono()).
*/

typedef struct idg_mono
{ TablePP	deps;			/* parent -> idg_mdep chain */
  trie	       *index;			/* Monotonic dependencies by skeleton */
  TablePP	index_deps;		/* index leaf -> its dependencies */
} idg_mono;

typedef struct idg_node
{ int           magic;			/* IDG_NODE_MAGIC */
  bool		concurrent;		/* Other threads modify the sets */
  trie	       *atrie;			/* answer trie */
  idg_set	affected;		/* parent IDG nodes */
  idg_set	dependent;		/* child IDG nodes */
  idg_set_block *lingering;		/* replaced blocks of both sets */
  idg_mono     *mono;			/* monotonic dependencies or NULL */
  struct idg_registry *registry;	/* registry we are in */
  unsigned	registry_index;		/* our slot in it */
  unsigned	answer_count;		/* #answers in previous complete state */
  unsigned	falsecount;		/* Invalidate count */
  unsigned	changes;		/* Shared: # changes (see idg_eval_end()) */
  Buffer	mono_pending;		/* Shared: deferred monotonic answers */
  unsigned	eval_changes;		/* Shared: changes at start of evaluation */
  unsigned	inserting;		/* Shared: threads adding monotonic answers */
#ifdef O_TRIE_STATS
  struct
  { unsigned	invalidated;		/* # times it was invalidated */
    unsigned	reevaluated;		/* # times it was re-evaluated */
  } stats;
#endif
				/* Other threads update the flags below */
				/* of shared nodes: no bit fields */
  bool		new_answer;		/* Update generated a new answer */
  bool		reevaluating;		/* currently re-evaluating */
  bool		lazy_queued;		/* There are answers queued */
  bool		force_reeval;		/* Forced reevaluation for monotonic */
  bool		mono_reevaluating;	/* Monotonic reevaluation in progress */
  bool		mono_claimed;		/* Shared: claimed for lazy reeval */
  unsigned	aborted : 1;		/* re-evaluation was aborted */
  unsigned	monotonic : 1;		/* Associated predicate is monotonic */
  unsigned	lazy : 1;		/* Lazy monotonic node */
  unsigned	tt_notrail : 1;		/* Do not trail new monotonic answers */
  unsigned	tt_new_dep : 1;		/* New dependency on transition mod */
  unsigned	mono_dep_seen : 1;	/* Has had a monotonic dependency */
} idg_node;


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Linked list of dependencies for monotonic tabling.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct idg_mdep
{ int            magic;			/* IDG_MDEP_MAGIC */
  unsigned	 lazy : 1;		/* Dependency is lazy */
  unsigned int	 hash;			/* Murmur hash of dependency */
  fastheap_term *dependency;		/* dependency structure */
  union
  { idg_node    *child;			/* Final child node */
    struct idg_mdep *dep;		/* Other dependency */
    void *any;
  } next;
  Buffer	 queue;			/* Unprocessed answers */
  union
  { trie_node     *index_node;		/* Leaf in the child's mono_index */
    struct idg_mdep *next_dead;		/* IDG_MDEP_DEAD: see free_mdep() */
  };
  struct idg_mdep *same_key;		/* Next dependency on index_node */
} idg_mdep;

#define TRIE_ARRAY_PREALLOCATED 7

typedef struct trie_array
{ trie **blocks[MAX_BLOCKS];
  trie *preallocated[TRIE_ARRAY_PREALLOCATED];
} trie_array;

typedef struct node_array		/* table_props.start_id --> node */
{ trie_node **blocks[MAX_BLOCKS];
  trie_node *preallocated[TRIE_ARRAY_PREALLOCATED];
} node_array;


		 /*******************************
		 *    TRANSACTION RECORDING	*
		 *******************************/

#define TT_TBL_INVALIDATE	0x001

typedef struct tbl_trail
{ Table		tables;			/* Affected tables */
  buffer	actions;
} tbl_trail;

typedef enum tbl_trail_type
{ TT_ANSWER = 1
} tbl_trail_type;

typedef struct tbl_trail_any
{ tbl_trail_type	type;		/* TT_* */
} tbl_trail_any;

typedef struct tbl_trail_table
{ tbl_trail_type	type;		/* TT_TABLE */
  atom_t		symbol;
} tbl_trail_table;

typedef struct tbl_trail_answer
{ tbl_trail_type	type;		/* TT_ANSWER */
  trie                 *atrie;
  trie_node	       *answer;
} tbl_trail_answer;


		 /*******************************
		 *     PREDICATE PROPERTIES	*
		 *******************************/

#define TP_TABLED	(0x0001)	/* Predicate is tabled */
#define TP_MONOTONIC	(0x0002)	/* Monotonic tabling */
#define TP_SHARED	(0x0004)	/* Shared tabling */
#define TP_OPAQUE	(0x0008)	/* Declared opaque */
#define TP_LAZY		(0x0010)	/* Lazy (monotonic) */
#define TP_INCREMENTAL	(0x0020)	/* Incremental tabling */
#define TP_VARIANT	(0x0040)	/* Plain variant tabling (S_TABLED) */

typedef enum
{ SUB_PATTERNS_NONE = 0,		/* No flat table recorded */
  SUB_PATTERNS_WORD,			/* sub_patterns.bits */
  SUB_PATTERNS_LIST			/* sub_patterns.list */
} sub_pattern_type;

typedef struct sub_pattern_node
{ struct sub_pattern_node *next;	/* Next (older) pattern */
  unsigned int	bound;			/* # bound arguments */
  uint64_t	mask[];			/* (arity+63)/64 words */
} sub_pattern_node;

typedef struct table_props
{ unsigned int	flags;			/* TP_* flags */
  size_t	abstract;		/* IDG abstraction */
  size_t	subgoal_abstract;	/* Subgoal abstraction */
  size_t	answer_abstract;	/* Answer abstraction */
  size_t	max_answers;		/* Answer count limit */
  Buffer	lazy_queue;		/* Queued clauses for monotonic tabling */
  unsigned int	start_id;		/* Index in the start node arrays */
					/* Subsumptive tabling: */
  bool		sub_unknown;		/* Tables sub_patterns misses */
  sub_pattern_type sub_type;		/* Representation of sub_patterns */
  union
  { uint64_t	bits;			/* Masks of arity <= 6 */
    sub_pattern_node *list;		/* Masks of a wider predicate */
  } sub_patterns;			/* Bound-argument masks of flat tables */
} table_props;

#define SUB_PATTERN_WORD_ARITY 6	/* 2^6 masks fit sub_patterns.bits */

/* An update of a shared incremental dynamic predicate.  See "UPDATE LOG"
 * in pl-tabling.c.  For TBL_UPD_PREDICATE, the clause is one of the
 * clauses that changed and represents its predicate.
 */

typedef enum tbl_upd_action
{ TBL_UPD_ASSERT = 0,			/* Clause was asserted */
  TBL_UPD_RETRACT,			/* Clause was retracted */
  TBL_UPD_PREDICATE			/* Many clauses of the predicate */
} tbl_upd_action;

typedef struct tbl_update
{ Clause	clause;			/* Asserted or retracted clause */
  gen_t		generation;		/* Generation of the update */
  int		writer;			/* Thread id of the updater */
  tbl_upd_action action;		/* What happened */
} tbl_update;

/* A transaction that commits more than this number of updates to
 * a predicate logs a single TBL_UPD_PREDICATE entry for them.
 */

#define TBL_UPD_COALESCE 64

/* True if updates of def must be logged for other threads: def is a
 * shared dynamic predicate whose updates are handled by dyn_update/2
 * (incremental, not opaque) or monotonic_update/2 (monotonic).  See
 * '$set_table_wrappers'/1.  Must be called holding L_GENERATION.
 */

static inline bool
tbl_logged_tp(unsigned int flags)
{ return ( !(flags&TP_TABLED) &&
	   ( (flags&(TP_INCREMENTAL|TP_OPAQUE)) == TP_INCREMENTAL ||
	     (flags&TP_MONOTONIC) ) );
}

static inline bool
tbl_tracked_update(Definition def)
{ return ( def->tabling &&
	   tbl_logged_tp(def->tabling->flags) &&
	   (def->flags&(P_DYNAMIC|P_THREAD_LOCAL|P_LOCALISED)) == P_DYNAMIC );
}

static inline bool
tbl_logged_update(Definition def)
{
#ifdef O_PLMT
  return ( unlikely(GD->tabling.update_log.subscribers > 0) &&
	   tbl_tracked_update(def) );
#else
  return false;
#endif
}

/* A committed update of a tracked predicate.  See tbl_commit_shared() */

typedef struct tbl_commit_update
{ Clause	clause;
  tbl_upd_action action;
} tbl_commit_update;


		 /*******************************
		 *	     PROTOTYPES		*
		 *******************************/

/* Result of I_TBL_COMPLETE.  See tbl_run_complete() */
typedef enum tbl_run_status
{ TBL_RUN_ERROR,			/* there is an exception */
  TBL_RUN_FAIL,				/* fail '$tbl_run'/9 */
  TBL_RUN_EXIT,				/* succeed deterministically */
  TBL_RUN_CONTINUE			/* continue in Prolog */
} tbl_run_status;

#if USE_LD_MACROS
#define		transaction_commit_tables(_)		LDFUNC(transaction_commit_tables, _)
#define		transaction_rollback_tables(_)		LDFUNC(transaction_rollback_tables, _)
#define		tbl_push_delay(atrie, wrapper, answer)	LDFUNC(tbl_push_delay, atrie, wrapper, answer)
#define		idg_add_dyncall(def, ctrie, variant)	LDFUNC(idg_add_dyncall, def, ctrie, variant)
#define		tbl_get_restraint_flag(t, key)		LDFUNC(tbl_get_restraint_flag, t, key)
#define		tbl_set_restraint_flag(t, key)		LDFUNC(tbl_set_restraint_flag, t, key)
#define		tbl_complete_answer_clause(def)		LDFUNC(tbl_complete_answer_clause, def)
#define		put_supervisor_goal(t, def, abstract)	LDFUNC(put_supervisor_goal, t, def, abstract)
#define		tbl_leader_finished(old, catcher, scc, wrapper) \
		LDFUNC(tbl_leader_finished, old, catcher, scc, wrapper)
#define		tbl_run_start(fr)			LDFUNC(tbl_run_start, fr)
#define		tbl_run_complete(fr)			LDFUNC(tbl_run_complete, fr)
#define		tbl_run_discard(scc)			LDFUNC(tbl_run_discard, scc)
#define		tbl_discard_fresh_component(_)		LDFUNC(tbl_discard_fresh_component, _)
#define		tbl_reset_add_answer(fr)		LDFUNC(tbl_reset_add_answer, fr)
#define		tbl_illegal_cut(fr)			LDFUNC(tbl_illegal_cut, fr)
#define		tbl_log_update(cl, action, gen)	LDFUNC(tbl_log_update, cl, action, gen)
#define		tbl_commit_shared(updates)		LDFUNC(tbl_commit_shared, updates)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

int	transaction_commit_tables(void);
int	transaction_rollback_tables(void);
void	merge_tabling_trail(tbl_trail *into, tbl_trail *from);

void	clearThreadTablingData(PL_local_data_t *ld, bool exit);
term_t	init_delay_list(void);
void	tbl_push_delay(atom_t atrie, Word wrapper,
		       trie_node *answer);
int	answer_is_conditional(trie_node *answer);
void	untable_from_clause(Clause cl);
void	initTabling(void);
void	cleanupTabling(void);
int	idg_add_dyncall(Definition def, trie *ctrie,
			term_t variant);
int	tbl_is_predicate_attribute(atom_t key);
void	tbl_reset_tabling_attributes(Definition def);
void	tbl_free_table_props(Definition def);
int	tbl_get_predicate_attribute(Definition def,
				    atom_t att, term_t value);
int	tbl_set_predicate_attribute(Definition def,
				    atom_t att, term_t value);
int	tbl_is_restraint_flag(atom_t key);
int	tbl_get_restraint_flag(term_t t, atom_t key);
int	tbl_set_restraint_flag(term_t t, atom_t key);
int	setMonotonicMode(atom_t a);
void	tbl_set_incremental_predicate(Definition def, int val);
atom_t	tbl_complete_answer_clause(Definition def);
trie_node *tbl_single_answer(trie *atrie);
void	tbl_release_node(trie *trie, trie_node *n);
void	tbl_move_delayinfo(trie_node *n);
bool	tbl_leader_finished(term_t old, term_t catcher,
			    term_t scc, term_t wrapper);
bool	tbl_run_start(LocalFrame fr);
tbl_run_status tbl_run_complete(LocalFrame fr);
bool	tbl_run_discard(term_t scc);
void	tbl_discard_fresh_component(void);
bool	tbl_reset_add_answer(LocalFrame fr);
bool	tbl_illegal_cut(LocalFrame fr);
bool	put_supervisor_goal(term_t t, Definition def, bool abstract);
#ifdef O_PLMT
Clause	tbl_log_update(Clause cl, tbl_upd_action action, gen_t gen);
bool	tbl_commit_shared(Buffer updates);
void	tbl_update_log_unsubscribe(PL_local_data_t *ld);
bool	tbl_set_update_log_size(size_t size);
#endif

#undef LDFUNC_DECLARATIONS

#endif /*_PL_TABLING_H*/
