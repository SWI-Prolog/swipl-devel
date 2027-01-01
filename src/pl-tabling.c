/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2017-2025, VU University Amsterdam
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
#include "pl-comp.h"
#include "pl-arith.h"
#include "pl-tabling.h"
#include "pl-copyterm.h"
#include "pl-wrap.h"
#include "pl-event.h"
#include "pl-allocpool.h"
#include "pl-dbref.h"
#include "pl-prims.h"
#include "pl-gc.h"
#include "pl-fli.h"
#include "pl-wam.h"
#include "pl-proc.h"
#include "pl-pro.h"
#include "pl-write.h"
#include "pl-util.h"
#include "pl-supervisor.h"
#include "os/pl-prologflag.h"
#include "pl-termhash.h"
#include "pl-variant.h"
#include "pl-index.h"
#include "pl-attvar.h"
#include "pl-modul.h"
#ifdef HAVE_SCHED_YIELD
#include <sched.h>
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
We provide two answer completion strategies:

  - Eager AC: #define O_AC_EAGER 1
    Complete each component fully before continuing to the next.
  - Lazy AC:  #undef O_AC_EAGER
    Only complete the leader of a component.  This is what XSB is
    doing.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define O_AC_EAGER 1
// #undef O_AC_EAGER

#define record_t fastheap_term *
#define PL_record(t)      term_to_fastheap_ex(t, true) /* thread-local */
#define PL_recorded(r, t) put_fastheap(r, t)
#define PL_erase(r)	  free_fastheap(r)

#define SINDEX_MAX	32
#define SINDEX_DEPTH	((int)sizeof(unsigned)) /* path levels, a byte each */
#define SINDEX_ARGS	0xff		/* last argument number in a path */

/* A key of a call-subsumption instance and the path it is at: argument
 * numbers from the skeleton down, a byte each, the skeleton's argument
 * in the lowest byte, so a path up to SINDEX_ARGS is an argument of the
 * skeleton.  A subgoal_abstract(N) table abstracts compound arguments,
 * so the keys that tell its callers apart are often a few levels down:
 * in ret(args(R,edge(A,B,C))) the keys of A, B and C are at the paths
 * 1.2.1, 1.2.2 and 1.2.3, read from the skeleton down.
 */

typedef struct sindex_key
{ unsigned	path;
  unsigned	key;
} sindex_key;

/* Describes how the keys of the arguments of a flat answer make the keys
 * of the answer for the target of a `forward` suspension.  See
 * wkl_forward().
 */

#define FORWARD_MAX_ARGS 16

typedef struct forward_arg
{ word		key;		/* constant */
  int		from;		/* argument of the answer or -1: constant */
} forward_arg;

typedef struct forward_map
{ word		target;		/* handle of the target worklist */
  functor_t	functor;	/* functor of the target skeleton */
  unsigned int	src_arity;	/* arity of the answer */
  unsigned int	arity;		/* arity of the target */
  forward_arg	args[];
} forward_map;

typedef struct suspension
{ record_t	term;		/* dependency/5 term with TNOT flag */
  record_t	instance;	/* Filter for call subsumption */
  sindex_key   *keys;		/* Index to find filter candidates */
  uintptr_t	info;		/* forward_map and SP_* flags */
} suspension;

/* A suspension is kept at 4 pointers as programs may have many small
 * clusters.  The flags use the low bits of the pointer to the
 * forward_map, which is NULL if it cannot forward answers by key.
 */

#define SP_EXACT	0x1		/* keys decide on atomic answers */
#define SP_FORWARD	0x2		/* only adds the answer to its target */
#define SP_FLAGS	(SP_EXACT|SP_FORWARD)

#define SP_IS_EXACT(sp)	  (!!((sp)->info & SP_EXACT))
#define SP_IS_FORWARD(sp) (!!((sp)->info & SP_FORWARD))
#define SP_MAP(sp)	  ((forward_map*)((sp)->info & ~(uintptr_t)SP_FLAGS))

/* Index of a suspension cluster on a few key paths.  Each member is
 * placed under the first path it has a key at, if any.  The members
 * under a path with the same key form a chain from the last to the
 * first through `prev`, as do the members no path keys, and all the
 * members under a path form one through `prev_all`, so walking chains
 * from their heads visits members in the order of the scan, from the
 * top of the cluster to its base.
 */

typedef struct sindex_path
{ unsigned	path;
  Table		heads;		/* key -> last member with that key, plus 1 */
  ssize_t	all;		/* last member under the path, or -1 */
} sindex_path;

/* A chain of an answer's candidates and the next member on it */

typedef struct sindex_cursor
{ ssize_t	at;		/* next member on the chain, or -1 */
  const ssize_t *link;		/* member -> previous member on the chain */
} sindex_cursor;

/* One cursor per path and one for the unkeyed members are enough for
 * the one completion step that iterates a cluster at a time.
 */

typedef struct sindex_table
{ ssize_t      *prev;		/* member -> previous with its key, or unkeyed */
  ssize_t      *prev_all;	/* member -> previous member under its path */
  size_t	allocated;	/* entries in prev and prev_all */
  ssize_t	unkeyed;	/* last member no path keys, or -1 */
  size_t	built;		/* members when the paths were chosen */
  sindex_cursor *cursors;	/* npaths+1, after paths */
  size_t	npaths;
  sindex_path	paths[];	/* in the order chosen */
} sindex_table;

typedef struct answer
{ trie_node    *node;		/* Point into answer trie */
} answer;

/* Index of an answer cluster that meets an indexed suspension cluster:
 * per path of the suspension index, the answers with the same key there
 * form a chain from the last to the first, as do those that are unbound
 * at the path.  Used to pass a suspension all its answers.
 */

typedef struct aindex_path
{ Table		heads;		/* key -> last answer with that key, plus 1 */
  ssize_t	wild;		/* last answer unbound at the path, or -1 */
  ssize_t      *prev;		/* answer -> previous on its chain */
  bool		exact;		/* keys identify the terms at the path */
} aindex_path;

typedef struct aindex_table
{ size_t	npaths;
  aindex_path	paths[];	/* as sindex_table.paths */
} aindex_table;

typedef struct wkl_step_state
{ worklist     *list;		/* worklist we enumerate */
  cluster      *acp;		/* Current answer cluster */
  cluster      *scp;		/* Current suspension cluster */
  answer       *answer;		/* Current answer */
  size_t	acp_index;	/* Index in answer cluster */
  struct
  { suspension *base;
    suspension *top;
    suspension *here;
  } suspensions;
  int		keys_inited;	/* #Initialized keys */
  bool		keys_exact;	/* keys identify the answer's arguments */
  sindex_key	keys[SINDEX_MAX]; /* suspension matching */
  sindex_table *sindex;		/* Index of scp or NULL */
  int		candidates;	/* CAND_* below */
  bool		by_suspension;	/* pass each suspension all answers */
  bool		decided;	/* the chain we are on holds only matches */
  aindex_table *aindex;		/* Index of acp or NULL (by_suspension) */
  ssize_t	at;		/* current answer (by_suspension) */
  ssize_t	at_wild;	/* chain to do after the current one or -1 */
  const ssize_t *prev;		/* links of the current chain or NULL */
  size_t	link;		/* Link for the last work or 0 */
  int		sharing;	/* SHARE_*: status of $tbl_wkl_answer/3 */
} wkl_step_state;

#define CAND_UNDECIDED	0	/* new answer, its candidates not looked up */
#define CAND_ALL	1	/* visit every suspension */
#define CAND_KEYED	2	/* visit the members sindex's cursors are on */

#if USE_LD_MACROS
#define	tbl_create_subcomponent(leader)			LDFUNC(tbl_create_subcomponent, leader)
#define	wkl_add_answer(wl, node)			LDFUNC(wkl_add_answer, wl, node)
#define	wkl_mode_add_answer(wl, trie, answer, delays)	LDFUNC(wkl_mode_add_answer, wl, trie, answer, delays)
#define	tbl_put_moded_args(t, node)			LDFUNC(tbl_put_moded_args, t, node)
#define	unify_skeleton(trie, wrapper, skel)		LDFUNC(unify_skeleton, trie, wrapper, skel)
#define	idg_init_variant(atrie, def, variant)		LDFUNC(idg_init_variant, atrie, def, variant)
#define	unify_component_status(t, scc)			LDFUNC(unify_component_status, t, scc)
#define	idg_add_edge(atrie, ctrie)			LDFUNC(idg_add_edge, atrie, ctrie)
#define	idg_set_current_wl(wlref)			LDFUNC(idg_set_current_wl, wlref)
#define	link_answer(wl, node)				LDFUNC(link_answer, wl, node)
#define	link_suspension(susp, dep)			LDFUNC(link_suspension, susp, dep)
#define	link_work(wl, sp, an, answer, target)		LDFUNC(link_work, wl, sp, an, answer, target)
#define	unlink_work(link)				LDFUNC(unlink_work, link)
#define	link_true(node)					LDFUNC(link_true, node)
#define	link_false(atrie)				LDFUNC(link_false, atrie)
#define	link_fresh(atrie)				LDFUNC(link_fresh, atrie)
#define	claim_answer_table(atrie, clrefp, flags)	LDFUNC(claim_answer_table, atrie, clrefp, flags)
#define	table_status_reeval_wait(atrie)			LDFUNC(table_status_reeval_wait, atrie)
#define	tripwire_answers_for_subgoal(wl)		LDFUNC(tripwire_answers_for_subgoal, wl)
#define	tripwire_incomplete_subgoals(def)		LDFUNC(tripwire_incomplete_subgoals, def)
#define	tripwire_scc_subgoals(wl, size0)		LDFUNC(tripwire_scc_subgoals, wl, size0)
#define	generalise_answer_substitution(spec, gen)	LDFUNC(generalise_answer_substitution, spec, gen)
#define	new_mdep(t)					LDFUNC(new_mdep, t)
#define	tt_has_modified_dependencies(atrie)		LDFUNC(tt_has_modified_dependencies, atrie)
#define	tt_add_table(atrie, flags)			LDFUNC(tt_add_table, atrie, flags)
#define	atrie_answer_event(atrie, node)			LDFUNC(atrie_answer_event, atrie, node)
#define	inner_is_monotonic(_)				LDFUNC(inner_is_monotonic, _)
#define	mono_queue_answer(atrie, ans, an)		LDFUNC(mono_queue_answer, atrie, ans, an)
#define	force_reeval(n)					LDFUNC(force_reeval, n)
#define find_dep(mdep, dep, found)			LDFUNC(find_dep, mdep, dep, found)
#define mono_index_find(src, consumer, dep, found)	LDFUNC(mono_index_find, src, consumer, dep, found)
#ifdef O_PLMT
#define tbl_sync_wanted(_)				LDFUNC(tbl_sync_wanted, _)
#define tbl_sync_point(def)				LDFUNC(tbl_sync_point, def)
#endif
#define mono_index_insert(src, consumer, mdep, dep)	LDFUNC(mono_index_insert, src, consumer, mdep, dep)
#define mono_index_build(src)				LDFUNC(mono_index_build, src)
#define	set_idg_current(atrie)				LDFUNC(set_idg_current, atrie)
#define idg_current(_)					LDFUNC(idg_current, _)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool	destroy_answer_trie(trie *atrie);
static bool	set_idg_current(trie *atrie);
static trie *	idg_current(void);
static bool	delayed_destroy_table(trie *atrie);
static void	free_worklist(worklist *wl);
static void	clean_worklist(worklist *wl);
static void	destroy_depending_worklists(worklist *wl0);
#ifdef O_PLMT
static void	abolish_shared_table(trie *atrie);
#endif
static void	free_worklist_set(worklist_set *wls, int freewl);
static void	add_global_worklist(worklist *wl);
static tbl_component *tbl_create_subcomponent(trie *leader);
static worklist *tbl_add_worklist(trie *atrie, tbl_component *scc);
static bool	wl_has_work(const worklist *wl);
static cluster *new_answer_cluster(worklist *wl, answer *first);
static void	wkl_append_left(worklist *wl, cluster *c);
static bool	wkl_add_answer(worklist *wl, trie_node *node);
static trie_node* wkl_mode_add_answer(worklist *wl, trie *trie, term_t answer,
				      term_t delays);
static bool	tbl_put_moded_args(term_t t, trie_node *node);
static void	del_child_component(tbl_component *parent, tbl_component *child);
static void	free_components_set(component_set *cs, int destroy);
static bool	unify_skeleton(trie *trie, term_t wrapper, term_t skel);
#ifdef O_DEBUG
static void	print_worklist(const char *prefix, worklist *wl);
static void	print_delay(const char *msg,
			    trie_node *variant, trie_node *answer);
static void	print_answer(const char *msg, trie_node *answer);
static bool	put_delay_info(term_t t, trie_node *answer);
static void	print_answer_table(trie *atrie, const char *msg, ...);
#endif
static bool	simplify_component(tbl_component *scc);
static void	idg_destroy(idg_node *node);
static void	idg_destroy_private(idg_node *node);
static void	idg_clean_affected(idg_node *node);
static void	idg_clean_dependent(idg_node *node);
static void	idg_free_mdeps(idg_node *child, idg_node *parent);
static void	idg_release_registry(PL_local_data_t *ld);
static void	idg_reset(idg_node *node);
static bool	idg_init_variant(trie *atrie, Definition def, term_t variant);
static void	reeval_complete(trie *atrie);
static void	reset_reevaluation(trie *atrie);
static bool	unify_component_status(term_t t, tbl_component *scc);
static bool	simplify_answer(worklist *wl, trie_node *answer, int truth,
				bool evaluating);
static bool	table_is_incomplete(trie *trie);
static void	free_node_array(node_array *a);
static int	idg_add_edge(trie *atrie, trie *ctrie);
static bool	idg_set_current_wl(term_t wlref);
static void	link_answer(worklist *wl, trie_node *node);
static bool	link_suspension(record_t susp, term_t dependency);
static size_t	link_work(worklist *wl, const suspension *sp,
			  trie_node *an, term_t answer, term_t target);
static void	unlink_work(size_t link);
static void	link_true(trie_node *node);
static void	link_false(trie *atrie);
static void	link_fresh(trie *atrie);
static void	clear_links(PL_local_data_t *ld);
static void	free_links(PL_local_data_t *ld);
#ifdef O_PLMT
static bool	claim_answer_table(trie *atrie, atom_t *clrefp,
				   int flags);
#endif
static atom_t	table_status_reeval_wait(trie *atrie);
static atom_t	tripwire_answers_for_subgoal(worklist *wl);
static bool	generalise_answer_substitution(term_t spec, term_t gen);
static bool	add_answer_count_restraint(void);
static bool	add_radial_restraint(void);
static bool	tbl_wl_tripwire(worklist *wl, atom_t action, atom_t wire);
static bool	tbl_pred_tripwire(Definition def, atom_t action, atom_t wire);
static bool	tripwire_incomplete_subgoals(Definition def);
static bool	tripwire_scc_subgoals(worklist *wl, size_t size0);
static idg_mdep *new_mdep(term_t t);
static void	free_mdep(idg_mdep *mdep);
static void	free_dead_mdeps(PL_local_data_t *ld);
static void	mdep_empty_queue(idg_mdep *mdep, size_t del);
static void	mdep_empty_queues(idg_mdep *mdep);
static int	mdep_unify_answers(term_t t, idg_mdep *mdep);
static void	prune_deleted_mdeps(idg_node *idg);
static void	tt_abolish_table(trie *atrie);
static bool	tt_has_modified_dependencies(trie *atrie);
#ifdef O_PLMT
static bool	tbl_sync_wanted(void);
static bool	tbl_sync_point(Definition def);
#else
#define tbl_sync_point(def) true
#endif
static void	tt_add_table(trie *atrie, int flags);
static bool	atrie_answer_event(trie *atrie, trie_node *node);
static table_props *get_predicate_table_props(Definition def);
static bool	inner_is_monotonic(void);
static int	mono_queue_answer(trie *atrie, term_t ans, word an);
static void	force_reeval(idg_node *n);
static int	idg_changed(trie *atrie, int flags);
static trie    *idg_propagate_change(idg_node *n, int flags);
static int	find_dep(idg_mdep *mdep, term_t dep, idg_mdep **found);
static int	mono_index_find(idg_node *src, idg_node *consumer, term_t dep,
				idg_mdep **found);
static bool	mono_index_insert(idg_node *src, idg_node *consumer,
				  idg_mdep *mdep, term_t dep);
static bool	mono_index_build(idg_node *src);
static void	mono_index_release(idg_node *src);
#undef LDFUNC_DECLARATIONS

/* Count walks over monotonic dependencies that saved an mdep to resume
   from: mdep_walk_suspend() when one first yields, mdep_walk_end() when
   it is done or cut.  See free_mdep().
*/

#define mdep_walk_suspend(_) LDFUNC(mdep_walk_suspend, _)
static inline void
mdep_walk_suspend(DECL_LD)
{ LD->tabling.mdeps.walks++;
}

#define mdep_walk_end(_) LDFUNC(mdep_walk_end, _)
static inline void
mdep_walk_end(DECL_LD)
{ if ( --LD->tabling.mdeps.walks == 0 && LD->tabling.mdeps.dead )
    free_dead_mdeps(LD);
}

static idg_mdep *idg_mdeps(idg_node *child, idg_node *parent);

#define WL_IS_SPECIAL(wl)  (((intptr_t)(wl)) & 0x1)
#define WL_IS_WORKLIST(wl) ((wl) && !WL_IS_SPECIAL(wl))

#define WL_GROUND   ((worklist *)0x21)
#define WL_DYNAMIC  ((worklist *)0x41)

#define WLFS_FREE_NONE		0x0000
#define WLFS_KEEP_COMPLETE	0x0001
#define WLFS_FREE_ALL		0x0002
#define WLFS_DISCARD_INCOMPLETE	0x0004

#define DV_DELETED		((trie*)0x1)
#define DA_NONGROUND		((trie_node*)0x2) /* answer of DV_DELETED */
#define DL_UNDEFINED		((delay_info*)0x1)

#define DL_IS_DELAY_LIST(dl)	((dl) && (dl) != DL_UNDEFINED)

/* As few answers have delay info, we do not want to add a field for it to
   each trie node.  Answer nodes are leaves, so we use the field for the
   children, tagged with TRIE_NODE_DATA.  Should the node have children,
   the delay info is in a table.  TN_DELAYINFO tells the node has delay
   info.  release_answer_node() removes it when the node goes.

   The table used to hold all delay info.  A lookup is typically a cache
   miss if there are many conditional answers.
*/

static TablePP answer_delay_infos;	/* trie_node -> delay_info */

static inline delay_info *
node_delayinfo(const trie_node *n)
{ if ( ison(n, TN_DELAYINFO) )
  { trie_children c = n->children;

    if ( likely(c&TRIE_NODE_DATA) )
      return (delay_info*)(c&~(trie_children)TRIE_NODE_DATA);

    GET_LD
    return lookupHTablePP(answer_delay_infos, (void*)n);
  }

  return NULL;
}

static void
set_node_delayinfo(trie_node *n, delay_info *di)
{ GET_LD

  if ( di )
  { bool in_table = ( ison(n, TN_DELAYINFO) &&
		      !(n->children&TRIE_NODE_DATA) );

    if ( likely(!in_table && !node_children(n)) )
    { n->children = (trie_children)di|TRIE_NODE_DATA;
      MEMORY_RELEASE();
    } else
    { updateHTablePP(answer_delay_infos, n, di);
    }
    set(n, TN_DELAYINFO);
  } else if ( ison(n, TN_DELAYINFO) )
  { clear(n, TN_DELAYINFO);
    if ( likely(n->children&TRIE_NODE_DATA) )
      n->children = 0;
    else
      deleteHTablePP(answer_delay_infos, n);
  }
}

/* Called if we are about to add a child to `n`, which has delay info in
   its `children` field.
*/

void
tbl_move_delayinfo(trie_node *n)
{ GET_LD
  delay_info *di = node_delayinfo(n);

  assert(di);
  updateHTablePP(answer_delay_infos, n, di);
  n->children = 0;
}

#define IDG_CHANGED_NODE	0x0001		/* Normal node change */
#define IDG_CHANGED_MONO	0x0002		/* Monotonic node change */
#define IDG_PROPAGATE_FORCE	0x0004		/* See (**) */
#define IDG_CHANGED_DEFERRED	0x0008		/* See idg_eval_end() */

#ifdef O_PLMT
#define LOCK_MONO_QUEUE()   countingMutexLock(&GD->tabling.queue_mutex)
#define UNLOCK_MONO_QUEUE() countingMutexUnlock(&GD->tabling.queue_mutex)
#else
#define LOCK_MONO_QUEUE()   (void)0
#define UNLOCK_MONO_QUEUE() (void)0
#endif

#ifdef O_PLMT
#define	LOCK_SHARED_TABLE(t)	countingMutexLock(&GD->tabling.mutex);
#define	UNLOCK_SHARED_TABLE(t)	countingMutexUnlock(&GD->tabling.mutex);

static inline void
drop_trie(trie *atrie)
{
#ifdef O_DEBUG
  int mytid = PL_thread_self();
  assert(mytid == atrie->tid);
  int rc = COMPARE_AND_SWAP_INT(&atrie->tid, mytid, 0);
  assert(rc);
#else
  atrie->tid = 0;
#endif
}

/* Called with the shared table lock held.  Wait for threads that add
 * monotonic answers to the table to finish.  See mono_defer_answer().
 */

static void
wait_for_mono_inserters(trie *atrie)
{ idg_node *n = atrie->data.IDG;

  if ( n )
  { while ( n->inserting )
    {
#ifdef HAVE_SCHED_YIELD
      sched_yield();
#else
      Pause(0.0001);
#endif
    }
  }
}

static inline void
take_trie(trie *atrie, int tid)
{ assert(atrie->data.worklist != WL_DYNAMIC);
  wait_for_mono_inserters(atrie);
#ifdef O_DEBUG
  int rc = COMPARE_AND_SWAP_INT(&atrie->tid, 0, tid);
  assert(rc);
#else
  atrie->tid = tid;
#endif
}

#define COMPLETE_WORKLIST(__trie, __code) \
	do \
	{ LOCK_SHARED_TABLE(__trie); \
	  if ( __trie->tid ) \
	  { DEBUG(0, assert(__trie->tid == PL_thread_self())); \
	  } else \
	  { take_trie(__trie, PL_thread_self()); \
	  } \
	  __code; \
	  drop_trie(__trie); \
	  cv_broadcast(&GD->tabling.cvar); \
	  UNLOCK_SHARED_TABLE(__trie); \
	} while(0)

static bool	wait_for_table_to_complete(trie *atrie);
static void	idg_eval_end(trie *atrie);
static inline bool idg_shared(const idg_node *n);
static bool	idg_count_change(idg_node *n, int flags);
#define mono_take_pending(atrie) LDFUNC(mono_take_pending, atrie)
static void	mono_take_pending(DECL_LD trie *atrie);
static void	free_mono_pending(Buffer *bp);
static void	free_mono_taken(Buffer b);
#define MONO_TAKE_PENDING(atrie) mono_take_pending(atrie)
#define wait_for_table_owner(atrie, mytid) \
	LDFUNC(wait_for_table_owner, atrie, mytid)
static bool	wait_for_table_owner(DECL_LD trie *atrie, int mytid);
static bool	table_needs_work(trie *atrie);
static void	register_waiting(int tid, trie *atrie);
static void	unregister_waiting(int tid, trie *atrie);
static bool	is_deadlock(trie *atrie);

#else /*O_PLMT*/

#define COMPLETE_WORKLIST(__trie, __code) \
	do { __code; } while(0)
#define MONO_TAKE_PENDING(atrie) (void)0

#endif /*O_PLMT*/


		 /*******************************
		 *	   FREED OBJECTS	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Creating and completing a table allocates and frees a component, two
worklist sets, a worklist and an answer cluster.  We keep up to
TBL_FREE_MAX freed objects of each kind per thread in a list linked
through their first word for reuse.  The lists are freed by
clearThreadTablingData().  Objects may be freed by another thread
than the one that allocated them, which is fine.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define TBL_FREE_COMPONENT	0
#define TBL_FREE_WORKLIST_SET	1
#define TBL_FREE_WORKLIST	2
#define TBL_FREE_CLUSTER	3
#define TBL_FREE_KINDS		4
#define TBL_FREE_MAX		16

static void *
tbl_alloc(int kind, size_t size)
{ GET_LD
  void *p;

  if ( HAS_LD && (p=LD->tabling.free_objects.list[kind]) )
  { LD->tabling.free_objects.list[kind] = *(void**)p;
    LD->tabling.free_objects.count[kind]--;
    return p;
  }

  return PL_malloc(size);
}

static void
tbl_free(int kind, void *p)
{ GET_LD

  if ( HAS_LD &&
       LD->tabling.free_objects.count[kind] < TBL_FREE_MAX &&
       !LD->tabling.free_objects.closed )
  { *(void**)p = LD->tabling.free_objects.list[kind];
    LD->tabling.free_objects.list[kind] = p;
    LD->tabling.free_objects.count[kind]++;
  } else
  { PL_free(p);
  }
}

static void
free_tbl_free_objects(PL_local_data_t *ld, bool closed)
{ for(int kind=0; kind<TBL_FREE_KINDS; kind++)
  { void *p, *next;

    for(p=ld->tabling.free_objects.list[kind]; p; p=next)
    { next = *(void**)p;
      PL_free(p);
    }
    ld->tabling.free_objects.list[kind] = NULL;
    ld->tabling.free_objects.count[kind] = 0;
  }
  if ( closed )
    ld->tabling.free_objects.closed = true;
}


		 /*******************************
		 *	  PROLOG HANDLES	*
		 *******************************/

/* Prolog refers to worklists and components using integer handles.  A
 * handle is a small integer that combines an index in the thread's slot
 * array (LD->tabling.handles) with a check: a serial of the thread and
 * the kind of object.  An object gets its handle on demand and keeps it
 * in `handle`.  Freeing the object frees its slot, so a stale handle no
 * longer matches the check of its slot, also if the slot is reused (by
 * an object that tbl_alloc() may have recycled).  Decoding a handle
 * costs a compare and two loads, which matters as each answer decodes
 * the handle of its worklist (see frame_worklist()).
 *
 * Worklists and components are private to the thread that created them
 * (`owner`) and handles are only valid in that thread (the slots are per
 * thread).  Other threads never get a handle: a table whose worklist
 * belongs to another thread has status `incomplete` for them (see
 * unify_table_status()).
 * When no slot is in use, which is typically the case after the leader
 * completes, the array is truncated.  The serial is never reset, so
 * old handles do not match the check of new ones until it wraps (25
 * bits).
 */

typedef struct tbl_handle_slot
{ void   *object;		/* Object, or next free slot + 1 if free */
  size_t check;			/* serial<<1|kind, or TBL_HANDLE_FREE */
} tbl_handle_slot;

#define TBL_HANDLE_WORKLIST	0
#define TBL_HANDLE_COMPONENT	1
#define TBL_HANDLE_INDEX_BITS	28
#define TBL_HANDLE_INDEX_MASK	(((size_t)1<<TBL_HANDLE_INDEX_BITS)-1)
#define TBL_HANDLE_BITS		(TAGGED_INT_BITS-1) /* positive small int */
#define TBL_HANDLE_CHECK_BITS	(TBL_HANDLE_BITS-1-TBL_HANDLE_INDEX_BITS)
#define TBL_HANDLE_SERIAL_MASK	(((size_t)1<<(TBL_HANDLE_CHECK_BITS-1))-1)
#define TBL_HANDLE_FREE		((size_t)-1)
#define TBL_HANDLE_SHRINK	1024	/* Free larger arrays when empty */

#define new_tbl_handle(obj, kind) LDFUNC(new_tbl_handle, obj, kind)
static word
new_tbl_handle(DECL_LD void *obj, int kind)
{ size_t idx, check;
  tbl_handle_slot *slot;

  if ( LD->tabling.handles.free )
  { idx = LD->tabling.handles.free-1;
    slot = &LD->tabling.handles.slots[idx];
    LD->tabling.handles.free = (size_t)slot->object;
  } else
  { if ( LD->tabling.handles.top == LD->tabling.handles.size )
    { size_t size = LD->tabling.handles.size ? LD->tabling.handles.size*2
					       : 256;

      if ( size > TBL_HANDLE_INDEX_MASK+1 )
	size = TBL_HANDLE_INDEX_MASK+1;
      if ( size == LD->tabling.handles.size )
	return 0;
      LD->tabling.handles.slots = PL_realloc(LD->tabling.handles.slots,
					     size*sizeof(tbl_handle_slot));
      LD->tabling.handles.size = size;
    }
    idx = LD->tabling.handles.top++;
    slot = &LD->tabling.handles.slots[idx];
  }

  check = ((++LD->tabling.handles.serial & TBL_HANDLE_SERIAL_MASK)<<1)|kind;
  slot->object = obj;
  slot->check = check;
  LD->tabling.handles.live++;

  return consInt(((word)check<<TBL_HANDLE_INDEX_BITS)|idx);
}

#define free_tbl_handle(handle) LDFUNC(free_tbl_handle, handle)
static void
free_tbl_handle(DECL_LD word handle)
{ size_t idx = (size_t)(valUInt(handle) & TBL_HANDLE_INDEX_MASK);
  tbl_handle_slot *slot;

  if ( !LD->tabling.handles.slots )	/* thread terminated */
    return;
  assert(idx < LD->tabling.handles.top);
  slot = &LD->tabling.handles.slots[idx];
  assert(slot->check == (size_t)(valUInt(handle) >> TBL_HANDLE_INDEX_BITS));
  slot->check = TBL_HANDLE_FREE;

  if ( --LD->tabling.handles.live == 0 )
  { LD->tabling.handles.top = 0;
    LD->tabling.handles.free = 0;
    if ( LD->tabling.handles.size > TBL_HANDLE_SHRINK )
    { PL_free(LD->tabling.handles.slots);
      LD->tabling.handles.slots = NULL;
      LD->tabling.handles.size = 0;
    }
  } else
  { slot->object = (void*)LD->tabling.handles.free;
    LD->tabling.handles.free = idx+1;
  }
}

static void
free_tbl_handles(PL_local_data_t *ld)
{ if ( ld->tabling.handles.slots )
  { PL_free(ld->tabling.handles.slots);
    memset(&ld->tabling.handles, 0, sizeof(ld->tabling.handles));
  }
}

/* The object of handle `w` of `kind`.  Returns NULL if `w` is not a
 * handle of `kind` and sets `*stale` if it is one of an object that was
 * freed.
 */

#define tbl_handle_object(w, kind, stale) \
	LDFUNC(tbl_handle_object, w, kind, stale)
static inline void *
tbl_handle_object(DECL_LD word w, int kind, bool *stale)
{ if ( likely(isTaggedInt(w)) )
  { word v = valUInt(w);
    size_t idx = (size_t)(v & TBL_HANDLE_INDEX_MASK);
    size_t check = (size_t)(v >> TBL_HANDLE_INDEX_BITS);

    if ( likely((check&1) == (size_t)kind) )
    { if ( likely(idx < LD->tabling.handles.top &&
		  LD->tabling.handles.slots[idx].check == check) )
	return LD->tabling.handles.slots[idx].object;
      *stale = true;
    }
  }

  return NULL;
}

/* The handle of an object.  Returns 0 if we are out of slots.
 */

#define worklist_handle(wl) LDFUNC(worklist_handle, wl)
static inline word
worklist_handle(DECL_LD worklist *wl)
{ DEBUG(0, assert(wl->owner == LD));

  if ( unlikely(!wl->handle) )
    wl->handle = new_tbl_handle(wl, TBL_HANDLE_WORKLIST);
  return wl->handle;
}

#define component_handle(c) LDFUNC(component_handle, c)
static inline word
component_handle(DECL_LD tbl_component *c)
{ DEBUG(0, assert(c->owner == LD));

  if ( unlikely(!c->handle) )
    c->handle = new_tbl_handle(c, TBL_HANDLE_COMPONENT);
  return c->handle;
}

#define unify_handle(t, h) LDFUNC(unify_handle, t, h)
static bool
unify_handle(DECL_LD term_t t, word h)
{ if ( h )
    return PL_unify_atomic(t, h);
  return PL_resource_error("table_handles");
}

#define unify_worklist(t, wl)  unify_handle(t, worklist_handle(wl))
#define unify_component(t, c)  unify_handle(t, component_handle(c))

/* Release the handle of an object that is freed or, for a worklist,
 * taken over by another thread.  Only the owner frees the slot: the slot
 * array is per thread.
 */

#define release_obj_handle(handlep, owner) \
	LDFUNC(release_obj_handle, handlep, owner)
static void
release_obj_handle(DECL_LD word *handlep, PL_local_data_t *owner)
{ if ( *handlep )
  { if ( owner == LD )
      free_tbl_handle(*handlep);
    *handlep = 0;
  }
}

#define release_worklist_handle(wl) \
	release_obj_handle(&(wl)->handle, (wl)->owner)
#define release_component_handle(c) \
	release_obj_handle(&(c)->handle, (c)->owner)

#define word_worklist(w, stale) LDFUNC(word_worklist, w, stale)
static inline worklist *
word_worklist(DECL_LD word w, bool *stale)
{ worklist *wl = tbl_handle_object(w, TBL_HANDLE_WORKLIST, stale);

  DEBUG(0, assert(!wl || (wl->magic == WORKLIST_MAGIC && wl->handle == w)));
  return wl;
}

#define handle_worklist(t, stale) LDFUNC(handle_worklist, t, stale)
static worklist *
handle_worklist(DECL_LD term_t t, bool *stale)
{ Word p = valTermRef(t);

  *stale = false;
  deRef(p);
  return word_worklist(*p, stale);
}

#define handle_component(t, stale) LDFUNC(handle_component, t, stale)
static tbl_component *
handle_component(DECL_LD term_t t, bool *stale)
{ Word p = valTermRef(t);
  tbl_component *c;

  *stale = false;
  deRef(p);
  c = tbl_handle_object(*p, TBL_HANDLE_COMPONENT, stale);
  DEBUG(0, assert(!c || (c->magic == COMPONENT_MAGIC && c->handle == *p)));
  return c;
}


		 /*******************************
		 *	     UPDATE LOG		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Private incremental tables over shared dynamic predicates (#1632)

An update of an incremental dynamic predicate runs its update events in
the updating thread.  These invalidate the affected tables of that
thread only.  To keep the private tables of other threads consistent, we
log updates of shared incremental and monotonic dynamic predicates in a
global ring buffer (see tbl_logged_update()).  Each thread applies the updates of other threads to its own
tables when it starts a tabled query from outside a tabling evaluation,
by running the same handlers as the update events.  No thread touches
the tables of another thread.

  - An update is logged while holding L_GENERATION, *before*
    publishing its generation.  Reading the log requires L_GENERATION,
    so a thread that applies the entry evaluates its tables with the
    update visible.  A thread that sees the generation of an update,
    e.g., as the start generation of a transaction, also sees the log
    head that includes the update.  If an evaluation sees an update
    whose entry was not yet applied, the entry invalidates the table
    at the next synchronisation: conservative, never late.
  - Updates are only logged while some other thread subscribed.  A
    thread subscribes when it creates its first private node for a
    dynamic predicate in the IDG, i.e., before it evaluates a table that
    depends on a dynamic predicate.  Subscribing holds L_GENERATION and
    the call that subscribes reads its generation afterwards (see
    S_INCR_DYNAMIC), such that an update is either visible to the
    evaluation or logged.  Inside a transaction we see the database at
    the start of the transaction; see subscribe_in_transaction().
  - Updates inside a transaction are logged when the transaction
    commits (see log_commit() in pl-transaction.c).  Inside a
    transaction we only apply the updates we can see.  See
    '$tbl_update_log'/1.
  - A thread skips its own entries: its update events handled them.
  - Entries hold a reference to the clause.  The ring buffer has a fixed
    size (flag `table_update_log_size`).  A thread whose cursor fell
    off the log invalidates all its tables of incremental dynamic
    predicates.  `complete_after` is the generation after which all
    updates are in the log.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef O_PLMT

#define UPDATE_LOG_SIZE 10000
#define ULOG GD->tabling.update_log

/* Called holding L_GENERATION before publishing the generation of the
 * update.  Returns the clause of the entry we overwrote, which the
 * caller must release after releasing L_GENERATION.
 */

Clause
tbl_log_update(DECL_LD Clause cl, tbl_upd_action action, gen_t gen)
{ if ( !ULOG.entries )
    return NULL;

  if ( ULOG.subscribers > (LD->tabling.update_log.subscribed ? 1 : 0) )
  { uint64_t seq = ULOG.head;
    tbl_update *e = &ULOG.entries[seq%ULOG.size];
    Clause old = e->clause;

    if ( seq+1-ULOG.tail > ULOG.size )	/* overwrite the oldest entry */
    { ULOG.tail = seq+1-ULOG.size;
      ULOG.complete_after = e->generation;
    }
    acquire_clause(cl);
    e->clause     = cl;
    e->generation = gen;
    e->writer     = LD->thread.info->pl_tid;
    e->action     = action;
    if ( LD->tabling.update_log.subscribed &&	/* we are up to date */
	 LD->tabling.update_log.cursor == seq )
      LD->tabling.update_log.cursor = seq+1;
    STORE_RELEASE(ULOG.head, seq+1);

    return old;
  } else				/* only we have tables */
  { ULOG.complete_after = gen;
    return NULL;
  }
}


/* Take the ring buffer out of the log if nobody needs it.  Must be
 * called holding L_GENERATION.  The caller must release the clauses
 * using free_update_entries() after releasing L_GENERATION.
 */

static tbl_update *
detach_update_entries(size_t *size)
{ tbl_update *entries = ULOG.entries;

  *size = ULOG.size;
  ULOG.entries = NULL;
  ULOG.tail = ULOG.head;

  return entries;
}

static void
free_update_entries(tbl_update *entries, size_t size)
{ if ( entries )
  { for(size_t i=0; i<size; i++)
    { if ( entries[i].clause )
	release_clause(entries[i].clause);
    }
    free(entries);
  }
}


/* Subscribe inside a transaction.  The tables we are about to create
 * reflect the database at the start of the transaction.  We must thus
 * apply the updates after the start of the transaction as soon as we
 * can see them.  If some of these updates are not in the log, we must
 * invalidate all tables when we can see them (see lost_updates()).
 * Called holding L_GENERATION.
 */

#define subscribe_in_transaction(_) LDFUNC(subscribe_in_transaction, _)
static void
subscribe_in_transaction(DECL_LD)
{ gen_t start = transaction_start();
  uint64_t seq = ULOG.head;

  while( seq > ULOG.tail &&
	 ULOG.entries[(seq-1)%ULOG.size].generation > start )
    seq--;
  LD->tabling.update_log.cursor = seq;
  if ( ULOG.complete_after > start )
  { LD->tabling.update_log.lost_from = start;
    LD->tabling.update_log.lost_to   = ULOG.complete_after;
  }
}


#define update_log_subscribe(_) LDFUNC(update_log_subscribe, _)
static bool
update_log_subscribe(DECL_LD)
{ if ( !LD->tabling.update_log.subscribed )
  { PL_LOCK(L_GENERATION);
    if ( !ULOG.entries )
    { if ( !(ULOG.entries = calloc(ULOG.size, sizeof(*ULOG.entries))) )
      { PL_UNLOCK(L_GENERATION);
	return PL_no_memory();
      }
      ULOG.tail = ULOG.head;
      ULOG.complete_after = GD->_generation;
    }
    ULOG.subscribers++;
    LD->tabling.update_log.cursor = ULOG.head;
    LD->tabling.update_log.subscribed = true;
    if ( transaction_start() )
      subscribe_in_transaction();
    PL_UNLOCK(L_GENERATION);
  }

  return true;
}


void
tbl_update_log_unsubscribe(PL_local_data_t *ld)
{ if ( ld->tabling.update_log.subscribed )
  { tbl_update *entries = NULL;
    size_t size = 0;

    PL_LOCK(L_GENERATION);
    ld->tabling.update_log.subscribed = false;
    if ( --ULOG.subscribers == 0 )
      entries = detach_update_entries(&size);
    PL_UNLOCK(L_GENERATION);
    free_update_entries(entries, size);
  }
}


/* Set the size of the log.  Keeps the most recent entries.
 */

bool
tbl_set_update_log_size(size_t size)
{ tbl_update *old = NULL, *new = NULL;
  size_t osize = 0;

  if ( size == 0 )
    size = 1;

retry:
  if ( ULOG.entries &&			/* subscribers have a log */
       !new && !(new = calloc(size, sizeof(*new))) )
    return PL_no_memory();

  PL_LOCK(L_GENERATION);
  if ( ULOG.entries && !new )		/* someone subscribed meanwhile */
  { PL_UNLOCK(L_GENERATION);
    goto retry;
  }
  if ( ULOG.entries )
  { uint64_t tail = ULOG.head > size ? ULOG.head-size : 0;

    if ( tail <= ULOG.tail )
      tail = ULOG.tail;
    else
      ULOG.complete_after = ULOG.entries[(tail-1)%ULOG.size].generation;
    for(uint64_t seq=tail; seq<ULOG.head; seq++)
    { tbl_update *e = &ULOG.entries[seq%ULOG.size];

      new[seq%size] = *e;
      e->clause = NULL;			/* moved */
    }
    old = ULOG.entries;
    osize = ULOG.size;
    ULOG.entries = new;
    ULOG.tail = tail;
    new = NULL;
  }
  ULOG.size = size;
  PL_UNLOCK(L_GENERATION);

  free_update_entries(old, osize);
  if ( new )				/* last subscriber left meanwhile */
    free(new);

  return true;
}


/* The generation of the database we see: inside a transaction the
 * database at the start of the transaction.  This includes suspended
 * transactions as they still need later updates when they end.
 */

#define visible_generation(_) LDFUNC(visible_generation, _)
static inline gen_t
visible_generation(DECL_LD)
{ gen_t start = transaction_start();

  return start ? start : GEN_MAX;
}

/* True if we can see some updates that are lost from the log.  The
 * lost updates are in lost_from..lost_to, excluding lost_from.
 */

#define lost_updates(limit) LDFUNC(lost_updates, limit)
static inline bool
lost_updates(DECL_LD gen_t limit)
{ return ( LD->tabling.update_log.lost_to &&
	   limit > LD->tabling.update_log.lost_from );
}

/* True if we should apply the log before starting a tabled query.
 * We do this only from outside a tabling evaluation: a component, the
 * propagation of monotonic answers or answer completion.
 */

static bool
tbl_sync_wanted(DECL_LD)
{ if ( !LD->tabling.update_log.subscribed ||
       LD->tabling.component ||
       LD->tabling.in_assert_propagation ||
       LD->tabling.in_answer_completion )
    return false;

  gen_t limit = visible_generation();

  if ( lost_updates(limit) )
    return true;
  if ( LD->tabling.update_log.cursor == ULOG.head )
    return false;
  return ( limit == GEN_MAX ||
	   LD->tabling.update_log.tx_limit != limit );
}


/* Called before looking up the table for a call to def.  The skip_sync
 * flag is set by '$tbl_reeval_prepare_top'/2, after which reeval/3
 * calls the goal of the table to re-evaluate.  We must not change the
 * IDG between preparing and starting the re-evaluation.
 */

static bool
tbl_sync_point(DECL_LD Definition def)
{ if ( LD->tabling.update_log.skip_sync )
  { LD->tabling.update_log.skip_sync = false;
    return true;
  }

  if ( def->tabling && ison(def->tabling, TP_INCREMENTAL|TP_MONOTONIC) &&
       tbl_sync_wanted() )
  { static predicate_t pred = NULL;

    if ( !pred )
      pred = PL_predicate("$tbl_sync", 0, "$tabling");

    return PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, 0);
  }

  return true;
}


static atom_t
upd_action_name(tbl_upd_action action)
{ switch(action)
  { case TBL_UPD_ASSERT:    return ATOM_assert;
    case TBL_UPD_RETRACT:   return ATOM_retract;
    case TBL_UPD_PREDICATE: return ATOM_predicate;
  }
  assert(0);
  return ATOM_predicate;
}


/** '$tbl_update_log'(-Updates) is det.
 *
 * Fetch the updates of other threads since our last call.  Updates
 * is a list of Action-ClauseRef, where Action is `assert`, `retract`
 * or `predicate`, or the atom `overflow` if updates were lost.  For
 * `predicate`, many clauses of the predicate of ClauseRef changed.
 *
 * Inside a transaction we only see the database at the start of the
 * transaction.  Applying a later update would make us re-evaluate the
 * table without the update and consider the table up to date.  We thus
 * stop at the first entry that is not visible and remember that we
 * are synced as far as we can see in tx_limit.  If the transaction
 * re-reads the global generation (see setTransactionStart()), the
 * limit no longer matches and we continue.
 *
 * (*) If we can see updates that are lost from the log, we invalidate
 * all tables.  This covers all updates we can see.  Inside a
 * transaction, lost updates that we cannot see yet remain in
 * lost_from..lost_to and invalidate all tables again when we can see
 * them.
 */

static
PRED_IMPL("$tbl_update_log", 1, tbl_update_log, 0)
{ PRED_LD
  tmp_buffer buf;
  bool overflow = false;
  bool rc = true;

  if ( !LD->tabling.update_log.subscribed )
    return PL_unify_nil(A1);

  int me = LD->thread.info->pl_tid;
  gen_t limit = visible_generation();
  initBuffer(&buf);
  PL_LOCK(L_GENERATION);
  uint64_t seq = LD->tabling.update_log.cursor;
  gen_t lost_to = LD->tabling.update_log.lost_to;
  if ( seq < ULOG.tail )		/* our entries were overwritten */
  { seq = ULOG.tail;
    if ( ULOG.complete_after > lost_to )
      lost_to = ULOG.complete_after;
    overflow = true;
  } else if ( lost_updates(limit) )
  { overflow = true;
  }
  if ( overflow )			/* (*) */
  { LD->tabling.update_log.lost_from = limit;
    LD->tabling.update_log.lost_to   = lost_to > limit ? lost_to : 0;
  }
  for(; seq < ULOG.head; seq++)
  { tbl_update *e = &ULOG.entries[seq%ULOG.size];

    if ( e->generation > limit )
    { LD->tabling.update_log.tx_limit = limit;
      break;
    }
    if ( !overflow && e->writer != me )
    { acquire_clause(e->clause);
      addBuffer(&buf, *e, tbl_update);
    }
  }
  LD->tabling.update_log.cursor = seq;
  PL_UNLOCK(L_GENERATION);

  if ( overflow )
    return PL_unify_atom_chars(A1, "overflow");

  tbl_update *u = baseBuffer(&buf, tbl_update);
  tbl_update *e = topBuffer(&buf, tbl_update);
  term_t tail = PL_copy_term_ref(A1);
  term_t head = PL_new_term_ref();
  term_t cref = PL_new_term_ref();

  for(; u<e; u++)
  { if ( rc )
      rc = ( PL_unify_list(tail, head, tail) &&
	     PL_put_clref(cref, u->clause) &&
	     PL_unify_term(head,
			   PL_FUNCTOR, FUNCTOR_minus2,
			     PL_ATOM, upd_action_name(u->action),
			     PL_TERM, cref) );
    release_clause(u->clause);
  }
  discardBuffer(&buf);

  return rc && PL_unify_nil(tail);
}


/* Invalidate the shared tables affected by the committed updates of a
 * transaction.  See transaction() in pl-transaction.c.  `updates` is a
 * buffer of tbl_commit_update.  This releases the clauses.  The caller
 * discards the buffer.  Calls '$tbl_commit_shared'/1 with a list of
 * Action-ClauseRef as '$tbl_update_log'/1.
 */

bool
tbl_commit_shared(DECL_LD Buffer updates)
{ tbl_commit_update *u = baseBuffer(updates, tbl_commit_update);
  tbl_commit_update *e = topBuffer(updates, tbl_commit_update);
  fid_t fid;
  bool rc = false;

  if ( (fid=PL_open_foreign_frame()) )
  { static predicate_t pred = NULL;
    term_t list = PL_new_term_ref();
    term_t tail = PL_copy_term_ref(list);
    term_t head = PL_new_term_ref();
    term_t cref = PL_new_term_ref();

    if ( !pred )
      pred = PL_predicate("$tbl_commit_shared", 1, "$tabling");

    rc = true;
    for(tbl_commit_update *p=u; rc && p<e; p++)
    { rc = ( PL_unify_list(tail, head, tail) &&
	     PL_put_clref(cref, p->clause) &&
	     PL_unify_term(head,
			   PL_FUNCTOR, FUNCTOR_minus2,
			     PL_ATOM, upd_action_name(p->action),
			     PL_TERM, cref) );
    }
    rc = ( rc && PL_unify_nil(tail) &&
	   PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, list) );
    PL_close_foreign_frame(fid);
  }

  for(; u<e; u++)
    release_clause(u->clause);

  return rc;
}


/** '$tbl_sync_wanted' is semidet.
 *
 * True if there are updates of other threads to apply and we are not
 * inside a tabling evaluation.
 */

static
PRED_IMPL("$tbl_sync_wanted", 0, tbl_sync_wanted, 0)
{ PRED_LD

  return tbl_sync_wanted();
}

#endif /*O_PLMT*/


		 /*******************************
		 *	     COMPONENTS		*
		 *******************************/

/* LD->tabling.active_components counts the components with status
   SCC_ACTIVE and LD->tabling.incomplete_tables the worklists in their
   `created_worklists`, such that another thread can read how many
   tables are incomplete (see '$tbl_incomplete'/3).
*/

static tbl_component *
new_component(void)
{ GET_LD
  tbl_component *c = tbl_alloc(TBL_FREE_COMPONENT, sizeof(*c));

  memset(c, 0, sizeof(*c));
  c->magic = COMPONENT_MAGIC;		/* status is SCC_ACTIVE */
  c->owner = LD;
  LD->tabling.active_components++;

  return c;
}

static void
set_component_status(tbl_component *c, scc_status status)
{ GET_LD

  if ( c->status == SCC_ACTIVE && status != SCC_ACTIVE )
  { assert(LD->tabling.active_components > 0);
    LD->tabling.active_components--;
  } else if ( c->status != SCC_ACTIVE && status == SCC_ACTIVE )
  { LD->tabling.active_components++;
  }
  c->status = status;
}

static void
uncount_created_worklists(PL_local_data_t *ld, worklist_set *wls)
{ size_t n = entriesBuffer(&wls->members, worklist*);

  assert(ld->tabling.incomplete_tables >= n);
  ld->tabling.incomplete_tables -= n;
}

#define FC_DESTROY	0x0001
#define FC_CHILD	0x0002

static void
push_component_set(segstack *stack, component_set *cs)
{ tbl_component **bp = baseBuffer(&cs->members, tbl_component*);
  tbl_component **tp = topBuffer(&cs->members, tbl_component*);
  typedef struct tbl_component *Component;

  for(; bp < tp; bp++)
  { if ( !pushSegStack(stack, *bp, Component) )
      outOfCore();
  }

  discardBuffer(&cs->members);
  PL_free(cs);
}

static void
free_component(tbl_component *c, int flags)
{ GET_LD
  assert(c->magic == COMPONENT_MAGIC);
  c->magic = 0;
  segstack stack;
  typedef struct tbl_component *Component;
  Component buf[100];

  if ( c == LD->tabling.component )
  { LD->tabling.component = c->parent;
    if ( !c->parent && LD->tabling.has_scheduling_component )
      LD->tabling.has_scheduling_component = false;
  }

  initSegStack(&stack, sizeof(Component), sizeof(buf), buf);
  if ( !pushSegStack(&stack, c, Component) )
    outOfCore();

  while( popSegStack(&stack, &c, Component) )
  { if ( !(flags&FC_CHILD) && c->parent )
      del_child_component(c->parent, c);
    flags |= FC_CHILD;				/* only for the first */
    if ( c->drop.symbol )
      PL_unregister_atom(c->drop.symbol);
    if ( c->worklist )
      free_worklist_set(c->worklist, WLFS_FREE_NONE);
    if ( c->delay_worklists )
      free_worklist_set(c->delay_worklists, WLFS_FREE_NONE);
    if ( c->created_worklists )
    { uncount_created_worklists(LD, c->created_worklists);
      free_worklist_set(c->created_worklists, WLFS_FREE_ALL);
    }
    if ( c->status == SCC_ACTIVE )
      set_component_status(c, SCC_COMPLETED);
    if ( c->children )
      push_component_set(&stack, c->children);
    if ( c->merged )
      push_component_set(&stack, c->merged);

    if ( c == LD->tabling.fresh_component )
      LD->tabling.fresh_component = NULL;
    release_component_handle(c);
    tbl_free(TBL_FREE_COMPONENT, c);
  }

  clearSegStack(&stack);
}


static void
add_child_component(tbl_component *parent, tbl_component *child)
{ component_set *cs;

  if ( !(cs=parent->children) )
  { cs = PL_malloc(sizeof(*cs));
    initBuffer(&cs->members);
    parent->children = cs;
  }

  addBuffer(&cs->members, child, tbl_component*);
}

static void
del_child_component(tbl_component *parent, tbl_component *child)
{ component_set *cs;

  if ( (cs=parent->children) )			/* can be merged */
  { tbl_component **bp = baseBuffer(&cs->members, tbl_component*);
    tbl_component **tp = topBuffer(&cs->members, tbl_component*);

    for(; *bp != child && bp < tp; bp++)
      ;
    if ( bp < tp )
    { memmove(bp, bp+1, (tp-bp-1)*sizeof(*bp));
      (void)popBuffer(&cs->members, tbl_component*);
    }
  }
}

static void
free_components_set(component_set *cs, int flags)
{ if ( (flags & FC_DESTROY) )
  { tbl_component **bp = baseBuffer(&cs->members, tbl_component*);
    tbl_component **tp = topBuffer(&cs->members, tbl_component*);

    for(; bp < tp; bp++)
      free_component(*bp, flags);
  }

  discardBuffer(&cs->members);
  PL_free(cs);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Merge all subcomponets of c into c.   The properties of the subcomponets
are destroyed and .status is set to SCC_MERGED.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void merge_children(tbl_component *c, tbl_component *m);
static void wls_set_component(worklist_set *wls, size_t size0, tbl_component *c);

static size_t
wls_size(const worklist_set *wls)
{ return wls ? entriesBuffer(&wls->members, worklist*) : 0;
}


static void
merge_component(tbl_component *c)
{ size_t s_global  = wls_size(c->worklist);
  size_t s_created = wls_size(c->created_worklists);

  if ( c->children )
    merge_children(c, c);

  wls_set_component(c->worklist, s_global, c);
  wls_set_component(c->created_worklists, s_created, c);

  DEBUG(MSG_TABLING_MERGE,
	Sdprintf("Grown SCC %p from %zd to %zd worklists\n",
		 c, s_created, wls_size(c->created_worklists)));
}


/* Make sure `c` is simplified on completion */

static void
need_simplify_component(tbl_component *c)
{ if ( c->neg_status == SCC_NEG_NONE ||
       c->neg_status == SCC_NEG_SIMPLIFY )
    c->neg_status = SCC_NEG_DELAY;
}


static void
wl_set_component(worklist *wl, tbl_component *c)
{ wl->component = c;
  wl->executing = false;
  if ( !wl->in_global_wl && wl_has_work(wl) )
    add_global_worklist(wl);
  if ( wl->negative )
  { DEBUG(MSG_TABLING_MERGE,
	  Sdprintf("Merging negative literal into SCC %zd\n",
		   pointerToInt(c)));
    need_simplify_component(c);
  } else if ( !isEmptyBuffer(&wl->late_delays) )
  { need_simplify_component(c);
  }
}


static void
wls_set_component(worklist_set *wls, size_t size0, tbl_component *c)
{ worklist **base = baseBuffer(&wls->members, worklist*);
  worklist **top  = topBuffer(&wls->members, worklist*);

#ifdef O_DEBUG
  size_t old = 0;
  for(; base < top; base++, old++)
  { if ( old < size0 )
      assert((*base)->component == c);
    else
      wl_set_component(*base, c);
  }
#else
  base += size0;			/* skip old ones */
  for(; base < top; base++)
    wl_set_component(*base, c);
#endif
}

static void
merge_component_sets(component_set **into, component_set **from)
{ typedef tbl_component* Component;

  if ( *into && *from )
  { tbl_component **s = baseBuffer(&(*from)->members, tbl_component*);
    size_t        cnt = entriesBuffer(&(*from)->members, tbl_component*);
    Buffer	    b = &(*into)->members;

    addMultipleBuffer(b, s, cnt, Component);
    free_components_set(*from, 0);
    *from = NULL;
  } else if ( *from )
  { *into = *from;
    *from = NULL;
  }
}


static void
merge_worklists(worklist_set **into, worklist_set **from)
{ typedef worklist* Worklist;

  if ( *into && *from )
  { worklist **s = baseBuffer(&(*from)->members, worklist*);
    size_t   cnt = entriesBuffer(&(*from)->members, worklist*);
    Buffer     b = &(*into)->members;

    addMultipleBuffer(b, s, cnt, Worklist);
    free_worklist_set(*from, WLFS_FREE_NONE);
    *from = NULL;
  } else if ( *from )
  { *into = *from;
    *from = NULL;
  }
}


/* Merge the worklists of `m`, whose children have been merged, into `c` */

static void
merge_one_component(tbl_component *c, tbl_component *m)
{ DEBUG(MSG_TABLING_MERGE,
	Sdprintf("Merged %zd into %zd, %zd worklists, %zd created\n",
		 pointerToInt(m), pointerToInt(c),
		 wls_size(m->worklist), wls_size(m->created_worklists)));

  merge_worklists(&c->worklist, &m->worklist);
  merge_worklists(&c->created_worklists, &m->created_worklists);
  merge_worklists(&c->delay_worklists, &m->delay_worklists);

  set_component_status(m, SCC_MERGED);
}


/* Merge all active components below m into c, children first.  Uses a
   stack of our own as the depth is that of the nested components, which
   is only limited by the Prolog stacks.
*/

typedef struct merge_state
{ tbl_component *m;			/* component we are merging */
  size_t	 next;			/* next child to handle */
} merge_state;

static void
merge_children(tbl_component *c, tbl_component *m)
{ tmp_buffer stack;
  merge_state here = {m, 0};

  initBuffer(&stack);
  for(;;)
  { component_set *cs = here.m->children;

    if ( cs && here.next < entriesBuffer(&cs->members, tbl_component*) )
    { tbl_component *child;

      child = fetchBuffer(&cs->members, here.next, tbl_component*);
      here.next++;
      assert(child->magic == COMPONENT_MAGIC);
      if ( child->status == SCC_ACTIVE )
      { addBuffer(&stack, here, merge_state);
	here.m    = child;
	here.next = 0;
      }
    } else
    { if ( cs )
	merge_component_sets(&here.m->merged, &here.m->children);
      if ( isEmptyBuffer(&stack) )
	break;
      merge_one_component(c, here.m);
      here = popBuffer(&stack, merge_state);
    }
  }
  discardBuffer(&stack);
}

		 /*******************************
		 *           WORKLISTS		*
		 *******************************/

static worklist_set *
new_worklist_set(worklist *wl)
{ worklist_set *wls = tbl_alloc(TBL_FREE_WORKLIST_SET, sizeof(*wls));

  initBuffer(&wls->members);
  addBuffer(&wls->members, wl, worklist*);

  return wls;
}


static void
add_global_worklist(worklist *wl)
{ tbl_component *c = wl->component;
  worklist_set *wls;

  if ( !(wls=c->worklist) )
    c->worklist = new_worklist_set(wl);
  else
    addBuffer(&wls->members, wl, worklist*);

  wl->in_global_wl = true;
}


static void
add_delay_worklist(worklist *wl)
{ tbl_component *c = wl->component;
  worklist_set *wls;

  if ( !(wls=c->delay_worklists) )
    c->delay_worklists = new_worklist_set(wl);
  else
    addBuffer(&wls->members, wl, worklist*);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Normal completion is done. There  may   be  worklists that are suspended
using negation_suspend/3. We wake  these  up   by  adding  a  new answer
cluster with a NULL node.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define negative_worklist(scc) LDFUNC(negative_worklist, scc)
static worklist *
negative_worklist(DECL_LD tbl_component *scc)
{ if ( scc->delay_worklists )
  { while( !isEmptyBuffer(&scc->delay_worklists->members) )
    { worklist *wl = popBuffer(&scc->delay_worklists->members, worklist*);

      if ( !wl->has_answers )	/* we have an unconditional answers, so no delay */
      { cluster *c;
	answer ans = {NULL};

	wl->neg_delayed = true;
	DEBUG(MSG_TABLING_NEG,
	      { term_t t = PL_new_term_ref();
		unify_trie_term(wl->table->data.variant, NULL, t);
		Sdprintf("Resuming negative node with delay list %zd: ",
			 pointerToInt(wl));
		PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	      });

	c = new_answer_cluster(wl, &ans);
	wkl_append_left(wl, c);
	if ( !wl->riac )
	  wl->riac = c;

	return wl;
      }
    }

    scc->neg_status = SCC_NEG_SIMPLIFY;
  }

#ifdef O_DEBUG
  if ( !DEBUGGING(TABLING_NO_SIMPLIFY) )
  { simplify_component(scc);
  } else
  { Sdprintf("Skipping (TABLING_NO_SIMPLIFY) simplifiation for SCC %zd\n",
	     pointerToInt(scc));
  }
#else
  simplify_component(scc);
#endif

  return NULL;
}


static bool
wl_has_work(const worklist *wl)
{ return wl->riac && wl->riac->next;
}

#define pop_worklist(c) LDFUNC(pop_worklist, c)
static worklist *
pop_worklist(DECL_LD tbl_component *c)
{ worklist_set *wls = c->worklist;

  if ( wls )
  { while( !isEmptyBuffer(&wls->members) )
    { worklist *wl = popBuffer(&wls->members, worklist*);
      wl->in_global_wl = false;

      if ( wl_has_work(wl) )
	return wl;
    }
  }

  return NULL;
}


static void
reset_global_worklist(tbl_component *c)
{ worklist_set *wls;

  if ( c && (wls = c->worklist) )
  { c->worklist = NULL;
    free_worklist_set(wls, WLFS_FREE_NONE);
  }
}


static void
add_newly_created_worklist(worklist *wl)
{ GET_LD
  tbl_component *c = wl->component;
  worklist_set *wls;

  LD->tabling.incomplete_tables++;

  if ( !(wls=c->created_worklists) )
  { wls	= c->created_worklists = tbl_alloc(TBL_FREE_WORKLIST_SET,
					   sizeof(*c->created_worklists));
    initBuffer(&wls->members);
  }

  addBuffer(&wls->members, wl, worklist*);
}

static void
reset_newly_created_worklists(PL_local_data_t *ld, tbl_component *c,
			      int flags)
{ worklist_set *wls;

  if ( c && (wls = c->created_worklists) )
  { c->created_worklists = NULL;
    uncount_created_worklists(ld, wls);
    free_worklist_set(wls, flags);
  }
}

static size_t
worklist_set_to_array(worklist_set *wls, worklist ***wlp)
{ if ( wls )
  { *wlp = (worklist**)baseBuffer(&wls->members, worklist*);
    return entriesBuffer(&wls->members, worklist*);
  } else
  { *wlp = NULL;
    return 0;
  }
}

static void
free_worklist_set(worklist_set *wls, int freewl)
{ if ( freewl )
  { worklist **wlp = (worklist**)baseBuffer(&wls->members, worklist*);
    size_t i, nwpl = entriesBuffer(&wls->members, worklist*);

    for(i=0; i<nwpl; i++)
    { worklist *wl = wlp[i];

      if ( (freewl&WLFS_FREE_ALL) || ison(wl->table, TRIE_COMPLETE) )
      { free_worklist(wl);
      } else if ( (freewl&WLFS_DISCARD_INCOMPLETE) )
      { trie *atrie = wl->table;

	if ( atrie->data.IDG && atrie->data.IDG->reevaluating )
	{ atrie->data.worklist = NULL;
	  free_worklist(wl);
	  reset_reevaluation(atrie);
	} else
	{ if ( table_is_incomplete(atrie) )
	  { DEBUG(MSG_TABLING_EXCEPTION,
		  print_answer_table(atrie, "Deleting incomplete answer table"));
	    destroy_answer_trie(atrie);
	  }
	}
      }
    }
  }

  discardBuffer(&wls->members);
  tbl_free(TBL_FREE_WORKLIST_SET, wls);
}


		 /*******************************
		 *	 TABLE DELAY LISTS	*
		 *******************************/

#ifdef O_DEBUG
static void print_dl_dependency(trie *from, trie *to);
#endif

static inline trie_node *
REC_DELAY(record_t r)
{ return (trie_node*)(((uintptr_t)r)|0x1);
}

static inline record_t
UNREC_DELAY(trie_node *r)
{ return (record_t)(((uintptr_t)r)&~(uintptr_t)1);
}

static int
IS_REC_DELAY(trie_node *r)
{ return (uintptr_t)r & 0x1;
}

int
answer_is_conditional(trie_node *answer)
{ delay_info *di;

  return ( (di=node_delayinfo(answer)) &&
	   (di == DL_UNDEFINED || !isEmptyBuffer(&di->delay_sets)) );
}

static delay_info *
answer_delay_info(worklist *wl, trie_node *answer, int create)
{ delay_info *di;

  if ( (di=node_delayinfo(answer)) )
  { return di;
  } else if ( !create )
  { return NULL;
  } else if ( (di=malloc(sizeof(*di))) )
  { di->variant = wl->table->data.variant;
    di->has_share_records = false;
    initBuffer(&di->delay_sets);
    initBuffer(&di->delays);
    set_node_delayinfo(answer, di);
    wl->undefined++;

    return di;
  } else
  { return NULL;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
destroy_delay_info(trie_node  *answer,  int  propagate)    removes   and
deallocates the delay info  that  may   be  associated  to  `answer`. If
`propagate` is true, it also removes   the backpointers to `answer` from
the worklist `delay` buffer of worklists   that  are references from the
delay elements.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
delete_answer(Buffer ab,  trie_node *answer)
{ trie_node **ap = baseBuffer(ab, trie_node*);
  trie_node **ep = topBuffer(ab, trie_node*);
  trie_node **op = ap;

  for(; ap < ep; ap++)
  { if ( *ap != answer )
      *op++ = *ap;
  }

  ab->top = (char*)op;
}

static void
destroy_delay_info(trie *atrie, trie_node *answer, int propagate)
{ delay_info *di = node_delayinfo(answer);

  if ( DL_IS_DELAY_LIST(di) )
  { set_node_delayinfo(answer, NULL);
    if ( di->has_share_records )
    { delay *d = baseBuffer(&di->delays, delay);
      delay *z = topBuffer(&di->delays, delay);

      for(; d < z; d++)		/* keep a flag to see whether we have these */
      { if ( IS_REC_DELAY(d->answer) )
	  PL_erase(UNREC_DELAY(d->answer));
      }
    }

    if ( propagate )
    { delay *db = baseBuffer(&di->delays, delay);
      delay *dt = topBuffer(&di->delays, delay);
      delay *d;

      for(d=db; d < dt; d++)
      { trie *at;

	if ( (at=d->variant) && at != DV_DELETED )
	{ worklist *wl = at->data.worklist;

	  if ( WL_IS_WORKLIST(wl) && !isEmptyBuffer(&wl->delays) )
	  { DEBUG(MSG_TABLING_VTRIE_DEPENDENCIES,
		  { GET_LD
		    term_t tab = PL_new_term_ref();
		    term_t dep = PL_new_term_ref();
		    unify_trie_term(atrie->data.variant, NULL, tab);
		    unify_trie_term(wl->table->data.variant, NULL, dep);
		    Sdprintf("  Deleting answer from table ");
		    PL_write_term(Serror, tab, 999, 0);
		    Sdprintf(" <-- ");
		    PL_write_term(Serror, dep, 999, PL_WRT_NEWLINE);
		  });

	    delete_answer(&wl->delays, answer);
	  }
	}
      }
    }

    discardBuffer(&di->delay_sets);
    discardBuffer(&di->delays);
    free(di);
  }
}


static void
answer_set_general_undefined(trie *atrie, trie_node *answer)
{ destroy_delay_info(atrie, answer, true);
  set_node_delayinfo(answer, DL_UNDEFINED);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Delete the undefined answers that depend on this worklist
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
delete_depending_answers(worklist *wl, TmpBuffer wlset)
{ DEBUG(MSG_TABLING_VTRIE_DEPENDENCIES,
	{ GET_LD
	  term_t t = PL_new_term_ref();
	  unify_trie_term(wl->table->data.variant, NULL, t);
	  Sdprintf("delete_depending_answers for ");
	  PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	});

  while( !isEmptyBuffer(&wl->delays) )
  { trie_node **top = topBuffer(&wl->delays, trie_node*);
    trie_node *answer = top[-1];
    delay_info *di;

    assert(wl->depend_abolish);

    if ( DL_IS_DELAY_LIST(di=node_delayinfo(answer)) )
    { trie *at = value_trie(di->variant->value);
      worklist *dwl;

      if ( WL_IS_WORKLIST((dwl=at->data.worklist)) &&
	   !dwl->depend_abolish )
      { assert(dwl != wl);
	assert(dwl->table != wl->table);
	DEBUG(MSG_TABLING_VTRIE_DEPENDENCIES,
	      print_dl_dependency(wl->table, dwl->table));
	dwl->depend_abolish = true;
	addBuffer(wlset, dwl, worklist *);
      }
      answer_set_general_undefined(at, answer);
    } else
    { (void)popBufferP(&wl->delays, trie_node *);
    }
  }

  discardBuffer(&wl->delays);
  initBuffer(&wl->delays);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
destroy_depending_worklists(worklist *wl) destroys worklists that have
answers pointing to this worklist and its answers.

(*) Such a table may be under evaluation, in which case we may not destroy
it now: free_worklist() releases the worklist the running evaluation is
using.  abolish_table() obeys the same restriction for the table it is
asked to abolish; it applies to the tables the abolish cascades into as
well.  delayed_destroy_table() schedules these for destruction as their
evaluation completes.

(**) The lock for shared tables is not recursive.  If wl0 belongs to a
shared table our caller holds it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
destroy_depending_worklists(worklist *wl0)
{ tmp_buffer wlset;

  initBuffer(&wlset);
  wl0->depend_abolish = true;
  delete_depending_answers(wl0, &wlset);
  while( !isEmptyBuffer(&wlset) )
  { worklist *wl = popBuffer(&wlset, worklist *);

    delete_depending_answers(wl, &wlset);
#ifdef O_PLMT
    if ( ison(wl->table, TRIE_ISSHARED) )
    { bool locked = ison(wl0->table, TRIE_ISSHARED);  /* (**) */

      if ( !locked )
	LOCK_SHARED_TABLE(wl->table);
      abolish_shared_table(wl->table);
      if ( !locked )
	UNLOCK_SHARED_TABLE(wl->table);
      continue;
    }
#endif
    if ( !delayed_destroy_table(wl->table) )   /* (*) */
      destroy_answer_trie(wl->table);
  }
  discardBuffer(&wlset);
}


static void *
destroy_delay_info_answer(trie_node *answer, void *ctx)
{ trie *atrie = ctx;

  if ( DL_IS_DELAY_LIST(node_delayinfo(answer)) )
  { answer_set_general_undefined(atrie, answer);
  }

  return NULL;
}


static void
destroy_delay_info_worklist(worklist *wl)
{ map_trie_node(&wl->table->root, destroy_delay_info_answer, wl->table);
}


static delay_set *
create_delay_set(delay_info *di)
{ delay_set *ds;

  if ( di &&
       (ds=allocFromBuffer(&di->delay_sets, sizeof(*ds))) )
  { ds->offset = entriesBuffer(&di->delays, delay);
    ds->size   = 0;
    ds->active = 0;

    return ds;
  }

  return NULL;
}

static size_t
add_to_delay_set(delay_info *di, delay_set *ds,
		 trie *variant, trie_node *answer)
{ delay *d;

  if ( (d=allocFromBuffer(&di->delays, sizeof(*d))) )
  { d->variant = variant;
    d->answer  = answer;
    if ( variant )
      ds->active++;
    return ++ds->size;
  } else
  { return 0;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Register a conditional answer with  the   worklist  associated  with the
variant that contributes to the condition. The argument is a node in the
variant table. If this node is not associated   with  a worklist it is a
completed node and we are just propagating an undefined literal.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
add_to_wl_delays(trie *at, trie_node *answer, worklist *wla)
{ worklist *wl = at->data.worklist;

  if ( WL_IS_WORKLIST(wl) )
  { DEBUG(MSG_TABLING_SIMPLIFY,
	  { GET_LD
	    term_t t = PL_new_term_ref();
	    term_t v = PL_new_term_ref();
	    term_t vt = PL_new_term_ref();
	    unify_trie_term(at->data.variant, NULL, t);
	    unify_trie_term(answer, NULL, v);
	    unify_trie_term(wla->table->data.variant, NULL, vt);
	    Sdprintf("Adding propagation to worklist for ");
	    PL_write_term(Serror, t, 999, 0);
	    Sdprintf(" to answer ");
	    PL_write_term(Serror, v, 999, 0);
	    Sdprintf(" of table ");
	    PL_write_term(Serror, vt, 999, PL_WRT_NEWLINE);
	  });
    addBuffer(&wl->delays, answer, trie_node *);
  } else
  { /* see '$tbl_table_complete_all'/3 */
    DEBUG(MSG_TABLING_VTRIE_DEPENDENCIES,
	  print_dl_dependency(wla->table, at));
    assert(0);
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Have simplify_component() propagate the truth of `answer` of `variant` when
the component of `wl` completes.  If `answer` is NULL, `variant` is ground
and unconditionally true, which decides the delayed tnot(variant).

If `instance` is true, `answer` is the node for an instantiated answer.  That
there is no such answer does not make it false, as it is an instance of a
more general answer.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
add_to_wl_late_delays(worklist *wl, trie *variant, trie_node *answer,
		      bool instance)
{ late_delay d = { .variant  = variant,
		   .answer   = answer,
		   .instance = instance
		 };

  addBuffer(&wl->late_delays, d, late_delay);
  need_simplify_component(wl->component);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
True if a delay that is being added to an answer is already decided.  This
happens if a goal was undefined when a suspension delayed on it and became
unconditionally true before the suspension produced its answer.  As the
truth of the goal was propagated before this answer existed, we must
propagate it again.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
delay_is_decided(const delay *d)
{ if ( d->answer )
  { return ( !IS_REC_DELAY(d->answer) &&
	     d->answer->value && !answer_is_conditional(d->answer) );
  } else
  { worklist *wl = d->variant->data.worklist;

    return WL_IS_WORKLIST(wl) && wl->has_answers;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Simplify a delay set after adding ds. This  pops the new delay set if it
is a duplicate.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
equal_delay(const delay *a, const delay *b)
{ return ( a->variant == b->variant &&
	   a->answer  == b->answer );
}

static bool
equal_delay_set(const delay *delays, const delay_set *a, const delay_set *b)
{ if ( a->size == b->size )
  { size_t ia = a->offset;
    size_t ib = b->offset;
    size_t ea = a->offset + a->size;

    for( ; ia < ea; ia++, ib++)
    { if ( !equal_delay(&delays[ia], &delays[ib]) )
	return false;
    }

    return true;
  }

  return false;
}


static bool
simplify_delay_set(delay_info *di, delay_set *ds)
{ delay     *delays = baseBuffer(&di->delays, delay);
  delay_set *base   = baseBuffer(&di->delay_sets, delay_set);

  for(; base < ds; base++)
  { if ( equal_delay_set(delays, base, ds) )
    { seekBuffer(&di->delays, ds->offset, delay);
      popBufferP(&di->delay_sets, delay_set);
      return true;
    }
  }

  return false;
}


#define word_to_answer(w) LDFUNC(word_to_answer, w)
static inline trie_node *
word_to_answer(DECL_LD word w)
{
#if O_BIG_ADDRESS
  int64_t i;

  if ( !isTaggedInt(w) && get_int64(w, &i) )
    return intToPointer((uintptr_t)i);
#endif
  assert(isTaggedInt(w));

  return intToPointer((uintptr_t)valInt(w));
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The delay list (`delays`) is a  list   of  delayed positive and negative
literals:

  - Negative literal ---> answer-trie ptr
  - Positive literal ---> answer-trie ptr + answer-node ptr

TBD: If we make an answer unconditional,  should we propagate this? Note
that the worklists still  point  to   this  answer.  That should trigger
propagation?

FIXME: delete variable sharing record
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef enum
{ UDL_FALSE = 0,
  UDL_TRUE,
  UDL_COMPLETE
} udl_status;

#define update_delay_list_any(wl, answer, skel, delays) LDFUNC(update_delay_list_any, wl, answer, skel, delays)
static int
update_delay_list_any(DECL_LD worklist *wl, trie_node *answer,
		      term_t skel, term_t delays)
{ Word ldlp;
  Word gdlp;

retry:
  deRef2(valTermRef(LD->tabling.delay_list), gdlp);
  gdlp = argTermP(*gdlp, 0);
  deRef(gdlp);
  deRef2(valTermRef(delays), ldlp);

  if ( isNil(*ldlp) && isNil(*gdlp) )
  { delay_info *di;

    if ( (di=node_delayinfo(answer)) )
    { destroy_delay_info(wl->table, answer, true);
      set_node_delayinfo(answer, NULL);
      wl->undefined--;
      wl->has_answers = true;
      DEBUG(MSG_TABLING_SIMPLIFY,
	    Sdprintf("Unconditional answer after conditional\n"));
      simplify_answer(wl, answer, true, true);
    }
					/* Incremental tabling */
    if ( wl->table->data.IDG && wl->table->data.IDG->reevaluating )
    { if ( isoff(answer, TN_IDG_UNCONDITIONAL) )
	simplify_answer(wl, answer, true, true);
    }

    DEBUG(TABLING_NO_EARLY_COMPLETION,
	  return UDL_TRUE);

    if ( wl->ground )				/* early completion */
      return UDL_COMPLETE;
    return UDL_TRUE;
  } else
  { delay_info *di = answer_delay_info(wl, answer, true);
    delay_set  *ds = create_delay_set(di);
    size_t count;
    Word tail;

    count = skip_list(ldlp, &tail);
    if ( !isNil(*tail) )
      return PL_type_error("delay_list", delays);
    count += skip_list(gdlp, &tail);
    if ( !isNil(*tail) )
      return PL_type_error("delay_list", LD->tabling.delay_list);

    if ( !hasGlobalSpace(count+2) )
    { if ( !ensureGlobalSpace(count+2, ALLOW_GC) )
	return false;
      goto retry;
    }

    if ( ds )
    { int pass = 0;
      Word dlp;
      Word   tshare = NULL;
      size_t nshare = 0;

      for(pass = 0; pass <= 1; pass++)
      {	dlp = pass ? ldlp : gdlp;

	for(; !isNil(*dlp); dlp = TailList(dlp))
	{ Word h;
	  trie *at;
	  trie_node *an;

	  deRef(dlp);
	  if ( !isList(*dlp) )
	  { PL_type_error("list", delays);
	    return UDL_FALSE;
	  }

	  h = HeadList(dlp);
	  deRef(h);
	  if ( isAtom(*h) )		/* Answer trie symbol */
	  { if ( (at=symbol_trie(word2atom(*h))) )
	    { an = NULL;
	    } else			/* deleted trie or 'undefined' */
	    { undef:
	      destroy_delay_info(wl->table, answer, true);
	      set_node_delayinfo(answer, DL_UNDEFINED);
	      return UDL_TRUE;
	    }
	  } else if ( isTerm(*h) )
	  { Functor f = valueTerm(*h);
	    Word p;

	    if ( f->definition == FUNCTOR_plus2 )
	    { deRef2(&f->arguments[0], p);
	      assert(isAtom(*p));
	      if ( !(at=symbol_trie(word2atom(*p))) )
	      { goto undef;
	      }
	      deRef2(&f->arguments[1], p);
	      if ( isInteger(*p) )
	      { an = word_to_answer(*p);
		assert(is_ground_trie_node(an));
	      } else
	      { int rc;

		/* ground() returns first var */
		if ( ground(p) != NULL )
		{ if ( !tshare )
		  { tshare = allocGlobalNoShift(3);
		    assert(tshare);
		    setVar(tshare[0]);		/* set at the end; keep GC safe */
		    tshare[1] = linkValI(valTermRef(skel));
		    tshare[2] = *p;
		    nshare = 1;
		  } else
		  { Word s = allocGlobalNoShift(1);
		    assert(s);
		    s[0] = *p;
		    nshare++;
		  }
		}

		if ( ison(at, TRIE_ISMAP) )	/* answer subsumption */
		{ Word rp;
		  trie_node *root;

		  assert(hasFunctor(*p, FUNCTOR_divide2));
		  rp = argTermP(*p, 0);
		  rc = trie_lookup(at, NULL, &root, rp+0, true, NULL);
		  if ( rc == true )
		  { rc = trie_lookup(at, root, &an, rp+1, true, NULL);
		  }
		} else
		{ rc = trie_lookup(at, NULL, &an, p, true, NULL);
		}

		if ( rc == true )
		{ // TBD: can we immediately simplify if this already has a value?
		  DEBUG(MSG_TABLING_DELAY_VAR,
			print_delay("Waiting for instantiated",
				    at->data.variant, an));
		  add_to_wl_late_delays(wl, at, an, true);
		} else
		{ return trie_trie_error(rc, at);
		}
	      }
	    } else
	    { PL_type_error("delay_list", delays);
	      return UDL_FALSE;
	    }
	  } else
	  { PL_type_error("delay_list", delays);
	    return UDL_FALSE;
	  }

	  assert(at->magic == TRIE_MAGIC);

	  if ( !add_to_delay_set(di, ds, at, an) )
	    goto nomem;
	} /*for list*/
      } /*for pass*/

      if ( tshare )
      { word w = consCompound(tshare);
	record_t r;

	tshare[0] = PL_new_functor(ATOM_v, nshare+1);
	r = PL_record(pushWordAsTermRef(&w));
	popTermRef();
	if ( r )
	{ if ( !add_to_delay_set(di, ds, NULL, REC_DELAY(r)) )
	    goto nomem;
	  di->has_share_records = true;
	} else
	{ return UDL_FALSE;
	}
      }

      if ( tshare || !simplify_delay_set(di, ds) )
      { delay *d = baseBuffer(&di->delays, delay);
	size_t i, e = ds->offset+ds->size;

	for(i=ds->offset; i<e; i++)
	{ if ( d[i].variant )
	  { if ( !add_to_wl_delays(d[i].variant, answer, wl) )
	      return UDL_FALSE;
	    if ( unlikely(delay_is_decided(&d[i])) )
	      add_to_wl_late_delays(wl, d[i].variant, d[i].answer, false);
	  }
	}
      }

      return UDL_TRUE;
    }

  nomem:
    PL_resource_error("memory");
    return UDL_FALSE;
  }
}


/* update_delay_list() handles the common case of an unconditional answer
 * that has no delay information inline.
 */

#define update_delay_list(wl, answer, skel, delays) LDFUNC(update_delay_list, wl, answer, skel, delays)
static inline int
update_delay_list(DECL_LD worklist *wl, trie_node *answer,
		  term_t skel, term_t delays)
{ Word ldlp;
  Word gdlp;

  deRef2(valTermRef(LD->tabling.delay_list), gdlp);
  gdlp = argTermP(*gdlp, 0);
  deRef(gdlp);
  deRef2(valTermRef(delays), ldlp);

  if ( isNil(*ldlp) && isNil(*gdlp) && !node_delayinfo(answer) &&
       !(wl->table->data.IDG && wl->table->data.IDG->reevaluating) )
  { DEBUG(TABLING_NO_EARLY_COMPLETION,
	  return UDL_TRUE);

    return wl->ground ? UDL_COMPLETE : UDL_TRUE;
  }

  return update_delay_list_any(wl, answer, skel, delays);
}


static void
delay_sets(delay_info *di, delay_set **base, delay_set **top)
{ *base = baseBuffer(&di->delay_sets, delay_set);
  *top  = topBuffer(&di->delay_sets, delay_set);
}

static void
get_delay_set(delay_info *di, delay_set *set, delay **base, delay **top)
{ *base = baseBuffer(&di->delays, delay) + set->offset;
  *top  = (*base) + set->size;
}


term_t
init_delay_list(void)
{ GET_LD
  term_t t = PL_new_term_ref();
  Word p = allocGlobal(2);

  p[0] = FUNCTOR_minus1;
  p[1] = ATOM_nil;

  *valTermRef(t) = consCompound(p);

  return t;
}


bool
PL_get_delay_list(term_t t)
{ GET_LD

  term_t dl = LD->tabling.delay_list;

  if ( t )
  { _PL_get_arg(1, dl, t);
    return !PL_get_nil(t);
  } else
  { Word p = valTermRef(dl);
    deRef(p);

    return argTerm(*p,0) != ATOM_nil ;
  }
}


static
PRED_IMPL("$tbl_delay_list", 1, tbl_delay_list, 0)
{ PRED_LD;
  term_t dl = LD->tabling.delay_list;
  term_t a = PL_new_term_ref();

  return ( _PL_get_arg(1, dl, a) &&
	   PL_unify(A1, a) );
}

static
PRED_IMPL("$tbl_set_delay_list", 1, tbl_set_delay_list, 0)
{ PRED_LD;
  term_t dl = LD->tabling.delay_list;
  Word p;

  if ( !ensureGlobalSpace(0, ALLOW_GC) )
    return false;

  p = valTermRef(dl);
  if ( isTerm(*p) )
  { p = argTermP(*p, 0);

    TrailAssignment(p);
    unify_vp(p, valTermRef(A1));
  }

  return true;
}

#define push_delay_list(p) LDFUNC(push_delay_list, p)
static void
push_delay_list(DECL_LD Word p)
{ Word dl = valTermRef(LD->tabling.delay_list);

  assert(isTerm(*dl));
  dl = argTermP(*dl, 0);
  p[2] = *dl;
  TrailAssignment(dl);
  *dl = consCompound(p);
}

/* Push a positive delay node.  If the answer is ground this is a
 * term atrie+answer, else it is a term atrie+wrapper.
 */

#define delay_to_data(answer, wrapper) LDFUNC(delay_to_data, answer, wrapper)
static word
delay_to_data(DECL_LD trie_node *answer, Word wrapper)
{ if ( unlikely(answer == NULL) )
  { return consInt(0);
  } else if ( is_ground_trie_node(answer) )
  {
#if SIZEOF_WORD == 8 && !O_BIG_ADDRESS
    word rc = consPtrInt(pointerToInt(answer));
    DEBUG(0, assert(intToPointer((uintptr_t)valInt(rc)) == answer));
    return rc;
#else
    word rc;
    intptr_t i = pointerToInt(answer);

    rc = consPtrInt(i);
    if ( i == valInt(rc) )
    { return rc;
    } else
    { /* Callers (tbl_push_delay, unify_dependency) pre-allocate global
       * space via ensureStackSpace() upstream and then use
       * allocGlobalNoShift() around this call.  put_int64() therefore
       * must not actually trigger GC/SHIFT; assert no exception slipped
       * through.
       */
      bool ok = put_int64(&rc, i);
      assert(ok && !exception_term);
      (void)ok;
      return rc;
    }
#endif
  } else
  { return linkValI(wrapper);
  }
}


void
tbl_push_delay(DECL_LD atom_t atrie, Word wrapper, trie_node *answer)
{ Word p;
  word p5 = delay_to_data(answer, wrapper);

  assert(p5);

  if ( (p = allocGlobalNoShift(6)) )
  { p[0] = FUNCTOR_dot2;
    p[1] = consCompound(&p[3]);
    p[3] = FUNCTOR_plus2;
    p[4] = atrie;
    p[5] = p5;

    push_delay_list(p);
  } else
  { assert(0);
  }
}


/** '$tbl_add_global_delays'(+Delays0, -Delays) is det.
 *
 *  Delays is the result of appending the  global delay list to Delays0.
 *  This is a highly time  critical   operation  and might eventually be
 *  merged into '$tbl_wkl_add_answer'/4 and '$tbl_suspend'/5.
 */

#define add_global_delays(delays, all) LDFUNC(add_global_delays, delays, all)
static bool
add_global_delays(DECL_LD term_t delays, term_t all)
{ term_t dl = PL_new_term_ref();

  _PL_get_arg(1, LD->tabling.delay_list, dl);

  if ( PL_get_nil(dl) )
  { return PL_unify(delays, all);
  } else if ( PL_get_nil(delays) )
  { return PL_unify(all, dl);
  } else
  { intptr_t len;
    Word tailp;
    Word dlp, p;
    word l;

    len = skip_list(valTermRef(dl), &tailp);
    assert(isNil(*tailp));

    if ( !(p=allocGlobal(3*len)) )
      return false;
    l = consCompound(p);

    dlp = valTermRef(dl);
    deRef(dlp);

    for(;;)
    { *p++ = FUNCTOR_dot2;
      *p++ = linkValI(HeadList(dlp));
      dlp = TailList(dlp);
      deRef(dlp);
      if ( isNil(*dlp) )
      { *p = linkValI(valTermRef(delays));
	return PL_unify_atomic(all, l);
      }
      *p   = consCompound(&p[1]);
      p++;
    }
  }
}

static
PRED_IMPL("$tbl_add_global_delays", 2, tbl_add_global_delays, 0)
{ PRED_LD

  return add_global_delays(A1, A2);
}

		 /*******************************
		 *	  SIMPLIFICATION	*
		 *******************************/

static bool	answer_completion(tbl_component *scc);

typedef struct propagate
{ worklist  *worklist;
  trie_node *answer;
  int	     result;
} propagate;

typedef struct agenda
{ size_t	done;
  bool		defer_false;		/* see remove_conditional_answer() */
  tmp_buffer	buffer;
} spf_agenda;

static void
init_spf_agenda(spf_agenda *a)
{ a->done = 0;
  a->defer_false = false;
  initBuffer(&a->buffer);
}

static void
exit_spf_agenda(spf_agenda *a)
{ discardBuffer(&a->buffer);
}

static bool
push_propagate(spf_agenda *a, worklist *wl, trie_node *answer, int result)
{ propagate *p = allocFromBuffer(&a->buffer, sizeof(*p));

  p->worklist = wl;
  p->answer   = answer;
  p->result   = result;

  return true;
}

static propagate *
pop_propagate(spf_agenda *a)
{ if ( isEmptyBuffer(&a->buffer) )
    return NULL;

  return popBufferP(&a->buffer, propagate);
}


static bool propagate_result(spf_agenda *agenda,
			    worklist *wl, trie_node *answer, int result);
#ifdef O_DEBUG
static void print_delay(const char *msg, trie_node *variant, trie_node *answer);
#endif

static bool
make_answer_unconditional(spf_agenda *agenda, trie_node *answer)
{ GET_LD
  delay_info *di = node_delayinfo(answer);

  if ( DL_IS_DELAY_LIST(di) )
  { trie *at = value_trie(di->variant->value);
    worklist *wl = at->data.worklist;
    assert(wl->magic == WORKLIST_MAGIC);

    DEBUG(MSG_TABLING_SIMPLIFY,
	  print_delay("   Making answer unconditional", di->variant, answer));

    destroy_delay_info(at, answer, true);
    if ( unlikely(LD->tabling.links != NULL) )
      link_true(answer);
    agenda->done++;
    wl->undefined--;
    wl->has_answers = true;

    if ( !isEmptyBuffer(&wl->delays) )
      push_propagate(agenda, wl, answer, true);
  } else
  { assert(0);
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Remove a conditional answer whose last delay set was removed.

The node is not pruned: the delay sets of  other answers and the delays
buffer of our worklist may still point at it.

If the answer is removed  while its component is  being evaluated, it is
not (yet) false: it may be derived  again by  a  clause that has not yet
been evaluated.  In that case `agenda->defer_false` is set and we do not
propagate, but  add the answer to `late_delays`, so simplify_component()
propagates  it at completion: false if the  node still has no value and
true if it was derived again unconditionally.  A component is simplified
at completion only if it has negation or  counted a simplification, so
we mark it as having delayed negation, as worklist_negative() does: else
a component without negation of  its own  completes  with the deferred
answer never propagated, and answers delaying on it stay undefined.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
remove_conditional_answer(spf_agenda *agenda, trie_node *answer)
{ delay_info *di = node_delayinfo(answer);

  if ( DL_IS_DELAY_LIST(di) )
  { trie *at = value_trie(di->variant->value);
    worklist *wl = at->data.worklist;

    assert(wl->magic == WORKLIST_MAGIC);

    DEBUG(MSG_TABLING_SIMPLIFY,
	  print_delay("    Removing conditional answer", di->variant, answer));

    destroy_delay_info(at, answer, true);
    trie_delete(at, answer, false);
    agenda->done++;
    wl->undefined--;

    if ( !isEmptyBuffer(&wl->delays) )
    { if ( agenda->defer_false && wl->component )
      { add_to_wl_late_delays(wl, at, answer, false);
      } else
	push_propagate(agenda, wl, answer, false);
    }
  }

  return true;
}



static void
answer_delay_sets(delay_info *di, delay_set **base, delay_set **top)
{ *base = baseBuffer(&di->delay_sets, delay_set);
  *top  = topBuffer(&di->delay_sets, delay_set);
}


/* Delete a member of a conjunction.  The table of the answer may discard its
 * nodes, so we cannot use the answer afterwards.  put_delay_set() needs to
 * know whether it had variables.
 */

static void
delete_delay(delay *d)
{ d->variant = DV_DELETED;
  if ( d->answer )
    d->answer = is_ground_trie_node(d->answer) ? NULL : DA_NONGROUND;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Propagate a result in worklist wl. For  negative nodes `answer` is NULL.
The `result` indicates whether the  answer   is  satisfied (true) or not
(false). If an answer is satisfied it is removed from the delay list and
if  the  resulting  delay  list  becomes    empty  the  answer  is  made
unconditional. Otherwise the delay list can   no longer become satisfied
and we remove the delay list. If this was the last delay list the answer
is definitely invalid and can be removed from the answer trie.

Answer to propagate is <wl,panswer> with truth result.
This answer is propagate to `answer`

(*) The propagation runs over the delay  lists and can reach answers of a
table that  completed in an  earlier SCC,  e.g., when
'$tbl_wkl_add_answer'/4 makes an answer of a re-evaluated table
unconditional.  Such  a  worklist has  no  component any  more (see
complete_worklist()); the count only  drives answer completion of the
component being simplified.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
propagate_to_answer(spf_agenda *agenda, worklist *wl,
		    trie_node *panswer, int result, trie_node *answer)
{ delay_info *di;
  trie *variant = wl->table;
  bool found = false;

  DEBUG(MSG_TABLING_SIMPLIFY, print_answer("  to", answer));

  if ( (di=answer_delay_info(NULL, answer, false)) )
  { delay_set *ds, *dz;
    delay *db = baseBuffer(&di->delays, delay);

    for(answer_delay_sets(di, &ds, &dz); ds < dz; ds++)
    { size_t o;
      size_t oe = ds->offset+ds->size;

      for(o=ds->offset; o<oe; o++)
      { delay *d = &db[o];

	if ( d->variant == variant )
	{ if ( d->answer == panswer || d->answer == NULL )
	  { int res;

	    DEBUG(MSG_TABLING_SIMPLIFY,
		  Sdprintf("   found (SCC=%zd, simplifications = %zd)\n",
			   pointerToInt(wl->component),
			   wl->component ? wl->component->simplifications : 0));

	    if ( d->answer == NULL )
	    { if ( result == false &&
		   (wl->has_answers || wl->undefined) )
		continue;
	      res = !result;
	    } else
	    { res = result;
	    }

	    found = true;
	    if ( wl->component )	/* (*) */
	      wl->component->simplifications++;

	    if ( res )			/* remove member from conjunction */
	    { delete_delay(d);
	      if ( --ds->active == 0 )
	      { make_answer_unconditional(agenda, answer);
		return found;
	      }
	    } else			/* remove the conjunction */
	    { memmove(ds, ds+1, sizeof(*ds)*(dz-ds-1));
	      (void)popBufferP(&di->delay_sets, delay_set);
	      ds--;			/* compensate for(;;ds++) */
	      dz--;
	      break;
	    }
	  }
	}
      }

      if ( isEmptyBuffer(&di->delay_sets) )
      { remove_conditional_answer(agenda, answer);
	return found;
      }
    }
  }

  if ( found )
    DEBUG(MSG_TABLING_SIMPLIFY, print_answer("  now", answer));

  return found;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
answer_delays_on(answer, atrie) is true if `answer` still has a delay
element that refers to the answer trie `atrie`, i.e., if `answer` belongs
in the `delays` buffer of atrie's worklist.

Only the elements of the delay sets  that are still alive count.  Removing
a delay set (propagate_to_answer()) leaves its elements in `di->delays`.
Counting these kept the answer  in the  `delays` buffer of a  table it no
longer depends on, and if that table  has no answers simplify_component()
propagated to it forever:  propagate_to_answer() finds nothing  to do and
the answer is never dropped from the buffer.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
answer_delays_on(trie_node *answer, trie *atrie)
{ delay_info *di;

  if ( DL_IS_DELAY_LIST(di=node_delayinfo(answer)) )
  { delay *db = baseBuffer(&di->delays, delay);
    delay_set *ds, *dz;

    for(answer_delay_sets(di, &ds, &dz); ds < dz; ds++)
    { delay *d = db+ds->offset;
      delay *z = d+ds->size;

      for(; d < z; d++)
      { if ( d->variant == atrie )
	  return true;
      }
    }
  }

  return false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Propagate <wl,panswer> with truth `result` to the answers that delay on
this table.

(*) Only the answers that delay on `panswer` are resolved by the loop.  An
answer that delays on another answer of this table still does and must
keep its entry in wl->delays: that buffer is how an abolish of this table
finds the tables depending on it (destroy_depending_worklists()) and how
the next propagation finds the answers to simplify.  We therefore walk the
buffer rather than draining it, deleting only the entries that no longer
delay on this table.  propagate_to_answer() may delete entries itself (and
destroy the answer), so we re-examine the buffer after each step.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
propagate_result(spf_agenda *agenda,
		 worklist *wl, trie_node *panswer, int result)
{ GET_LD
  size_t i = 0;

  if ( unlikely(LD->tabling.links != NULL) && !result &&
       !(wl->has_answers || wl->undefined) ) /* see propagate_to_answer() */
    link_false(wl->table);

  DEBUG(MSG_TABLING_SIMPLIFY,
	{ print_delay(result ? "Propagating true" : "Propagating false",
		      wl->table->data.variant, panswer);
	  Sdprintf("  %zd dependent answers\n",
		   entriesBuffer(&wl->delays, trie_node*));
	});

  while( i < (size_t)entriesBuffer(&wl->delays, trie_node*) )
  { trie_node *answer = fetchBuffer(&wl->delays, i, trie_node*);

    propagate_to_answer(agenda, wl, panswer, result, answer);

    if ( i < (size_t)entriesBuffer(&wl->delays, trie_node*) &&
	 fetchBuffer(&wl->delays, i, trie_node*) == answer )
    { if ( answer_delays_on(answer, wl->table) )	/* (*) */
	i++;
      else
	delete_answer(&wl->delays, answer);
    }
  }

  return true;
}


static bool
simplify_answer(worklist *wl, trie_node *answer, int truth, bool evaluating)
{ spf_agenda agenda;
  propagate *p;

  init_spf_agenda(&agenda);
  agenda.defer_false = evaluating;
  push_propagate(&agenda, wl, answer, truth);
  while( (p=pop_propagate(&agenda)) )
    propagate_result(&agenda, p->worklist, p->answer, p->result);
  exit_spf_agenda(&agenda);

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
True if the answer table has no answers.  While re-evaluating, answers of
the previous evaluation that have not (yet) been re-derived are still in
the trie, marked TN_IDG_DELETED.  reeval_complete() removes them after the
component is simplified, so they must not count here.  Otherwise answers
delaying on tnot(this) remain conditional.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void *
live_answer_node(trie_node *n, void *ctx)
{ (void)ctx;

  if ( n->value && isoff(n, TN_IDG_DELETED) )
    return n;

  return NULL;
}

static bool
table_has_no_answers(trie *atrie)
{ idg_node *n;

  if ( atrie->value_count == 0 )
    return true;
  if ( (n=atrie->data.IDG) && n->reevaluating )
    return !map_trie_node(&atrie->root, live_answer_node, NULL);

  return false;
}


static bool
simplify_component(tbl_component *scc)
{ spf_agenda agenda;
  propagate *p;
  worklist **wlp0 = baseBuffer(&scc->created_worklists->members, worklist*);
  worklist **top  = topBuffer(&scc->created_worklists->members, worklist*);
  worklist **wlp;
  int undefined, pass;
#ifndef O_AC_EAGER
  size_t simplified0 = scc->simplifications;
#endif

  DEBUG(MSG_TABLING_SIMPLIFY,
	{ GET_LD
	  term_t t = PL_new_term_ref();
	  unify_trie_term(scc->leader->data.variant, NULL, t);
	  Sdprintf("Simplifying SCC %zd; leader = ", pointerToInt(scc));
	  PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	});

  GET_LD
  if ( unlikely(LD->tabling.links != NULL) )
  { for(wlp = wlp0; wlp < top; wlp++)	/* these are false before we start */
    { if ( table_has_no_answers((*wlp)->table) )
	link_false((*wlp)->table);
    }
  }

  init_spf_agenda(&agenda);

  for(pass=0; ;pass++)
  { int count = 0;

    undefined = 0;

    for(wlp = wlp0; wlp < top; wlp++)
    { worklist *wl = *wlp;

      if ( pass == 0 )
	clean_worklist(wl);

      if ( wl->negative &&
	   wl->neg_delayed &&
	   !isEmptyBuffer(&wl->delays) &&
	   table_has_no_answers(wl->table) )
      { DEBUG(MSG_TABLING_SIMPLIFY,
	      { GET_LD
		term_t t = PL_new_term_ref();
		unify_trie_term(wl->table->data.variant, NULL, t);
		Sdprintf("No conditional answers for %zd: ", pointerToInt(wl));
		PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	      });

	count++;
	push_propagate(&agenda, wl, NULL, false);
	while( (p=pop_propagate(&agenda)) )
	  propagate_result(&agenda, p->worklist, p->answer, p->result);
      }

      if ( !isEmptyBuffer(&wl->late_delays) )
      { late_delay *bn = baseBuffer(&wl->late_delays, late_delay);
	late_delay *en = topBuffer(&wl->late_delays, late_delay);
	late_delay *on = bn;

	for(; bn < en; bn++)
	{ trie_node *an = bn->answer;

	  if ( bn->instance && !an->value )
	  { *on++ = *bn;
	  } else if ( !an || !answer_is_conditional(an) )
	  { worklist *dwl = bn->variant->data.worklist;

	    if ( !WL_IS_WORKLIST(dwl) )
	      continue;
	    DEBUG(MSG_TABLING_SIMPLIFY,
		  print_delay("Propagating decided delay",
			      bn->variant->data.variant, an));
	    count++;
	    push_propagate(&agenda, dwl, an, !an || an->value != 0);
	    while( (p=pop_propagate(&agenda)) )
	      propagate_result(&agenda, p->worklist, p->answer, p->result);
	  } else
	  { *on++ = *bn;
	  }
	}
	wl->late_delays.top = (char*)on;
      }

      if ( wl->undefined )
	undefined++;
    }

    if ( count == 0 || undefined == 0 )
      break;
  }

  exit_spf_agenda(&agenda);

#ifndef O_AC_EAGER
  if ( (simplified0 != scc->simplifications) )
  { size_t cnt = scc->simplifications - simplified0 ;
    tbl_component *c;

    for(c = scc->parent; c; c = c->parent)
      c->simplifications += cnt;
  }
#endif

  /* DSW: there cannot be any "uncovering" of a positive loop if there
   * was no simplification
   */

  DEBUG(MSG_TABLING_SIMPLIFY,
	Sdprintf("Simplified SCC %zd; undefined = %d; simplifications: %zd\n",
		 pointerToInt(scc), undefined, scc->simplifications));

  if ( undefined && scc->simplifications )
    return answer_completion(scc);
  else
    return true;
}

#ifdef O_DEBUG
static void
print_dl_dependency(trie *from, trie *to)
{ GET_LD
  term_t From = PL_new_term_ref();
  term_t To   = PL_new_term_ref();

  unify_trie_term(from->data.variant, NULL, From);
  unify_trie_term(to->data.variant, NULL, To);
  Sdprintf("Delay list dep from %p (", from);
  PL_write_term(Serror, From, 999, 0);
  Sdprintf(") -> %p (", to);
  PL_write_term(Serror, To, 999, 0);
  Sdprintf(")\n");
}
#endif

		 /*******************************
		 *	ANSWER COMPLETION	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The role of answer completion  is  to   remove  positive  loops from the
remaining delay lists. We do   this by calling answer_completion(+ATrie)
in  boot/tabling.pl.  This  predicate  uses  recursive  tabling  on  the
residual program that involves the given  ATrie and removing all answers
deduced as false and marking those deduced as true as `answer_completed`

We search for a candidate worklist as one that is undefined (e.g., has a
residual program) and has at  least  one   depending  answer  that has a
positive delay element because a positive loop needs to include at least
one positive dependency.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define call_answer_completion(atrie) LDFUNC(call_answer_completion, atrie)
static bool
call_answer_completion(DECL_LD trie *atrie)
{ fid_t fid;

  if ( (fid = PL_open_foreign_frame()) )
  { predicate_t pred;
    term_t av = PL_new_term_refs(2);
    int rc;
    tbl_component *scc_old = LD->tabling.component;
    int hsc = LD->tabling.has_scheduling_component;
    tbl_status saved = { .scc  = scc_old,	/* for '$tbl_sdg'/3 */
			 .prev = LD->tabling.saved_status };

    pred = _PL_predicate("answer_completion", 2, "$tabling",
			 &GD->procedures.answer_completion2);

    DEBUG(MSG_TABLING_AC,
	  { term_t t = PL_new_term_ref();
	    unify_trie_term(atrie->data.variant, NULL, t);
	    Sdprintf("Calling answer completion for: ");
	    PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	  });

    LD->tabling.saved_status = &saved;
    LD->tabling.component = NULL;
    LD->tabling.has_scheduling_component = false;
    LD->tabling.in_answer_completion = true;
    rc = ( PL_put_atom(av+0, trie_symbol(atrie)) &&
	   unify_skeleton(atrie, 0, av+1) &&
	   PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, av) );
    LD->tabling.in_answer_completion = false;
    LD->tabling.has_scheduling_component = hsc;
    LD->tabling.component = scc_old;
    LD->tabling.saved_status = saved.prev;

    PL_close_foreign_frame(fid);
    return rc;
  } else
    return false;				/* stack overflow */
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A variant can only be subject to answer   completion  if it has at least
one answer that  is  undefined  and   has  a  condition  containing only
positive delay elements.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef O_AC_EAGER
static bool
has_positive_dl(trie_node *n)
{ delay_info *di;

  if ( n->value && DL_IS_DELAY_LIST(di=node_delayinfo(n)) )
  { delay_set *ds, *dz;
    delay *db = baseBuffer(&di->delays, delay);

    for(answer_delay_sets(di, &ds, &dz); ds < dz; ds++)
    { size_t o;
      size_t oe = ds->offset+ds->size;

      for(o=ds->offset; o<oe; o++)
      { delay *d = &db[o];

	if ( d->variant && d->variant != DV_DELETED )
	{ if ( d->answer )
	    return true;
	}
      }
    }
  }

  return false;
}

static bool
is_ac_candidate_wl(worklist *wl)
{ if ( wl->undefined && !wl->answer_completed &&
       !isEmptyBuffer(&wl->delays) )
  { trie_node **n = baseBuffer(&wl->delays, trie_node*);
    trie_node **z =  topBuffer(&wl->delays, trie_node*);

    for( ; n < z; n++)
    { if ( has_positive_dl(*n) )
	return true;
    }
  }

  return false;
}
#endif /*O_AC_EAGER*/


static bool
answer_completion(tbl_component *scc)
{ GET_LD

#ifdef O_DEBUG
  if ( DEBUGGING(TABLING_NO_AC) )
    return true;
#endif

  if ( LD->tabling.in_answer_completion )
    return true;			/* not recursive! */

#ifdef O_AC_EAGER
  worklist **wlp = baseBuffer(&scc->created_worklists->members, worklist*);
  worklist **top = topBuffer(&scc->created_worklists->members, worklist*);

  for(; wlp < top; wlp++)
  { worklist *wl = *wlp;

    if ( is_ac_candidate_wl(wl) )
    { if ( !call_answer_completion(wl->table) )
	return false;
    }
  }

  return true;
#else
  return call_answer_completion(scc->leader);
#endif /*O_AC_EAGER*/
}

/** '$tbl_force_truth_value'(+AnswerNode, +Value, -Count)
 *
 * Force AnswerNode to have truth value Value.  Count returns the
 * number of answer nodes that have been changed, which may be more
 * than one due to propagation.
 */

static
PRED_IMPL("$tbl_force_truth_value", 3, tbl_force_truth_value, 0)
{ PRED_LD
  void *ptr;
  bool truth;
  int rc = false;

  if ( PL_get_pointer_ex(A1, &ptr) &&
       PL_get_stdbool_ex(A2, &truth) )
  { trie_node *answer = ptr;
    delay_info *di = node_delayinfo(answer);
    spf_agenda agenda;
    propagate *p;

    init_spf_agenda(&agenda);

    if ( DL_IS_DELAY_LIST(di) )
    { trie *at = value_trie(di->variant->value);
      worklist *wl = at->data.worklist;

      DEBUG(MSG_TABLING_AC,
	    { term_t v = PL_new_term_ref();
	      term_t a = PL_new_term_ref();

	      unify_trie_term(at->data.variant, NULL, v);
	      unify_trie_term(answer, NULL, a);
	      Sdprintf("Forcing answer ");
	      PL_write_term(Serror, a, 999, 0);
	      Sdprintf(" for ");
	      PL_write_term(Serror, v, 999, 0);
	      Sdprintf(" to false\n");
	    });

      if ( WL_IS_WORKLIST(wl) )
      { if ( truth )
	  rc = make_answer_unconditional(&agenda, answer);
	else
	  rc = remove_conditional_answer(&agenda, answer);
      } else
      { rc = PL_permission_error("force_truth_value", "answer", A1);
      }
    } else					/* answer is not conditional */
    { if ( !truth )
      { trie *at = get_trie_from_node(answer);

	trie_delete(at, answer, false);		/* TBD: propagate? */
      }
      rc = true;
    }

    while( rc && (p=pop_propagate(&agenda)) )
      rc = propagate_result(&agenda, p->worklist, p->answer, p->result);

    rc = rc && PL_unify_integer(A3, agenda.done);

    exit_spf_agenda(&agenda);
  }

  return rc;
}


static
PRED_IMPL("$tbl_set_answer_completed", 1, tbl_set_answer_completed, 0)
{ trie *trie;

  if ( get_trie(A1, &trie) )
  { worklist *wl;

    if ( WL_IS_WORKLIST((wl=trie->data.worklist)) )
    { wl->answer_completed = true;

      return true;
    }

    if ( ison(trie, TRIE_COMPLETE) )
      return true;

    return PL_permission_error("set_answer_complete", "trie", A1);
  }

  return false;
}

static
PRED_IMPL("$tbl_is_answer_completed", 1, tbl_is_answer_completed, 0)
{ trie *trie;

  if ( get_trie(A1, &trie) )
  { worklist *wl;

    if ( WL_IS_WORKLIST((wl=trie->data.worklist)) )
      return wl->answer_completed;

    return !!ison(trie, TRIE_COMPLETE);
  }

  return false;
}


#ifdef O_DEBUG
static void
print_delay(const char *msg, trie_node *variant, trie_node *answer)
{ GET_LD
  term_t t = PL_new_term_ref();

  unify_trie_term(variant, NULL, t);
  Sdprintf("%s: %s", msg, answer ? "" : "~");
  PL_write_term(Serror, t, 999, answer ? 0 : PL_WRT_NEWLINE);
  if ( answer )
  { PL_put_variable(t);
    unify_trie_term(answer, NULL, t);
    Sdprintf(", answer: ");
    PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
  }
}

static void
print_answer(const char *msg, trie_node *answer)
{ GET_LD
  trie *at = get_trie_from_node(answer);
  term_t t = PL_new_term_ref();

  unify_trie_term(at->data.variant, NULL, t);
  Sdprintf("[Thread %d] %s: variant ", PL_thread_self(), msg);
  PL_write_term(Serror, t, 999, 0);
  PL_put_variable(t);
  unify_trie_term(answer, NULL, t);
  Sdprintf(", answer: ");
  PL_write_term(Serror, t, 999, 0);
  if ( !answer->value )
    Sdprintf(" (NULL)");
  if ( answer_is_conditional(answer) )
  { put_delay_info(t, answer);
    Sdprintf(" (IF ");
    PL_write_term(Serror, t, 999, 0);
    Sdprintf(")\n");
  } else
    Sdprintf("\n");
}

static void
print_answer_table(trie *atrie, const char *msg, ...)
{ GET_LD
  va_list args;
  term_t t = PL_new_term_ref();

  va_start(args, msg);
  unify_trie_term(atrie->data.variant, NULL, t);
  if ( msg )
  { if ( ison(atrie, TRIE_ISSHARED) )
      Sdprintf("Thread [%d]: ", PL_thread_self());

    Svdprintf(msg, args);
    Sdprintf(": <trie>(%p) for ", atrie);
  }
  va_end(args);
  PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
}

#endif

		 /*******************************
		 *	      SUSPEND		*
		 *******************************/

void
save_tabling_status(tbl_status *state)
{ GET_LD

  state->scc = LD->tabling.component;
  state->hsc = LD->tabling.has_scheduling_component;
  state->iac = LD->tabling.in_answer_completion;
  state->iap = LD->tabling.in_assert_propagation;
  state->fresh = LD->tabling.fresh_component;
  state->prev = LD->tabling.saved_status;

  LD->tabling.saved_status             = state;
  LD->tabling.component                = NULL;
  LD->tabling.has_scheduling_component = false;
  LD->tabling.in_answer_completion     = false;
  LD->tabling.in_assert_propagation    = false;
  LD->tabling.fresh_component          = NULL;
}


void
restore_tabling_status(tbl_status *state)
{ GET_LD

  LD->tabling.component                = state->scc;
  LD->tabling.has_scheduling_component = state->hsc;
  LD->tabling.in_answer_completion     = state->iac;
  LD->tabling.in_assert_propagation    = state->iap;
  LD->tabling.fresh_component          = state->fresh;
  LD->tabling.saved_status             = state->prev;
}



		 /*******************************
		 *     (THREAD) VARIANT TABLE	*
		 *******************************/

static void release_variant_table_node(trie *trie, trie_node *node);

/* Get the variant  table.  If `shared` is `true`, this  is for shared
 * tabling.  Otherwise  it is for  (thread) local tabling.   This trie
 * maps call variants to answer tables.
 */

#define variant_table(shared) LDFUNC(variant_table, shared)

static trie *
variant_table(DECL_LD bool shared)
{ trie **tp;
  alloc_pool *pool;

#ifdef O_PLMT
  if ( shared )
  { tp   = &GD->tabling.variant_table;
    if ( !(pool = GD->tabling.node_pool) )
    { if ( (pool = new_alloc_pool("shared_table_space",
				  GD->options.sharedTableSpace)) )
      { if ( !COMPARE_AND_SWAP_PTR(&GD->tabling.node_pool, NULL, pool) )
	{ free_alloc_pool(pool);
	  pool = GD->tabling.node_pool;
	}
      } else
      { return NULL;
      }
    }
  } else
#endif
  { tp   = &LD->tabling.variant_table;
    if ( !(pool = LD->tabling.node_pool) )
    { pool = LD->tabling.node_pool = new_alloc_pool("private_table_space",
						    GD->options.tableSpace);
      if ( !pool )
	return NULL;
    }
  }

  if ( *tp == NULL )
  { trie *t;

    if ( (t = trie_create(pool)) )
    { atom_t symb;

      set(t, TRIE_ISVARIANT);
      if ( shared )
	set(t, TRIE_CONCURRENT);		/* before publishing in *tp */
      symb = trie_symbol(t);

      if ( COMPARE_AND_SWAP_PTR(tp, NULL, t) )
      { if ( shared )
	{ set(t, TRIE_ISSHARED);
	  acquire_trie(t);			/* bit misuse */
	}
      } else
      { PL_unregister_atom(symb);		/* destroyed by atom-GC */
      }
    }
  }

  return *tp;
}


#define RAT_CLEANUP	0x1		/* Clearing the variant table */
#define RAT_BULK	0x2		/* All private tables go */

static void
reset_answer_table(trie *atrie, int flags)
{ worklist *wl;
  idg_node *n;

  if ( WL_IS_WORKLIST(wl=atrie->data.worklist) )
  { if ( !isEmptyBuffer(&wl->delays) && !(flags&RAT_CLEANUP) )
      destroy_depending_worklists(wl);
    if ( wl->undefined )
      destroy_delay_info_worklist(wl);
    atrie->data.worklist = NULL;
    clear(atrie, TRIE_ABOLISH_ON_COMPLETE);
    free_worklist(wl);
  } else if ( wl )
  { atrie->data.worklist = NULL;		/* make fresh again */
  }
  clear(atrie, TRIE_COMPLETE);

  if ( (n=atrie->data.IDG) )
  { if ( ison(atrie, TRIE_ISSHARED) && GD->halt.cleaning != CLN_DATA )
    { idg_reset(n);
    } else
    { atrie->data.IDG = NULL;
      if ( (flags&RAT_BULK) )
	idg_destroy_private(n);
      else
	idg_destroy(n);
    }
  }

  if ( ison(atrie, TRIE_ISTRACKED) )
    tt_abolish_table(atrie);

  trie_empty(atrie);
}


static void
release_variant_table_node(trie *variant_table, trie_node *node)
{ (void)variant_table;

  if ( node->value )
  { trie *atrie = value_trie(node->value);

    reset_answer_table(atrie,
		       variant_table->magic == TRIE_CMAGIC ? RAT_CLEANUP : 0);
    assert(atrie->data.variant == node);
    atrie->data.variant = NULL;
  }
}


static bool
is_variant_trie(trie *trie)
{ return ison(trie, TRIE_ISVARIANT);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
clear_variant_table() destroys all tables of a variant table.

(*) Emptying the variant trie releases the tables one by one.  After
releasing a table, clear_node() drops the reference to its answer trie,
which atom-GC (running in the gc thread) may reclaim immediately.  If a
table that is released later holds a conditional answer that delays on
it, destroy_delay_info() uses the answer trie from the delay element to
remove this answer from its worklist and thus accesses freed memory.  We
therefore first destroy the delay info of all tables, while the variant
trie keeps all answer tries alive.

(**) Another thread may be enumerating the variant table, e.g., using
trie_gen/3 in an engine, and thus hold a reference.  As it is marked
TRIE_CMAGIC, the last release_trie() empties it (trie_clean()).  We
hold a reference ourselves while deciding, so exactly one thread, the
one whose release brings the count to zero, empties the table.  If
there are readers we do the delay info pass (*) while our reference
prevents them from emptying the table concurrently.

A private variant table is torn down in bulk (abolish_all_tables/0 on
ErgoAI's cyc150 took 28s for 12.9M tables, mostly cache misses):

  - We empty the variant table, taking over its values, the answer
    tries (trie_empty_take()), and then reset the tables in creation
    order (sort_table_values()).  The tries and their IDG nodes were
    allocated in this order, so this causes far fewer cache misses than
    the order of the variant table.  We only release the tries after
    resetting all tables.  This keeps them alive, so we do not need the
    delay info pass (*), and atom-GC does not run during the resets.
  - The IDG edges of a private node connect to other private nodes of
    this variant table, unless the node is `concurrent` (it has shared
    children).  We first remove the edges of these rare nodes as
    usual.  All other nodes free their edge sets without removing the
    edge from the set of the other end (idg_destroy_private()), which
    avoids touching the other node.
  - The IDG registry of the thread holds exactly these nodes.  We
    detach it before the resets and release it after, instead of
    deleting the nodes one by one.  Readers of the registry (see
    idg_reader_registry()) defer the freeing of the nodes.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void *
destroy_delay_info_table(trie_node *node, void *ctx)
{ (void)ctx;

  if ( node->value )
  { trie *atrie = value_trie(node->value);
    worklist *wl = atrie->data.worklist;

    if ( WL_IS_WORKLIST(wl) && wl->undefined )
      destroy_delay_info_worklist(wl);
  }

  return NULL;
}


static void *
idg_unlink_concurrent_table(trie_node *node, void *ctx)
{ (void)ctx;

  if ( node->value )
  { trie *atrie = value_trie(node->value);
    idg_node *n = atrie->data.IDG;

    if ( n && n->concurrent )
    { idg_clean_affected(n);
      idg_clean_dependent(n);
    }
  }

  return NULL;
}

typedef struct bulk_reset
{ idg_registry *registry;		/* registry of the thread */
  size_t	idg_nodes;		/* # nodes destroyed from it */
  word	       *values;			/* variant table values */
  size_t	count;			/* # in values */
  size_t	size;			/* allocated size of values */
} bulk_reset;

static void
reset_table_bulk(word value, bulk_reset *br)
{ trie *atrie = value_trie(value);
  idg_node *n = atrie->data.IDG;

  if ( n )
  { if ( n->registry == br->registry )
      br->idg_nodes++;
    else				/* not expected */
      idg_registry_delete(n->registry, n->registry_index);
  }
  reset_answer_table(atrie, RAT_CLEANUP|RAT_BULK);
  atrie->data.variant = NULL;
}

/* Take the value of a variant table node into br->values (see
 * trie_empty_take()).  br->values has room for all values of the
 * variant table, so the realloc() is a precaution.  Without memory we
 * reset the table immediately and release the value.
 */

static void
take_table_value(word value, void *ctx)
{ bulk_reset *br = ctx;

  if ( br->count == br->size )
  { size_t size = br->size ? br->size*2 : 1024;
    word *values = realloc(br->values, size*sizeof(word));

    if ( !values )
    { reset_table_bulk(value, br);
      trie_release_value(value);
      return;
    }
    br->values = values;
    br->size   = size;
  }

  br->values[br->count++] = value;
}

/* Sort the values in creation order of the tables.  For a symbol this
 * is the order of the atom index and else (mostly) the address of the
 * answer trie.  We use an LSD radix sort on the significant bits of the
 * value, which is much faster than qsort() for millions of values.
 * Each pass clears and scans 2^RADIX_BITS counters though, so for fewer
 * than RADIX_MIN_VALUES values we use qsort().  abolish_all_tables/0 on
 * a few tables is common, e.g., in a loop.  Leaves the values unsorted
 * if there is no memory.
 */

#define RADIX_BITS 16
#define RADIX_MIN_VALUES 16384

static int
compare_table_values(const void *p1, const void *p2)
{ word v1 = *(const word*)p1;
  word v2 = *(const word*)p2;

  return v1 < v2 ? -1 : v1 > v2 ? 1 : 0;
}

static void
sort_table_values(bulk_reset *br)
{ word lo = ~(word)0, hi = 0;
  word *tmp;

  if ( br->count < 2 )
    return;
  if ( br->count < RADIX_MIN_VALUES )
  { qsort(br->values, br->count, sizeof(word), compare_table_values);
    return;
  }
  for(size_t i=0; i<br->count; i++)
  { word v = br->values[i];

    if ( v < lo ) lo = v;
    if ( v > hi ) hi = v;
  }

  word range = (hi-lo)>>3;		/* values are 8-aligned plus tag */
  if ( range == 0 || !(tmp=malloc(br->count*sizeof(word))) )
    return;

  size_t *counts = malloc(((size_t)1<<RADIX_BITS)*sizeof(size_t));
  if ( !counts )
  { free(tmp);
    return;
  }

  word *from = br->values, *to = tmp;
  size_t mask = ((size_t)1<<RADIX_BITS)-1;

  for(unsigned shift=0; shift < sizeof(word)*8 && (range>>shift); shift += RADIX_BITS)
  { memset(counts, 0, (mask+1)*sizeof(size_t));
    for(size_t i=0; i<br->count; i++)
      counts[(((from[i]-lo)>>3)>>shift)&mask]++;
    size_t pos = 0;
    for(size_t d=0; d<=mask; d++)
    { size_t c = counts[d];
      counts[d] = pos;
      pos += c;
    }
    for(size_t i=0; i<br->count; i++)
      to[counts[(((from[i]-lo)>>3)>>shift)&mask]++] = from[i];
    word *t = from; from = to; to = t;
  }

  if ( from != br->values )
    memcpy(br->values, from, br->count*sizeof(word));
  free(counts);
  free(tmp);
}

/* Empty the variant table vtrie that has no readers.  If `delays_done`,
 * the delay info pass (*) was already done.
 */

static void
empty_variant_table(PL_local_data_t *ld, trie *vtrie, bool delays_done)
{ bulk_reset br = { .size = vtrie->value_count };

  if ( ld && !delays_done && br.size &&
       (br.values = malloc(br.size*sizeof(word))) )
  { br.registry = ld->tabling.idg_registry;
    if ( ld->tabling.concurrent_idg_nodes )
      map_trie_node(&vtrie->root, idg_unlink_concurrent_table, NULL);
    ld->tabling.idg_registry = NULL;
    trie_empty_take(vtrie, take_table_value, &br);
    sort_table_values(&br);		/* creation order: fewer cache misses */
    for(size_t i=0; i<br.count; i++)
      reset_table_bulk(br.values[i], &br);
    if ( br.registry )			/* the nodes' and the thread's */
      idg_registry_release_n(br.registry, br.idg_nodes+1);
    for(size_t i=0; i<br.count; i++)
      trie_release_value(br.values[i]);
    free(br.values);
    ld->tabling.concurrent_idg_nodes = 0;
    ld->tabling.dyn_orphan_events = 0;
  } else
  { if ( !delays_done )
      map_trie_node(&vtrie->root, destroy_delay_info_table, NULL); /* (*) */
    trie_empty(vtrie);
  }
}

/* Clear the variant table *vtriep and the start node cache *startp.
 * `ld` is the owner of a private variant table or NULL for the shared
 * one.
 */

static void
clear_variant_table(PL_local_data_t *ld, trie **vtriep, node_array **startp)
{ trie *vtrie;
  node_array *sa;

  if ( (vtrie=*vtriep) )
  { bool readers;

    acquire_trie(vtrie);			/* (**) */
    vtrie->magic = TRIE_CMAGIC;
    if ( ison(vtrie, TRIE_ISSHARED) )
      ATOMIC_DEC(&vtrie->references);		/* acquired in variant_table() */
    if ( (readers = (vtrie->references > 1)) )
      map_trie_node(&vtrie->root, destroy_delay_info_table, NULL); /* (*) */
    if ( ATOMIC_DEC(&vtrie->references) == 0 )
      empty_variant_table(ld, vtrie, readers);
					/* else the last reader empties it */
    PL_unregister_atom(vtrie->symbol);
    *vtriep = NULL;
  }

  if ( (sa=*startp) )				/* nodes are in vtrie */
  { *startp = NULL;
    free_node_array(sa);
  }
}


#define VAR_SKEL_FAST 8
static functor_t fast_ret_functor[VAR_SKEL_FAST] = {0};

#define unify_trie_ret(ret, vars) LDFUNC(unify_trie_ret, ret, vars)

static size_t
trie_ret_arity(Word const *pp, Word const *ep)
{
#if O_TRIE_ATTVAR
  size_t arity = 0;

  for(Word const *ap = pp; ap<ep; ap++)
  { if ( isAttVar(**ap) )
      ap++;
    arity++;
  }

  return arity;
#else
  return ep-pp;
#endif
}

static functor_t
ret_functor(size_t arity)
{ functor_t vf;

  if ( arity < VAR_SKEL_FAST )
  { if ( !(vf=fast_ret_functor[arity]) )
      fast_ret_functor[arity] = vf = PL_new_functor(ATOM_ret, arity);
  } else
  { vf = PL_new_functor(ATOM_ret, arity);
  }

  assert(valueFunctor(vf));
  return vf;
}

static int /* bool or *_OVERFLOW */
unify_trie_ret(DECL_LD term_t ret, TmpBuffer vars)
{ Word *pp = baseBuffer(vars, Word);
  Word *ep = topBuffer(vars, Word);
  size_t arity = trie_ret_arity(pp, ep);
  functor_t vf;

  assert(arity > 0);
  vf = ret_functor(arity);

  if ( hasGlobalSpace(arity+1) )
  { Word p = allocGlobalNoShift(arity+1);
    word w = consCompound(p);
    *p++ = vf;

    for(; pp < ep; pp++)
    { Word ap = *pp;

      if ( isVar(*ap) )
      { *p++ = makeRefG(ap);
#if O_TRIE_ATTVAR
      } else if ( isAttVar(*ap) )
      { *p++ = makeRefG(ap);
	pp++;			/* skip attribute */
#endif
      } else			/* can this happen? */
      { *p++ = *ap;
      }
    }

    if ( PL_is_variable(ret) )
      return PL_unify_atomic(ret, w);
    else
      return unify_ptrs(valTermRef(ret), &w, ALLOW_RETCODE);
  }

  return GLOBAL_OVERFLOW;
}


static void
release_answer_node(trie *atrie, trie_node *node)
{ if ( ison(node, TN_DELAYINFO) )
  { if ( DL_IS_DELAY_LIST(node_delayinfo(node)) )
      destroy_delay_info(atrie, node, true);
    set_node_delayinfo(node, NULL);		/* DL_UNDEFINED */
  }
}


/* Called by the trie code when node n of the answer trie or variant
   table trie is released.
*/

void
tbl_release_node(trie *trie, trie_node *n)
{ if ( ison(trie, TRIE_ISVARIANT) )
    release_variant_table_node(trie, n);
  else
    release_answer_node(trie, n);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
get_answer_table(+Variant, -Return, int flags)

Find the answer table for  Variant  and   its  return  template  (a term
ret/N). If `create` is true, create the table if it does not exist.

(*) We must avoid a race  with   trie_discard_clause().  As  long as the
(atom) clause reference is not garbage collected  the clause is safe. We
first check there is an atom, then push  it as a volatile atom and check
it again. If the atom is still valid it is not protected against atom-gc
by pushVolatileAtom() and will  be  unified   before  anything  else  in
'$variant_table'/5, so it remains valid.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define AT_CREATE		0x0001
#define AT_MODED		0x0002	/* moded tabling: trie has values */
#define AT_SHARED		0x0004	/* find a shared table */
#define AT_PRIVATE		0x0008	/* find a private table */
#define AT_NOCLAIM		0x0010	/* Do not claim ownership */


#define AT_ABSTRACT		0x0020	/* subgoal_abstract(N) tabling */
#define AT_NOFRESH		0x0040	/* A fresh table does not exist */
#define AT_NOHANDLE		0x0080	/* No handle for a fresh private table */
#define AT_SCOPE_MASK (AT_SHARED|AT_PRIVATE)

#ifdef O_PLMT
/* True if a call to a predicate with table properties tp uses the
 * shared table.  A shared incremental or monotonic table reflects the
 * database outside transactions.  Inside a transaction we see another
 * database: the database at the start of the transaction with our own
 * updates.  We therefore use a private table, which is kept consistent
 * as any private table, including the updates of other threads.
 */

#define tbl_use_shared(tp) LDFUNC(tbl_use_shared, tp)
static inline bool
tbl_use_shared(DECL_LD const table_props *tp)
{ return ( ison(tp, TP_SHARED) &&
	   !( LD->transaction.generation &&
	      ison(tp, TP_INCREMENTAL|TP_MONOTONIC) ) );
}
#endif

/* A table that has no answers and nobody is filling.  Abolishing a
   shared table resets it to this state rather than deleting it.
*/

static bool
table_is_fresh(const trie *atrie)
{ worklist *wl = atrie->data.worklist;

  return ( isoff(atrie, TRIE_COMPLETE) &&
	   !WL_IS_WORKLIST(wl) &&
	   wl != WL_DYNAMIC );
}

#define pred_max_table_subgoal_size(def) LDFUNC(pred_max_table_subgoal_size, def)
static inline size_t
pred_max_table_subgoal_size(DECL_LD const Definition def)
{ size_t limit;

  limit = def->tabling ? def->tabling->subgoal_abstract : (size_t)-1;
  if ( limit == (size_t)-1 )
    limit = LD->tabling.restraint.max_table_subgoal_size;

  return limit;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Subsumptive tabling must find a complete table that is more general than
a call.  Walking the variant trie with the call meets every table of the
predicate that unifies with it, only to reject those that bind a
variable of the call.  For a _flat_ call, whose arguments are atomic or
distinct unbound variables, a more general table either repeats a
variable or is the call with some of its bound arguments made variables.
We find the latter by variant lookups, trying only the patterns of bound
arguments (masks) the predicate has had tables for.

A mask has a bit for each bound argument.  `sub_patterns` of the
predicate's table_props holds the masks of the flat tables created, as
described by `sub_type`.  Up to arity SUB_PATTERN_WORD_ARITY,
`sub_patterns.bits` is a bitmap of the 2^arity possible masks.  Wider
predicates use `sub_patterns.list`, a list of the masks, which is no
longer than the number of tables the predicate has had.  `sub_unknown`
is set if a table was created that sub_patterns cannot describe and that
may answer a flat call: one repeating a variable or one created by
subgoal abstraction.  Then '$tbl_more_general_tables'/2 fails and the
caller walks the variant trie.

Threads that share tables record patterns without a lock.  The list only
grows, by adding a node at its head using compare-and-swap, so a lookup
can walk it at any time.  A thread that loses the race checks the nodes
added meanwhile, so a mask is never added twice.

A pattern whose tables have been abolished costs a failed lookup.  The
bitmap is cleared with the other tabling properties of the predicate,
i.e., when it is reloaded.  The list is kept until the predicate is
destroyed, so a concurrent lookup never reads freed memory.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef enum
{ SUB_FLAT,				/* atomic or distinct variables */
  SUB_REPEATED,				/* atomic or variables, some shared */
  SUB_NOT_FLAT				/* compound or attributed variable */
} sub_shape;

#define SUB_MASK_WORDS(arity) ((arity) > 64 ? ((arity)+63)/64 : 1)
#define SUB_MASK_BIT(mask, i) ((mask)[(i)/64] & ((uint64_t)1<<((i)%64)))

static int
cmp_word_ptrs(const void *p1, const void *p2)
{ Word w1 = *(const Word*)p1;
  Word w2 = *(const Word*)p2;

  return w1 < w2 ? -1 : w1 > w2 ? 1 : 0;
}

/* Classify the arguments argv of a call or table and fill `mask`, which
   has SUB_MASK_WORDS(arity) words, with its bound arguments */

static sub_shape
sub_pattern(Word argv, size_t arity, uint64_t *mask)
{ tmp_buffer vars;
  size_t nvars;
  bool repeated = false;

  memset(mask, 0, SUB_MASK_WORDS(arity)*sizeof(*mask));
  initBuffer(&vars);
  for(size_t i=0; i<arity; i++)
  { Word p = &argv[i];

    deRef(p);
    switch(tag(*p))
    { case TAG_VAR:
	addBuffer(&vars, p, Word);
	break;
      case TAG_ATTVAR:
      case TAG_COMPOUND:
	discardBuffer(&vars);
	return SUB_NOT_FLAT;
      default:
	mask[i/64] |= (uint64_t)1<<(i%64);
    }
  }

  if ( (nvars=entriesBuffer(&vars, Word)) > 1 )
  { Word *vp = baseBuffer(&vars, Word);

    if ( nvars <= 8 )
    { for(size_t i=1; !repeated && i<nvars; i++)
      { for(size_t j=0; j<i; j++)
	{ if ( vp[i] == vp[j] )
	  { repeated = true;
	    break;
	  }
	}
      }
    } else
    { qsort(vp, nvars, sizeof(*vp), cmp_word_ptrs);
      for(size_t i=1; i<nvars; i++)
      { if ( vp[i] == vp[i-1] )
	{ repeated = true;
	  break;
	}
      }
    }
  }
  discardBuffer(&vars);

  return repeated ? SUB_REPEATED : SUB_FLAT;
}

static size_t
sizeof_sub_pattern_node(size_t arity)
{ return offsetof(sub_pattern_node, mask[SUB_MASK_WORDS(arity)]);
}

/* Add `mask` to the list of masks of `tp` unless it is there */

static void
add_sub_pattern_list(table_props *tp, size_t arity, const uint64_t *mask)
{ size_t nwords = SUB_MASK_WORDS(arity);
  size_t bytes = nwords*sizeof(*mask);
  sub_pattern_node *head = tp->sub_patterns.list;
  sub_pattern_node *seen = NULL;	/* nodes from here are checked */
  sub_pattern_node *new = NULL;

  for(;;)
  { for(sub_pattern_node *n = head; n != seen; n = n->next)
    { if ( memcmp(n->mask, mask, bytes) == 0 )
      { if ( new )
	  freeHeap(new, sizeof_sub_pattern_node(arity));
	return;
      }
    }

    if ( !new )
    { new = allocHeapOrHalt(sizeof_sub_pattern_node(arity));
      memcpy(new->mask, mask, bytes);
      new->bound = 0;
      for(size_t i=0; i<nwords; i++)
	new->bound += POPCOUNT64(mask[i]);
    }
    new->next = head;
    if ( COMPARE_AND_SWAP_PTR(&tp->sub_patterns.list, head, new) )
      return;
    seen = head;
    head = tp->sub_patterns.list;
  }
}

/* Record the pattern of the new table for `variant` (M:Head) */

#define record_sub_pattern(def, variant, abstracted) \
	LDFUNC(record_sub_pattern, def, variant, abstracted)
static void
record_sub_pattern(DECL_LD Definition def, term_t variant, bool abstracted)
{ table_props *tp = def->tabling;
  size_t arity = def->functor->arity;
  Module m = NULL;
  Word p;
  tmp_buffer mb;
  uint64_t *mask;

  if ( !tp || ison(tp, TP_VARIANT) )
    return;
  if ( abstracted )
  { tp->sub_unknown = true;
    return;
  }

  p = stripModule(valTermRef(variant), &m, SM_NOCREATE);
  deRef(p);
  if ( arity > 0 ? !hasFunctor(*p, def->functor->functor)
		 : *p != def->functor->name )
    return;				/* e.g., moded tabling */
  initBuffer(&mb);
  mask = allocFromBuffer(&mb, SUB_MASK_WORDS(arity)*sizeof(uint64_t));
  switch(sub_pattern(arity > 0 ? argTermP(*p, 0) : NULL, arity, mask))
  { case SUB_FLAT:
    { if ( arity <= SUB_PATTERN_WORD_ARITY )
      { uint64_t *wp = &tp->sub_patterns.bits;
	uint64_t bit = (uint64_t)1<<mask[0];

	if ( !(*wp & bit) )
	  ATOMIC_OR(wp, bit);
	if ( tp->sub_type != SUB_PATTERNS_WORD )
	  tp->sub_type = SUB_PATTERNS_WORD;
      } else
      { add_sub_pattern_list(tp, arity, mask);
	if ( tp->sub_type != SUB_PATTERNS_LIST )
	  tp->sub_type = SUB_PATTERNS_LIST;
      }
      break;
    }
    case SUB_REPEATED:
      tp->sub_unknown = true;
      break;
    case SUB_NOT_FLAT:			/* cannot answer a flat call */
      break;
  }
  discardBuffer(&mb);
}


/* A stack epoch is used to detect that the stacks were shifted or
   garbage collected, which invalidates pointers into the stacks.
*/

typedef struct stack_epoch
{ int64_t	gcs;
  Word		gbase;
  void	       *lbase;
} stack_epoch;

#define get_stack_epoch(e) LDFUNC(get_stack_epoch, e)
static void
get_stack_epoch(DECL_LD stack_epoch *e)
{ e->gcs   = LD->gc.stats.totals.collections;
  e->gbase = gBase;
  e->lbase = lBase;
}

#define stacks_moved(e) LDFUNC(stacks_moved, e)
static bool
stacks_moved(DECL_LD const stack_epoch *e)
{ return ( e->gcs   != LD->gc.stats.totals.collections ||
	   e->gbase != gBase ||
	   e->lbase != (void*)lBase );
}


#define get_answer_table(def, t, ret, clrefp, flags) LDFUNC(get_answer_table, def, t, ret, clrefp, flags)
static trie *
get_answer_table(DECL_LD Definition def, term_t t, term_t ret, atom_t *clrefp,
		 int flags)
{ trie *variants;
  trie *atrie;
  trie_node *node;
  int rc;
  Word v;
  tmp_buffer vars;
  mark m;
  bool shared;
  size_abstract sa = {.from_depth = 2, .size = (size_t)-1};

#ifdef O_PLMT
  if ( (flags & AT_SCOPE_MASK) )
  { shared = !!(flags&AT_SHARED);
  } else
  { if ( !def )					/* we should avoid these */
    { Procedure proc;

      if ( get_procedure(t, &proc, 0, GP_RESOLVE) )
      { def = proc->definition;
      } else
      { assert(0);
	return NULL;
      }
    }
    shared = def->tabling && tbl_use_shared(def->tabling);
  }
#else
  shared = false;
#endif

  if ( def )			/* otherwise we don't need it anyway */
    sa.size = pred_max_table_subgoal_size(def);
  variants = variant_table(shared);
  initBuffer(&vars);

retry:
  Mark(m);
  v = valTermRef(t);
  rc = trie_lookup_abstract(variants, NULL, &node, v, (flags&AT_CREATE),
			    &sa, &vars);

  if ( rc > 0 )
  { if ( rc == TRIE_ABSTRACTED )
    { atom_t action = LD->tabling.restraint.max_table_subgoal_size_action;

      DEBUG(MSG_TABLING_RESTRAINT,
	    Sdprintf("Trapped by subgoal size restraint\n"));
      if ( action == ATOM_abstract && !(flags&AT_ABSTRACT) )
	action = ATOM_error;

      if ( action != ATOM_abstract )
      { if ( tbl_pred_tripwire(def, action, ATOM_max_table_subgoal_size) )
	{ sa.size = (size_t)-1;
	  emptyBuffer(&vars, (size_t)-1);
	  goto retry;
	} else
	{ discardBuffer(&vars);
	  return NULL;
	}
      }
    }

    if ( node->value )
    { atrie = value_trie(node->value);
    } else if ( (flags&AT_CREATE) )
    {
#ifdef O_PLMT
      alloc_pool *pool = (shared ? GD->tabling.node_pool
				 : LD->tabling.node_pool);
#else
      alloc_pool *pool = LD->tabling.node_pool;
#endif

      if ( !(atrie = trie_create(pool)) )
	return NULL;
      set(atrie, TRIE_ISTABLE|((flags&AT_MODED) ? TRIE_ISMAP : TRIE_ISSET));
      atrie->data.predicate = def;
      atrie->data.variant = node;
      if ( def && !(flags&AT_MODED) )
	record_sub_pattern(def, t, rc == TRIE_ABSTRACTED);

#ifdef O_PLMT
      if ( shared )
      { atom_t symb = trie_symbol(atrie);

	set(atrie, TRIE_ISSHARED);
	if ( def && def->tabling &&	/* Monotonic propagation by other */
	     ison(def->tabling, TP_MONOTONIC) ) /* threads adds answers */
	  set(atrie, TRIE_CONCURRENT);	/* while others read the table */
	if ( COMPARE_AND_SWAP_WORD(&node->value, 0, symb) )
	{ set(node, TN_PRIMARY);
	  TRIE_COUNT_INC(variants, value_count);
	} else				/* atom-GC destroys our trie */
	{ PL_unregister_atom(symb);
	  atrie = value_trie(node->value);
	}
      } else
#endif
      { set(atrie, TRIE_LOCAL);
	set(node, TN_PRIMARY);		/* symbol when needed */
	node->value = triePtrValue(atrie);
	TRIE_COUNT_INC(variants, value_count);
      }
    } else
    { discardBuffer(&vars);
      return NULL;
    }

    if ( (flags&AT_NOFRESH) && table_is_fresh(atrie) )
    { discardBuffer(&vars);
      return NULL;
    }

#ifdef O_PLMT
    stack_epoch epoch;

    get_stack_epoch(&epoch);
    if ( !claim_answer_table(atrie, clrefp, flags) )
    { discardBuffer(&vars);
      return NULL;
    }
    if ( ret && stacks_moved(&epoch) )	/* waiting or compiling moved */
    { emptyBuffer(&vars, (size_t)-1);	/* the stacks: vars is invalid */
      Mark(m);
      v = valTermRef(t);
      if ( trie_lookup_abstract(variants, NULL, &node, v, false,
				&sa, &vars) <= 0 ||
	   !node->value || value_trie(node->value) != atrie )
      { discardBuffer(&vars);
	return NULL;
      }
    }
#endif

    if ( ret )
    { if ( isEmptyBuffer(&vars) )		/* TBD: only needed first time */
      { if ( WL_IS_WORKLIST(atrie->data.worklist) )
	{ atrie->data.worklist->ground = true;
	} else if ( !atrie->data.worklist )
	{ atrie->data.worklist = WL_GROUND;
	}
	if ( !PL_unify_atom(ret, ATOM_ret) )
	  atrie = NULL;
      } else
      { int rc;

	if ( (rc=unify_trie_ret(ret, &vars)) != true )
	{ if ( rc < 0 )
	  { Undo(m);
	    emptyBuffer(&vars, (size_t)-1);
	    if ( makeMoreStackSpace(rc, ALLOW_GC) )
	      goto retry;
	  }
	  atrie = NULL;
	}
      }
    }
    discardBuffer(&vars);

    return atrie;
  } else
  { discardBuffer(&vars);
  }

  trie_error(rc, t);
  return NULL;
}


void
clearThreadTablingData(PL_local_data_t *ld, bool exit)
{ reset_global_worklist(ld->tabling.component);
  reset_newly_created_worklists(ld, ld->tabling.component, WLFS_KEEP_COMPLETE);
  if ( exit )
    free_links(ld);
  else
    clear_links(ld);
  clear_variant_table(ld, &ld->tabling.variant_table, &ld->tabling.start_nodes);
  free_tbl_free_objects(ld, exit);
  if ( exit || ld->tabling.mdeps.walks == 0 )
    free_dead_mdeps(ld);
  if ( exit )
  { idg_release_registry(ld);
    free_tbl_handles(ld);
#ifdef O_PLMT
    tbl_update_log_unsubscribe(ld);
    if ( ld->tabling.mono_pending )
    { Buffer b = ld->tabling.mono_pending;

      ld->tabling.mono_pending = NULL;
      free_mono_taken(b);
    }
#endif
  }
}


		 /*******************************
		 *   CALL SUBSUPTION INDEXING	*
		 *******************************/

/* The keys of a call-subsumption instance, breadth first: those of the
 * skeleton's arguments, then those of the arguments of the compound
 * ones, down to SINDEX_DEPTH levels, at most SINDEX_MAX-1 keys ended by
 * a 0 path, or NULL if it has none.  A key whose truncation to unsigned
 * is 0 is left out, as a table cannot hold it.  The queue holds the
 * skeleton and each compound keyed, so at most SINDEX_MAX entries.
 * Time: one index_of_word() per argument read, of at most SINDEX_MAX
 * compounds.
 */

/* True if the key of `w` identifies it: no other constant has this key */

static inline bool
is_exact_key(word w)
{ return ( (isAtom(w) || isTaggedInt(w)) &&
	   w == (word)(unsigned int)w );
}


/* True if the instance's arguments are distinct plain variables and
 * constants identified by their key.  The keys then decide whether it
 * unifies with an answer whose arguments all have exact keys.  See
 * suspension_matches_index().
 */

#define instance_is_exact(instance) LDFUNC(instance_is_exact, instance)
static bool
instance_is_exact(DECL_LD term_t instance)
{ Word p = valTermRef(instance);
  Functor f;
  size_t i, j, arity;
  Word vars[SINDEX_MAX];
  size_t nvars = 0;

  deRef(p);
  if ( !isTerm(*p) )
    return false;
  f = valueTerm(*p);
  arity = arityFunctor(f->definition);
  if ( arity >= SINDEX_MAX )		/* not all may have a key */
    return false;

  for(i=0; i<arity; i++)
  { Word a = &f->arguments[i];

    deRef(a);
    if ( isVar(*a) )
    { for(j=0; j<nvars; j++)
      { if ( vars[j] == a )
	  return false;
      }
      vars[nvars++] = a;
    } else if ( !is_exact_key(*a) )
    { return false;
    }
  }

  return true;
}


#define suspension_keys(instance) LDFUNC(suspension_keys, instance)
static sindex_key *
suspension_keys(DECL_LD term_t instance)
{ Word p = valTermRef(instance);

  deRef(p);
  if ( isTerm(*p) )
  { sindex_key keys[SINDEX_MAX];
    Word queue[SINDEX_MAX];		/* compounds whose arguments are next */
    unsigned qpath[SINDEX_MAX];
    int qlevel[SINDEX_MAX];
    size_t n = 0, qhead = 0, qtail = 1;

    queue[0]  = p;
    qpath[0]  = 0;
    qlevel[0] = 0;
    while ( qhead < qtail && n < SINDEX_MAX-1 )
    { Functor f = valueTerm(*queue[qhead]);
      unsigned path = qpath[qhead];
      int level = qlevel[qhead++];
      size_t i, arity = arityFunctor(f->definition);
      size_t max = (level == 0 ? SINDEX_MAX : SINDEX_ARGS);

      if ( arity > max )
	arity = max;
      for(i=0; i<arity && n < SINDEX_MAX-1; i++)
      { Word a = &f->arguments[i];
	unsigned key;

	deRef(a);
	if ( (key=(unsigned int)index_of_word(*a)) )
	{ keys[n].path = path | (unsigned)(i+1) << (8*level);
	  keys[n].key  = key;
	  if ( isTerm(*a) && level+1 < SINDEX_DEPTH )
	  { queue[qtail]  = a;
	    qpath[qtail]  = keys[n].path;
	    qlevel[qtail] = level+1;
	    qtail++;
	  }
	  n++;
	}
      }
    }

    if ( n > 0 )
    { keys[n].path = 0;
      keys[n].key  = 0;
      n++;

      size_t bytes = n*sizeof(*keys);
      sindex_key *gk = malloc(bytes);

      if ( gk )
	memcpy(gk, keys, bytes);
      return gk;
    }
  }

  return NULL;
}


/* How an answer meets a key path */
#define AK_KEY		0	/* a nonvar there, whose key is returned */
#define AK_WILD		1	/* a variable there or above: any key */
#define AK_ABSENT	2	/* a nonvar above it lacks the argument */

/* The key of an answer at a path.  An answer that lacks the path below
 * a nonvar cannot unify with an instance keyed there, as the instance
 * has a compound with that argument at each level above the key.
 * Time: one dereference per level of the path.
 */

#define answer_key(answer, path, key, w) LDFUNC(answer_key, answer, path, key, w)
static int
answer_key(DECL_LD term_t answer, unsigned path, unsigned *key, Word w)
{ Word p = valTermRef(answer);

  for( ; path; path >>= 8)
  { unsigned argn = path & 0xff;
    Functor f;

    deRef(p);
    if ( canBind(*p) )
      return AK_WILD;
    if ( !isTerm(*p) )
      return AK_ABSENT;
    f = valueTerm(*p);
    if ( argn > arityFunctor(f->definition) )
      return AK_ABSENT;
    p = &f->arguments[argn-1];
  }

  if ( w )
    *w = *p;
  return (*key = (unsigned int)index_of_word(*p)) ? AK_KEY : AK_WILD;
}


/* False if the suspension's instance cannot unify with the answer for a
 * difference at one of its key paths: the answer has another key there
 * or lacks the path below a nonvar.  `skeys` holds the answer's keys by
 * argument of the skeleton, one based; keys further down are read from
 * the answer itself.  Deeper keys tell apart the calls to an abstract
 * table, whose instances share the functors above them.
 */

/* The arguments of a flat answer: ret/N where all arguments are atoms or
 * small integers.  These are the keys on the path to its trie node, so we
 * need not unify the answer to match it with the suspensions.
 */

typedef struct flat_answer
{ size_t	arity;
  word		args[SINDEX_MAX];
} flat_answer;

static bool
get_flat_answer(const trie_node *an, flat_answer *fa)
{ word rev[SINDEX_MAX];
  size_t n = 0;

  if ( !an->parent )
    return false;
  for( ; an->parent->parent; an = an->parent)
  { word k = an->key;

    if ( !(isAtom(k) || isTaggedInt(k)) || n == SINDEX_MAX-1 )
      return false;
    rev[n++] = k;
  }
  if ( n == 0 || !isFunctor(an->key) ||
       arityFunctor(an->key) != n )
    return false;

  fa->arity = n;
  for(size_t i=0; i<n; i++)
    fa->args[i] = rev[n-1-i];

  return true;
}

/* As answer_key() for a flat answer */

static inline int
flat_answer_key(const flat_answer *fa, unsigned path, unsigned *key, Word w)
{ if ( path-1 >= fa->arity )		/* also for deeper paths */
    return AK_ABSENT;
  if ( w )
    *w = fa->args[path-1];
  *key = (unsigned int)index_of_word(fa->args[path-1]);

  return *key ? AK_KEY : AK_WILD;
}

#define suspension_matches_index(susp, skeys, answer) \
	LDFUNC(suspension_matches_index, susp, skeys, answer)
static int
suspension_matches_index(DECL_LD const suspension *susp,
			 const sindex_key *skeys, term_t answer)
{ if ( likely(susp->keys!=NULL) )
  { const sindex_key *k;

    for(k=susp->keys; k->path; k++)
    { unsigned ak;

      if ( k->path <= SINDEX_ARGS )
      { ak = skeys[k->path].key;
	if ( unlikely(k->key != ak) && likely(!!ak) )
	  return false;
      } else
      { switch( answer_key(answer, k->path, &ak, NULL) )
	{ case AK_KEY:
	    if ( k->key != ak )
	      return false;
	    break;
	  case AK_ABSENT:
	    return false;
	  default:
	    break;
	}
      }
    }
  }

  return true;
}


#define suspension_matches(answer, susp) LDFUNC(suspension_matches, answer, susp)
static int
suspension_matches(DECL_LD term_t answer, const suspension *susp)
{ fid_t fid;
  term_t tmp;

  if ( (fid=PL_open_foreign_frame()) &&
       (tmp = PL_new_term_ref()) &&
       PL_recorded(susp->instance, tmp) )
  { int ok;

    DEBUG(MSG_TABLING_CALL_SUBSUMPTION,
	  Sdprintf("Skeleton: ");
	  PL_write_term(Serror, tmp, 1200, 0);
	  Sdprintf(", instance: ");
	  PL_write_term(Serror, answer, 1200, PL_WRT_NEWLINE));

    ok = PL_unify(tmp, answer);
    PL_discard_foreign_frame(fid);

    return ok ? true : PL_exception(0) ? -1 : false;
  } else
    return -1;
}

		 /*******************************
		 *  ANSWER/SUSPENSION CLUSTERS	*
		 *******************************/

static unsigned
suspension_key_at(const suspension *sp, unsigned path)
{ const sindex_key *k;

  if ( sp->keys )
  { for(k=sp->keys; k->path; k++)
    { if ( k->path == path )
	return k->key;
    }
  }

  return 0;
}

static void
sindex_free(cluster *c)
{ sindex_table *ix;

  if ( (ix=c->sindex) )
  { size_t j;

    c->sindex = NULL;
    for(j=0; j<ix->npaths; j++)
      destroyHTable(ix->paths[j].heads);
    free(ix->prev);
    free(ix->prev_all);
    free(ix);
  }
}

/* Add member `i` of a cluster, which must be the member after the last
 * one indexed, under the first path it has a key at.  False if out of
 * memory.
 * Time: a key search per path and a hash update.
 */

#define sindex_add(ix, sp, i) LDFUNC(sindex_add, ix, sp, i)
static bool
sindex_add(DECL_LD sindex_table *ix, const suspension *sp, size_t i)
{ size_t j;

  if ( i >= ix->allocated )
  { size_t n = (ix->allocated ? ix->allocated*2 : 16);
    ssize_t *prev;

    while ( n <= i )
      n *= 2;
    if ( !(prev = realloc(ix->prev, n*sizeof(*prev))) )
      return false;
    ix->prev = prev;
    if ( !(prev = realloc(ix->prev_all, n*sizeof(*prev))) )
      return false;
    ix->prev_all  = prev;
    ix->allocated = n;
  }

  for(j=0; j<ix->npaths; j++)
  { sindex_path *ip = &ix->paths[j];
    unsigned key = suspension_key_at(sp, ip->path);

    if ( key )
    { ix->prev[i]     = (ssize_t)lookupHTable(ip->heads, key) - 1;
      ix->prev_all[i] = ip->all;
      updateHTable(ip->heads, key, (table_value_t)i+1);
      ip->all = (ssize_t)i;
      return true;
    }
  }
  ix->prev[i] = ix->unkeyed;
  ix->unkeyed = (ssize_t)i;

  return true;
}

/* Index the members of a suspension cluster from `from` on, if it has
 * an index.  Without memory for it, the cluster is scanned instead.
 */

#define sindex_extend(c, from) LDFUNC(sindex_extend, c, from)
static void
sindex_extend(DECL_LD cluster *c, size_t from)
{ if ( c->sindex )
  { suspension *base = baseBuffer(&c->members, suspension);
    size_t i, n = entriesBuffer(&c->members, suspension);

    for(i=from; i<n; i++)
    { if ( !sindex_add(c->sindex, &base[i], i) )
      { sindex_free(c);
	break;
      }
    }
  }
}

static void
init_cluster_index(cluster *c)
{ c->sindex       = NULL;
  c->sindex_tried = 0;
  c->paired       = false;
}

static cluster *
new_answer_cluster(worklist *wl, answer *ans)
{ cluster *c;

  if ( (c=wl->free_clusters) )
  { wl->free_clusters = c->next;
    c->type = CLUSTER_ANSWERS;
  } else
  { c = tbl_alloc(TBL_FREE_CLUSTER, sizeof(*c));
    c->type = CLUSTER_ANSWERS;
    initBuffer(&c->members);
  }
  init_cluster_index(c);
  addBuffer(&c->members, *ans, answer);

  return c;
}

static void
free_answer_cluster(cluster *c)
{ discardBuffer(&c->members);
  tbl_free(TBL_FREE_CLUSTER, c);
}

static void
add_to_answer_cluster(cluster *c, answer *ans)
{ addBuffer(&c->members, *ans, answer);
}

static void
merge_answer_clusters(cluster *to, cluster *from)
{ typedef answer* Answer;

  addMultipleBuffer(&to->members,
		    baseBuffer(&from->members, answer),
		    entriesBuffer(&from->members, answer),
		    Answer);
}

static answer *
get_answer_from_cluster(cluster *c, size_t index)
{ return &fetchBuffer(&c->members, index, answer);
}

static size_t
prune_answer_cluster(cluster *c)
{ answer *base = baseBuffer(&c->members, answer);
  answer *top  = topBuffer(&c->members, answer);
  answer *out  = base;

  for( ; base < top; base++)
  { trie_node *n = base->node;
    if ( n->value )
      *out++ = *base;
    else
      prune_node(NULL, n);
  }

  c->members.top = (char*)out;

  return top-out;
}

static inline record_t
TNOT(record_t r, int is_tnot)
{ return (record_t)(((uintptr_t)r)|is_tnot);
}

static inline record_t
UNTNOT(record_t r)
{ return (record_t)(((uintptr_t)r)&~(uintptr_t)1);
}

static int
IS_TNOT(record_t r)
{ return (uintptr_t)r & 0x1;
}

/* True if resuming the suspension merely adds the (instantiated) target
 * skeleton to the target table: the continuation is empty because the
 * tabled call is the last call of the target's clause, there are no
 * delays and no constraints.  `term` is a dependency/5 term.
 */

#define is_forward_suspension(sp, term) LDFUNC(is_forward_suspension, sp, term)
static bool
is_forward_suspension(DECL_LD const suspension *sp, term_t term)
{ Word p = valTermRef(term);
  Word a;
  Functor f;

  deRef(p);
  if ( !isTerm(*p) || (sp->term->flags & FH_ATTVARS) )
    return false;
  f = valueTerm(*p);
  deRef2(&f->arguments[4], a);			/* Delays */
  if ( !isNil(*a) )
    return false;
  deRef2(&f->arguments[1], a);			/* Continuation */
  if ( !hasFunctor(*a, FUNCTOR_call_continuation1) )
    return false;
  deRef2(argTermP(*a, 0), a);

  return isNil(*a);
}

/* Create the forward_map for a `forward` suspension.  NULL if the source
 * and target skeleton are not flat, the source shares variables or the
 * target has variables that are not in the source.
 */

#define create_forward_map(term) LDFUNC(create_forward_map, term)
static forward_map *
create_forward_map(DECL_LD term_t term)
{ Word p = valTermRef(term);
  Word src, dst, wl;
  Word vars[FORWARD_MAX_ARGS];
  size_t i, j, src_arity, arity;
  forward_map *map;

  deRef(p);
  src = argTermP(*p, 0);
  dst = argTermP(*p, 2);
  wl  = argTermP(*p, 3);
  deRef(src);
  deRef(dst);
  deRef(wl);
  if ( !isTerm(*src) || !isTerm(*dst) || !isTaggedInt(*wl) )
    return NULL;
  src_arity = arityTerm(*src);
  arity     = arityTerm(*dst);
  if ( src_arity > FORWARD_MAX_ARGS || arity > FORWARD_MAX_ARGS )
    return NULL;

  for(i=0; i<src_arity; i++)
  { Word a = argTermP(*src, i);

    deRef(a);
    if ( isVar(*a) )
    { for(j=0; j<i; j++)
      { if ( vars[j] == a )
	  return NULL;
      }
      vars[i] = a;
    } else if ( isAtom(*a) || isTaggedInt(*a) )
    { vars[i] = NULL;
    } else
    { return NULL;
    }
  }

  if ( !(map=malloc(sizeof(*map)+arity*sizeof(*map->args))) )
    return NULL;
  map->target	 = *wl;
  map->functor	 = functorTerm(*dst);
  map->src_arity = (unsigned int)src_arity;
  map->arity	 = (unsigned int)arity;
  for(i=0; i<arity; i++)
  { Word a = argTermP(*dst, i);

    deRef(a);
    map->args[i].from = -1;
    map->args[i].key  = *a;
    if ( isVar(*a) )
    { for(j=0; j<src_arity; j++)
      { if ( vars[j] == a )
	{ map->args[i].from = (int)j;
	  break;
	}
      }
      if ( map->args[i].from < 0 )
	goto no_map;
    } else if ( !(isAtom(*a) || isTaggedInt(*a)) )
    { goto no_map;
    }
  }

  return map;

no_map:
  free(map);
  return NULL;
}

#define new_suspension(sp, term, is_tnot, instance) LDFUNC(new_suspension, sp, term, is_tnot, instance)
static bool
new_suspension(DECL_LD suspension *sp, term_t term, int is_tnot,
	       term_t instance)
{ if ( !(sp->term=PL_record(term)) )
    return false;

  sp->info = 0;
  if ( unlikely(instance) )
  { if ( !(sp->instance=PL_record(instance)) )
    { PL_erase(sp->term);
      return false;
    }
    sp->keys = suspension_keys(instance);
    if ( sp->keys && instance_is_exact(instance) )
      sp->info |= SP_EXACT;
  } else
  { sp->instance = 0;
    sp->keys = NULL;
  }

  if ( unlikely(LD->tabling.links != NULL) &&
       !link_suspension(sp->term, term) )
    return false;
  if ( !is_tnot && is_forward_suspension(sp, term) )
    sp->info |= (uintptr_t)create_forward_map(term)|SP_FORWARD;
  sp->term = TNOT(sp->term, is_tnot);

  return true;
}


#define new_suspension_cluster(wl, first, is_tnot, instance) LDFUNC(new_suspension_cluster, wl, first, is_tnot, instance)
static cluster *
new_suspension_cluster(DECL_LD worklist *wl, term_t first, int is_tnot,
		       term_t instance)
{ cluster *c;
  suspension s;

  if ( !new_suspension(&s, first, is_tnot, instance) )
    return NULL;

  if ( (c=wl->free_clusters) )
  { wl->free_clusters = c->next;
    c->type = CLUSTER_SUSPENSIONS;
  } else
  { c = tbl_alloc(TBL_FREE_CLUSTER, sizeof(*c));
    c->type = CLUSTER_SUSPENSIONS;
    initBuffer(&c->members);
  }
  init_cluster_index(c);
  addBuffer(&c->members, s, suspension);

  return c;
}

static void
free_suspension_cluster(cluster *c)
{ suspension *base = baseBuffer(&c->members, suspension);
  size_t entries = entriesBuffer(&c->members, suspension);
  size_t i;

  sindex_free(c);
  for(i=0; i<entries; i++)
  { suspension *s = &base[i];

    PL_erase(UNTNOT(s->term));
    if ( s->instance )
      PL_erase(s->instance);
    if ( s->keys )
      free(s->keys);
    free(SP_MAP(s));
  }

  discardBuffer(&c->members);
  tbl_free(TBL_FREE_CLUSTER, c);
}

#define add_to_suspension_cluster(c, sterm, is_tnot, instance) LDFUNC(add_to_suspension_cluster, c, sterm, is_tnot, instance)
static bool
add_to_suspension_cluster(DECL_LD cluster *c, term_t sterm, int is_tnot,
			  term_t instance)
{ suspension s;

  if ( !new_suspension(&s, sterm, is_tnot, instance) )
    return false;
  addBuffer(&c->members, s, suspension);
  sindex_extend(c, entriesBuffer(&c->members, suspension)-1);

  return true;
}

/* Append the suspensions of `from` to `to`, extending the index of `to`
 * and dropping that of `from`.
 */

#define merge_suspension_cluster(to, from, do_free) \
	LDFUNC(merge_suspension_cluster, to, from, do_free)
static void
merge_suspension_cluster(DECL_LD cluster *to, cluster *from, int do_free)
{ typedef suspension* Suspension;
  size_t indexed = entriesBuffer(&to->members, suspension);

  addMultipleBuffer(&to->members,
		    baseBuffer(&from->members, suspension*),
		    entriesBuffer(&from->members, suspension*),
		    Suspension);
  sindex_extend(to, indexed);
  sindex_free(from);
  init_cluster_index(from);
  if ( do_free )
  { discardBuffer(&from->members);
    PL_free(from);
  }
}


static suspension *
get_suspension_from_cluster(cluster *c, size_t index)
{ DEBUG(CHK_SECURE, assert(index < entriesBuffer(&c->members, suspension)));
  return &fetchBuffer(&c->members, index, suspension);
}

static void
free_cluster(cluster *c)
{ if ( c->type == CLUSTER_ANSWERS )
    free_answer_cluster(c);
  else
    free_suspension_cluster(c);
}

static size_t
acp_size(cluster *c)
{ return entriesBuffer(&c->members, answer);
}

static size_t
scp_size(cluster *c)
{ return entriesBuffer(&c->members, suspension);
}

/* How a path would split the members no chosen path keys yet */

typedef struct sindex_assessment
{ unsigned	path;
  size_t	keyed;		/* members left with a key at the path */
  uint64_t	squares;	/* sum of their buckets' squared sizes */
  Table		counts;		/* key -> members left with that key */
} sindex_assessment;

/* The paths to index a suspension cluster on, chosen greedily: among
 * the members no chosen path keys yet, the path that leaves an answer
 * the fewest members to visit, those it does not key plus the bucket
 * expected for a key drawn as the members' keys are, the sum of the
 * squared bucket sizes over the number keyed.  A path is taken while it
 * saves more than one visit, about what looking up its key costs.
 * False if none does or memory runs out.
 * Time: a hash update per key of each member left, once per path taken
 * and once more.
 */

static bool
sindex_choose(cluster *c, tmp_buffer *chosen)
{ size_t i, n = scp_size(c);
  const suspension *base = get_suspension_from_cluster(c, 0);
  char *placed = calloc(n, 1);
  Table where = newHTable(16);		/* path -> assessment, plus 1 */
  tmp_buffer as;

  initBuffer(&as);
  while ( placed )
  { sindex_assessment *a, *ae, *best = NULL;
    double most = 1.0;

    for(i=0; i<n; i++)
    { const sindex_key *k;

      if ( placed[i] || !base[i].keys )
	continue;
      for(k=base[i].keys; k->path; k++)
      { size_t ai = (size_t)lookupHTable(where, k->path);
	uint64_t count;

	if ( !ai )
	{ sindex_assessment new = { .path = k->path, .counts = newHTable(16) };

	  addBuffer(&as, new, sindex_assessment);
	  ai = entriesBuffer(&as, sindex_assessment);
	  addNewHTable(where, k->path, (table_value_t)ai);
	}
	a = &fetchBuffer(&as, ai-1, sindex_assessment);
	count = lookupHTable(a->counts, k->key);
	updateHTable(a->counts, k->key, count+1);
	a->squares += 2*count+1;
	a->keyed++;
      }
    }

    ae = topBuffer(&as, sindex_assessment);
    for(a=baseBuffer(&as, sindex_assessment); a < ae; a++)
    { double saved = (double)a->keyed - (double)a->squares/(double)a->keyed;

      if ( saved > most )
      { most = saved;
	best = a;
      }
    }
    if ( best )
    { unsigned path = best->path;

      addBuffer(chosen, path, unsigned);
      for(i=0; i<n; i++)
      { if ( !placed[i] && suspension_key_at(&base[i], path) )
	  placed[i] = true;
      }
    }
    for(a=baseBuffer(&as, sindex_assessment); a < ae; a++)
      destroyHTable(a->counts);
    seekBuffer(&as, 0, sindex_assessment);
    clearHTable(where);
    if ( !best )
      break;
  }

  discardBuffer(&as);
  destroyHTable(where);
  free(placed);

  return entriesBuffer(chosen, unsigned) > 0;
}

/* The index of a suspension cluster about to meet `answers` answers.
 * A cluster met once by one answer is scanned, as indexing it would
 * cost a scan.  One met again or by more answers is indexed if a path
 * saves visits, and its paths are chosen again once it has doubled; a
 * cluster no path helps is assessed again once it has doubled.
 */

#define scp_index(scp, answers) LDFUNC(scp_index, scp, answers)
static sindex_table *
scp_index(DECL_LD cluster *scp, size_t answers)
{ bool again = scp->paired;
  size_t j, npaths, n = scp_size(scp);
  sindex_table *ix;
  tmp_buffer chosen;

  scp->paired = true;
  if ( (ix=scp->sindex) )
  { if ( n < 2*ix->built )
      return ix;
    sindex_free(scp);
  }
  if ( n < 2 || (!again && answers < 2) ||
       (scp->sindex_tried && n < 2*scp->sindex_tried) )
    return NULL;
  initBuffer(&chosen);
  if ( !sindex_choose(scp, &chosen) )
  { discardBuffer(&chosen);
    scp->sindex_tried = n;
    return NULL;
  }
  npaths = entriesBuffer(&chosen, unsigned);
  if ( !(ix=malloc(sizeof(*ix) + npaths*sizeof(sindex_path) +
		   (npaths+1)*sizeof(sindex_cursor))) )
  { discardBuffer(&chosen);
    return NULL;
  }
  ix->prev      = NULL;
  ix->prev_all  = NULL;
  ix->allocated = 0;
  ix->unkeyed   = -1;
  ix->built     = n;
  ix->cursors   = (sindex_cursor*)&ix->paths[npaths];
  ix->npaths    = npaths;
  for(j=0; j<npaths; j++)
  { ix->paths[j].path  = fetchBuffer(&chosen, j, unsigned);
    ix->paths[j].heads = newHTable(16);
    ix->paths[j].all   = -1;
  }
  discardBuffer(&chosen);
  scp->sindex = ix;
  sindex_extend(scp, 0);

  return scp->sindex;
}

		 /*******************************
		 *	   TABLE WORKLIST	*
		 *******************************/

static worklist *
new_worklist(trie *trie)
{ GET_LD
  worklist *wl;

  wl = tbl_alloc(TBL_FREE_WORKLIST, sizeof(*wl));
  memset(wl, 0, sizeof(*wl));
  wl->magic = WORKLIST_MAGIC;
  wl->owner = LD;
  wl->table = trie;
  if ( trie->data.worklist == WL_GROUND )
    wl->ground = true;
  initBuffer(&wl->delays);
  initBuffer(&wl->late_delays);
  trie->data.worklist = wl;

  return wl;
}


static void
free_worklist(worklist *wl)
{ cluster *c, *next;
  trie *atrie;

  assert(wl->magic == WORKLIST_MAGIC);
  wl->magic = 0;

  if ( (atrie=wl->table) && atrie->data.worklist )
  { if ( atrie->data.worklist == wl )
      atrie->data.worklist = NULL;
    else
      Sdprintf("Oops, worklist trie doesn't point back at me!\n");
  }

  for(c=wl->head; c; c = next)
  { next = c->next;
    free_cluster(c);
  }
  for(c=wl->free_clusters; c; c = next)
  { next = c->next;
    free_cluster(c);
  }
  discardBuffer(&wl->delays);
  discardBuffer(&wl->late_delays);

  release_worklist_handle(wl);
  tbl_free(TBL_FREE_WORKLIST, wl);
}


static void
clean_worklist(worklist *wl)
{ cluster *c, *next;

  wl->riac = NULL;
  if ( wl->head )
  { for(c=wl->head; c; c = next)
    { next = c->next;
      free_cluster(c);
    }
    wl->head = wl->tail = NULL;
  }

  if ( wl->free_clusters )
  { for(c=wl->free_clusters; c; c = next)
    { next = c->next;
      free_cluster(c);
    }
    wl->free_clusters = NULL;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Complete the worklist `wl`.  If `destroy`, the worklist is not needed any
more.  Otherwise  it is  kept because  the table  has conditional
answers or other answers delay on it.

(*) The SCC is completed and will be  freed by '$tbl_free_component'/1
while this worklist  survives it.  Clear the  reference: simplification
can  reach a  completed  worklist  through the  delay  lists (see
propagate_to_answer()), and the tables  that are re-activated get a new
component from tbl_add_worklist().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* True if we may discard the nodes of the complete answer trie `atrie`
 * after it is compiled (see trie_discard_nodes()).  The caller verified
 * there are no conditional answers.  Incremental tables qualify as the
 * reevaluation restores the nodes from the clause (see prepare_reeval()).
 * After a reevaluation the worklist does not reliably tell whether there
 * are conditional answers, so we check the answers of tables with an IDG.
 * Monotonic tables add answers to the complete trie.
 */

static void *
conditional_answer_node(trie_node *n, void *ctx)
{ (void)ctx;

  return n->value && answer_is_conditional(n) ? n : NULL;
}

static bool
answer_nodes_discardable(trie *atrie)
{ Definition def = atrie->data.predicate;
  idg_node *idg = atrie->data.IDG;

  return ( isoff(atrie, TRIE_ISMAP|TRIE_ISSHARED|TRIE_ISTRACKED) &&
	   !(idg && idg->monotonic) &&
	   def && def->tabling &&
	   ison(def->tabling, TP_VARIANT) &&
	   isoff(def->tabling, TP_MONOTONIC) &&
	   !(idg && map_trie_node(&atrie->root, conditional_answer_node, NULL)) );
}

/* Mark the table of wl as complete.  Returns true if the table is a
 * shared table that was changed during its evaluation.  We must check
 * this before we drop the table: after that, another thread may claim
 * it and reset `eval_changes` (see idg_eval_end()).
 */

#ifdef O_PLMT
#define IDG_EVAL_CHANGED(atrie, changed) \
	do \
	{ idg_node *_n = (atrie)->data.IDG; \
	  MEMORY_BARRIER(); \
	  if ( _n && _n->changes != _n->eval_changes ) \
	    changed = true; \
	} while(0)
#else
#define IDG_EVAL_CHANGED(atrie, changed) (void)0
#endif

#define complete_worklist(wl, destroy) LDFUNC(complete_worklist, wl, destroy)
static bool
complete_worklist(DECL_LD worklist *wl, int destroy)
{ trie *atrie = wl->table;
  bool changed = false;

  if ( tt_has_modified_dependencies(atrie) )
    tt_add_table(atrie, TT_TBL_INVALIDATE);
  if ( unlikely(LD->tabling.links != NULL) && table_has_no_answers(atrie) )
    link_false(atrie);

  if ( destroy )
  { free_worklist(wl);
    COMPLETE_WORKLIST(atrie,
		      { atrie->data.worklist = NULL;
			if ( !LD->tabling.links &&
			     answer_nodes_discardable(atrie) )
			  set(atrie, TRIE_DISCARDABLE);
			set(atrie, TRIE_COMPLETE);
			MONO_TAKE_PENDING(atrie);
			IDG_EVAL_CHANGED(atrie, changed);
		      });
  } else
  { clean_worklist(wl);
    wl->component = NULL;		/* (*) */

    COMPLETE_WORKLIST(atrie,
		      { set(atrie, TRIE_COMPLETE);
			MONO_TAKE_PENDING(atrie);
			IDG_EVAL_CHANGED(atrie, changed);
		      });
  }

  return changed;
}


static bool
worklist_negative(worklist *wl)
{ if ( !wl->negative )
  { wl->negative = true;
    add_delay_worklist(wl);
    if ( wl->component->neg_status == SCC_NEG_NONE )
      wl->component->neg_status = SCC_NEG_DELAY;
  }

  return true;
}


/*
 * Remove deleted answers from a worklist.  Deleted answers
 * are normally caused by answer subsumption where the answer
 * is a secondary node in the trie.  As old secondary nodes
 * are replaced by new ones, the worklist may contain deleted
 * nodes.  This removes these nodes from the answer clusters.
 * as well as from the answer tries.  It is called after adding
 * a new subsuming answer has created enough garbage or, when
 * the worklist is executing, as soon as the worklist execution
 * is complete.
 */

static size_t
prune_answers_worklist(worklist *wl)
{ cluster *c;
  size_t gained = 0;

  for(c=wl->head; c; c=c->next)
  { if ( c->type == CLUSTER_ANSWERS )
      gained += prune_answer_cluster(c);
  }

  DEBUG(MSG_TABLING_MODED,
	Sdprintf("Pruned %zd answers\n", gained));

  return gained;
}


/* The work is done if there is no answer cluster or there is
   no suspension right of the answer cluster
*/

static bool
worklist_work_done(worklist *wl)
{ return !wl->riac || !wl->riac->next;
}


static void
wkl_append_left(worklist *wl, cluster *c)
{ if ( wl->head )
  { c->prev = NULL;
    c->next = wl->head;
    wl->head->prev = c;
    wl->head = c;
  } else
  { c->next = c->prev = NULL;
    wl->head = wl->tail = c;
  }
}


static void
wkl_append_right(worklist *wl, cluster *c)
{ if ( wl->tail )
  { c->next = NULL;
    c->prev = wl->tail;
    wl->tail->next = c;
    wl->tail = c;
  } else
  { c->next = c->prev = NULL;
    wl->head = wl->tail = c;
  }
}


static void
update_riac(worklist *wl, cluster *acp)
{ cluster *c;

  if ( !acp->next ||
       acp->next->type == CLUSTER_ANSWERS )
  { for(c=acp->prev; c; c = c->prev)
    { if ( c->type == CLUSTER_ANSWERS )
      { wl->riac = c;
	return;
      }
    }

    wl->riac = NULL;
  }
}


static void
wkl_swap_clusters(worklist *wl, cluster *acp, cluster *scp)
{ cluster *a = acp->prev;		/* before the couple */
  cluster *z = scp->next;		/* after the couple */

  assert(acp->next == scp);

  if ( a ) a->next = scp; else wl->head = scp;
  if ( z ) z->prev = acp; else wl->tail = acp;
  scp->prev = a;
  acp->next = z;
  scp->next = acp;
  acp->prev = scp;

  update_riac(wl, acp);

  DEBUG(MSG_TABLING_WORK, print_worklist("Swapped: ", wl));
}


#define potentially_add_to_global_worklist(wl) LDFUNC(potentially_add_to_global_worklist, wl)
static void
potentially_add_to_global_worklist(DECL_LD worklist *wl)
{ if ( !wl->in_global_wl && !wl->executing )
    add_global_worklist(wl);
}


static bool
wkl_add_answer(DECL_LD worklist *wl, trie_node *an)
{ potentially_add_to_global_worklist(wl);
  answer ans = {an};

  if ( unlikely(LD->tabling.links != NULL) )
    link_answer(wl, an);
  if ( !answer_is_conditional(an) )
    wl->has_answers = true;

  if ( wl->head && wl->head->type == CLUSTER_ANSWERS )
  { add_to_answer_cluster(wl->head, &ans);
  } else
  { cluster *c = new_answer_cluster(wl, &ans);
    wkl_append_left(wl, c);
    if ( !wl->riac )
      wl->riac = c;
  }
  DEBUG(MSG_TABLING_WORK,
	{ print_worklist("Added answer: ", wl);
	});

  return true;
}


#define wkl_add_suspension(wl, suspension, is_tnot, inst) LDFUNC(wkl_add_suspension, wl, suspension, is_tnot, inst)
static bool
wkl_add_suspension(DECL_LD worklist *wl, term_t suspension, int is_tnot,
		   term_t inst)
{ potentially_add_to_global_worklist(wl);
  if ( wl->tail && wl->tail->type == CLUSTER_SUSPENSIONS )
  { if ( !add_to_suspension_cluster(wl->tail, suspension, is_tnot, inst) )
      return false;
  } else
  { cluster *c = new_suspension_cluster(wl, suspension, is_tnot, inst);
    if ( !c )
      return false;
    wkl_append_right(wl, c);
    if ( c->prev && c->prev->type == CLUSTER_ANSWERS )
      wl->riac = c->prev;
  }
  DEBUG(MSG_TABLING_WORK, print_worklist("Added suspension: ", wl));

  return true;
}


#ifdef O_DEBUG
static void
print_worklist(const char *prefix, worklist *wl)
{ cluster *c;

  Sdprintf("%s", prefix);
  for(c=wl->head; c; c=c->next)
  { if ( c->type == CLUSTER_ANSWERS )
    { Sdprintf("ACP(%d)%s ", acp_size(c), c == wl->riac ? "[RIAC]" : "");
    } else
    { Sdprintf("SCP(%d) ", scp_size(c));
    }
  }
  Sdprintf("\n");
}
#endif



		 /*******************************
		 *	PROLOG CONNECTION	*
		 *******************************/

#define unify_fresh(t, atrie, def, create) LDFUNC(unify_fresh, t, atrie, def, create)
static bool
unify_fresh(DECL_LD term_t t, trie *atrie, Definition def, int create)
{ if ( create )
  { if ( !tripwire_incomplete_subgoals(def) )
      return false;

    tbl_component *scc = tbl_create_subcomponent(atrie);
    LD->tabling.fresh_component = scc;	/* see tbl_discard_fresh_component() */
    worklist *wl = tbl_add_worklist(atrie, scc);

    if ( wl )
    { functor_t f = ison(atrie, TRIE_ISSHARED) ? FUNCTOR_fresh_shared2
						: FUNCTOR_fresh2;
      word w1, w2;
      Word p, v;

      wl->predicate = def;
      if ( !(w1 = component_handle(scc)) ||
	   !(w2 = worklist_handle(wl)) )
	return PL_resource_error("table_handles");
      if ( !(p = allocGlobal(3)) )
	return false;
      v = valTermRef(t);
      p[0] = f;
      p[1] = w1;
      p[2] = w2;
      deRef(v);
      if ( canBind(*v) )
	return bindConst(v, consCompound(p));

      return PL_unify_term(t, PL_FUNCTOR, f,
				 PL_INT64, (int64_t)valInt(w1),
				 PL_INT64, (int64_t)valInt(w2));
    } else
    { return false;
    }
  } else
  { return PL_unify_atom(t, ATOM_fresh);
  }
}


#define complete_or_invalid_status(atrie, create) \
	LDFUNC(complete_or_invalid_status, atrie, create)
static atom_t
complete_or_invalid_status(DECL_LD trie *atrie, int create)
{ idg_node *n;

  if ( (n=atrie->data.IDG) )
  { if ( n->monotonic && !n->lazy && !n->force_reeval )
      return ATOM_complete;
    if ( n->monotonic && n->lazy && LD->tabling.in_assert_propagation && !create )
      return ATOM_complete;
    if ( n->falsecount > 0 )
      return ATOM_invalid;
    if ( n->reevaluating )
      return ATOM_fresh;
  }

  return ATOM_complete;
}


#define unify_complete_or_invalid(t, atrie, def, create) LDFUNC(unify_complete_or_invalid, t, atrie, def, create)
static bool
unify_complete_or_invalid(DECL_LD term_t t, trie *atrie,
			  Definition def, int create)
{ atom_t status = complete_or_invalid_status(atrie, create);

  if ( status == ATOM_fresh && create )
    return unify_fresh(t, atrie, def, create);
  else
    return PL_unify_atom(t, status);
}


/** unify_table_status(DECL_LD term_t t, trie *trie, Definition def, int create)
 *
 * @param `t` is unified with the status of `trie`.  Possible values
 * are:
 *
 *   - A worklist (if the trie is incomplete)
 *   - `incomplete` (if another thread is completing the trie)
 *   - `complete`
 *   - `invalid`
 *   - `dynamic` (for pseudo answer tries representing an incremental
 *     dynamic predicate)
 *   - `fresh` (if `create` is `false`)
 *   - `fresh(SCC, WL)` (if `create` is `true`), or
 *     `fresh_shared(SCC, WL)` for a shared table
 *
 * @param `create` If `true`, we are going to use this worklist for
 * filling the trie.  This is used by '$tbl_variant_table'/6 and
 * friends.
 */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
We are about to consume from the incomplete worklist wl.  If it belongs to
another component than the current one, the current component depends on
it and must be merged into it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define merge_consumer_component(wl) LDFUNC(merge_consumer_component, wl)
static bool
merge_consumer_component(DECL_LD worklist *wl)
{ if ( wl->component != LD->tabling.component )
  { DEBUG(MSG_TABLING_WORK,
	  Sdprintf("Merging into %p (current = %p)\n",
		   wl->component, LD->tabling.component));
    size_t size0 = wls_size(wl->component->created_worklists);

    merge_component(wl->component);
    LD->tabling.component = wl->component;
    if ( !tripwire_scc_subgoals(wl, size0) )
      return false;
  }

  return true;
}

#define unify_table_status(t, trie, def, create) LDFUNC(unify_table_status, t, trie, def, create)
static int
unify_table_status(DECL_LD term_t t, trie *trie, Definition def, int create)
{ if ( ison(trie, TRIE_COMPLETE) )
  { return unify_complete_or_invalid(t, trie, def, create);
  } else
  { worklist *wl = trie->data.worklist;

    if ( WL_IS_WORKLIST(wl) )
    { if ( create && !merge_consumer_component(wl) )
	return false;

      if ( wl->owner != LD )		/* another thread completes it */
	return PL_unify_atom(t, ATOM_incomplete);
      return unify_worklist(t, wl);
    }

    if ( wl == WL_DYNAMIC )
      return PL_unify_atom(t, ATOM_dynamic);

    assert(!wl || wl == WL_GROUND);
    return unify_fresh(t, trie, def, create);
  }
}


#define table_status(trie) LDFUNC(table_status, trie)
static atom_t
table_status(DECL_LD trie *trie)
{ if ( ison(trie, TRIE_COMPLETE) )
  { return complete_or_invalid_status(trie, false);
  } else
  { worklist *wl = trie->data.worklist;

    if ( WL_IS_WORKLIST(wl) )
      return ATOM_incomplete;
    else if ( wl == WL_DYNAMIC )
      return ATOM_dynamic;
    else
      return ATOM_fresh;
  }
}


static bool
table_is_incomplete(trie *trie)
{ return ( WL_IS_WORKLIST(trie->data.worklist) &&
	   isoff(trie, TRIE_COMPLETE) );
}


static bool
unify_skeleton(DECL_LD trie *atrie, term_t wrapper, term_t skeleton)
{ if ( !wrapper && !(wrapper=PL_new_term_ref()) )
    return false;

  if ( atrie->data.variant &&
       unify_trie_term(atrie->data.variant, NULL, wrapper) )
  { worklist *wl = atrie->data.worklist;
    Definition def = WL_IS_WORKLIST(wl) ? wl->predicate : NULL;
    int flags = ison(atrie, TRIE_ISSHARED) ? AT_SHARED : AT_PRIVATE;
    return ( get_answer_table(def, wrapper, skeleton,
			      NULL, flags|AT_NOCLAIM) != NULL);
  }

  return false;
}


static bool
get_scc(term_t t, tbl_component **cp)
{ GET_LD
  bool stale;
  tbl_component *c = handle_component(t, &stale);

  if ( c )
  { *cp = c;
    return true;
  }
  if ( stale )
    return PL_existence_error("table_component", t),false;

  return PL_type_error("table_component", t),false;
}

#define get_worklist(t, wlp) LDFUNC(get_worklist, t, wlp)
static bool
get_worklist(DECL_LD term_t t, worklist **wlp)
{ bool stale;
  worklist *wl = handle_worklist(t, &stale);

  if ( wl )
  { *wlp = wl;
    return true;
  }
  if ( stale )
    return PL_existence_error("worklist", t),false;

  return PL_type_error("worklist", t),false;
}


static bool
tnot_get_worklist(term_t t, worklist **wlp, int *is_tnot)
{ GET_LD
  bool stale;
  worklist *wl;

  if ( (wl=handle_worklist(t, &stale)) )
  { *wlp = wl;
    *is_tnot = false;
    return true;
  }

  if ( PL_is_functor(t, FUNCTOR_tnot1) )
  { term_t a = PL_new_term_ref();
    _PL_get_arg(1, t, a);
    if ( (wl=handle_worklist(a, &stale)) )
    { *wlp = wl;
      *is_tnot = true;
      return true;
    }
  }

  return PL_type_error("worklist", t),false;
}


static worklist *
tbl_add_worklist(trie *atrie, tbl_component *scc)
{ GET_LD
  worklist *wl;

  if ( !WL_IS_WORKLIST(wl=atrie->data.worklist) )
  { wl = new_worklist(atrie);
  } else if ( wl->owner != LD )		/* taken over from another thread */
  { wl->handle = 0;			/* in the slots of the old owner */
    wl->owner = LD;
  }

  wl->component = scc;
  add_global_worklist(wl);
  add_newly_created_worklist(wl);
  if ( unlikely(LD->tabling.links != NULL) )
    link_fresh(atrie);
  clear(atrie, TRIE_COMPLETE);

  return wl;
}


static bool
destroy_answer_trie(trie *atrie)
{ if ( atrie->data.variant)
  { trie *vtrie = get_trie_from_node(atrie->data.variant);

    if ( is_variant_trie(vtrie) )
    { DEBUG(MSG_TABLING_VTRIE_DEPENDENCIES,
	    print_answer_table(atrie, "Delete answer trie for"));

      if ( ison(atrie, TRIE_ISSHARED) )
      { COMPLETE_WORKLIST(atrie,		/* lock might be overkill */
			  reset_answer_table(atrie, false));
      } else
	trie_delete(vtrie, atrie->data.variant, true);

      return true;
    }
  }

  return false;
}


static bool
delayed_destroy_table(trie *atrie)
{ if ( table_is_incomplete(atrie) )
  { set(atrie, TRIE_ABOLISH_ON_COMPLETE);
    DEBUG(MSG_TABLING_ABOLISH,
	  print_answer_table(atrie, "Scheduling for delayed abolish"));
    return true;
  }

  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A call to an incremental dynamic predicate from a table adds a dynamic
pseudo table to the variant trie, whose IDG node records the tables that
depend on this call variant.  Once no table depends on it the node is
useless, but nothing used to remove it: abolishing tables per module or
per subgoal left them all behind (only abolish_all_tables/0 reclaimed
them by discarding the whole variant trie).

orphan_dynamic_table() tells whether a private dynamic pseudo table has
no dependent tables and may be deleted.  abolish_table() collects the
dynamic children of a table before destroying it and deletes those that
lost their last dependent with it.  It also deletes a dynamic pseudo
table that is abolished directly if it is already an orphan.  Shared
pseudo tables are left alone.

Tables also drop their edges to dynamic nodes without being abolished:
reevaluation clears all edges of the table and only adds those of the
calls it makes this time, and tables destroyed on completion or dropped
as intermediate tables do not pass abolish_table().  Each removed edge
that leaves a private dynamic node without dependents is counted in
LD->tabling.dyn_orphan_events.  When a root component completes and
this count reaches the number of variants, sweep_orphan_dynamic_tables()
deletes all orphans.  The count overestimates as most nodes are adopted
again by a reevaluation, but this keeps the amortized cost of a sweep
constant per removed edge.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
orphan_dynamic_table(const trie *atrie)
{ idg_node *n;

  return ( atrie->data.worklist == WL_DYNAMIC &&
	   atrie->data.variant &&
	   isoff(atrie, TRIE_ISSHARED) &&
	   (n=atrie->data.IDG) &&
	   idg_set_is_empty(&n->affected) );
}

static void
delete_dynamic_table(trie *atrie)
{ trie *vtrie = get_trie_from_node(atrie->data.variant);

  if ( is_variant_trie(vtrie) )
    trie_delete(vtrie, atrie->data.variant, true);
}

static void
collect_dynamic_children(trie *atrie, Buffer b)
{ idg_node *n;

  if ( (n=atrie->data.IDG) )
  { idg_set_enum en;
    idg_node *dep;

    idg_set_enum_init(&en, &n->dependent);
    while( (dep=idg_set_next(&en)) )
    { trie *ctrie = dep->atrie;

      if ( ctrie->data.worklist == WL_DYNAMIC &&
	   isoff(ctrie, TRIE_ISSHARED) )
	addBuffer(b, ctrie, trie*);
    }
  }
}

static void
delete_orphan_dynamic_tables(Buffer b)
{ trie **tp = baseBuffer(b, trie*);
  trie **te = topBuffer(b, trie*);

  for(; tp < te; tp++)
  { if ( orphan_dynamic_table(*tp) )
      delete_dynamic_table(*tp);
  }
}

#define DYN_ORPHAN_SWEEP_MIN 1024

static void *
collect_orphan_dynamic_table(trie_node *n, void *ctx)
{ if ( n->value )
  { trie *atrie = value_trie(n->value);

    if ( orphan_dynamic_table(atrie) )
      addBuffer((Buffer)ctx, atrie, trie*);
  }

  return NULL;
}

#define sweep_orphan_dynamic_tables(_) LDFUNC(sweep_orphan_dynamic_tables, _)
static void
sweep_orphan_dynamic_tables(DECL_LD)
{ trie *vtrie = LD->tabling.variant_table;

  if ( vtrie &&
       LD->tabling.dyn_orphan_events >= DYN_ORPHAN_SWEEP_MIN &&
       LD->tabling.dyn_orphan_events >= vtrie->value_count )
  { tmp_buffer b;

    initBuffer(&b);
    map_trie_node(&vtrie->root, collect_orphan_dynamic_table, &b);
    delete_orphan_dynamic_tables((Buffer)&b);
    discardBuffer(&b);
    LD->tabling.dyn_orphan_events = 0;
  }
}

#ifdef O_PLMT
/* Abolish a shared table.  Called with the shared table lock held.  If the
 * table is being evaluated, it is abolished when this completes.
 */

static void
abolish_shared_table(trie *atrie)
{ int mytid = PL_thread_self();

  if ( !atrie->tid )			/* no owner */
  { take_trie(atrie, mytid);
    assert(!table_is_incomplete(atrie));
    reset_answer_table(atrie, false);
    drop_trie(atrie);
  } else if ( atrie->tid == mytid )	/* I am the owner */
  { if ( !delayed_destroy_table(atrie) )
    { reset_answer_table(atrie, false);
      drop_trie(atrie);
      cv_broadcast(&GD->tabling.cvar);
    }
  } else
  { set(atrie, TRIE_ABOLISH_ON_COMPLETE);
    DEBUG(MSG_TABLING_ABOLISH,
	  print_answer_table(atrie, "Scheduling for delayed abolish"));
  }
}
#endif

static bool
abolish_table(trie *atrie)
{ if ( atrie->data.worklist == WL_DYNAMIC )
  { if ( orphan_dynamic_table(atrie) )
      delete_dynamic_table(atrie);
    return true;
  }

  if ( atrie->data.variant)
  { trie *vtrie = get_trie_from_node(atrie->data.variant);

    if ( is_variant_trie(vtrie) )
    {
#ifdef O_PLMT
      if ( ison(atrie, TRIE_ISSHARED) )
      { LOCK_SHARED_TABLE(atrie);
	abolish_shared_table(atrie);
	UNLOCK_SHARED_TABLE(atrie);
      } else
#endif
      { if ( !delayed_destroy_table(atrie) )
	{ tmp_buffer b;

	  initBuffer(&b);
	  collect_dynamic_children(atrie, (Buffer)&b);
	  trie_delete(vtrie, atrie->data.variant, true);
	  delete_orphan_dynamic_tables((Buffer)&b);
	  discardBuffer(&b);
	}
      }

      return true;
    }
  }

  return true;
}

/** '$tbl_destroy_table'(+Trie)
 *
 * Destroy a single trie table.  Succeeds silently if the answer trie
 * has already been destroyed.
 */

static
PRED_IMPL("$tbl_destroy_table", 1, tbl_destroy_table, 0)
{ trie *atrie;

  if ( get_trie(A1, &atrie) )
    return abolish_table(atrie);

  return false;
}


/** '$tbl_pop_worklist'(+SCC, -Worklist) is semidet.
 *
 * Pop next worklist from the component.
 */

static
PRED_IMPL("$tbl_pop_worklist", 2, tbl_pop_worklist, 0)
{ PRED_LD
  tbl_component *scc;

  if ( get_scc(A1, &scc) )
  { if ( scc->status == SCC_ACTIVE )
    { worklist *wl;

      if ( (wl=pop_worklist(scc)) )
	return unify_worklist(A2, wl);

      if (
#ifndef O_AC_EAGER
	    scc->simplifications ||
#endif
	    scc->neg_status != SCC_NEG_NONE )
      { if ( (wl=negative_worklist(scc)) )
	  return unify_worklist(A2, wl);
      }
    }
  }

  return false;
}

/** '$tbl_wkl_add_answer'(+Worklist, +Answer, +Delays, -Complete) is semidet.
 *
 * Add an answer to the worklist's trie  and the worklist answer cluster
 * using trie_insert_new/3. Fails if a  variant   of  Term is already in
 * Worklist.
 *
 * @arg Answer is either a ret/N (normal tabling) or a (ret/N)/ModeArgs
 * term (answer subsumption).
 */

#define pred_max_table_answer_size(def) LDFUNC(pred_max_table_answer_size, def)
static inline size_t
pred_max_table_answer_size(DECL_LD const Definition def)
{ size_t limit;

  limit = def->tabling ? def->tabling->answer_abstract : (size_t)-1;
  if ( limit == (size_t)-1 )
    limit = LD->tabling.restraint.max_table_answer_size;

  return limit;
}


/* tbl_add_answer() adds Answer with Delays to the worklist and its
 * answer trie.  Returns false if the answer is a variant of an existing
 * answer or on an exception, TBL_ANSWER_NEW for a new answer and
 * TBL_ANSWER_COMPLETE if the answer completes the table (the `Complete`
 * argument of '$tbl_wkl_add_answer'/4 is `!`).
 */

#define TBL_ANSWER_NEW      1
#define TBL_ANSWER_COMPLETE 2

#define tbl_add_answer_found(wl, answer, delays, rc, node) \
	LDFUNC(tbl_add_answer_found, wl, answer, delays, rc, node)
static int tbl_add_answer_found(DECL_LD worklist *wl,
				term_t answer, term_t delays,
				int rc, trie_node *node);

#define tbl_add_answer(wl, answer, delays) LDFUNC(tbl_add_answer, wl, answer, delays)
static int
tbl_add_answer(DECL_LD worklist *wl, term_t answer, term_t delays)
{ trie_node *node;

#ifdef O_PLMT
  DEBUG(0, assert(isoff(wl->table, TRIE_ISSHARED) || wl->table->tid));
#endif

  if ( ison(wl->table, TRIE_ISMAP) )
    return wkl_mode_add_answer(wl, wl->table, answer, delays) ? TBL_ANSWER_NEW
						      : false;

  int rc = trie_insert_flat(wl->table, &node, valTermRef(answer));
  return tbl_add_answer_found(wl, answer, delays, rc, node);
}

/* tbl_add_answer_found() continues tbl_add_answer() after
 * trie_insert_flat() returned `rc` and `node`.
 */

static int
tbl_add_answer_found(DECL_LD worklist *wl, term_t answer, term_t delays,
		     int rc, trie_node *node)
{ { Word kp = valTermRef(answer);
    atom_t action;
    size_abstract sa = {.from_depth = 2};
    bool complete = false;

    if ( rc == TRIE_LOOKUP_NOT_FLAT )
    { sa.size = pred_max_table_answer_size(wl->predicate);
      rc = trie_lookup_abstract(wl->table, NULL, &node, kp,
				true, &sa, NULL);
    }
    if ( rc > 0 )				/* ok or abstracted */
    { idg_node *idg;

      if ( rc == TRIE_ABSTRACTED )
      { atom_t action = LD->tabling.restraint.max_table_answer_size_action;

	DEBUG(MSG_TABLING_RESTRAINT,
	      print_answer_table(wl->table, "Max answer size exceeded"));

	if ( action == ATOM_bounded_rationality )
	{ if ( !add_radial_restraint() )
	    return false;
	} else if ( action == ATOM_fail ||
		    !tbl_wl_tripwire(wl, action, ATOM_max_table_answer_size) )
	{ trie_delete(wl->table, node, true);
	  return false;
	}
      }

      if ( node->value )
      { if ( node->value == ATOM_trienode )
	{ if ( ison(node, TN_IDG_DELETED) )
	  { clear(node, TN_IDG_DELETED);
	    goto update_dl;
	  } else
	  { if ( answer_is_conditional(node) )
	    { int udl = update_delay_list(wl, node, answer, delays);

	      if ( unlikely(LD->tabling.links != NULL) &&
		   !answer_is_conditional(node) )
		link_answer(wl, node); /* this made it true */
	      if ( udl == UDL_COMPLETE )
		return TBL_ANSWER_COMPLETE;
	    }
	  }

	  return false;				/* already in trie */
	}
	return PL_permission_error("modify", "trie_key", answer);
      } else if ( (action=tripwire_answers_for_subgoal(wl)) )
      { DEBUG(MSG_TABLING_RESTRAINT,
	      print_answer_table(wl->table, "Answer count exceeded"));
	if ( action == ATOM_bounded_rationality )
	{ term_t gen;

	  trie_delete(wl->table, node, true);

	  if ( !(gen = PL_new_term_ref()) ||
	       !generalise_answer_substitution(answer, gen) ||
	       !add_answer_count_restraint() )
	    return false;

	  kp = valTermRef(gen);
	  rc = trie_lookup(wl->table, NULL, &node, kp, true, NULL);
	  if ( rc == true )
	  { set_trie_value_word(wl->table, node, ATOM_trienode);
	    if ( update_delay_list(wl, node, answer, delays) == UDL_FALSE )
	      return false;
	    return TBL_ANSWER_COMPLETE;
	  } else
	  { return trie_error(rc, gen);
	  }
	} else
	{ if ( tbl_wl_tripwire(wl, action, ATOM_max_answers_for_subgoal) )
	  { goto add_anyway;
	  } else
	  { trie_delete(wl->table, node, true);
	    return false;
	  }
	}
      } else
      { add_anyway:
	set_trie_value_word(wl->table, node, ATOM_trienode);
	if ( (idg=wl->table->data.IDG) && idg->reevaluating )
	{ set(node, TN_IDG_ADDED);
	  idg->new_answer = true;
	}

      update_dl:
	rc = update_delay_list(wl, node, answer, delays);

	switch(rc)
	{ case UDL_FALSE:
	    return false;
	  case UDL_COMPLETE:
	    complete = true;
	  default:
	    ;
	}

	if ( !wkl_add_answer(wl, node) )
	  return false;
	return complete ? TBL_ANSWER_COMPLETE : TBL_ANSWER_NEW;
      }
    }

    return trie_error(rc, answer);
  }
}

static
PRED_IMPL("$tbl_wkl_add_answer", 4, tbl_wkl_add_answer, 0)
{ PRED_LD
  worklist *wl;

  if ( get_worklist(A1, &wl) )
  { int rc = tbl_add_answer(wl, A2, A3);

    if ( rc == TBL_ANSWER_COMPLETE )
      return PL_unify_atom(A4, ATOM_cut);
    return !!rc;
  }

  return false;
}

/* tbl_reset_add_answer() is called by I_EXITRESET for '$tbl_reset'/6
 * if the goal succeeded.  `fr` is the frame of '$tbl_reset'/6.  Returns
 * true if the answer completes the table and false otherwise.  If false
 * is returned there may be an exception.
 *
 * Most answers are variants of existing ones.  These are handled
 * without opening a foreign frame: the worklist is decoded inline and
 * trie_insert_flat() creates no term references.  Otherwise the found
 * or created node is passed to tbl_add_answer_found() inside a foreign
 * frame.
 */

#define frame_worklist(fr) LDFUNC(frame_worklist, fr)
static inline worklist *
frame_worklist(DECL_LD LocalFrame fr)
{ Word p = argFrameP(fr, 3);
  bool stale = false;
  worklist *wl;

  deRef(p);
  if ( likely((wl=word_worklist(*p, &stale)) != NULL) )
    return wl;

  if ( get_worklist(consTermRef(argFrameP(fr, 3)), &wl) )
    return wl;
  return NULL;
}

/* tbl_illegal_cut() raises an error for a cut in the frame `fr` that
 * prunes a call to an incomplete table.  This is the case for a cut in
 * a frame that was resumed by tabling (FR_TBL_RESUMED) and for a cut to
 * a choice point slot that was active when tabling suspended the frame
 * (see put_environment() in pl-cont.c).  Always returns false.
 */

bool
tbl_illegal_cut(DECL_LD LocalFrame fr)
{ Definition def = fr->predicate;
  fid_t fid;

  if ( (fid=PL_open_foreign_frame()) )
  { term_t pi = PL_new_term_ref();

    if ( pi &&
	 unify_definition(MODULE_user, pi, def, 0,
			  GP_NAMEARITY|GP_HIDESYSTEM) )
      PL_permission_error("cut", "incomplete_table", pi);
    PL_close_foreign_frame(fid);
  }

  return false;
}

bool
tbl_reset_add_answer(DECL_LD LocalFrame fr)
{ worklist *wl;
  trie_node *node;
  int rc;

  if ( !(wl = frame_worklist(fr)) )
    return false;

#ifdef O_PLMT
  DEBUG(0, assert(isoff(wl->table, TRIE_ISSHARED) || wl->table->tid));
#endif

  if ( isoff(wl->table, TRIE_ISMAP) )
  { rc = trie_insert_flat(wl->table, &node, argFrameP(fr, 4));
    if ( rc == true &&
	 node->value == ATOM_trienode &&
	 isoff(node, TN_IDG_DELETED) &&
	 !answer_is_conditional(node) )
      return false;			/* variant of an existing answer */
  } else
  { rc = 0;				/* not used */
    node = NULL;
  }

  term_t frref = consTermRef(fr);
  fid_t fid = PL_open_foreign_frame();
  int rcadd;

  fr = (LocalFrame)valTermRef(frref);
  if ( ison(wl->table, TRIE_ISMAP) )
    rcadd = tbl_add_answer(wl,
			   consTermRef(argFrameP(fr, 4)),
			   consTermRef(argFrameP(fr, 5)));
  else
    rcadd = tbl_add_answer_found(wl,
				 consTermRef(argFrameP(fr, 4)),
				 consTermRef(argFrameP(fr, 5)),
				 rc, node);
  PL_close_foreign_frame(fid);

  return rcadd == TBL_ANSWER_COMPLETE;
}

/** wkl_mode_add_answer(DECL_LD worklist *wl, trie *trie, term_t answer, term_t delays)
 *
 * Add an answer Args for moded arguments to the worklist's trie and the
 * worklist answer cluster using  trie_insert_new/3   and  mode directed
 * tabling.
 *
 * @param answer is a term Return/ModedArgs
 */

#define AS_NEW_DEFINED 0x1
#define AS_OLD_DEFINED 0x2

typedef struct sa_context
{ worklist  *wl;
  trie	    *atrie;
  trie_node *root;
  trie_node *added;
  term_t     skel;
  term_t     argv;			/* Arguments for '$tabling':update/8 */
  term_t     delays;
  int	     flags;			/* AS_*_DEFINED */
  int	     garbage;			/* # not pruned dummy nodes */
} sa_context;

#define TRIE_MAP_FALSE ((void*)1)	/* error while mapping */
#define TRIE_MAP_DONE  ((void*)2)	/* found existing answer subsuming new */
#define TRIE_MAP_TRUE  NULL		/* mapped all nodes */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
add_subsuming_answer() adds a new aggregate value   as  a secondary node
below `root`. If `old` is  present,  the   new  value  replaces  the one
pointer to by `old`. This poses two problems.

  - We must remove `old` from its answer cluster.  We have little clue
    about which answer cluster holds the `old` answer though.  Adding
    data in the node to help finding the cluster is not that useful
    as clusters can be merged and the answer array may be relocated.

  - We must prune `old` from the trie. If we do not, we waste a lot
    of memory and update_subsuming_answers(), using map_trie_node()
    becomes slow, resulting in quadratic complexity.

These issues are currently resolved  by calling prune_answers_worklist()
and prune_trie() if there are more than   10 deleted answers. The number
10 should depend on

  - The ratio (deleted answers/real answers) in the worklist's answer
    clusters as the prune time is proportional to the total number
    of deleted plus real answers in these clusters.
  - The ration (prunable trie nodes/total trie nodes) in the answer
    trie as this refers wasted memory and map_trie_node() walking over
    deleted nodes.

Returns the added secundary node if a   new  aggregated value was set or
NULL when no new value was set or some error happened.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define add_subsuming_answer(wl, atrie, root, skel, old, margs, delays) LDFUNC(add_subsuming_answer, wl, atrie, root, skel, old, margs, delays)
static trie_node *
add_subsuming_answer(DECL_LD worklist *wl, trie *atrie, trie_node *root, term_t skel,
		     trie_node *old, term_t margs, term_t delays)
{ trie_node *node;
  Word vp;
  int rc;

  vp = valTermRef(margs);
  rc = trie_lookup(atrie, root, &node, vp, true, NULL);
  if ( rc == true )
  { if ( isoff(node, TN_SECONDARY) )
    { node->value = ATOM_trienode;
      set(node, TN_SECONDARY);

      if ( old )
	trie_delete(atrie, old, false);

      if ( wl )
      { if ( update_delay_list(wl, node, skel, delays) == UDL_FALSE )
	  return NULL;

	wkl_add_answer(wl, node);
      }
      return node;
    } else
    { if ( ison(node, TN_IDG_DELETED) )
	clear(node, TN_IDG_DELETED);

      if ( wl && answer_is_conditional(node) )
       update_delay_list(wl, node, skel, delays);
    }

    return NULL;			/* no change */
  } else
  { term_t trie;

    if ( (trie = PL_new_term_ref()) &&
	 PL_unify_atomic(trie, trie_symbol(atrie)) )
      trie_error(rc, trie);

    return NULL;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Calls

    '$tabling':update(+Flags, +Head, +Module, +Old, +New, -Agg, -Action)
		      av+0,    av+1,  av+2,    av+3, av+4, av+5, av+6
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void *
update_subsuming_answer(trie_node *node, void *ptr)
{ sa_context *ctx = ptr;

  if ( ison(node, TN_SECONDARY) )
  { GET_LD
    predicate_t PRED_update7;
    term_t av = ctx->argv;
    term_t agg = av+5;
    term_t action = av+6;
    atom_t conditional = answer_is_conditional(node) ? 0
						     : AS_OLD_DEFINED;

    PRED_update7 = _PL_predicate("update", 7, "$tabling",
				 &GD->procedures.update7);

    if ( tbl_put_moded_args(av+3, node) &&
	 PL_put_integer(av+0, ctx->flags|conditional) &&
	 PL_put_variable(agg) &&
	 PL_put_variable(action) &&
	 PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, PRED_update7, av) )
    { trie_node *del;
      atom_t action;

      if ( !PL_get_atom_ex(av+6, &action) )
	return TRIE_MAP_FALSE;

      DEBUG(MSG_TABLING_MODED,
	    { Sdprintf("Updated answer (action = %s): ", PL_atom_chars(action));
	      PL_write_term(Serror, av+3, 1200, 0);
	      Sdprintf(" to ");
	      PL_write_term(Serror, agg, 1200, PL_WRT_NEWLINE);
	    });

      if ( action == ATOM_done )
	return TRIE_MAP_DONE;
      else if ( action == ATOM_keep )
	del = NULL;
      else
	del = node;

      if ( (ctx->added = add_subsuming_answer(ctx->wl, ctx->atrie, ctx->root,
					      ctx->skel, del, agg,
					      ctx->delays)) )
	return TRIE_MAP_TRUE;

      return TRIE_MAP_FALSE;
    } else
    { if ( PL_exception(0) )
	return TRIE_MAP_FALSE;
      DEBUG(MSG_TABLING_MODED, Sdprintf("No change!\n"));
      return TRIE_MAP_TRUE;
    }
  } else
  { if ( !trie_has_children(node) )
      ctx->garbage++;

    return TRIE_MAP_TRUE;
  }
}


#define update_subsuming_answers(wl, atrie, root, skel, margs, delays) LDFUNC(update_subsuming_answers, wl, atrie, root, skel, margs, delays)
static trie_node *
update_subsuming_answers(DECL_LD worklist *wl, trie *atrie, trie_node *root, term_t skel,
			 term_t margs, term_t delays)
{ Word ldlp;
  Word gdlp;

  sa_context ctx = { .wl      = wl,
		     .atrie   = atrie,
		     .root    = root,
		     .added   = NULL,
		     .skel    = skel,
		     .delays  = delays,
		     .flags   = 0,
		     .garbage = 0
		   };

  if ( !( (ctx.argv = PL_new_term_refs(7)) &&
	  PL_put_functor(ctx.argv+1, atrie->data.predicate->functor->functor) &&
	  PL_put_atom(ctx.argv+2,    atrie->data.predicate->module->name) &&
	  PL_put_term(ctx.argv+4,    margs) ) )
    return NULL;

  if ( delays )				/* normal tabling */
  { deRef2(valTermRef(LD->tabling.delay_list), gdlp);
    gdlp = argTermP(*gdlp, 0);
    deRef(gdlp);
    deRef2(valTermRef(delays), ldlp);

    if ( isNil(*ldlp) && isNil(*gdlp) )
      ctx.flags = AS_NEW_DEFINED;
  } else
  { ctx.flags = AS_NEW_DEFINED;		/* monotonic tabling */
  }

  if ( map_trie_node(root, update_subsuming_answer, &ctx) == TRIE_MAP_FALSE )
    return NULL;

  if ( ctx.garbage > 10 )
  { if ( wl )
    { if ( wl->executing )
	wl->needs_answer_gc = 1;
      else
	prune_answers_worklist(wl);
    } else				/* monotonic tabling */
    { idg_node *idg;

      if ( (idg=atrie->data.IDG) && idg->lazy )
	prune_deleted_mdeps(idg);

      prune_trie(atrie, root, NULL, NULL);
    }
  }

  return ctx.added;
}


static trie_node *
wkl_mode_add_answer(DECL_LD worklist *wl, trie *atrie,
		    term_t answer, term_t delays)
{ Word kp;
  trie_node *root;
  int rc;
  term_t av = PL_new_term_refs(2);
  term_t skel  = av+0;
  term_t margs = av+1;

  DEBUG(MSG_TABLING_MODED,
	{ print_answer_table(atrie, "New moded answer for");
	});

  kp = valTermRef(answer);
  deRef(kp);
  if ( hasFunctor(*kp, FUNCTOR_divide2) )
  { kp = argTermP(*kp, 0);
    *valTermRef(skel)  = linkValI(kp);
    *valTermRef(margs) = linkValI(kp+1);
  } else
  { return PL_domain_error("moded_answer", answer),NULL;
  }

  rc = trie_lookup(atrie, NULL, &root, kp, true, NULL);
  if ( rc == true )
  { if ( ison(root, TN_PRIMARY) )
    { if ( ison(root, TN_IDG_DELETED) )
      { clear(root, TN_IDG_DELETED);
	 DEBUG(MSG_TABLING_MODED,
	       Sdprintf("First answer while re-evaluating\n"));
	return add_subsuming_answer(wl, atrie, root,
				    skel, NULL, margs, delays);
      } else
      { return update_subsuming_answers(wl, atrie, root,
					skel, margs, delays);
      }
    } else
    { DEBUG(MSG_TABLING_MODED,
	    { Sdprintf("First answer: ");
	      PL_write_term(Serror, margs, 1200, PL_WRT_NEWLINE);
	    });

      set_trie_value_word(atrie, root, ATOM_trienode);
      return add_subsuming_answer(wl, atrie, root,
				  skel, NULL, margs, delays);
    }
  } else
  { return trie_error(rc, skel),NULL;
  }
}


/** '$tbl_suspend'(+Ball, +Continuation, +Skeleton, +Worklist, +Delays)
 *  is semidet.
 *
 * Handle a goal that suspended while running for Worklist.  If Ball is
 * one of the terms below, add the suspension to the worklist SourceWL
 * and _fail_, which is what must happen next.
 *
 *   - call_info(SrcSkeleton, SourceWL)
 *   - call_info(SrcSkeleton, InstSkeleton, SourceWL)
 *
 * Succeeds if Ball is something else.  See delim_monotonic/5 in tabling.pl.
 */

static
PRED_IMPL("$tbl_suspend", 5, tbl_suspend, 0)
{ PRED_LD
  term_t av, swl, inst;
  worklist *wl;
  int is_tnot;

  if ( PL_is_functor(A1, FUNCTOR_call_info2) )
    inst = 0;
  else if ( PL_is_functor(A1, FUNCTOR_call_info3) )
    inst = PL_new_term_ref();
  else
    return true;

  if ( !(av=PL_new_term_refs(5)) ||
       !(swl=PL_new_term_ref()) )
    return false;
  _PL_get_arg(1, A1, av+0);
  if ( inst )
  { _PL_get_arg(2, A1, inst);
    _PL_get_arg(3, A1, swl);
  } else
  { _PL_get_arg(2, A1, swl);
  }

  if ( PL_put_term(av+1, A2) &&
       PL_put_term(av+2, A3) &&
       PL_put_term(av+3, A4) &&
       add_global_delays(A5, av+4) &&
       PL_cons_functor_v(av, FUNCTOR_dependency5, av) &&
       tnot_get_worklist(swl, &wl, &is_tnot) )
    (void)wkl_add_suspension(wl, av, is_tnot, inst);

  return false;				/* handled or exception */
}


/** '$tbl_wkl_make_follower'(+Worklist) is det.
 *
 * Turn a worklist that used  to  be   a  leader  into  a follower after
 * merging it with a parent SCC. This   implies  we must move the answer
 * clusters in front of the dependency clusters.
 */

static
PRED_IMPL("$tbl_wkl_make_follower", 1, tbl_wkl_make_follower, 0)
{ PRED_LD
  worklist *wl;

  if ( get_worklist(A1, &wl) )
  { cluster *scp = NULL;
    cluster *acp = NULL;
    cluster *c, *next;

    for(c=wl->head; c; c=next)
    { next = c->next;

      if ( c->type == CLUSTER_ANSWERS )
      { if ( acp )
	{ merge_answer_clusters(acp, c);
	  free_answer_cluster(c);
	} else
	{ acp = c;
	  acp->prev = acp->next = NULL;
	}
      } else
      { if ( scp )
	{ merge_suspension_cluster(scp, c, true);
	} else
	{ scp = c;
	  scp->prev = scp->next = NULL;
	}
      }
    }

    wl->head = wl->tail = NULL;
    if ( acp )
    { wkl_append_left(wl, acp);
      wl->riac = acp;
    } else
    { wl->riac = NULL;
    }
    if ( scp )
      wkl_append_right(wl, scp);

    if ( acp && scp )
      add_global_worklist(wl);

    return true;
  }

  return false;
}


/** '$tbl_wkl_done'(+Worklist) is semidet.
 *
 * True if the worklist is complete
 */

static
PRED_IMPL("$tbl_wkl_done", 1, tbl_wkl_done, 0)
{ PRED_LD
  worklist *wl;

  return get_worklist(A1, &wl) && worklist_work_done(wl);
}

/** '$tbl_wkl_negative'(+Worklist) is semidet.
 *
 * True if the worklist is complete
 */

static
PRED_IMPL("$tbl_wkl_negative", 1, tbl_wkl_negative, 0)
{ PRED_LD
  worklist *wl;

  return get_worklist(A1, &wl) && worklist_negative(wl);
}


/** '$tbl_tbl_wkl_is_false'(+Worklist) is semidet.
 *
 * True if the worklist is is  a  negative   node  that  is true (has no
 * definite solutions). This is used at   the end of negation_suspend/4,
 * after we delayed the negation. This  means   we  must fail if we have
 * definite answers, but succeed if  there   are  conditional answers as
 * simplification has not yet been done.
 */

static
PRED_IMPL("$tbl_wkl_is_false", 1, tbl_wkl_is_false, 0)
{ PRED_LD
  worklist *wl;

  if ( get_worklist(A1, &wl) )
  { assert(wl->negative);

    return wl->neg_delayed && !wl->has_answers;
  }

  return false;
}

/** '$tbl_wkl_answer_trie'(+Worklist, -Trie) is det.
 *
 * True when Trie is the answer trie associated with Worklist
 */

static
PRED_IMPL("$tbl_wkl_answer_trie", 2, tbl_wkl_answer_trie, 0)
{ GET_LD
  worklist *wl;

  return ( get_worklist(A1, &wl) &&
	   PL_unify_atom(A2, trie_symbol(wl->table)) );
}


/** '$tbl_wkl_work'(+Worklist, -Answer, -ModeArgs,
 *		    -Goal, -Continuation, -Wrapper, -TargetTable,
 *		    -Delays) is nondet.
 *
 * True when Answer must be tried on Suspension.  Backtracking
 * basically does
 *
 *   ```
 *   member(Answer, RIAC),
 *   member(Suspension, LastSuspensionCluster)
 *   ```
 *
 * If the carthesian product is exhausted it tries to re-start using the
 * possible new RIAC and SCP.  During its execution, worklist->executing
 * is true to avoid the worklist to   become part of the global worklist
 * again.
 *
 * This replaces table_get_work/3 from the pure Prolog implementation.
 */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Unify the 4 arguments  of  the   dependecy  structure  with subsequent 4
output arguments.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define unify_arg_term(a, v) LDFUNC(unify_arg_term, a, v)
static inline void
unify_arg_term(DECL_LD term_t a, Word v)
{ Word p = valTermRef(a);

  deRef(p);
  DEBUG(CHK_SECURE, assert(isVar(*p)));
  Trail(p, linkValI(v));
}

/* Unify `term` with the Prolog term represented by `node`.  Note that
 * the node can be a secondary value in the case of answer subsumption,
 * in which case a term Ret/ModeArgs is created.
 */

#define tbl_unify_answer(node, term) LDFUNC(tbl_unify_answer, node, term)
static bool
tbl_unify_answer(DECL_LD trie_node *node, term_t term)
{ if ( node )
  { if ( unlikely(ison(node, TN_SECONDARY)) )
    { term_t av = PL_new_term_refs(2);

      return ( unify_trie_term(node, &node, av+1) &&
	       unify_trie_term(node, NULL,  av+0) &&
	       PL_cons_functor_v(av+0, FUNCTOR_divide2, av) &&
	       PL_unify_output(term, av+0) );
    } else
    { return unify_trie_term(node, NULL, term);
    }
  }

  return true;				/* for negative dummy solutions */
}


#define unify_dependency(a0, dependency, wl, answer, unified) \
	LDFUNC(unify_dependency, a0, dependency, wl, answer, unified)
static int
unify_dependency(DECL_LD term_t a0, term_t dependency,
		 worklist *wl, trie_node *answer, bool unified)
{ if ( !ensureStackSpace(10, 5) )
    return false;

  term_t srcskel = PL_new_term_ref();
  Word dp = valTermRef(dependency);
  Functor f;

  deRef(dp);
  if ( unlikely(!isTerm(*dp)) )
    return false;
  f = valueTerm(*dp);

  unify_arg_term(srcskel, &f->arguments[0]); /* SrcSkeleton */
  unify_arg_term(a0+1,    &f->arguments[1]); /* Continuation */
  unify_arg_term(a0+2,    &f->arguments[2]); /* TargetSkeleton */
  unify_arg_term(a0+3,    &f->arguments[3]); /* TargetWL */
  unify_arg_term(a0+4,    &f->arguments[4]); /* Delays */

  if ( unified || !answer )
  { if ( !PL_unify(srcskel, a0+0) )
      return false;
  } else				/* unify the answer into the skeleton */
  { if ( !tbl_unify_answer(answer, srcskel) ||
	 !PL_unify(a0+0, srcskel) )
      return false;
  }
  if ( !idg_set_current_wl(a0+3) )
    return false;

  if ( unlikely(!answer) )			    /* negative delay */
  { Word p = allocGlobalNoShift(3);

    assert(p);
    p[0] = FUNCTOR_dot2;
    p[1] = trie_symbol(wl->table);

    push_delay_list(p);
  } else if ( unlikely(answer_is_conditional(answer)) )
  { word p5 = delay_to_data(answer, valTermRef(a0+0));
    Word p = allocGlobalNoShift(6);
    assert(p);

    p[0] = FUNCTOR_dot2;
    p[1] = consCompound(&p[3]);
    p[3] = FUNCTOR_plus2;
    p[4] = trie_symbol(wl->table);
    p[5] = p5;

    push_delay_list(p);
  }

  return true;
}




static bool
tbl_put_moded_args(DECL_LD term_t t, trie_node *node)
{ if ( node )
  { if ( unlikely(ison(node, TN_SECONDARY)) )
      return unify_trie_term(node, NULL, t);
    else
      return put_trie_value(t, node); /* TBD: Can become ATOM_trienode */
  } else				/* negative dummy solution */
  { *valTermRef(t) = ATOM_trienode;
    return true;
  }
}


/* Point an index's cursors at an answer's candidates: per path, the
 * members with the answer's key there, all members under it if the
 * answer leaves the path unbound, none if the answer lacks it; then the
 * members no path keys.  Returns the first candidate, the highest
 * member a cursor is at, or -1.
 * Time: a key lookup per path.
 */

#define sindex_candidates(ix, answer, fa) \
	LDFUNC(sindex_candidates, ix, answer, fa)
static ssize_t
sindex_candidates(DECL_LD sindex_table *ix, term_t answer,
		  const flat_answer *fa)
{ sindex_cursor *c = ix->cursors;
  ssize_t first = ix->unkeyed;
  size_t j;

  for(j=0; j<ix->npaths; j++, c++)
  { const sindex_path *ip = &ix->paths[j];
    unsigned key;

    switch( fa ? flat_answer_key(fa, ip->path, &key, NULL)
	       : answer_key(answer, ip->path, &key, NULL) )
    { case AK_KEY:
	c->at   = (ssize_t)lookupHTable(ip->heads, key) - 1;
	c->link = ix->prev;
	break;
      case AK_WILD:
	c->at   = ip->all;
	c->link = ix->prev_all;
	break;
      default:
	c->at   = -1;
	c->link = NULL;
    }
    if ( c->at > first )
      first = c->at;
  }
  c->at   = ix->unkeyed;
  c->link = ix->prev;

  return first;
}

/* Move the cursor at member `i` down its chain and return the next
 * candidate, the highest member a cursor is at, or -1.  The chains hold
 * disjoint members, so one cursor is at `i`.
 * Time: O(paths).
 */

static ssize_t
sindex_next(sindex_table *ix, ssize_t i)
{ sindex_cursor *c = ix->cursors;
  sindex_cursor *e = c + ix->npaths + 1;
  ssize_t next = -1;

  for( ; c < e; c++)
  { if ( c->at == i )
      c->at = c->link[i];
    if ( c->at > next )
      next = c->at;
  }

  return next;
}

/* Move to the next suspension to offer the current answer: the next
 * candidate of an indexed cluster, else the next suspension down.  Once
 * exhausted, it keeps failing.
 */

static bool
wkl_next_suspension(wkl_step_state *state)
{ if ( state->candidates == CAND_KEYED )
  { ssize_t i = sindex_next(state->sindex,
			    state->suspensions.here - state->suspensions.base);

    if ( i >= 0 )
    { state->suspensions.here = state->suspensions.base + i;
      return true;
    }
    state->candidates = CAND_ALL;
    state->suspensions.here = state->suspensions.base;
  }

  return --state->suspensions.here >= state->suspensions.base;
}


/* Get the dependency term of the suspension we resume next into the
 * cache.  An answer that is passed to many suspensions finds them all
 * over the memory.  Resuming the current one leaves the time to do so.
 */

static inline void
prefetch_suspension(const suspension *sp)
{
#if defined(__GNUC__) || defined(__clang__)
  const char *r = (const char*)UNTNOT(sp->term);

  __builtin_prefetch(r);
  __builtin_prefetch(r+64);
  __builtin_prefetch(r+128);
  __builtin_prefetch(r+192);
#endif
}

/* Processing a pair of clusters by suspension.
 *
 * Passing an answer to all suspensions resumes another continuation for
 * each step, which typically also adds its answers to another part of
 * the target trie.  If the clusters are big, all these are cache misses.
 * Passing all answers to a suspension resumes the same continuation
 * again and again, typically with related target answers.  This is also
 * the order in which XSB's consumers get their answers.
 *
 * If the suspensions have an instance to match, we need the answers of
 * a suspension without visiting all, i.e., an index on the answers.
 */

static void
aindex_free(aindex_table *ax)
{ if ( ax )
  { for(size_t j=0; j<ax->npaths; j++)
    { if ( ax->paths[j].heads )
	destroyHTable(ax->paths[j].heads);
      free(ax->paths[j].prev);
    }
    free(ax);
  }
}

/* Index the answers of `acp` on the paths of `ix`.  NULL if we
 * run out of memory.
 * Time: unify each answer and a hash update per path.
 */

#define aindex_create(acp, ix) LDFUNC(aindex_create, acp, ix)
static aindex_table *
aindex_create(DECL_LD cluster *acp, const sindex_table *ix)
{ size_t n = acp_size(acp);
  size_t i, j;
  aindex_table *ax = calloc(1, sizeof(*ax)+ix->npaths*sizeof(*ax->paths));
  fid_t fid;
  term_t tmp;
  flat_answer fa;
  bool flat;

  if ( !ax )
    return NULL;
  ax->npaths = ix->npaths;
  for(j=0; j<ax->npaths; j++)
  { aindex_path *ap = &ax->paths[j];

    if ( !(ap->prev = malloc(n*sizeof(*ap->prev))) )
      goto error;
    ap->heads = newHTable(16);
    ap->wild  = -1;
    ap->exact = true;
  }

  if ( !(fid = PL_open_foreign_frame()) )
    goto error;
  tmp = PL_new_term_ref();
  for(i=0; i<n; i++)
  { trie_node *an = get_answer_from_cluster(acp, i)->node;

    if ( !an || an->value == 0 )	/* tnot restart or removed */
      continue;
    flat = get_flat_answer(an, &fa);
    if ( !flat && !tbl_unify_answer(an, tmp) )
    { PL_close_foreign_frame(fid);
      goto error;
    }
    for(j=0; j<ax->npaths; j++)
    { aindex_path *ap = &ax->paths[j];
      unsigned key;
      word w;

      switch( flat ? flat_answer_key(&fa, ix->paths[j].path, &key, &w)
		   : answer_key(tmp, ix->paths[j].path, &key, &w) )
      { case AK_KEY:
	  ap->prev[i] = (ssize_t)lookupHTable(ap->heads, key) - 1;
	  updateHTable(ap->heads, key, (table_value_t)i+1);
	  if ( !is_exact_key(w) )
	    ap->exact = false;
	  break;
	case AK_WILD:
	  ap->prev[i] = ap->wild;
	  ap->wild = (ssize_t)i;
	  break;
	default:
	  break;
      }
    }
    if ( !flat )
    { PL_rewind_foreign_frame(fid);
      setVar(*valTermRef(tmp));
    }
  }
  PL_close_foreign_frame(fid);

  return ax;

error:
  aindex_free(ax);
  return NULL;
}

/* Find the first answer for the current suspension.  False if there is
 * none.
 */

static bool
wkl_first_answer(wkl_step_state *state)
{ const suspension *sp = state->suspensions.here;

  state->decided = false;
  if ( state->aindex )
  { for(size_t j=0; j<state->aindex->npaths; j++)
    { const aindex_path *ap = &state->aindex->paths[j];
      unsigned path = state->sindex->paths[j].path;
      unsigned key = suspension_key_at(sp, path);

      if ( key )
      { state->prev    = ap->prev;
	state->at      = (ssize_t)lookupHTable(ap->heads, key) - 1;
	state->at_wild = ap->wild;
	state->decided = ( SP_IS_EXACT(sp) && ap->exact &&
			   sp->keys[1].path == 0 );
	if ( state->at < 0 )
	{ state->at      = state->at_wild;
	  state->at_wild = -1;
	  state->decided = false;
	}
	return state->at >= 0;
      }
    }
  }
  state->prev    = NULL;
  state->at_wild = -1;
  state->at      = (ssize_t)acp_size(state->acp)-1;

  return state->at >= 0;
}

static bool
wkl_next_answer(wkl_step_state *state)
{ if ( state->at < 0 )
    return false;
  if ( state->prev )
  { if ( (state->at = state->prev[state->at]) < 0 )
    { state->at      = state->at_wild;
      state->at_wild = -1;
      state->decided = false;
    }
  } else
  { state->at--;
  }

  return state->at >= 0;
}

/* Move to the next pair.  False if all pairs are done.
 */

static bool
wkl_next_by_suspension(wkl_step_state *state, bool first)
{ bool rc;

  if ( state->suspensions.here < state->suspensions.base )
    return false;
  rc = first ? wkl_first_answer(state) : wkl_next_answer(state);
  while ( !rc )
  { if ( --state->suspensions.here < state->suspensions.base )
      return false;
    rc = wkl_first_answer(state);
  }

  state->answer      = get_answer_from_cluster(state->acp, state->at);
  state->keys_inited = 0;
  return true;
}

/* Prepare for the pairs of an answer and suspension cluster, both non
 * empty.  False if there is nothing to do.
 */

#define wkl_init_pair(state, acp, scp) LDFUNC(wkl_init_pair, state, acp, scp)
static bool
wkl_init_pair(DECL_LD wkl_step_state *state, cluster *acp, cluster *scp)
{ size_t sz_acp = acp_size(acp);
  size_t sz_scp = scp_size(scp);

  state->acp		  = acp;
  state->scp		  = scp;
  state->acp_index        = sz_acp;
  state->answer           = get_answer_from_cluster(acp, sz_acp-1);
  state->suspensions.base = get_suspension_from_cluster(scp, 0);
  state->suspensions.top  = get_suspension_from_cluster(scp, sz_scp-1);
  state->suspensions.here = state->suspensions.top;
  state->keys_inited      = 0;
  state->sindex	          = scp_index(scp, sz_acp);
  state->candidates       = CAND_UNDECIDED;
  state->by_suspension    = false;

  if ( sz_acp > 1 && sz_scp > 1 )
  { if ( state->sindex )
    { if ( sz_acp >= 8 && sz_acp >= sz_scp/4 &&
	   (state->aindex=aindex_create(acp, state->sindex)) )
	state->by_suspension = true;
    } else if ( !state->suspensions.base->instance &&
		!state->suspensions.top->instance )
    { state->by_suspension = true;
    }
    if ( state->by_suspension )
    { state->candidates = CAND_ALL;
      return wkl_next_by_suspension(state, true);
    }
  }

  return true;
}

/* Done with a pair of clusters */

static void
wkl_exit_pair(wkl_step_state *state)
{ aindex_free(state->aindex);
  state->aindex        = NULL;
  state->by_suspension = false;
}

#define advance_wkl_state(state) LDFUNC(advance_wkl_state, state)
static bool
advance_wkl_state(DECL_LD wkl_step_state *state)
{ if ( state->by_suspension )
  { if ( wkl_next_by_suspension(state, false) )
      return true;
    wkl_exit_pair(state);
    goto pair_done;
  }

  if ( !wkl_next_suspension(state) )
  { state->suspensions.here = state->suspensions.top;
    if ( --state->acp_index == 0 )
    { cluster *acp, *scp;

    pair_done:
      /* Merge adjacent suspension clusters */
      if ( (scp=state->scp)->prev && scp->prev->type == CLUSTER_SUSPENSIONS )
      { scp->prev->next = scp->next;
	scp->next->prev = scp->prev;
	merge_suspension_cluster(scp->prev, scp, false);
	seekBuffer(&scp->members, 0, record_t);
	scp->next = state->list->free_clusters;
	state->list->free_clusters = scp;
      }
      state->sindex = NULL;

      /* Merge adjacent answer clusters */
      if ( (acp=state->acp)->next && acp->next->type == CLUSTER_ANSWERS )
      { acp->prev->next = acp->next;
	acp->next->prev = acp->prev;
	merge_answer_clusters(acp->next, acp);
	seekBuffer(&acp->members, 0, answer);
	acp->next = state->list->free_clusters;
	state->list->free_clusters = acp;
      }

      /* If more work, re-initialize.  Skip empty clusters: an answer
       * cluster may be empty after pruning deleted answers (see
       * prune_answers_worklist()).
       */
      while ( (acp=state->list->riac) && (scp=acp->next) )
      { DEBUG(MSG_TABLING_WORK,
	      print_worklist("Next step: ", state->list));
	assert(acp->type == CLUSTER_ANSWERS);
	assert(scp->type == CLUSTER_SUSPENSIONS);
	wkl_swap_clusters(state->list, acp, scp);
	state->acp       = acp;
	state->scp       = scp;

	if ( acp_size(acp) > 0 && scp_size(scp) > 0 )
	{ if ( wkl_init_pair(state, acp, scp) )
	    return true;
	  wkl_exit_pair(state);
	  goto pair_done;
	}
      }

      return false;
    } else
    { state->answer = get_answer_from_cluster(state->acp, state->acp_index-1);
      state->keys_inited = 0;
      state->candidates  = CAND_UNDECIDED;
    }
  }

  return true;
}


static void
free_wkl_state(wkl_step_state *state)
{ worklist *wl = state->list;

  aindex_free(state->aindex);
  wl->executing = false;
  wl->step = NULL;
  freeForeignState(state, sizeof(*state));
  if ( wl->needs_answer_gc )
    prune_answers_worklist(wl);
}


/* An answer that resuming a `forward` suspension adds without condition */

static inline bool
is_forward_answer(trie_node *an)
{ return ( an && an->value &&
	   isoff(an, TN_SECONDARY) &&
	   !answer_is_conditional(an) );
}

/* Add the current answer to the target of the current suspension, whose
 * continuation is empty.  This does the same as resuming it using
 * '$tbl_reset'/6, but without leaving '$tbl_wkl_work'/7.  If we process
 * the clusters by suspension, continue with the next answers that are
 * known to match, restoring the suspension only once.
 *
 * On FWD_OK we are done with the current pair.  On FWD_PENDING the state
 * is at a new pair that must be processed.
 */

#define FWD_ERROR	0		/* exception */
#define FWD_OK		1
#define FWD_PENDING	2
#define FWD_NO		3		/* cannot do this; resume */

/* Get the keys for the target of `map` from the flat answer `an`.  False
 * if the answer is not flat.
 */

static inline bool
forward_keys(const forward_map *map, const trie_node *an, word *keys)
{ word akeys[FORWARD_MAX_ARGS];
  size_t i;

  for(i=map->src_arity; i-- > 0; an = an->parent)
  { word k = an->key;

    if ( !(isAtom(k) || isTaggedInt(k)) || !an->parent )
      return false;
    akeys[i] = k;
  }
  if ( !an->parent || an->parent->parent )	/* must be ret/N below root */
    return false;

  for(i=0; i<map->arity; i++)
  { const forward_arg *a = &map->args[i];

    keys[i] = a->from < 0 ? a->key : akeys[a->from];
  }

  return true;
}

#define is_known_answer(node) \
	( (node)->value == ATOM_trienode && \
	  isoff(node, TN_IDG_DELETED) && \
	  !answer_is_conditional(node) )

#define wkl_forward(state) LDFUNC(wkl_forward, state)
static int
wkl_forward(DECL_LD wkl_step_state *state)
{ const suspension *sp = state->suspensions.here;
  int rc = FWD_ERROR;
  fid_t outer = 0, fid = 0;
  term_t dep = 0, srcskel = 0, skel = 0, delays = 0;
  const forward_map *map = SP_MAP(sp);
  worklist *wl = NULL;

  if ( map )
  { bool stale = false;
    wl = word_worklist(map->target, &stale);
  }

  for(;;)
  { trie_node *an = state->answer->node;
    trie_node *node = NULL;
    word keys[FORWARD_MAX_ARGS];
    int irc = false;
    bool have_node;

    LD->statistics.inferences++;
    have_node = ( wl && map && isoff(wl->table, TRIE_ISMAP) &&
		  forward_keys(map, an, keys) );
    if ( have_node )
    { irc = trie_insert_keys(wl->table, &node, map->functor,
			     map->arity, keys);
      if ( irc == true && is_known_answer(node) )
	goto next;
    }

    if ( !dep )				/* restore the suspension */
    { Word dp;
      Functor f;
      term_t target;

      if ( !(outer=PL_open_foreign_frame()) ||
	   !(dep=PL_new_term_refs(5)) ||
	   !PL_recorded(sp->term, dep) )
	goto out;
      srcskel = dep+1;
      skel    = dep+2;
      target  = dep+3;
      delays  = dep+4;

      dp = valTermRef(dep);
      deRef(dp);
      f = valueTerm(*dp);
      *valTermRef(srcskel) = linkValI(&f->arguments[0]);
      *valTermRef(skel)    = linkValI(&f->arguments[2]);
      *valTermRef(target)  = linkValI(&f->arguments[3]);
      *valTermRef(delays)  = linkValI(&f->arguments[4]);

      if ( !get_worklist(target, &wl) )
	goto out;
      if ( ison(wl->table, TRIE_ISMAP) )
      { rc = FWD_NO;
	goto out;
      }
      if ( !(fid=PL_open_foreign_frame()) )
	goto out;
    }

    if ( unify_trie_term(an, NULL, srcskel) )
    { if ( !have_node )
	irc = trie_insert_flat(wl->table, &node, valTermRef(skel));
      if ( !(irc == true && is_known_answer(node)) )
      { if ( !set_idg_current(wl->table) )
	  goto out;
	tbl_add_answer_found(wl, skel, delays, irc, node);
      }
    }
    if ( PL_exception(0) )
      goto out;
    PL_rewind_foreign_frame(fid);

  next:
    if ( unlikely(is_signalled()) && PL_handle_signals() < 0 )
      goto out;

    if ( !state->by_suspension ||
	 !(state->decided || !sp->instance) ||
	 !wkl_next_answer(state) )
    { rc = FWD_OK;
      break;
    }
    state->answer      = get_answer_from_cluster(state->acp, state->at);
    state->keys_inited = 0;
    if ( !(state->decided || !sp->instance) ||
	 !is_forward_answer(state->answer->node) )
    { rc = FWD_PENDING;
      break;
    }
  }

out:
  if ( fid )
    PL_close_foreign_frame(fid);
  if ( outer )
  { if ( rc == FWD_ERROR )
      PL_close_foreign_frame(outer);
    else
      PL_discard_foreign_frame(outer);
  }

  return rc;
}


/* Sharing the continuation.  Normally '$tbl_wkl_work'/7 creates a fresh
 * copy of the suspension for each answer.  If there are more answers for
 * the current suspension it leaves the source skeleton unbound and binds
 * `More`.  Next, '$tbl_wkl_answer'/3 enumerates the answers by unifying
 * the skeleton, such that backtracking preserves the copy.  This only
 * deals with unconditional answers that are known to match and without
 * attributed variables.  If the next answer is not one of these,
 * '$tbl_wkl_answer'/3 leaves the state at this answer and
 * '$tbl_wkl_work'/7 proceeds from there.
 */

#define SHARE_NO	0	/* not sharing */
#define SHARE_BUSY	1	/* '$tbl_wkl_answer'/3 is to be called */
#define SHARE_DONE	2	/* did all answers for the suspension */
#define SHARE_NEXT	3	/* state is at an unprocessed answer */

/* True if the current suspension gets another answer */

static inline bool
wkl_has_more_answers(const wkl_step_state *state)
{ const suspension *sp = state->suspensions.here;

  if ( state->by_suspension )
  { return ( (state->decided || !sp->instance) &&
	     (state->prev ? state->prev[state->at] >= 0 : state->at > 0) );
  }

  return ( state->suspensions.base == state->suspensions.top &&
	   !sp->instance &&
	   state->acp_index > 1 );
}

static bool
wkl_next_shared_answer(wkl_step_state *state)
{ if ( !wkl_has_more_answers(state) )
    return false;

  if ( state->by_suspension )
  { wkl_next_answer(state);
    state->answer = get_answer_from_cluster(state->acp, state->at);
  } else
  { state->acp_index--;
    state->answer = get_answer_from_cluster(state->acp, state->acp_index-1);
    state->candidates = CAND_ALL;
  }
  state->keys_inited = 0;

  return true;
}

/* Unify a0+1... with the current suspension, leaving the source skeleton
 * in a0 unbound.  Returns false without an exception if the suspension
 * has attributed variables.
 */

#define share_suspension(state, a0) LDFUNC(share_suspension, state, a0)
static bool
share_suspension(DECL_LD wkl_step_state *state, term_t a0)
{ Word attvars = LD->attvar.attvars;
  term_t susp;
  Word dp;
  Functor f;

  if ( !(susp=PL_new_term_ref()) ||
       !PL_recorded(state->suspensions.here->term, susp) ||
       LD->attvar.attvars != attvars ||
       !ensureStackSpace(10, 6) )
    return false;

  dp = valTermRef(susp);
  deRef(dp);
  f = valueTerm(*dp);
  for(int i=0; i<5; i++)
    unify_arg_term(a0+i, &f->arguments[i]);

  return PL_unify_atom(a0+5, ATOM_true);
}

/** '$tbl_wkl_answer'(+Worklist, -Answer, +TargetWorklist) is nondet.
 *
 * Unify Answer with the answers for the suspension that was made
 * available by '$tbl_wkl_work'/7 if this binds `More`.
 * This is normally called by '$tbl_reset'/6 from the environments of the
 * continuation (see I_RESET).  It is pruned if an answer completes the
 * target table.
 */

static
PRED_IMPL("$tbl_wkl_answer", 3, tbl_wkl_answer, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  wkl_step_state *state;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { worklist *wl;

      if ( !get_worklist(A1, &wl) )
	return false;
      state = wl->step;
      if ( !state || state->sharing != SHARE_BUSY )
	return PL_error(NULL, 0, "no shared suspension",
			ERR_PERMISSION, ATOM_access, ATOM_worklist, A1);
      break;
    }
    case FRG_REDO:
      state = CTX_PTR;
      break;
    default:				/* '$tbl_wkl_work'/7 cleans up */
      state = CTX_PTR;
      state->sharing = SHARE_NEXT;	/* state is at the next answer */
      return true;
  }

  if ( !tbl_unify_answer(state->answer->node, A2) ||
       !idg_set_current_wl(A3) )
    return false;

  if ( !wkl_next_shared_answer(state) )
  { state->sharing = SHARE_DONE;
    return true;
  }
  if ( !is_forward_answer(state->answer->node) ||
       unlikely(LD->tabling.links != NULL) )
  { state->sharing = SHARE_NEXT;
    return true;
  }

  ForeignRedoPtr(state);
}


/* Initialize the keys to match the suspensions from a flat answer */

static void
wkl_init_flat_keys(wkl_step_state *state, const flat_answer *fa)
{ state->keys_exact = true;		/* atoms and small integers */
  for(size_t i=0; i<fa->arity; i++)
  { state->keys[i].key = (unsigned int)index_of_word(fa->args[i]);
    if ( !is_exact_key(fa->args[i]) )
      state->keys_exact = false;
  }
  state->keys_inited = true;
}


/**
 * '$tbl_wkl_work'(+WorkList,
 *		   -Answer,
 *		   -Continuation, -TargetSkeleton, -TargetWorklist,
 *		   -Delays, -More)
 *
 * If More is unbound, Answer is the answer.  Otherwise Answer is to be
 * enumerated using '$tbl_wkl_answer'/3.
 *
 * Time: each answer of the answer cluster meets every suspension of the
 * suspension cluster, or, if that cluster is indexed, per index path the
 * suspensions under it with the answer's key there, or all those under
 * it if the answer leaves the path unbound, and the suspensions no path
 * keys, at O(paths) each.
 */

static
PRED_IMPL("$tbl_wkl_work", 7, tbl_wkl_work, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  wkl_step_state *state;
  trie_node *can = NULL;
  flat_answer fa;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { worklist *wl;

      if ( get_worklist(A1, &wl) )
      { cluster *acp, *scp;

	while ( (acp=wl->riac) && (scp=acp->next) )
	{ size_t sz_acp = acp_size(acp);
	  size_t sz_scp = scp_size(scp);

	  wkl_swap_clusters(wl, acp, scp);

	  if ( sz_acp > 0 && sz_scp > 0 )	/* else empty, e.g., pruned */
	  { DEBUG(MSG_TABLING_WORK,
		  print_worklist("First step: ", wl));
	    state = allocForeignState(sizeof(*state));
	    state->list   = wl;
	    state->aindex = NULL;
	    state->link   = 0;
	    state->sharing = SHARE_NO;
	    wl->executing = true;
	    wl->step	  = state;

	    if ( wkl_init_pair(state, acp, scp) ||
		 advance_wkl_state(state) )
	      goto work;
	    free_wkl_state(state);
	    return false;
	  }
	}
      }

      return false;
    }
    case FRG_REDO:
      state = CTX_PTR;
      if ( state->link )
      { unlink_work(state->link);
	state->link = 0;
      }
      if ( state->sharing != SHARE_NO )
      { bool next = (state->sharing == SHARE_NEXT);

	state->sharing = SHARE_NO;
	if ( !next && !advance_wkl_state(state) )
	{ free_wkl_state(state);
	  return false;
	}
      }
      break;
    case FRG_CUTTED:
      state = CTX_PTR;
      free_wkl_state(state);
      return true;
    default:
      assert(0);
      return false;
  }

work:
  Mark(fli_context->mark);

  do
  { const suspension *sp;
    term_t susp;
    trie_node *an;

  again:
    an = state->answer->node;

    /* Ignore (1) removed answer due to simplification
     *        (2) dummy restart for delayed negation,
     *        (3) conditional answer for tnot
     */

    if ( (an != NULL && an->value == 0) )	/* removed answer */
    { if ( state->by_suspension )
	continue;
      state->suspensions.here = state->suspensions.base;/* skip all suspensions */
      state->candidates = CAND_ALL;
      continue;
    }

    /* An indexed suspension cluster offers a new answer only to its
     * candidates, from the top down as the scan does.
     */
    if ( state->candidates == CAND_UNDECIDED )
    { state->candidates = CAND_ALL;
      if ( state->sindex && an )
      { ssize_t i;

	bool flat = ( can != an && get_flat_answer(an, &fa) );
	if ( flat )
	{ wkl_init_flat_keys(state, &fa);
	} else if ( can != an )
	{ if ( can )
	    Undo(fli_context->mark);
	  if ( !tbl_unify_answer(an, A2) )
	    break;				/* resource error */
	  can = an;
	}
	if ( (i=sindex_candidates(state->sindex, A2, flat ? &fa : NULL)) < 0 )
	{ state->suspensions.here = state->suspensions.base; /* none */
	  continue;
	}
	state->suspensions.here = state->suspensions.base + i;
	state->candidates = CAND_KEYED;
      }
    }

    sp = state->suspensions.here;

    if ( (an == NULL && !IS_TNOT(sp->term)) ||
	 (an != NULL && IS_TNOT(sp->term) && answer_is_conditional(an)) )
      continue;

    /* We got an answer we want to pass the suspension cluster.  A2
     * is unified with it if we need it to filter the suspensions.
     * Otherwise unify_dependency() unifies the answer directly into
     * the source skeleton of the suspension.
     */

    /* WFS: need to add a positive node to the delay list if `an`
     * is conditional.  The positive node contains the variant
     * we continue and `an`, but is _independant_ from the
     * condition on `an`.
     */

    /* Call subsumption: filter out suspensions for which the
     * answer does not unify with the answer skeleton for the
     * subsumed table.  Note that this implies that we often
     * hold the same answer (an) against multiple suspensions
     * and therefore we avoid unifying A2 with `an` multiple
     * times.  This block may (1) just be traversed without
     * side effects, (2) `break` on resource errors or
     * (3) `continue`, calling advance_wkl_state() to skip
     * if this suspension is not applicable to this answer
     * instance.
     */

    if ( sp->instance && an && !state->decided )
    { int rc;

/* Make A2 hold the answer unless it does so already */
#define NEED_ANSWER() \
	do \
	{ if ( can != an ) \
	  { if ( can ) \
	      Undo(fli_context->mark); \
	    can = NULL; \
	    if ( !tbl_unify_answer(an, A2) ) \
	      goto out_fail;			/* resource error */ \
	    can = an; \
	  } \
	} while(0)

      if ( !state->keys_inited && can != an && get_flat_answer(an, &fa) )
	wkl_init_flat_keys(state, &fa);

      if ( !state->keys_inited )
      { NEED_ANSWER();
	Word p = valTermRef(A2);
	Functor f;
	size_t arity, i;

	deRef(p);
	assert(isTerm(*p));
	f = valueTerm(*p);
	arity = arityFunctor(f->definition);

	if ( arity > SINDEX_MAX )
	  arity = SINDEX_MAX;

	state->keys_exact = (arity < SINDEX_MAX);
	for(i=0; i<arity; i++)
	{ word w = f->arguments[i];

	  state->keys[i].key = (unsigned int)index_of_word(w);
	  if ( !is_exact_key(w) )
	    state->keys_exact = false;
	}

	state->keys_inited = true;
      }

      const sindex_key *skeys = state->keys;
      skeys--;					/* key args are one based */

      for(;;)
      { if ( !SP_IS_EXACT(sp) )			/* may need deeper keys */
	  NEED_ANSWER();
	if ( unlikely((suspension_matches_index(sp, skeys, A2))) )
	{ if ( SP_IS_EXACT(sp) && state->keys_exact )
	    goto match;
	  NEED_ANSWER();
	  rc = suspension_matches(A2, sp);

	  if ( rc == true )  goto match;
	  if ( rc != false ) goto out_fail;
	}

	if ( state->by_suspension )
	  goto next;
	if ( likely(wkl_next_suspension(state)) )
	{ sp = state->suspensions.here;
	  if ( unlikely(!sp->instance) )
	    goto match;
	} else
	{ goto next;
	}
      }
    }

    /* Found real work to do.  If we get here we can only fail due to
     * resource errors.  Normally we succeed with or without a choice
     * point.
     */

  match:
    if ( SP_IS_FORWARD(sp) && is_forward_answer(an) &&
	 likely(LD->tabling.links == NULL) )
    { if ( can )
      { Undo(fli_context->mark);
	can = NULL;
      }
      switch( wkl_forward(state) )
      { case FWD_OK:
	  goto next;
	case FWD_PENDING:
	  goto again;
	case FWD_NO:
	  break;
	default:
	  goto out_fail;
      }
    }

    if ( can && can != an )			/* A2 holds another answer */
    { Undo(fli_context->mark);
      can = NULL;
    }
    if ( !can && is_forward_answer(an) && !IS_TNOT(sp->term) &&
	 wkl_has_more_answers(state) && likely(LD->tabling.links == NULL) )
    { if ( share_suspension(state, A2) )
      { state->sharing = SHARE_BUSY;
	ForeignRedoPtr(state);
      }
      if ( PL_exception(0) )
	break;
      Undo(fli_context->mark);
    }
    { Word attvars = LD->attvar.attvars;

      if ( !( (susp=PL_new_term_ref()) &&
	      PL_recorded(UNTNOT(sp->term), susp) ) )
	break;			/* resource errors */
				/* the skeleton has constraints: unify */
      if ( LD->attvar.attvars != attvars && can != an )
      { if ( !tbl_unify_answer(an, A2) )
	  break;
	can = an;
      }
				/* unifies A4..A8 */
      if ( !unify_dependency(A2, susp, state->list, an, can == an) )
	break;			/* resource errors */
      if ( unlikely(LD->tabling.links != NULL) &&
	   !(state->link=link_work(state->list, sp, an, A2, A5)) )
	break;			/* resource errors */
    }

    DEBUG(MSG_TABLING_WORK,
	  { Sdprintf("Work: %d %d\n\t",
		     (int)state->acp_index,
		     (int)(state->suspensions.here - state->suspensions.base));
	    PL_write_term(Serror, A2, 1200, PL_WRT_NEWLINE);
	    Sdprintf("\t");
	    PL_write_term(Serror, susp, 1200, PL_WRT_NEWLINE);
	  });

    if ( advance_wkl_state(state) )
    { prefetch_suspension(state->suspensions.here);
      ForeignRedoPtr(state);
    } else
    { free_wkl_state(state);
      return true;
    }
  next:
    ;
  } while ( advance_wkl_state(state) );

out_fail:
  free_wkl_state(state);
  return false;
}


/** '$tbl_variant_table'(+Closure, +Variant, -Trie, -Status,
 *			 -Skeleton, -IsMono) is det.
 *
 * Retrieve the table for Variant. Status is one of
 *
 *   - `fresh` if the table is new
 *   - `complete` if the table is completed
 *   - A worklist pointer
 *
 * If the table is fresh, private and has no IDG node, Trie is left
 * unbound to avoid creating a symbol for it.
 */

#define tbl_variant_table(closure, variant, Trie, abstract,	    \
			  status, ret, is_monotonic, flags)	    \
	LDFUNC(tbl_variant_table, closure, variant, Trie, abstract, \
	       status, ret, is_monotonic, flags)

static bool
tbl_variant_table(DECL_LD term_t closure, term_t variant, term_t Trie,
		  term_t abstract, term_t status, term_t ret,
		  term_t is_monotonic, int flags)
{ trie *atrie;
  Definition def = NULL;
  atom_t clref = 0;

  if ( !get_closure_predicate(closure, &def) )
  { Procedure proc;			/* e.g., start_tabling(0, ...) */

    if ( !get_procedure(variant, &proc, 0, GP_RESOLVE|GP_EXISTENCE_ERROR) )
      return false;
    def = proc->definition;
  }

  if ( !tbl_sync_point(def) )
    return false;
					/* moded tabling needs the trie */
  if ( (atrie=get_answer_table(def, variant, ret,
			       (flags&AT_MODED) ? NULL : &clref, flags)) )
  { if ( !idg_init_variant(atrie, def, variant)  ||
	 !idg_add_edge(atrie, NULL) )
      return false;

    if ( is_monotonic &&
	 def->tabling && ison(def->tabling, TP_MONOTONIC) &&
	 ( LD->tabling.in_assert_propagation ||
	   inner_is_monotonic() ) )
    { assert(ison(environment_frame, FR_INRESET));
      if ( !PL_unify_bool(is_monotonic, true) )
	return false;
      clref = 0;		/* the monotonic dependency needs the trie */
    }

    if ( clref )
    { TRIE_STAT_INC(atrie, gen_call);
      return ( PL_unify_atomic(Trie, clref) &&
	       PL_unify_atomic(status, ATOM_complete) );
    } else
    { if ( !unify_table_status(status, atrie, def, true) )
	return false;
      if ( (flags&AT_NOHANDLE) &&
	   !atrie->data.IDG &&
	   PL_is_functor(status, FUNCTOR_fresh2) )
	return true;
      return PL_unify_atomic(Trie, trie_symbol(atrie));
    }
  }

  return false;
}

static
PRED_IMPL("$tbl_variant_table", 6, tbl_variant_table, 0)
{ PRED_LD

  bool rc = tbl_variant_table(A1, A2, A3, 0, A4, A5, A6,
			      AT_CREATE|AT_NOHANDLE);
  DEBUG(CHK_SECURE, checkStacks(NULL));
  return rc;
}


/** '$tbl_abstract_table'(+Closure, :Wrapper, -Trie,
			  -Abstract, -Status, -Skeleton)

Abstract is one of `0` or a generalization of Wrapper
*/

static
PRED_IMPL("$tbl_abstract_table", 6, tbl_abstract_table, 0)
{ PRED_LD

  return tbl_variant_table(A1, A2, A3, A4, A5, A6, 0,
			   AT_CREATE|AT_ABSTRACT);
}


static
PRED_IMPL("$tbl_moded_variant_table", 6, tbl_moded_variant_table, 0)
{ PRED_LD

  return tbl_variant_table(A1, A2, A3, 0, A4, A5, A6,
			   AT_CREATE|AT_MODED);
}


static
PRED_IMPL("$tbl_existing_variant_table", 5, tbl_existing_variant_table, 0)
{ PRED_LD
  trie *trie;
  Definition def = NULL;
  atom_t clref = 0;

  get_closure_predicate(A1, &def);
  if ( def && !tbl_sync_point(def) )
    return false;

  if ( (trie=get_answer_table(def, A2, A5, &clref, AT_NOFRESH)) )
  { return ( PL_unify_atomic(A3, trie_symbol(trie)) &&
	     unify_table_status(A4, trie, def, true) );
  }

  return false;
}


static
PRED_IMPL("$tbl_local_variant_table", 1, tbl_local_variant_table, 0)
{ PRED_LD
  trie *trie = LD->tabling.variant_table;

  if ( trie )
    return PL_unify_atomic(A1, trie_symbol(trie));

  return false;
}


static
PRED_IMPL("$tbl_global_variant_table", 1, tbl_global_variant_table, 0)
{
#ifdef O_PLMT
  PRED_LD
  trie *trie = GD->tabling.variant_table;

  if ( trie )
    return PL_unify_atomic(A1, trie_symbol(trie));
#endif

  return false;
}


/** '$tbl_variant_table'(?Table) is nondet.
 *
 *  True when Table is a variant table. If there is both a local and
 *  global table it first returns the local one and then the global one.
 *  '$tbl_local_variant_table'/1 and '$tbl_global_variant_table'/1 fetch
 *  a specific table.
 *
 *  This predicate is in C to make it easy to be deterministic in case
 *  there is no global table.
 */

/** '$tbl_more_general_tables'(:Wrapper, -Tries) is semidet.
 *
 * Tries is a list of the  tables of Wrapper's predicate that are more
 * general than Wrapper, the most specific first.  Fails if this cannot
 * be decided by variant lookups (see sub_pattern()): Wrapper is not
 * flat, its predicate uses variant tabling, for which no patterns are
 * recorded, or its predicate has a table sub_patterns does not
 * describe.  The caller must then walk the variant trie.
 */

typedef struct sub_candidate
{ unsigned int	bound;			/* # bound arguments */
  const uint64_t *mask;			/* mask of the candidate table */
} sub_candidate;

/* True if all bits of mask are in callmask */

static inline bool
sub_mask_subsumes(const uint64_t *mask, const uint64_t *callmask,
		  size_t nwords)
{ for(size_t i=0; i<nwords; i++)
  { if ( mask[i] & ~callmask[i] )
      return false;
  }
  return true;
}

static int
cmp_sub_candidates(const void *p1, const void *p2)
{ const sub_candidate *c1 = p1;
  const sub_candidate *c2 = p2;

  return c1->bound < c2->bound ? 1 : c1->bound > c2->bound ? -1 : 0;
}

static
PRED_IMPL("$tbl_more_general_tables", 2, tbl_more_general_tables, 0)
{ PRED_LD
  Procedure proc;
  Definition def;
  table_props *tp;
  size_t arity, nwords;
  Module m = NULL;
  Word p, argv;
  uint64_t *callmask;
  trie *variants;
  tmp_buffer mb, cands, found;
  uint64_t wmasks[64];			/* masks from sub_patterns.bits */
  bool rc = false;

  if ( !get_procedure(A1, &proc, 0, GP_RESOLVE) )
    return false;
  def = proc->definition;
  if ( !(tp=def->tabling) || tp->sub_unknown ||
       ison(tp, TP_VARIANT) )		/* patterns are not recorded */
    return false;
  arity = def->functor->arity;
  nwords = SUB_MASK_WORDS(arity);
  p = stripModule(valTermRef(A1), &m, SM_NOCREATE);
  deRef(p);
  if ( arity > 0 ? !hasFunctor(*p, def->functor->functor)
		 : *p != def->functor->name )
    return false;
  argv = arity > 0 ? argTermP(*p, 0) : NULL;

  initBuffer(&mb);
  initBuffer(&cands);
  initBuffer(&found);
  callmask = allocFromBuffer(&mb, nwords*sizeof(uint64_t));
  if ( sub_pattern(argv, arity, callmask) != SUB_FLAT )
    goto out;

#ifdef O_PLMT
  variants = tbl_use_shared(tp) ? GD->tabling.variant_table
				: LD->tabling.variant_table;
#else
  variants = LD->tabling.variant_table;
#endif

  if ( variants )
  { switch(tp->sub_type)
    { case SUB_PATTERNS_NONE:
	break;
      case SUB_PATTERNS_WORD:
      { uint64_t bits = tp->sub_patterns.bits;
	size_t nw = 0;

	while ( bits )
	{ uint64_t s = LSB64(bits);
	  bits &= bits-1;

	  if ( !(s & ~callmask[0]) )
	  { sub_candidate c = { POPCOUNT64(s), &wmasks[nw] };

	    wmasks[nw++] = s;
	    addBuffer(&cands, c, sub_candidate);
	  }
	}
	break;
      }
      case SUB_PATTERNS_LIST:
      { for(sub_pattern_node *n = tp->sub_patterns.list; n; n = n->next)
	{ if ( sub_mask_subsumes(n->mask, callmask, nwords) )
	  { sub_candidate c = { n->bound, n->mask };

	    addBuffer(&cands, c, sub_candidate);
	  }
	}
	break;
      }
    }
  }

  size_t ncands = entriesBuffer(&cands, sub_candidate);

  if ( ncands > 0 )
  { sub_candidate *cv = baseBuffer(&cands, sub_candidate);
    trie_node *start = NULL;
    tmp_buffer vars, gargs;
    Word gargv;

    if ( ncands > 1 )
      qsort(cv, ncands, sizeof(*cv), cmp_sub_candidates);

    initBuffer(&vars);
    initBuffer(&gargs);
    gargv = allocFromBuffer(&gargs, arity*sizeof(word));
    for(size_t i=0; i<ncands; i++)
    { trie_node *node;

      for(size_t a=0; a<arity; a++)	/* other args are fresh variables */
      { Word ap = &argv[a];

	deRef(ap);
	gargv[a] = SUB_MASK_BIT(cv[i].mask, a) ? *ap : 0;
      }
      emptyBuffer(&vars, (size_t)-1);
      if ( trie_lookup_flat(variants, &start, &node, def, gargv,
			    &vars) == true &&
	   node->value )
	addBuffer(&found, value_trie(node->value), trie*);
    }
    discardBuffer(&gargs);
    discardBuffer(&vars);
  }

  term_t tail = PL_copy_term_ref(A2);
  term_t head = PL_new_term_ref();
  size_t nfound = entriesBuffer(&found, trie*);
  trie **fv = baseBuffer(&found, trie*);

  rc = true;
  for(size_t i=0; rc && i<nfound; i++)
  { rc = ( PL_unify_list(tail, head, tail) &&
	   PL_unify_atomic(head, trie_symbol(fv[i])) );
  }
  rc = rc && PL_unify_nil(tail);

out:
  discardBuffer(&found);
  discardBuffer(&cands);
  discardBuffer(&mb);
  return rc;
}


/** '$tbl_subsumed_table'(+Closure, :Wrapper, -Trie, -Status,
 *			  -Skeleton) is semidet.
 *
 * Handle the common case for a call to a predicate that uses call
 * subsumption: the call is flat, there is no table for it and there is a
 * more general table that is complete or being evaluated by us.  Trie is
 * this table, Status is `complete` or a worklist and Skeleton is the
 * instance of the return skeleton of Trie for Wrapper.  As with
 * '$tbl_consumer_status'/4 and '$idg_add_edge'/1, merges the component
 * of an incomplete table and adds the IDG edge.
 *
 * Fails without side effects in all other cases, notably if there is a
 * variant table or the predicate is shared, incremental or monotonic.
 * See start_subsumptive_tabling/3.
 *
 * Time: a variant lookup per matching pattern of the predicate's tables.
 */

static
PRED_IMPL("$tbl_subsumed_table", 5, tbl_subsumed_table, 0)
{ PRED_LD
  Definition def = NULL;
  table_props *tp;
  size_t arity;
  Module m = NULL;
  Word p, argv;
  uint64_t callmask[1];
  trie *variants = LD->tabling.variant_table;
  trie *best = NULL;
  uint64_t best_mask = 0;
  bool best_complete = false;
  trie_node *start = NULL;
  tmp_buffer vars;

  if ( !variants ||
       !get_closure_predicate(A1, &def) ||
       !(tp=def->tabling) ||
       tp->sub_unknown ||
       tp->sub_type != SUB_PATTERNS_WORD ||
       ison(tp, TP_VARIANT|TP_INCREMENTAL|TP_MONOTONIC) )
    return false;
#ifdef O_PLMT
  if ( tbl_use_shared(tp) )
    return false;
#endif

  arity = def->functor->arity;
  p = stripModule(valTermRef(A2), &m, SM_NOCREATE);
  deRef(p);
  if ( arity == 0 || !hasFunctor(*p, def->functor->functor) )
    return false;
  argv = argTermP(*p, 0);
  if ( sub_pattern(argv, arity, callmask) != SUB_FLAT )
    return false;

  initBuffer(&vars);
  for(uint64_t bits = tp->sub_patterns.bits; bits; bits &= bits-1)
  { uint64_t mask = LSB64(bits);
    word gargv[SUB_PATTERN_WORD_ARITY];
    trie_node *node;
    trie *atrie;
    bool complete;

    if ( (mask & ~callmask[0]) )
      continue;
    for(size_t a=0; a<arity; a++)	/* other args are fresh variables */
    { if ( (mask & ((uint64_t)1<<a)) )
      { Word ap = &argv[a];

	deRef(ap);
	gargv[a] = *ap;
      } else
      { gargv[a] = 0;
      }
    }
    emptyBuffer(&vars, (size_t)-1);
    if ( trie_lookup_flat(variants, &start, &node, def, gargv,
			  &vars) != true ||
	 !node->value )
      continue;
    atrie = value_trie(node->value);
    if ( table_is_fresh(atrie) )
      continue;
    if ( mask == callmask[0] ||		/* variant */
	 atrie->data.IDG )
    { best = NULL;
      break;
    }
    complete = ison(atrie, TRIE_COMPLETE);
    if ( !complete &&
	 !(WL_IS_WORKLIST(atrie->data.worklist) &&
	   atrie->data.worklist->owner == LD) )
    { best = NULL;
      break;
    }
    if ( !best ||
	 (complete && !best_complete) ||
	 (complete == best_complete &&
	  POPCOUNT64(mask) > POPCOUNT64(best_mask)) )
    { best          = atrie;
      best_mask     = mask;
      best_complete = complete;
    }
  }
  discardBuffer(&vars);

  if ( best )
  { size_t rarity = arity-POPCOUNT64(best_mask);
    term_t skel = PL_new_term_ref();
    trie *ctrie;
    Word r;

    if ( !hasGlobalSpace(rarity+1) )
    { int rc;

      if ( (rc=ensureGlobalSpace(rarity+1, ALLOW_GC)) != true )
	return raiseStackOverflow(rc);
      p = stripModule(valTermRef(A2), &m, SM_NOCREATE);
      deRef(p);
      argv = argTermP(*p, 0);
    }
    r = allocGlobalNoShift(rarity+1);
    *valTermRef(skel) = consCompound(r);
    *r++ = ret_functor(rarity);
    for(size_t a=0; a<arity; a++)
    { if ( !(best_mask & ((uint64_t)1<<a)) )
	*r++ = linkValI(&argv[a]);
    }

    if ( (ctrie=idg_current()) && ctrie->data.IDG &&
	 !idg_add_edge(best, ctrie) )
      return false;
    if ( !best_complete && !merge_consumer_component(best->data.worklist) )
      return false;

    return ( PL_unify_atomic(A3, trie_symbol(best)) &&
	     (best_complete ? PL_unify_atom(A4, ATOM_complete)
			    : unify_worklist(A4, best->data.worklist)) &&
	     PL_unify(A5, skel) );
  }

  return false;
}


#ifdef O_PLMT
#define enum_variant_tables(t, shared, ctx) \
	LDFUNC(enum_variant_tables, t, shared, ctx)
static foreign_t
enum_variant_tables(DECL_LD term_t t, bool shared, control_t PL__ctx)
{ trie *trie;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
      if ( (trie=LD->tabling.variant_table) )
      { if ( PL_unify_atomic(t, trie_symbol(trie)) )
	{ if ( shared && GD->tabling.variant_table )
	    ForeignRedoInt(1);
	  else
	    return true;
	}
      }
    /*FALLTHROUGH*/
    case FRG_REDO:
      if ( shared && (trie=GD->tabling.variant_table) )
	return PL_unify_atomic(t, trie_symbol(trie));
      return false;
    case FRG_CUTTED:
      return true;
	default:
      assert(0);
      return false;
  }
}

static
PRED_IMPL("$tbl_variant_table", 1, tbl_variant_table, PL_FA_NONDETERMINISTIC)
{ PRED_LD

  return enum_variant_tables(A1, true, PL__ctx);
}

/** '$tbl_update_variant_table'(-VariantTable) is nondet.
 *
 * Enumerate the variant tables that must be updated by an update of a
 * dynamic predicate.  This is as '$tbl_variant_table'/1, but excludes
 * the shared variant table inside a transaction: other threads cannot
 * see the update yet.  The shared tables are updated at the commit.
 * See tbl_commit_shared().
 */

static
PRED_IMPL("$tbl_update_variant_table", 1, tbl_update_variant_table,
	  PL_FA_NONDETERMINISTIC)
{ PRED_LD

  return enum_variant_tables(A1, !LD->transaction.generation, PL__ctx);
}
#endif

/** '$tbl_table_status'(+Trie, -Status)
 *
 * Get the status of an answer table.
 */

static
PRED_IMPL("$tbl_table_status", 2, tbl_table_status, 0)
{ PRED_LD
  trie *trie;

  return ( get_trie(A1, &trie) &&
	   unify_table_status(A2, trie, NULL, false)
	 );
}


/** '$tbl_table_status'(+Trie, -Status, -Wrapper, -Skeleton)
 *
 * Get the status of Trie as well as its wrapper and Skeleton.
 */

static
PRED_IMPL("$tbl_table_status", 4, tbl_table_status, 0)
{ PRED_LD
  trie *trie;
  term_t wv = PL_new_term_ref();

  return ( get_trie(A1, &trie) &&
	   unify_table_status(A2, trie, NULL, false) &&
	   unify_skeleton(trie, wv, A4) &&
	   PL_unify(A3, wv)
	 );
}


/** '$tbl_consumer_status'(+Trie, -Status, -Wrapper, -Skeleton)
 *
 * As '$tbl_table_status'/4, for a call that will consume the answers of
 * Trie, a more general table  (call subsumption).  If Trie is incomplete
 * and belongs to another component, that component is merged with the
 * current one as for a variant call.  If Trie is a shared table that
 * another thread is completing, we wait for it as for a variant call.
 * Status is then `complete`, `invalid` or, if the other thread abandoned
 * the table, `fresh`.
 */

static
PRED_IMPL("$tbl_consumer_status", 4, tbl_consumer_status, 0)
{ PRED_LD
  trie *trie;
  term_t wv = PL_new_term_ref();

  if ( get_trie(A1, &trie) )
  { worklist *wl;

#ifdef O_PLMT
    if ( ison(trie, TRIE_ISSHARED) && isoff(trie, TRIE_COMPLETE) )
    { int mytid = PL_thread_self();

      if ( trie->tid && trie->tid != mytid )
      { bool ok;

	LOCK_SHARED_TABLE(trie);
	ok = ( !trie->tid || trie->tid == mytid ||
	       wait_for_table_owner(trie, mytid) );
	UNLOCK_SHARED_TABLE(trie);
	if ( !ok )
	  return false;
      }
    }
#endif

    wl = trie->data.worklist;

    if ( isoff(trie, TRIE_COMPLETE) && WL_IS_WORKLIST(wl) &&
	 wl->owner == LD && !merge_consumer_component(wl) )
      return false;

    return ( unify_table_status(A2, trie, NULL, false) &&
	     unify_skeleton(trie, wv, A4) &&
	     PL_unify(A3, wv) );
  }

  return false;
}


/** '$tbl_table_pi'(+ATrie, -PredicateIndicator)
 *
 * Get the predicate indicator that is associated with an answer trie.
 * This is used for e.g., abstracting the IDG to predicates.
 */

static
PRED_IMPL("$tbl_table_pi", 2, tbl_table_pi, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { term_t av = PL_new_term_refs(3);
    term_t wrapper = av+0;
    term_t module  = av+1;
    term_t head	   = av+2;

    if ( unify_trie_term(atrie->data.variant, NULL, wrapper) )
    { atom_t name;
      size_t arity;

      assert(PL_is_functor(wrapper, FUNCTOR_colon2));
      _PL_get_arg(1, wrapper, module);
      _PL_get_arg(2, wrapper, head);
      if ( PL_get_name_arity(head, &name, &arity) )
      { return PL_unify_term(A2, PL_FUNCTOR, FUNCTOR_colon2,
				   PL_TERM, module,
				   PL_FUNCTOR, FUNCTOR_divide2,
				     PL_ATOM, name,
				     PL_INTPTR, (intptr_t)arity);
      }
    }
  }

  return false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Finish re-evaluation of a component by  running reeval_complete() on all
re-evaluated answer tables. Typically either none   of the answer tables
is a re-evaluated one or all are.  In   some  cases though, there may be
some non-reevaluated tables, either because the   table was abolished or
because a new table gets involved into the SCC.

We could maintain a flag on the   SCC telling re-evaluated tables may be
involved. Not sure it is worth while.

(*) Another thread may invalidate a shared table just before we start
its re-evaluation and increment `falsecount` after prepare_reeval()
reset it.  The table is then invalid after the re-evaluation, which is
conservative.  See "Shared tables and concurrent changes".
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
wls_reeval_complete(worklist **wls, size_t ntables)
{ size_t i;
  size_t reevaluated = 0;

  for(i=0; i<ntables; i++)
  { worklist *wl = wls[i];
    trie *atrie = wl->table;
    idg_node *n;

    if ( (n=atrie->data.IDG) )
    { if ( n->reevaluating )
      { reeval_complete(atrie);
	reevaluated++;
      }
    }
  }

  if ( reevaluated )
  { for(i=0; i<ntables; i++)
    { worklist *wl = wls[i];
      trie *atrie = wl->table;
      idg_node *n;

      if ( (n=atrie->data.IDG) )
      { n->reevaluating = false;
	assert(n->falsecount == 0 || ison(atrie, TRIE_ISSHARED)); /* (*) */
      }
    }
  }
}


/* Return the answer node of the complete table `atrie` if it has a
 * single unconditional answer and does not need a compiled clause.
 * Incremental tables are compiled because the trie may change while
 * we enumerate it.  Generating a single answer is deterministic, so
 * there is nothing to disturb and we unify the answer from the trie
 * (S_TRIE_GEN).  This saves the clause of most incremental tables.
 * Other tables are compiled to discard their nodes (see
 * trie_maybe_discard_nodes()).
 */

trie_node *
tbl_single_answer(trie *atrie)
{ if ( atrie->value_count == 1 &&
       atrie->data.IDG &&
       !atrie->clause &&
       !atrie->data.worklist &&		/* no conditional answers */
       isoff(atrie, TRIE_ISSHARED|TRIE_ISMAP) )
    return trie_single_value_node(atrie);

  return NULL;
}


/* Unify `cl` with the answers of the leader of `scc` for done_leader/4.
 * (*) If possible this is the answer trie, avoiding compilation of tables
 * that are never called again.  We compile if the answers are conditional
 * (the clause holds the delays), the trie may change while enumerating
 * (shared and incremental tables, unless they have a single answer; see
 * tbl_single_answer()) or the trie is abolished on completion.  We also
 * compile if the trie has at least table_compile_threshold (Prolog flag)
 * nodes per answer: the clause is about half the size of the nodes,
 * which we can then discard at once.  This trades time for memory
 * (1000naiveReverse: 72ms/65Mb with 32, 61ms/94Mb without).  Moded
 * tables do not use the clause.
 */

#define unify_leader_clause(scc, cl, is_trie) \
	LDFUNC(unify_leader_clause, scc, cl, is_trie)
static int
unify_leader_clause(DECL_LD tbl_component *scc, term_t cl, bool *is_trie)
{ trie *atrie = scc->leader;
  worklist *wl = atrie->data.worklist;
  atom_t clref;

  *is_trie = false;
  TRIE_STAT_INC(atrie, gen_call);
  bool defined = !WL_IS_WORKLIST(wl) || !wl->undefined;

  if ( !(clref=atrie->clause) &&
       isoff(atrie, TRIE_ISSHARED|TRIE_ABOLISH_ON_COMPLETE) &&
       ( atrie->data.IDG
	   ? ( defined && isoff(atrie, TRIE_ISMAP) &&
	       atrie->value_count == 1 && trie_single_value_node(atrie) )
	   : ( ison(atrie, TRIE_ISMAP) ||
	       ( defined &&
		 atrie->node_count/((size_t)atrie->value_count+1) <
		   LD->table_flags.compile_threshold ) ) ) )
  { *is_trie = true;
    return PL_unify_atom(cl, trie_symbol(atrie));   /* see (*) */
  }

  clref = compile_trie(GD->procedures.trie_gen_compiled2->definition, atrie);
  return PL_unify_atomic(cl, clref);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Dropping intermediate tables (Prolog flag table_drop_intermediate).  A
chain of tables such as for naive reverse creates many tables that only
serve the initial query.  When the root component completes, we abolish
completed child components that are cheap to recompute relative to the
memory they use.

A child component is droppable if it completed with a single table that
is private, not incremental and has no conditional answers (i.e., its
answer trie is TRIE_DISCARDABLE).  Its cost is the number of inferences
from its creation to its completion, excluding its child components.
Walking from the leaves up, a dropped table's recompute cost includes
the cost of the dropped tables below it.  We keep a table if

  - it is smaller than TABLE_DROP_MIN_SIZE bytes,
  - it was called again after its completion, or
  - its recompute cost exceeds `table_drop_intermediate` times its own
    cost.

See doc/tabling/intermediate-tables.md.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define TABLE_DROP_MIN_SIZE 1024

static void
droppable_table(tbl_component *c, trie *atrie)
{ atom_t symbol = trie_symbol(atrie);

  registerAtomLocally(symbol);		/* components are thread-local */
  c->drop.symbol    = symbol;
  c->drop.size      = trie_table_size(atrie);
  c->drop.gen_calls = atrie->stats.gen_call;
}

static void
children_of_component(tbl_component *c, tmp_buffer *b)
{ if ( c->children )
  { tbl_component **bp = baseBuffer(&c->children->members, tbl_component*);
    tbl_component **tp = topBuffer(&c->children->members, tbl_component*);

    for(; bp < tp; bp++)
    { if ( (*bp)->status == SCC_COMPLETED )
	addBuffer(b, *bp, tbl_component*);
    }
  }
}

#define drop_intermediate_tables(root) LDFUNC(drop_intermediate_tables, root)
static void
drop_intermediate_tables(DECL_LD tbl_component *root)
{ tmp_buffer order;
  size_t i, count;
  int64_t factor = (int64_t)LD->table_flags.drop_intermediate;
  trie *vtrie = LD->tabling.variant_table;	/* private tables only */

  initBuffer(&order);				/* pre-order */
  addBuffer(&order, root, tbl_component*);
  for(i=0; i<entriesBuffer(&order, tbl_component*); i++)
    children_of_component(fetchBuffer(&order, i, tbl_component*), &order);

  count = entriesBuffer(&order, tbl_component*);
  for(i=count; i-- > 1; )			/* children first, not the root */
  { tbl_component *c = fetchBuffer(&order, i, tbl_component*);
    int64_t below = 0, recompute = 0;
    bool keep = true;

    if ( c->children )
    { tbl_component **bp = baseBuffer(&c->children->members, tbl_component*);
      tbl_component **tp = topBuffer(&c->children->members, tbl_component*);

      for(; bp < tp; bp++)
      { if ( (*bp)->status == SCC_COMPLETED )
	{ below += (*bp)->inferences;
	  recompute += (*bp)->drop.recompute;
	}
      }
    }
    int64_t own = c->inferences > below ? c->inferences - below : 0;
    recompute += own;

    if ( c->drop.symbol )
    { trie *atrie = symbol_trie(c->drop.symbol);

      keep = ( !atrie ||
	       c->drop.size < TABLE_DROP_MIN_SIZE ||
	       atrie->stats.gen_call > c->drop.gen_calls ||
	       recompute > factor*own );
      if ( !keep )
      { DEBUG(MSG_TABLING_ABOLISH,
	      print_answer_table(atrie, "Dropping intermediate table"));
	if ( vtrie && !table_is_incomplete(atrie) )
	  trie_delete(vtrie, atrie->data.variant, true);
      }
      PL_unregister_atom(c->drop.symbol);
      c->drop.symbol = 0;
    }
    c->drop.recompute = keep ? 0 : recompute;
  }

  discardBuffer(&order);
}


/** '$tbl_table_complete_all'(+SCC, -Status, -Clause)
 *
 * Complete and reset all newly created tables.  Status is one of
 * `merged`, `complete` or `final` (completed the root component).
 * Clause is the answer trie of the leader or its compiled clause.
 *
 * (*) currently we keep worklists that play a role on a network
 * of undefined answers.  That is needed for lazy answer completion
 * (see O_AC_EAGER).  If we do not do so, we still must keep track
 * of dependencies when abolishing tries.
 */

/* True if one of the arguments of the answer skeleton is an attributed
 * variable.
 */

#define skeleton_has_attvar(skel) LDFUNC(skeleton_has_attvar, skel)
static bool
skeleton_has_attvar(DECL_LD term_t skel)
{ Word p = valTermRef(skel);

  deRef(p);
  if ( isTerm(*p) )
  { Functor f = valueTerm(*p);
    size_t arity = arityFunctor(f->definition);

    for(size_t i=0; i<arity; i++)
    { Word a;

      deRef2(&f->arguments[i], a);
      if ( isAttVar(*a) )
	return true;
    }
  }

  return false;
}


#define table_complete_all(scc, status, cl, skel) \
	LDFUNC(table_complete_all, scc, status, cl, skel)

static bool
table_complete_all(DECL_LD term_t scc, term_t status, term_t cl,
		   term_t skel)
{ bool for_leader = !!skel;
  tbl_component *c;
  bool is_trie = false;

  if ( !get_scc(scc, &c) )
    return false;

  if ( c->status == SCC_ACTIVE )
  { worklist **wls;
    size_t ntables = worklist_set_to_array(c->created_worklists, &wls);
    size_t i;
    int rc;

    trie *leader = c->leader;
    bool leader_stays = isoff(leader, TRIE_ABOLISH_ON_COMPLETE);

    wls_reeval_complete(wls, ntables);
    rc = unify_leader_clause(c, cl, &is_trie);
#ifdef O_PLMT
    tmp_buffer ended;			/* see idg_eval_end() */
    initBuffer(&ended);
#endif

    for(i=0; i<ntables; i++)
    { worklist *wl = wls[i];
      trie *atrie = wl->table;

      DEBUG(MSG_TABLING_WORK,
	    { term_t t = PL_new_term_ref();
	      unify_trie_term(atrie->data.variant, NULL, t);
	      Sdprintf("Setting wl %zd in scc %zd to COMPLETE.  Variant: ",
		       pointerToInt(wl), pointerToInt(c));
	      PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	    });

      if ( ison(atrie, TRIE_ABOLISH_ON_COMPLETE) )
      { atrie->data.worklist = NULL;
	wl->table = NULL;
	destroy_answer_trie(atrie);
	free_worklist(wl);
      } else
      { int destroy = !wl->undefined && isEmptyBuffer(&wl->delays); /* see (*) */

#ifdef O_PLMT
	if ( complete_worklist(wl, destroy) )
	  addBuffer(&ended, atrie, trie*);
#else
	complete_worklist(wl, destroy);
#endif
      }
    }
#ifdef O_PLMT
    for(trie **tp = baseBuffer(&ended, trie*);
	tp < topBuffer(&ended, trie*);
	tp++)
      idg_eval_end(*tp);
    discardBuffer(&ended);
#endif
    reset_newly_created_worklists(LD, c, WLFS_FREE_NONE);
    set_component_status(c, SCC_COMPLETED);
    if ( rc && leader_stays )		/* compiled by unify_leader_clause() */
      trie_maybe_discard_nodes(leader);
    c->inferences = LD->statistics.inferences - c->inferences;
    if ( LD->table_flags.drop_intermediate && !LD->tabling.links )
    { if ( c->parent )
      { if ( rc && ntables == 1 && leader_stays &&
	     ison(leader, TRIE_DISCARDABLE|TRIE_DISCARDED) &&
	     !leader->data.IDG )
	  droppable_table(c, leader);
      } else
      { drop_intermediate_tables(c);
      }
    }

    if ( c->parent && LD->tabling.component == c )
      LD->tabling.component = c->parent;
    if ( !c->parent )
    { LD->tabling.has_scheduling_component = false;
      if ( LD->tabling.active_components == 0 )
	sweep_orphan_dynamic_tables();
    }

    if ( !rc )
      return false;

    if ( for_leader )
    { if ( is_trie )
      { trie_node *answer;

	if ( leader->value_count == 0 )
	  return PL_unify_atom(status, ATOM_false);
	if ( (answer=trie_single_value_node(leader)) &&
	     !skeleton_has_attvar(skel) )	/* (*) */
	  return ( unify_trie_term(answer, NULL, skel) &&
		   PL_unify_atom(status, ATOM_true) );
      }
      return PL_unify_atom(status, is_trie ? ATOM_trie : ATOM_clause);
    }
  }

  if ( for_leader && c->status == SCC_MERGED )
    return PL_unify_atom(status, ATOM_merged);

  return unify_component_status(status, c);
}

static
PRED_IMPL("$tbl_table_complete_all", 3, tbl_table_complete_all, 0)
{ PRED_LD

  return table_complete_all(A1, A2, A3, 0);
}

/** '$tbl_free_component'(+SCC)
 *
 * Destroy a component and all subcomponents
 */

static
PRED_IMPL("$tbl_free_component", 1, tbl_free_component, 0)
{ PRED_LD
  tbl_component *c;

  if ( get_scc(A1, &c) )
  { assert(!c->parent);
    if ( LD->tabling.component == c )
      free_component(c, FC_DESTROY);
    assert(LD->tabling.component == NULL);
    return true;
  }

  return false;
}


/** '$tbl_table_discard_all'(+SCC)
 *
 * Discard all newly created tables and the worklists. This is used if
 * an exception happens during tabling.
 */

#define table_discard_all(c) LDFUNC(table_discard_all, c)
static void
table_discard_all(DECL_LD tbl_component *c)
{ if ( c->status != SCC_MERGED )
  { tbl_component *parent = c->parent;

    if ( c->created_worklists )
      reset_newly_created_worklists(LD, c, WLFS_DISCARD_INCOMPLETE);
    reset_global_worklist(c);

    LD->tabling.component = parent;
    free_component(c, FC_DESTROY);

    if ( !parent )
      LD->tabling.has_scheduling_component = false;
  }
}

static
PRED_IMPL("$tbl_table_discard_all", 1, tbl_table_discard_all, 0)
{ PRED_LD
  tbl_component *c;

  if ( get_scc(A1, &c) )
    table_discard_all(c);

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
tbl_leader_finished() is  the  cleanup  of   '$tbl_leader'/5,  which  runs
the leader of a new table (see create_table/6 in tabling.pl).  It is called
directly by callCleanupHandler() rather than as  a  Prolog cleanup goal,
avoiding the qualification, resolving and calling of a goal.

It restores the current IDG node.  If the leader completed the root
component, the component is destroyed.  If the leader raised an
exception, the tables of the component are discarded.  On exit, we only
compare the component with the current one before using it, as the
component of a leader that was merged into another component may have
been destroyed with that component.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
tbl_leader_finished(DECL_LD term_t old, term_t catcher,
		    term_t scc, term_t wrapper)
{ trie *atrie;
  atom_t a;

  if ( !set_idg_current(get_trie_noex(old, &atrie) ? atrie : NULL) )
    return false;

  if ( PL_get_atom(catcher, &a) && (a == ATOM_exit || a == ATOM_fail) )
  { tbl_component *c = LD->tabling.component;
    bool discarded;

    if ( a == ATOM_exit && c &&
	 handle_component(scc, &discarded) == c &&
	 c->status == SCC_COMPLETED && !c->parent )
    { free_component(c, FC_DESTROY);
      assert(LD->tabling.component == NULL);
    }
    return true;
  }

  if ( PL_is_functor(catcher, FUNCTOR_exception1) )
  { tbl_component *c;

    if ( get_scc(scc, &c) )
      table_discard_all(c);
    return true;
  }

  return printMessage(ATOM_error,
		      PL_FUNCTOR_CHARS, "tabling", 1,
			PL_FUNCTOR_CHARS, "unexpected_result", 2,
			  PL_TERM, wrapper,
			  PL_TERM, catcher);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Support for '$tbl_run'/9 (init.pl), which runs the leader of a new table
in a single frame.  See I_TBL_RUN in pl-vmi.c.

tbl_run_start() sets the current IDG node and clears the delay list.
Both are backtrackable assignments made after creating the choice point
for the branch that completes the table.  So, they are restored before
completion and there is no need to restore them explicitly.

tbl_run_complete() is called if the worker has no more answers.  The
first time, the Ball argument is unbound.  If there is work to do, this
binds Ball to `work` and Cont to the worklist.  Prolog runs the
completion loop and calls us again.  Otherwise it completes the tables.
Ball becomes the status and Cont the trie or its clause:

  - `true` if the table has a single answer, which is unified with
    Skeleton.  See also (*).
  - `false` if the table has no answers.
  - `trie` if Cont is the answer trie.
  - `clause` if Cont is the compiled clause of the answer trie.
  - `merged` if SCC was merged into another component.

Most leaders, e.g., all leaders of naive reverse, have zero or one
answer.  '$tbl_run'/9 has no choice points at this moment, so we can
simply assign the arguments.

(*) If the call has attributed variables we return a single answer as
`trie`, such that the wakeup runs after we are done with this frame.

  After completion there is nothing to clean
up, so we clear FR_CLEANUP.

tbl_run_discard() is the cleanup (see callCleanupHandler()).  It is only
called if the frame is discarded before the component is completed.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Arguments of '$tbl_run'/9.  The first six are those of '$tbl_reset'/6 */
#define TBL_RUN_BALL	 1
#define TBL_RUN_CONT	 2
#define TBL_RUN_SKELETON 4
#define TBL_RUN_SCC	 6
#define TBL_RUN_TRIE	 7
#define TBL_RUN_RETURN	 8

/* Frame from the term reference to its first argument */
#define runFrame(av) \
	((LocalFrame)addPointer(valTermRef(av), -(intptr_t)sizeof(struct localFrame)))

bool
tbl_run_start(DECL_LD LocalFrame fr)
{ term_t av = consTermRef(argFrameP(fr, 0));
  trie *atrie = NULL;
  Word p;

  get_trie_noex(av+TBL_RUN_TRIE, &atrie);
  if ( !set_idg_current(atrie) )
    return false;

  p = valTermRef(LD->tabling.delay_list);
  if ( isTerm(*p) && !isNil(*argTermP(*p, 0)) )
  { if ( !ensureGlobalSpace(0, ALLOW_GC) )
      return false;
    p = argTermP(*valTermRef(LD->tabling.delay_list), 0);
    TrailAssignment(p);
    *p = ATOM_nil;
  }

  return true;
}


#define run_complete(av) LDFUNC(run_complete, av)
static tbl_run_status
run_complete(DECL_LD term_t av)
{ term_t status = av+TBL_RUN_BALL;
  term_t clause = av+TBL_RUN_CONT;
  tbl_component *c;
  word st;

  if ( !get_scc(av+TBL_RUN_SCC, &c) )
    return TBL_RUN_ERROR;

  if ( *valTermRef(status) != ATOM_work && c->status == SCC_ACTIVE )
  { worklist *wl = pop_worklist(c);

    if ( !wl && (
#ifndef O_AC_EAGER
	   c->simplifications ||
#endif
	   c->neg_status != SCC_NEG_NONE) )
      wl = negative_worklist(c);

    if ( wl )
    { *valTermRef(status) = ATOM_work;
      setVar(*valTermRef(clause));
      return unify_worklist(clause, wl) ? TBL_RUN_CONTINUE : TBL_RUN_ERROR;
    }
  }

  setVar(*valTermRef(status));
  setVar(*valTermRef(clause));
  if ( !table_complete_all(av+TBL_RUN_SCC, status, clause,
			   av+TBL_RUN_SKELETON) )
  { if ( PL_exception(0) )
      return TBL_RUN_ERROR;
    clearLocal(runFrame(av), FR_CLEANUP);
    return TBL_RUN_FAIL;
  }
  st = *valTermRef(status);

  if ( LD->tabling.component == c &&
       c->status == SCC_COMPLETED && !c->parent )
  { free_component(c, FC_DESTROY);
    assert(LD->tabling.component == NULL);
  }
  clearLocal(runFrame(av), FR_CLEANUP);

  if ( st == ATOM_merged )
    return TBL_RUN_CONTINUE;
#ifdef O_PLMT
  if ( LD->tabling.mono_pending )
    return TBL_RUN_CONTINUE;
#endif

  if ( *valTermRef(av+TBL_RUN_RETURN) != ATOM_answers )
    return PL_unify(av+TBL_RUN_RETURN, status) ? TBL_RUN_EXIT : TBL_RUN_FAIL;
  if ( st == ATOM_true )
    return TBL_RUN_EXIT;
  if ( st == ATOM_false )
    return TBL_RUN_FAIL;

  return TBL_RUN_CONTINUE;
}

tbl_run_status
tbl_run_complete(DECL_LD LocalFrame fr)
{ term_t av = consTermRef(argFrameP(fr, 0));
  tbl_run_status rc = TBL_RUN_ERROR;
  fid_t fid;

  if ( (fid=PL_open_foreign_frame()) )
  { rc = run_complete(av);
    PL_close_foreign_frame(fid);
  }

  return rc;
}


bool
tbl_run_discard(DECL_LD term_t scc)
{ tbl_component *c;

  if ( get_scc(scc, &c) )
    table_discard_all(c);

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The component and worklist of a fresh table are created by
'$tbl_variant_table'/6 and friends, but the cleanup that discards them
if the leader raises an exception is only armed when '$tbl_leader'/5
reaches '$call_cleanup' (I_CALLCLEANUP), several Prolog calls later.  An
exception that arrives in between, notably from a signal handled at
one of these call ports (thread_signal/2, call_with_time_limit/2,
abort/0), used to leave the table incomplete and owned by the thread
for good (Issue #1670).

LD->tabling.fresh_component is the component that is created but not
yet protected.  I_CALLCLEANUP for '$tbl_leader'/5 clears it and if an
exception is thrown while it is set, tbl_discard_fresh_component() is
called from B_THROW to discard the tables of the component, as
tbl_leader_finished() does for an exception of the leader.  Signal
handlers and break levels (save_tabling_status()) hide the component,
so they do not discard it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
tbl_discard_fresh_component(DECL_LD)
{ tbl_component *c = LD->tabling.fresh_component;

  LD->tabling.fresh_component = NULL;
  if ( c && c == LD->tabling.component )
  { DEBUG(MSG_TABLING_EXCEPTION,
	  Sdprintf("Discarding fresh component %p\n", c));
    table_discard_all(c);
  }
}


static tbl_component *
tbl_create_subcomponent(DECL_LD trie *leader)
{ if ( !LD->tabling.has_scheduling_component )
  { LD->tabling.has_scheduling_component = true;
    if ( !LD->tabling.component || LD->tabling.in_answer_completion )
      LD->tabling.component = new_component();
    else
      set_component_status(LD->tabling.component, SCC_ACTIVE);
    LD->tabling.component->leader = leader;
    LD->tabling.component->inferences = LD->statistics.inferences;
  } else
  { tbl_component *c = new_component();
    tbl_component *p;

    c->leader = leader;
    c->inferences = LD->statistics.inferences;
    c->parent = (p=LD->tabling.component);
    LD->tabling.component = c;
    add_child_component(p, c);
  }

  return LD->tabling.component;
}


static bool
unify_component_status(DECL_LD term_t t, tbl_component *scc)
{ atom_t status;

  switch(scc->status)
  { case SCC_ACTIVE:	status = ATOM_active; break;
    case SCC_MERGED:	status = ATOM_merged; break;
    case SCC_COMPLETED:
    { if ( scc->parent )
	status = ATOM_complete;
      else
	status = ATOM_final;
      break;
    }
    default:
      assert(0);
      return false;
  }

  return PL_unify_atom(t, status);
}

/** '$tbl_abolish_local_tables' is det.
 *
 * Clear the thread table data.  Fails silently if tabling is in
 * progress.
 */

static
PRED_IMPL("$tbl_abolish_local_tables", 0, tbl_abolish_local_tables, 0)
{ PRED_LD

  if ( !LD->tabling.has_scheduling_component )
  { clearThreadTablingData(LD, false);
    return true;
  }

  return false;
}

/** '$tbl_trienode'(-X) is det.
 *
 * X is the reserved node value for non-moded arguments.
 */

static
PRED_IMPL("$tbl_trienode", 1, tbl_trienode, 0)
{ PRED_LD

  return PL_unify_atom(A1, ATOM_trienode);
}

/** '$tbl_is_trienode'(@X) is det.
 *
 * True if X is the reserved trie node.
 */

static
PRED_IMPL("$tbl_is_trienode", 1, tbl_is_trienode, 0)
{ PRED_LD
  Word p = valTermRef(A1);

  deRef(p);
  return *p == ATOM_trienode;
}

		 /*******************************
		 *     INSPECT TABLING DATA	*
		 *******************************/

static
PRED_IMPL("$tbl_scc", 1, tbl_scc, 0)
{ PRED_LD

  if ( LD->tabling.component )
    return unify_component(A1, LD->tabling.component);

  return false;
}

static bool
unify_wl_set(term_t l, worklist_set *wls)
{ GET_LD
  worklist **p;
  size_t i, n = worklist_set_to_array(wls, &p);

  term_t tail = PL_copy_term_ref(l);
  term_t head = PL_new_term_ref();
  for(i=0; i<n; i++)
  { if ( !PL_unify_list(tail, head, tail) ||
	 !unify_worklist(head, p[i]) )
      return false;
  }

  return PL_unify_nil(tail);
}

static bool
unify_scc_set(term_t l, component_set *cs)
{ GET_LD
  term_t tail = PL_copy_term_ref(l);

  if ( cs )
  { tbl_component **c = baseBuffer(&cs->members, tbl_component*);
    tbl_component **top = topBuffer(&cs->members, tbl_component*);
    term_t head = PL_new_term_ref();

    for(; c < top; c++)
    { if ( !PL_unify_list(tail, head, tail) ||
	   !unify_component(head, *c) )
	return false;
    }
  }

  return PL_unify_nil(tail);
}

static int
unify_component_or_null(term_t t, tbl_component *c)
{ GET_LD

  if ( c )
    return unify_component(t, c);
  else
    return PL_unify_atom_chars(t, "null");
}

static
PRED_IMPL("$tbl_scc_data", 2, tbl_scc_data, 0)
{ PRED_LD
  tbl_component *scc;

  if ( get_scc(A1, &scc) )
  { term_t av = PL_new_term_refs(5);
    term_t t = PL_new_term_ref();

    return ( unify_component_or_null(av+0, scc->parent) &&
	     unify_scc_set(av+1, scc->children) &&
	     unify_component_status(av+2, scc) &&
	     unify_wl_set(av+3, scc->worklist) &&
	     unify_wl_set(av+4, scc->created_worklists) &&
	     PL_cons_functor_v(t, FUNCTOR_scc5, av) &&
	     PL_unify(t, A2) );
  }

  return false;
}


static bool
unify_cluster(term_t t, cluster *c, int is_riac)
{ GET_LD

  if ( is_riac )
  { term_t a = PL_new_term_ref();
    if ( !PL_unify_term(t, PL_FUNCTOR_CHARS, "riac", 1,
			     PL_TERM, a) )
      return false;
    t = a;
  }

  term_t tail = PL_copy_term_ref(t);
  term_t head = PL_new_term_ref();

  if ( c->type == CLUSTER_ANSWERS )
  { trie_node **ap  = baseBuffer(&c->members, trie_node*);
    trie_node **top = topBuffer(&c->members, trie_node*);

    for(; ap < top; ap++)
    { trie_node *an = *ap;

      if ( !PL_unify_list(tail, head, tail) ||
	   !tbl_unify_answer(an, head)  )
	return false;
    }
    return PL_unify_nil(tail);
  } else
  { suspension *sp  = baseBuffer(&c->members, suspension);
    suspension *top = topBuffer(&c->members, suspension);
    term_t tmp = PL_new_term_ref();

    assert(c->type == CLUSTER_SUSPENSIONS);

    for(; sp < top; sp++)
    { if ( !PL_unify_list(tail, head, tail) ||
	   !PL_recorded(UNTNOT(sp->term), tmp) ||
	   !PL_unify(tmp, head) )
	return false;
    }
    return PL_unify_nil(tail);
  }
}


static bool
unify_clusters(term_t t, worklist *wl)
{ GET_LD
  cluster *c;
  term_t tail = PL_copy_term_ref(t);
  term_t head = PL_new_term_ref();

  for(c=wl->head; c; c=c->next)
  { if ( !PL_unify_list(tail, head, tail) ||
	 !unify_cluster(head, c, c==wl->riac) )
      return false;
  }

  return PL_unify_nil(tail);
}


static
PRED_IMPL("$tbl_worklist_data", 2, tbl_worklist_data, 0)
{ PRED_LD
  worklist *wl;

  if ( get_worklist(A1, &wl) )
  { term_t av = PL_new_term_refs(5);
    term_t t = PL_new_term_ref();

    return ( unify_component(av+0, wl->component) &&
	     PL_unify_atomic(av+1, trie_symbol(wl->table)) &&
	     PL_unify_bool(av+2, wl->in_global_wl) &&
	     PL_unify_bool(av+3, wl->executing) &&
	     unify_clusters(av+4, wl) &&
	     PL_cons_functor_v(t, FUNCTOR_worklist5, av) &&
	     PL_unify(t, A2)
	   );
  }

  return false;
}


static
PRED_IMPL("$tbl_wkl_table", 2, tbl_wkl_table, 0)
{ PRED_LD
  worklist *wl;

  return ( get_worklist(A1, &wl) &&
	   PL_unify_atomic(A2, trie_symbol(wl->table)) );
}


typedef struct
{ term_t skel;
  bool   tries;		/* Literals refer to the answer tables */
} answer_ctx;

/** '$tbl_answer'(+Trie, -Answer, -Condition) is nondet.
 */

#define put_delay_set(cond, di, set, ctx) \
	LDFUNC(put_delay_set, cond, di, set, ctx)

static bool
put_delay_set(DECL_LD term_t cond, delay_info *di, delay_set *set,
	      answer_ctx *ctx)
{ delay *base, *top;
  term_t av = PL_new_term_refs(6);
  int count = 0;
  term_t gshare = 0;
  term_t gskel  = 0;
  size_t arity  = 0;
  term_t tmp    = av+4;
  term_t ret    = av+5;

  get_delay_set(di, set, &base, &top);

  /* Get the variable sharing term */
  if ( top > base && top[-1].answer && !top[-1].variant )
  { record_t r;

    assert(IS_REC_DELAY(top[-1].answer));
    r = UNREC_DELAY(top[-1].answer);
    if ( !(gshare = PL_new_term_refs(2)) ||
	 !PL_recorded(r, gshare) )
      return false;
    PL_get_name_arity(gshare, NULL, &arity);
    gskel = gshare+1;
    _PL_get_arg(1, gshare, gskel);
    if ( !PL_unify(gskel, ctx->skel) )
    { DEBUG(0, Sdprintf("Oops, global skeleton doesn't unify\n"));
      return false;
    }

    top--;

    DEBUG(MSG_TABLING_DELAY_VAR,
	  { Sdprintf("Got sharing skeleton of size %zd\n", arity);
	    pl_writeln(gshare);
	  });
  }

  for(--top; top >= base; top--)
  { term_t c1 = count == 0 ? cond : av+0;

    if ( top->variant == DV_DELETED )
    { if ( top->answer == DA_NONGROUND )
	arity--;
      continue;
    }
    if ( top->answer )				/* positive delay */
    { term_t ans  = av+1;
      term_t uans;

      PL_put_variable(c1);
      PL_put_variable(ans);
      PL_put_variable(ret);

      if ( !unify_trie_term(top->variant->data.variant, NULL, c1) )
	return false;
      if ( !get_answer_table(NULL, c1, ret, NULL, false) )
      { Sdprintf("OOPS! could not find variant table\n");
	return false;
      }

      if ( ison(top->answer, TN_SECONDARY) ) /* Ret/ModeArgs */
      { if ( !tbl_unify_answer(top->answer, ans) ||
	     !PL_get_arg(1, ans, tmp) ||
	     !PL_unify(tmp, ret) ||
	     !PL_get_arg(2, ans, tmp) ||
	     !( ctx->tries ||
		PL_cons_functor(c1, FUNCTOR_divide2, c1, tmp) ) )
	  return false;
	uans = ans;
      } else
      { if ( !unify_trie_term(top->answer, NULL, ret) )
	  return false;
	uans = ret;
      }

      if ( !is_ground_trie_node(top->answer) )
      { assert(gshare);

	_PL_get_arg(arity, gshare, gskel);
	if ( !PL_unify(gskel, uans) )
	{ DEBUG(0, Sdprintf("Oops, skeleton %zd does not unify\n", arity));
	  pl_writeln(gskel);
	  pl_writeln(ans);
	  return false;
	}
	arity--;
      }

      if ( ctx->tries &&
	   !( PL_put_atom(tmp, trie_symbol(top->variant)) &&
	      PL_cons_functor(c1, FUNCTOR_dtbl_dl2, tmp, ret) ) )
	return false;
    } else if ( ctx->tries )			/* negative delay */
    { if ( !PL_put_atom(c1, trie_symbol(top->variant)) ||
	   !PL_cons_functor(c1, FUNCTOR_dtbl_tnot1, c1) )
	return false;
    } else
    { PL_put_variable(c1);
      if ( !unify_trie_term(top->variant->data.variant, NULL, c1) ||
	   !PL_cons_functor(c1, FUNCTOR_tnot1, c1) )
	return false;
    }

    if ( count++ > 0 )
    { if ( !PL_cons_functor(cond, FUNCTOR_comma2, c1, cond) )
	return false;
    }
  }

  PL_reset_term_refs(av);

  return true;
}

#define unify_delay_info(t, answer, ctxp) \
	LDFUNC(unify_delay_info, t, answer, ctxp)

static bool
unify_delay_info(DECL_LD term_t t, trie_node *answer, void *ctxp)
{ delay_info *di;

  if ( (di=answer_delay_info(NULL, answer, false)) )
  { if ( DL_IS_DELAY_LIST(di) )
    { term_t av = PL_new_term_refs(2);
      term_t cond = av+1;
      delay_set *base, *top;
      int count = 0;
      answer_ctx *ctx = ctxp;

      delay_sets(di, &base, &top);
      for(; base < top; base++)
      { term_t c1 = count == 0 ? cond : av+0;

	if ( isEmptyBuffer(&di->delay_sets) )
	  continue;

	if ( !put_delay_set(c1, di, base, ctx) )
	  return false;

	if ( count++ > 0 )
	{ if ( !PL_cons_functor_v(cond, FUNCTOR_semicolon2, av) )
	    return false;
	}
      }

      return PL_unify(t, cond);
    } else
    { return PL_unify_atom(t, ATOM_undefined);
    }
  } else
  { return PL_unify_atom(t, ATOM_true);
  }
}

#if O_DEBUG
static bool
put_delay_info(term_t t, trie_node *answer)
{ GET_LD
  answer_ctx ctx;

  ctx.tries = false;
  return ( (ctx.skel = PL_new_term_ref()) &&
	   PL_put_variable(t) &&
	   unify_delay_info(t, answer, &ctx) );
}
#endif

/** '$tbl_answer'(+Trie, ?Skeleton, -Condition) is nondet.
 */

static
PRED_IMPL("$tbl_answer", 3, tbl_answer, PL_FA_NONDETERMINISTIC)
{ answer_ctx ctx;

  ctx.skel  = A2;
  ctx.tries = false;
  return trie_gen(A1, 0, A2, 0, A3, unify_delay_info, &ctx, PL__ctx);
}

/** '$tbl_answer_ac'(+Trie, ?Skeleton, -Condition) is nondet.
 *
 * As '$tbl_answer'/3, but a positive literal of  Condition is written as
 * '$tbl_dl'(AnswerTrie, Return) and a negative one as '$tbl_tnot'(AnswerTrie),
 * where AnswerTrie is the table of the  delay.  Used by answer completion,
 * which must evaluate the  literal  in this table and  not in another one
 * that unifies with the goal.
 */

static
PRED_IMPL("$tbl_answer_ac", 3, tbl_answer_ac, PL_FA_NONDETERMINISTIC)
{ answer_ctx ctx;

  ctx.skel  = A2;
  ctx.tries = true;
  return trie_gen(A1, 0, A2, 0, A3, unify_delay_info, &ctx, PL__ctx);
}

/** '$tbl_answer_c'(+Trie, +Skeleton, -ModedArgs, -Condition) is nondet.
 */

static
PRED_IMPL("$tbl_answer_c", 4, tbl_answer_c, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  trie *trie;

  if ( CTX_CNTRL == FRG_CUTTED )
    return clear_trie_gen_state(CTX_PTR);

  if ( get_trie_nodes(A1, &trie) )
  { Word kp;
    trie_node *root;
    int rc;

    kp = valTermRef(A2);
    rc = trie_lookup(trie, NULL, &root, kp, false, NULL);
    if ( rc == true )
    { answer_ctx ctx;

      ctx.skel  = A2;
      ctx.tries = false;
      return trie_gen_raw(trie, root, A3, 0, A4, unify_delay_info, &ctx, PL__ctx);
    } else
    { rc = trie_error(rc, A1);
    }

    return rc;
  }

  return false;
}


#define unify_delay_info_dl(t, answer, ctx) \
	LDFUNC(unify_delay_info_dl, t, answer, ctx)

static bool
unify_delay_info_dl(DECL_LD term_t t, trie_node *answer, void *ctx)
{ (void) ctx;

  if ( (answer->flags & (TN_IDG_DELETED|TN_IDG_ADDED)) == TN_IDG_DELETED )
    return false;

  if ( answer_is_conditional(answer) )
  { if ( is_ground_trie_node(answer) )
      return PL_unify_pointer(t, answer);
    else
      return PL_unify_atom(t, ATOM_nonground);
  } else
  { return PL_unify_atom(t, ATOM_true);
  }
}

static
PRED_IMPL("$tbl_answer_dl", 3, tbl_answer_dl, PL_FA_NONDETERMINISTIC)
{ return trie_gen(A1, 0, A2, 0, A3, unify_delay_info_dl, NULL, PL__ctx);
}

/** '$tbl_answer_dl'(+ATrie, +Skeleton, -Sumbsuming, -DL) is nondet.
*/

static
PRED_IMPL("$tbl_answer_dl", 4, tbl_answer_dl, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  trie *trie;

  if ( CTX_CNTRL == FRG_CUTTED )
    return clear_trie_gen_state(CTX_PTR);

  if ( get_trie_nodes(A1, &trie) )
  { Word kp;
    trie_node *root;
    int rc;

    kp = valTermRef(A2);
    rc = trie_lookup(trie, NULL, &root, kp, false, NULL);
    if ( rc == true )
    { return trie_gen_raw(trie, root, A3, 0, A4, unify_delay_info_dl,
			  NULL, PL__ctx);
    } else
    { rc = trie_error(rc, A1);
    }

    return rc;
  }

  return false;
}


/** '$tbl_answer_update_dl'(+ATrie, -Skeleton) is nondet.
 *
 * Obtain an answer from ATrie.  If the answer is conditional, update
 * the global delay list.  If the answer is ground with a term
 * ATrie+ANode and otherwise ATrie+Wrapper.  Wrapper is Skeleton/ModeArgs
 * for moded tables.
 */

typedef struct
{ term_t atrie;
  term_t skeleton;			/* Skeleton for moded tables or 0 */
} update_dl_ctx;

#define answer_update_delay_list(wrapper, answer, vctx) \
	LDFUNC(answer_update_delay_list, wrapper, answer, vctx)

static bool
answer_update_delay_list(DECL_LD term_t wrapper, trie_node *answer, void *vctx)
{ update_dl_ctx *ctx = vctx;

  if ( answer_is_conditional(answer) )
  { Word p;

    if ( ctx->skeleton && !is_ground_trie_node(answer) )
    { term_t tmp = PL_new_term_ref();

      if ( !PL_cons_functor(tmp, FUNCTOR_divide2, ctx->skeleton, wrapper) )
	return false;
      wrapper = tmp;
    }
    if ( !ensureStackSpace(10, 2) )
      return false;
    p = valTermRef(ctx->atrie);
    deRef(p);
    assert(isAtom(*p));

    tbl_push_delay(word2atom(*p), valTermRef(wrapper), answer);
  }

  return true;
}

static
PRED_IMPL("$tbl_answer_update_dl", 2, tbl_answer_update_dl,
	  PL_FA_NONDETERMINISTIC)
{ update_dl_ctx ctx;

  ctx.atrie    = A1;
  ctx.skeleton = 0;

  return trie_gen(A1, 0, A2, 0, A2, answer_update_delay_list, &ctx, PL__ctx);
}


/** '$tbl_answer_update_dl'(+Trie, +Skeleton, -ModeArgs) is nondet.
*/

static
PRED_IMPL("$tbl_answer_update_dl", 3, tbl_answer_update_dl,
	  PL_FA_NONDETERMINISTIC)
{ PRED_LD
  trie *trie;

  if ( CTX_CNTRL == FRG_CUTTED )
    return clear_trie_gen_state(CTX_PTR);

  if ( get_trie_nodes(A1, &trie) )
  { Word kp;
    trie_node *root;
    int rc;

    kp = valTermRef(A2);
    rc = trie_lookup(trie, NULL, &root, kp, false, NULL);
    if ( rc == true )
    { update_dl_ctx ctx;

      ctx.atrie    = A1;
      ctx.skeleton = A2;
      return trie_gen_raw(trie, root, A3, 0, A3,
			  answer_update_delay_list, &ctx, PL__ctx);
    } else
    { rc = trie_error(rc, A1);
    }

    return rc;
  }

  return false;
}


/** '$tbl_implementation'(:G0, -G) is det.
 *
 * Find location where G is actually defined and raise an error of the
 * predicate is not tabled.
 */

static bool
is_tabled(Definition def)
{ table_props *props;

  return (props=def->tabling) && ison(props, TP_TABLED);
}


#define tbl_implementation(g0, g, must_be_tabled) LDFUNC(tbl_implementation, g0, g, must_be_tabled)
static int
tbl_implementation(DECL_LD term_t g0, term_t g, int must_be_tabled)
{ Module m = NULL;
  term_t t = PL_new_term_ref();
  functor_t f = 0;
  Procedure proc;
  Definition def;

  if ( !PL_strip_module(g0, &m, t) )
    return false;
  if ( !PL_get_functor(t, &f) )
    return PL_type_error("callable", g0);
  if ( !(proc = resolveProcedure(f, m)) )
    return false;				/* should not happen */

  if ( !isDefinedProcedure(proc) )
    trapUndefined(getProcDefinition(proc));
  def = getProcDefinition(proc);

  if ( must_be_tabled && !is_tabled(def) )
  { return PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
		    ATOM_tnot, ATOM_non_tabled_procedure, proc);
  }

  if ( def->module == m )
  { return PL_unify(g, g0);
  } else
  { return PL_unify_term(g, PL_FUNCTOR, FUNCTOR_colon2,
			      PL_ATOM, def->module->name,
			      PL_TERM, t);
  }
}


static
PRED_IMPL("$tnot_implementation", 2, tnot_implementation, PL_FA_TRANSPARENT)
{ PRED_LD

  return tbl_implementation(A1, A2, true);
}


/** '$tbl_tnot'(:Goal, -Status, -Trie, -Skeleton, -Worker) is semidet.
 *
 * Implements the common case of tnot/1: Goal uses variant tabling and its
 * table is private and not incremental or monotonic.  Finds or creates
 * the table.  Fails if this has an unconditional answer.  Otherwise,
 * Status is one of
 *
 *   - `true` if the table is complete and has no answers
 *   - `delay` if the only answer of Trie is conditional
 *   - fresh(SCC, WorkList) if the table is new.  The caller must run
 *     Worker as the leader.
 *   - A worklist if the table is incomplete and has no answers.  The
 *     current component is merged with the component of the table.
 *   - `general` if this is not the common case.  This has no side
 *     effects, except that there may be a new fresh table.
 */

static
PRED_IMPL("$tbl_tnot", 5, tbl_tnot, PL_FA_TRANSPARENT)
{ PRED_LD
  Module m = NULL;
  term_t head = PL_new_term_ref();
  functor_t f;
  Procedure proc;
  Definition def;
  table_props *tp;
  trie *atrie;
  worklist *wl;

  if ( !PL_strip_module(A1, &m, head) ||
       !PL_get_functor(head, &f) ||
       !(proc = resolveProcedure(f, m)) ||
       !isDefinedProcedure(proc) )
    goto general;
  def = getProcDefinition(proc);
  if ( def->module != m ||
       !(tp=def->tabling) ||
       (tp->flags & (TP_TABLED|TP_VARIANT|
		     TP_SHARED|TP_INCREMENTAL|TP_MONOTONIC)) !=
		    (TP_TABLED|TP_VARIANT) )
    goto general;

  if ( !tbl_sync_point(def) ||
       !(atrie=get_answer_table(def, A1, A4, NULL, AT_CREATE)) )
    return false;
  if ( atrie->data.IDG )
    goto general;

  wl = atrie->data.worklist;
  if ( isoff(atrie, TRIE_COMPLETE) )
  { if ( !wl || wl == WL_GROUND )
      return ( unify_wrapped_goal(A5, head, def, ATOM_table) &&
	       unify_fresh(A2, atrie, def, true) );
    if ( !WL_IS_WORKLIST(wl) )
      goto general;
    if ( !merge_consumer_component(wl) )
      return false;
  }

  if ( atrie->value_count > 0 )
  { trie_node *answer = trie_single_value_node(atrie);

    if ( !answer )			/* non-ground goal */
      goto general;
    return ( answer_is_conditional(answer) &&
	     PL_unify_atomic(A3, trie_symbol(atrie)) &&
	     PL_unify_atom(A2, ATOM_delay) );
  }

  if ( ison(atrie, TRIE_COMPLETE) )
    return PL_unify_atom(A2, ATOM_true);

  return unify_worklist(A2, wl);

general:
  return !PL_exception(0) && PL_unify_atom(A2, ATOM_general);
}


/** '$tbl_tnot_merged'(+WorkList, -Status, -Trie) is semidet.
 *
 * Get the status for tnot/1 after running the leader of a new table that
 * was merged into the component of a parent.  WorkList is the worklist
 * of this table.  Fails if the table has an unconditional answer.
 * Otherwise Status is one of
 *
 *   - `delay` if the only answer of Trie is conditional
 *   - `suspend` if the table has no answers
 *   - `general` if there are multiple answers
 */

static
PRED_IMPL("$tbl_tnot_merged", 3, tbl_tnot_merged, 0)
{ PRED_LD
  worklist *wl;
  trie_node *answer;

  if ( !get_worklist(A1, &wl) ||
       !merge_consumer_component(wl) )
    return false;

  if ( wl->table->value_count == 0 )
    return PL_unify_atom(A2, ATOM_suspend);
  if ( !(answer=trie_single_value_node(wl->table)) )
    return PL_unify_atom(A2, ATOM_general);

  return ( answer_is_conditional(answer) &&
	   PL_unify_atomic(A3, trie_symbol(wl->table)) &&
	   PL_unify_atom(A2, ATOM_delay) );
}


static
PRED_IMPL("$tbl_implementation", 2, tbl_implementation, PL_FA_TRANSPARENT)
{ PRED_LD

  return tbl_implementation(A1, A2, false);
}

/**
 * '$is_answer_trie'(@Trie, -Type) is semidet
 *
 * True if Trie is an answer trie, possible already destroyed.  Type
 * is one of
 *
 *   - dynamic
 *   - monotonic(How)
 *     How is one of `lazy` or `eager`
 *   - incremental
 *   - normal
 */

static
PRED_IMPL("$is_answer_trie", 2, is_answer_trie, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie_noex(A1, &atrie) &&
       ison(atrie, TRIE_ISTABLE) )
  { idg_node *n;

    if ( atrie->data.worklist == WL_DYNAMIC )
    { return PL_unify_atom(A2, ATOM_dynamic);
    } else if ( (n=atrie->data.IDG) )
    { if ( n->monotonic )
	return PL_unify_term(A2, PL_FUNCTOR, FUNCTOR_monotonic1, PL_ATOM, n->lazy ? ATOM_lazy : ATOM_eager);

      return PL_unify_atom(A2, ATOM_incremental);
    } else
    { return PL_unify_atom(A2, ATOM_normal);
    }
  }

  return false;
}




		 /*******************************
		 *     TRANSACTION SUPPORT	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
True when `atrie` is an incremental or  monotonic table, we are inside a
transaction and one of the dependent predicates has been modified inside
the transaction. If this is the case we   must invalidate the table on a
rollback of the transaction.  More precisely:

  - For an incremental table we need to invalidate iff
    - For a fresh table the initial evaluation depends on modified
      dynamic predicates
    - For a revaluated table it depends on modified predicates either
      at the start of the reevaluation or the end.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
tt_has_modified_dependencies(DECL_LD trie *atrie)
{ idg_node *n;
  int found = false;

  if ( (n=atrie->data.IDG) &&
       LD->transaction.predicates )
  { idg_set_enum en;
    idg_node *dep;

    idg_set_enum_init(&en, &n->dependent);
    while( (dep=idg_set_next(&en)) )
    { trie *strie = dep->atrie;

      if ( strie->data.worklist == WL_DYNAMIC &&
	   lookupHTablePW(LD->transaction.predicates,
			  strie->data.predicate) )
      { found = true;
	break;
      }
    }
  }

  return found;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
tt_mono_status(DECL_LD trie *atrie) figures out how   to deal with a lazy
monotonic table that is  being  reevaluated.   It  is  called before the
reevaluation happens and examines the table status:

  - If any of the dependent _tables_ is invalid, mark the table to
    be invalidated.  Normally lazy monotonic tables reevaluation
    starts at the leafs and an invalid dependent table thus indicates
    a cycle.  Possibly there are scenarios where we can do better.
  - Example the the queued clauses from dynamic dependencies and
    - If all are older than the transaction, revaluate without
      trailing.
    - If all are from the transaction, trail the answers
    - If there is a mix, mark for invalidation.  Again, it might
      be possible to do better.  It is hard to tell whether an
      answer is due to a new clause or due to an old one.

This is called from '$mono_reeval_prepare'/2
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct
{ size_t invalid_dep_tables;
  size_t global_clauses;
  size_t local_clauses;
} mono_dep_status;


#define lg_clauses(mdep, s) LDFUNC(lg_clauses, mdep, s)
static void
lg_clauses(DECL_LD idg_mdep *mdep, mono_dep_status *s)
{ if ( mdep->queue )
  { word *base = baseBuffer(mdep->queue, word);
    word *top  = topBuffer(mdep->queue, word);

    for(; base < top; base++)
    { if ( isAtom(*base) )
      { Clause cl = clause_dbref(word2atom(*base));

	if ( !ison(cl, CL_ERASED) )
	{ if ( cl->generation.created < GEN_TRANSACTION_BASE )
	    s->global_clauses++;
	  else if ( cl->generation.created >= LD->transaction.gen_base &&
		    cl->generation.created <  LD->transaction.gen_max )
	    s->local_clauses++;
	}
      } else
      { assert(0);
      }
    }
  }
}

typedef enum
{ M_INVALID_DEPS,
  M_OLD_CLAUSES,
  M_MIXED_CLAUSES,
  M_NEW_CLAUSES			/* also none of the above */
} mono_status;

#define tt_mono_status(atrie) LDFUNC(tt_mono_status, atrie)
static mono_status
tt_mono_status(DECL_LD trie *atrie)
{ idg_node *an;
  mono_dep_status status = {0};

  if ( (an=atrie->data.IDG) )
  { idg_set_enum en;
    idg_node *dep;

    DEBUG(MSG_TABLING_TRANSACTION,
	  print_answer_table(atrie, "tt_mono_status()"));

    idg_set_enum_init(&en, &an->dependent);
    while( (dep=idg_set_next(&en)) )
    { trie *strie = (trie *)dep->atrie;

      if ( strie->data.worklist == WL_DYNAMIC )
      { idg_mdep *mdep;

	DEBUG(MSG_TABLING_TRANSACTION,
	      print_answer_table(strie, "Dynamic dependency"));

	if ( (mdep=idg_mdeps(dep, an)) )
	  lg_clauses(mdep, &status);
      } else
      { if ( dep->falsecount > 0 ||
	     dep->force_reeval )
	  status.invalid_dep_tables++;
      }

      if ( status.invalid_dep_tables )
	break;
    }
  }

  if ( status.invalid_dep_tables )
    return M_INVALID_DEPS;
  else if ( status.global_clauses && status.local_clauses )
    return M_MIXED_CLAUSES;
  else
    return status.global_clauses ? M_OLD_CLAUSES : M_NEW_CLAUSES;
}




static void
tt_free_table_symbol(table_key_t k, table_value_t v)
{ atom_t symbol = (atom_t)k;
  (void)v;

  PL_unregister_atom(symbol);
}


#define tt_trail(_) LDFUNC(tt_trail, _)
static tbl_trail *
tt_trail(DECL_LD)
{ tbl_trail *tt;

  if ( unlikely(!(tt=LD->transaction.table_trail)) )
  { tt = allocHeapOrHalt(sizeof(*tt));
    memset(tt, 0, sizeof(*tt));
    initBuffer(&tt->actions);
    tt->tables = newHTable(16);
    tt->tables->free_symbol = tt_free_table_symbol;
    LD->transaction.table_trail = tt;
  }

  return tt;
}


static void
tbl_trail_free(tbl_trail *tt)
{ discardBuffer(&tt->actions);
  destroyHTable(tt->tables);
  freeHeap(tt, sizeof(*tt));
}


#define tt_alloc(bytes) LDFUNC(tt_alloc, bytes)
static void *
tt_alloc(DECL_LD size_t bytes)
{ tbl_trail *tt = tt_trail();
  size_t *szp;
  char *buf;

  buf  = allocFromBuffer(&tt->actions, bytes+sizeof(*szp));
  szp  = (size_t*)&buf[bytes];
  *szp = bytes;

  return buf;
}


static void
tt_add_table(DECL_LD trie *atrie, int flags)
{ if ( LD->transaction.generation )
  { tbl_trail *tt = tt_trail();
    atom_t symbol = trie_symbol(atrie);

    updateHTable(tt->tables, (table_key_t)symbol, (table_value_t)flags);
    registerAtomLocally(symbol);	/* transactions are thread-local */
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A    monotonic    new    answer    was      added    to    atrie    from
`$tbl_monotonic_add_answer`/2. If the table is not marked to be (forced)
reevaluated already, we record the answer in our trail.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define tt_add_answer(atrie, node) LDFUNC(tt_add_answer, atrie, node)
static void
tt_add_answer(DECL_LD trie *atrie, trie_node *node)
{ if ( LD->transaction.generation )
  { idg_node *idg;

    if ( !((idg=atrie->data.IDG) && idg->tt_notrail) )
    { tbl_trail *tt = tt_trail();

      if ( !lookupHTable(tt->tables, (table_key_t)trie_symbol(atrie)) )
      { tbl_trail_answer *a = tt_alloc(sizeof(*a));
	a->type   = TT_ANSWER;
	a->atrie  = atrie;
	a->answer = node;

	if ( isoff(atrie, TRIE_ISTRACKED) )
	  set(atrie, TRIE_ISTRACKED);
      }
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
tt_abolish_table(trie *atrie) is called  when   atrie  is  abolished. It
discards all answers that have been registered with this table.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
tt_abolish_table(trie *atrie)
{ GET_LD
  tbl_trail *tt;

  if ( (tt=LD->transaction.table_trail) )
  { size_t *base = baseBuffer(&tt->actions, size_t);
    size_t *top  = topBuffer(&tt->actions, size_t);

    while(top>base)
    { tbl_trail_any *tsz;
      size_t bytes = *--top;

      top = addPointer(top, -bytes);
      tsz = (tbl_trail_any*)top;

      switch(tsz->type)
      { case TT_ANSWER:
	{ tbl_trail_answer *ta = (tbl_trail_answer*)tsz;

	  if ( ta->atrie == atrie )
	  { ta->atrie = NULL;
	    ta->answer = NULL;
	  }

	  break;
	}
	default:
	  assert(0);
      }
    }
  }
}


int
transaction_commit_tables(DECL_LD)
{ tbl_trail *tt;

  if ( (tt=LD->transaction.table_trail) )
  { size_t *base = baseBuffer(&tt->actions, size_t);
    size_t *top  = topBuffer(&tt->actions, size_t);

    LD->transaction.table_trail = NULL;

    while(top>base)
    { tbl_trail_any *tsz;
      size_t bytes = *--top;

      top = addPointer(top, -bytes);
      tsz = (tbl_trail_any*)top;

      switch(tsz->type)
      { case TT_ANSWER:
	  break;
	default:
	  assert(0);
      }
    }

    tbl_trail_free(tt);
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Rollback a new monotonic anwser. If the   table is eager this is simple:
just remove the answer. If it is lazy, the answer may be propagated into
the queues of affected tables, so we need to prune these.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
tt_rollback_answer(trie *atrie, trie_node *answer)
{ idg_node *idg;

  DEBUG(MSG_TABLING_TRANSACTION,
	print_answer("Rollback: ", answer));

  if ( (idg=atrie->data.IDG) && idg->lazy )
  { word v = answer->value;

    answer->value = 0;
    prune_deleted_mdeps(idg);
    answer->value = v;
  }

  trie_delete(atrie, answer, true);
}


static bool
tt_rollback_tables(Table affected)
{ int rc = true;

  FOR_TABLE(affected, n, v)
  { atom_t symbol = (atom_t)n;
    int flags = (int)(uintptr_t) v;
    trie *atrie = symbol_trie(symbol);
    idg_node *n;

    DEBUG(0,assert(flags==TT_TBL_INVALIDATE));
    (void)flags;

    if ( (n=atrie->data.IDG) )
    { int flags = IDG_CHANGED_NODE;

      if ( n->monotonic )
	flags |= IDG_CHANGED_MONO;

      if ( !idg_changed(atrie, flags) )
	rc = false;		/* can this happen? */
      if ( n->monotonic && !n->force_reeval )
      { n->force_reeval = true;	/* dependents lose their source too */
	idg_propagate_change(n, IDG_PROPAGATE_FORCE);
      }
    }
  }

  return rc;
}


static bool
tt_rollback_actions(Buffer b)
{ size_t *base = baseBuffer(b, size_t);
  size_t *top  = topBuffer(b, size_t);

  while( top > base )
  { tbl_trail_any *tsz;
    size_t bytes = *--top;

    top = addPointer(top, -bytes);
    tsz = (tbl_trail_any*)top;

    switch(tsz->type)
    { case TT_ANSWER:
      { tbl_trail_answer *ta = (tbl_trail_answer*)tsz;

	if ( ta->atrie )
	  tt_rollback_answer(ta->atrie, ta->answer);
	break;
      }
      default:
	assert(0);
    }
  }

  return true;
}


/* Rollback the tables of a transaction.  The tables we invalidate need
 * not be recorded in the trail: as we do not re-evaluate them, they do
 * not depend on the changes of the parent transaction.  For a nested
 * transaction, we are still inside the transaction, so we must disable
 * recording explicitly.
 */

int
transaction_rollback_tables(DECL_LD)
{ tbl_trail *tt;
  int rc = true;

  if ( (tt=LD->transaction.table_trail) )
  { gen_t gen = LD->transaction.generation;

    LD->transaction.table_trail = NULL;
    LD->transaction.generation = 0;
    rc = tt_rollback_tables(tt->tables);
    rc = tt_rollback_actions(&tt->actions) && rc;
    LD->transaction.generation = gen;

    tbl_trail_free(tt);
  }

  return rc;
}

void
merge_tabling_trail(tbl_trail *into, tbl_trail *from)
{ size_t bytes = sizeOfBuffer(&from->actions);
  void *to = allocFromBuffer(&into->actions, bytes);

  memcpy(to, baseBuffer(&from->actions, char), bytes);
  discardBuffer(&from->actions);
  freeHeap(from, sizeof(*from));
}


		 /*******************************
		 *	 IDG CONSTRUCTION	*
		 *******************************/

/* IDG nodes, their edge sets and the registry are allocated from the
   pool of the answer trie, so they count as table space.  NULL if the
   pool is exhausted, raising a resource error.
*/

static inline alloc_pool *
idg_pool(const idg_node *n)
{ return n->atrie->alloc_pool;
}

static idg_node *
idg_new(trie *atrie)
{ alloc_pool *pool = atrie->alloc_pool;
  idg_node *n;
  idg_registry *reg;

  if ( !(n = alloc_from_pool(pool, sizeof(*n))) )
    return NULL;
  memset(n, 0, sizeof(*n));
  n->magic = IDG_NODE_MAGIC;
  n->atrie = atrie;

#ifdef O_PLMT
  if ( ison(atrie, TRIE_ISSHARED) )
  { reg = GD->tabling.idg_registry;
  } else
#endif
  { GET_LD

    if ( !(reg=LD->tabling.idg_registry) )
      reg = LD->tabling.idg_registry = idg_registry_new();
  }
  size_t index = idg_registry_add(reg, n, pool);
  if ( index > UINT_MAX )		/* includes (size_t)-1: error */
  { if ( index != (size_t)-1 )
    { idg_registry_delete(reg, index);
      PL_resource_error("table_space");
    }
    free_to_pool(pool, n, sizeof(*n));
    return NULL;
  }
  n->registry_index = (unsigned)index;
  n->registry = reg;

  return n;
}

/* The IDG nodes of the thread described by ld are released */

static void
idg_release_registry(PL_local_data_t *ld)
{ idg_registry *reg;

  if ( (reg=ld->tabling.idg_registry) )
  { ld->tabling.idg_registry = NULL;
    idg_registry_release(reg);
  }
}

/* The monotonic dependencies of n (see idg_mono) */

static inline TablePP
idg_mono_deps(const idg_node *n)
{ idg_mono *m = n->mono;

  return m ? m->deps : NULL;
}

static inline trie *
idg_mono_index(const idg_node *n)
{ idg_mono *m = n->mono;

  return m ? m->index : NULL;
}

static inline TablePP
idg_mono_index_deps(const idg_node *n)
{ idg_mono *m = n->mono;

  return m ? m->index_deps : NULL;
}

/* Make sure n has an idg_mono.  Returns NULL after raising a resource
   error.  It is freed with the node (idg_free_node()).
*/

static idg_mono *
idg_ensure_mono(idg_node *n)
{ idg_mono *m;

  if ( !(m=n->mono) )
  { if ( !(m=alloc_from_pool(idg_pool(n), sizeof(*m))) )
      return NULL;
    memset(m, 0, sizeof(*m));
    if ( !COMPARE_AND_SWAP_PTR(&n->mono, NULL, m) )
    { free_to_pool(idg_pool(n), m, sizeof(*m));
      m = n->mono;
    }
  }

  return m;
}

/* Where replaced blocks of the edge sets of n go: NULL if only this
   thread accesses them.  See pl-idgset.h.
*/

static inline idg_set_block **
idg_lingering(idg_node *n)
{ if ( n->concurrent || ison(n->atrie, TRIE_ISSHARED) )
    return &n->lingering;

  return NULL;
}

/* The chain of monotonic dependencies of the edge child->parent or NULL */

static inline idg_mdep *
idg_mdeps(idg_node *child, idg_node *parent)
{ GET_LD
  TablePP t;

  if ( (t=idg_mono_deps(child)) )
    return lookupHTablePP(t, parent);

  return NULL;
}

static void	idg_free_affected(void *p, void *ctx);
static void	idg_free_dependent(void *p, void *ctx);

static void
idg_clean_affected(idg_node *node)
{ idg_set_clear(&node->affected, idg_free_affected, node,
		idg_lingering(node), idg_pool(node));
}

static void
idg_clean_dependent(idg_node *node)
{ idg_set_clear(&node->dependent, idg_free_dependent, node,
		idg_lingering(node), idg_pool(node));
}


static void
idg_reset(idg_node *node)
{ idg_clean_affected(node);
  idg_clean_dependent(node);
  node->answer_count = 0;
  node->new_answer   = false;
  node->reevaluating = false;
  node->force_reeval = false;
  node->falsecount   = 0;
#ifdef O_PLMT
  free_mono_pending(&node->mono_pending);
#endif
}

static void
idg_free_node(void *ptr, void *ctx)
{ idg_node *n = ptr;

  if ( n->mono )
    free_to_pool(ctx, n->mono, sizeof(idg_mono));
  free_to_pool(ctx, ptr, sizeof(idg_node));
}

static void
idg_destroy(idg_node *node)
{ TablePP table;

  idg_clean_affected(node);
  idg_clean_dependent(node);
  if ( node->mono && (table=node->mono->deps) )
  { node->mono->deps = NULL;
    destroyHTablePP(table);
  }
  mono_index_release(node);
#ifdef O_PLMT
  free_mono_pending(&node->mono_pending);
#endif
  idg_set_free_lingering(&node->lingering, idg_pool(node));
  idg_registry_delete(node->registry, node->registry_index);

  idg_free_or_defer(idg_free_node, node, idg_pool(node));
}

static void
idg_free_mdeps_affected(void *p, void *ctx)
{ idg_free_mdeps(ctx, p);
}

/* As idg_destroy() for a node whose neighbours are all destroyed with it
 * (see clear_variant_table()).  We do not remove the edges from the
 * sets of the neighbours, but we must free the monotonic dependencies
 * of our edges to our parents.  The caller releases the registry.
 */

static void
idg_destroy_private(idg_node *node)
{ TablePP table;

  idg_set_clear(&node->affected,
		idg_mono_deps(node) ? idg_free_mdeps_affected : NULL, node,
		idg_lingering(node), idg_pool(node));
  idg_set_clear(&node->dependent, NULL, NULL,
		idg_lingering(node), idg_pool(node));
  if ( node->mono && (table=node->mono->deps) )
  { node->mono->deps = NULL;
    destroyHTablePP(table);
  }
  mono_index_release(node);
  idg_set_free_lingering(&node->lingering, idg_pool(node));

  idg_free_or_defer(idg_free_node, node, idg_pool(node));
}

/* Free the monotonic dependencies of one (child, parent) edge, the chain
   ending in the child node.  Each key of the child's mono_index belongs
   to one parent, so it goes with its edge.
*/

static idg_node *
free_mdep_chain(idg_node *child)
{ idg_node *src = child;

  while ( src->magic != IDG_NODE_MAGIC )
    src = ((idg_mdep*)src)->next.child;

  while ( child->magic != IDG_NODE_MAGIC )
  { idg_mdep *mdep = (idg_mdep*)child;

    child = mdep->next.child;
    if ( mdep->index_node && idg_mono_index_deps(src) &&
	 lookupHTablePP(idg_mono_index_deps(src), mdep->index_node) == mdep )
    { deleteHTablePP(idg_mono_index_deps(src), mdep->index_node);
      trie_delete(idg_mono_index(src), mdep->index_node, true);
    }
    free_mdep(mdep);
  }

  return child;
}

/* Free the monotonic dependencies of the edge child->parent */

static void
idg_free_mdeps(idg_node *child, idg_node *parent)
{ GET_LD
  idg_mdep *mdep;

  if ( idg_mono_deps(child) &&
       (mdep=deleteHTablePP(idg_mono_deps(child), parent)) )
    free_mdep_chain((idg_node*)mdep);
}

/* The edge child->parent is removed from child->affected (p is the
   parent) and parent->dependent (p is the child).  Remove the other
   half.
*/

static void
idg_free_affected(void *p, void *ctx)
{ idg_node *parent = p;
  idg_node *child  = ctx;

  idg_free_mdeps(child, parent);
  if ( !idg_set_delete(&parent->dependent, child, idg_lingering(parent),
		       idg_pool(parent)) )
    Sdprintf("OOPS: idg_free_affected() failed to delete backlink\n");
}

static void
idg_free_dependent(void *p, void *ctx)
{ idg_node *child  = p;
  idg_node *parent = ctx;

  if ( idg_set_delete(&child->affected, parent, idg_lingering(child),
		      idg_pool(child)) )
  { trie *ctrie = child->atrie;

    idg_free_mdeps(child, parent);
    if ( ctrie->data.worklist == WL_DYNAMIC &&
	 isoff(ctrie, TRIE_ISSHARED) &&
	 idg_set_is_empty(&child->affected) )
    { GET_LD
      LD->tabling.dyn_orphan_events++;	/* see sweep_orphan_dynamic_tables() */
    }
  } else
    Sdprintf("OOPS: idg_free_dependent() failed to delete backlink\n");
}


/**
 * Throw error(dependency_error(shared(Parent), private(Child)), _)
 */

#define idg_dependency_error(parent, child) LDFUNC(idg_dependency_error, parent, child)
static bool
idg_dependency_error(DECL_LD idg_node *parent, idg_node *child)
{ term_t av;

  return ( (av=PL_new_term_refs(3)) &&
	   unify_trie_term(parent->atrie->data.variant, NULL, av+0) &&
	   unify_trie_term(child->atrie->data.variant,  NULL, av+1) &&
	   PL_unify_term(av+2,
			 PL_FUNCTOR, FUNCTOR_error2,
			   PL_FUNCTOR_CHARS, "dependency_error", 2,
			     PL_FUNCTOR_CHARS, "shared", 1, PL_TERM, av+0,
			     PL_FUNCTOR_CHARS, "private", 1,PL_TERM, av+1,
			   PL_VARIABLE) &&
	   PL_raise_exception(av+2));
}


#define idg_dependency_error_dyncall(parent, call) LDFUNC(idg_dependency_error_dyncall, parent, call)
static bool
idg_dependency_error_dyncall(DECL_LD idg_node *parent, term_t call)
{ term_t av;

  return ( (av=PL_new_term_refs(2)) &&
	   unify_trie_term(parent->atrie->data.variant, NULL, av+0) &&
	   PL_unify_term(av+1,
			 PL_FUNCTOR, FUNCTOR_error2,
			   PL_FUNCTOR_CHARS, "idg_dependency_error", 2,
			     PL_FUNCTOR_CHARS, "shared", PL_TERM, av+0,
			     PL_FUNCTOR_CHARS, "private", PL_TERM, call,
			   PL_VARIABLE) &&
	   PL_raise_exception(av+1));
}


#define idg_dependency_error_mono(src_trie, dst_trie) LDFUNC(idg_dependency_error_mono, src_trie, dst_trie)
static bool
idg_dependency_error_mono(DECL_LD trie *src_trie, trie *dst_trie)
{ term_t av;

  return ( (av=PL_new_term_refs(3)) &&
	   unify_trie_term(dst_trie->data.variant, NULL, av+0) &&
	   unify_trie_term(src_trie->data.variant,  NULL, av+1) &&
	   PL_unify_term(av+2,
			 PL_FUNCTOR, FUNCTOR_error2,
			   PL_FUNCTOR_CHARS, "dependency_error", 2,
			     PL_TERM, av+0,
			     PL_FUNCTOR_CHARS, "monotonic", 1,PL_TERM, av+1,
			   PL_VARIABLE) &&
	   PL_raise_exception(av+2));
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Create a bi-directional link between parent and   child node. We use the
hash tables as sets only, but we use   the _other side_ as entry _value_
to recover the full link and allow   ->free_symbol()  to delete the back
pointer.

For monotonic tabling we need to store   the continuation along with the
edge. This is passed as  a  Prolog   term  in  the `dep` parameter. This
causes the link from the child to   the parent (child->affected) to be a
pointer to an `mdep` structure. See new_mdep().

(*) An invalid child, or a child that is being re-evaluated, decrements
the falsecount of all nodes it affects when it becomes valid without
changes.  A new edge from such a child to a complete parent that is not
being re-evaluated must thus count, or the parent becomes valid while
another of its dependencies is still invalid.  This happens if
monotonic propagation into the parent calls an invalid table.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define idg_add_child(parent, child, dep, flags) LDFUNC(idg_add_child, parent, child, dep, flags)

/* An answer table indexes its monotonic dependencies; a dynamic call
   variant's are found through its predicate's variant trie, and shared
   tables keep their chains.
*/

static inline bool
mono_indexable(const idg_node *n)
{ return ( n->atrie->data.worklist != WL_DYNAMIC &&
	   isoff(n->atrie, TRIE_ISSHARED) );
}

static bool
idg_add_child(DECL_LD idg_node *parent, idg_node *child, term_t dep, int flags)
{ volatile TablePP t;
  int added;

  DEBUG(MSG_TABLING_IDG,
	{ term_t f = PL_new_term_ref();
	  term_t t = PL_new_term_ref();
	  unify_trie_term( child->atrie->data.variant, NULL, f);
	  unify_trie_term(parent->atrie->data.variant, NULL, t);
	  Sdprintf("IDG: Edge %s", dep ? "(dep) " : "");
	  PL_write_term(Serror, f, 999, 0);
	  Sdprintf(" [fc=%d] -> ", child->falsecount);
	  PL_write_term(Serror, t, 999, 0);
	  Sdprintf(" [fc=%d]\n", parent->falsecount);
	});

  if ( ison(parent->atrie, TRIE_ISSHARED) &&
       isoff(child->atrie, TRIE_ISSHARED) )
    return idg_dependency_error(parent, child);
  if ( ison(child->atrie, TRIE_ISSHARED) &&	/* our private parent */
       isoff(parent->atrie, TRIE_ISSHARED) &&	/* gets a shared child */
       !parent->concurrent )
  { parent->concurrent = true;
    LD->tabling.concurrent_idg_nodes++;	/* see clear_variant_table() */
  }

					/* both halves or neither */
  if ( (added=idg_set_add(&child->affected, parent, idg_lingering(child),
			  idg_pool(child))) < 0 )
    return false;
  if ( idg_set_add(&parent->dependent, child, idg_lingering(parent),
		   idg_pool(parent)) < 0 )
  { if ( added )
      idg_set_delete(&child->affected, parent, idg_lingering(child),
		     idg_pool(child));
    return false;
  }
  if ( added && (child->falsecount > 0 || child->reevaluating) && /* (*) */
       !parent->reevaluating && !table_is_incomplete(parent->atrie) )
    ATOMIC_INC(&parent->falsecount);

  if ( dep )
  { idg_mdep *mdep0 = idg_mdeps(child, parent); /* chain old dependency */
    idg_mdep *mdep;

    if ( !mdep0 )
      mdep0 = (idg_mdep*)child;			/* a chain ends in the child */

    switch( idg_mono_index(child) ? mono_index_find(child, parent, dep, &mdep)
			      : find_dep(mdep0, dep, &mdep) )
    { case true:
	break;
      case false:
	DEBUG(MSG_TABLING_IDG,
	      Sdprintf("  New dependency\n"));
	if ( !idg_ensure_mono(child) )
	  return false;
	if ( !(mdep=new_mdep(dep)) )
	  return false;
	if ( child->lazy )
	  parent->lazy = true;
	if ( parent->lazy )
	  mdep->lazy = true;
					/* index the second and later */
	if ( mono_indexable(child) &&
	     (idg_mono_index(child) || child->mono_dep_seen) &&
	     !( (idg_mono_index(child) || mono_index_build(child)) &&
		mono_index_insert(child, parent, mdep, dep) ) )
	{ free_mdep(mdep);
	  return false;
	}
	child->mono_dep_seen = true;
	mdep->next.any = mdep0;
	if ( !(t=idg_mono_deps(child)) )
	{ t = newHTablePP(4);
	  if ( !COMPARE_AND_SWAP_PTR(&child->mono->deps, NULL, t) )
	  { destroyHTablePP(t);
	    t = child->mono->deps;
	  }
	}
	if ( mdep0 == (idg_mdep*)child )
	  addHTablePP(t, parent, mdep);
	else
	  updateHTablePP(t, parent, mdep);
	break;
      default:
	return false;				   /* resource error */
    }

    if ( mdep->lazy && LD->transaction.generation &&
	 child->atrie->data.worklist == WL_DYNAMIC &&
	 LD->transaction.predicates &&
	 lookupHTablePW(LD->transaction.predicates,
			child->atrie->data.predicate) )
      parent->tt_new_dep = true;
  }

  return true;
}


static bool
idg_init_variant(DECL_LD trie *atrie, Definition def, term_t variant)
{ if ( !atrie->data.IDG )
  { if ( unlikely(!def) )
    { Procedure proc;

      if ( get_procedure(variant, &proc, 0, GP_RESOLVE|GP_EXISTENCE_ERROR) )
	def = proc->definition;
      else
	return false;
    }

    if ( (def->tabling && ison(def->tabling, TP_MONOTONIC|TP_INCREMENTAL)) )
    { idg_node *n = idg_new(atrie);

      if ( !n )
	return false;
      if ( def->tabling )
      { if ( ison(def->tabling, TP_MONOTONIC) )
	  n->monotonic = true;
	if ( ison(def->tabling, TP_LAZY) )
	  n->lazy = true;
      }

      if ( !COMPARE_AND_SWAP_PTR(&atrie->data.IDG, NULL, n) )
	idg_destroy(n);
    }
  }

  return true;
}


/* Set the current node.  As all users only consider tables that have an
 * IDG node, a table without one is the same as no current node.  This
 * avoids creating a symbol for the trie of such tables.
 */

static bool
set_idg_current(DECL_LD trie *atrie)
{ Word p;

  if ( atrie && !atrie->data.IDG )
    atrie = NULL;
  if ( !atrie && isVar(*valTermRef(LD->tabling.idg_current)) )
    return true;

  if ( !ensureGlobalSpace(0, ALLOW_GC) )
    return false;
  p = valTermRef(LD->tabling.idg_current);
  TrailAssignment(p);
  if ( atrie )
    *p = trie_symbol(atrie);
  else
    setVar(*p);

  return true;
}

static trie *
idg_current(DECL_LD)
{ word current = *valTermRef(LD->tabling.idg_current);

  if ( current )
  { DEBUG(0, assert(isAtom(current)));
    return symbol_trie(word2atom(current));
  }

  return NULL;
}



/** Add an edge from the current node to the new child represented
 * by `atrie`.  If `ctrie` is given it is used.  Otherwise idg_current()
 * is used.
 *
 *   - true:  created a dependency
 *   - false: something is wrong
 *   - -1:    there is no current node
 */

static int
idg_add_edge(DECL_LD trie *atrie, trie *ctrie)
{ if ( atrie->data.IDG )
  { if ( !ctrie )
      ctrie = idg_current();

    if ( ctrie && ctrie->data.IDG )
      return idg_add_child(ctrie->data.IDG, atrie->data.IDG, 0, 0);
  }

  return -1;
}

/** '$idg_add_edge'(+ATrie) is det.
 *
 * Add a child to the current dependency tree.  Used by tnot/1
 * if the tnot is resolved from an already existing table.
 */

static
PRED_IMPL("$idg_add_edge", 1, idg_add_edge, 0)
{ PRED_LD
  trie *ctrie = idg_current();

  if ( ctrie && ctrie->data.IDG )
  { trie *atrie;

    if ( get_trie(A1, &atrie) )
      return !!idg_add_edge(atrie, ctrie);

    return false;
  }

  return true;
}


/** '$idg_set_current'(-OldCurrent, +ATrie)
 *
 * Set the current to Atrie and return the old current.  ATrie is unbound
 * for a fresh table that has no IDG node.  See '$tbl_variant_table'/6.
 */

static
PRED_IMPL("$idg_set_current", 2, idg_set_current, 0)
{ PRED_LD
  trie *atrie = NULL;

  if ( PL_is_variable(A2) || get_trie(A2, &atrie) )
  { atom_t current;

    if ( (current = word2atom(*valTermRef(LD->tabling.idg_current))) )
    { if ( !PL_unify_atom(A1, current) )
	return false;
    }
    return set_idg_current(atrie);
  }

  return false;
}


/** '$idg_add_dyncall'(+Variant)
 *
 * Called on a call to an incremental dynamic predicate.
 *
 * (*) If we make a call we should reset the `falsecount` to 0 as this
 * may have added a new dependency.  Ideally we should keep track of the
 * edges we have signalled, although we need to lookup the dynamic trie
 * from the assert/removed variant anyway and propagation to node that
 * have already been triggered stop quickly.  Setting the `falsecount`
 * to zero should be considered similar to re-evaluating an incremental
 * tabled predicate when it is called.
 */

#define trie_for_dynamic_predicate(def, ctrie, variant) LDFUNC(trie_for_dynamic_predicate, def, ctrie, variant)
static trie *
trie_for_dynamic_predicate(DECL_LD Definition def, trie *ctrie, term_t variant)
{ trie *atrie;
  int flags = (AT_CREATE|AT_NOCLAIM);

  if ( ison(ctrie, TRIE_ISSHARED) )
  { flags |= AT_SHARED;

    /* a shared table cannot depend on a thread-local predicate */
    /* TBD: Avoid the procedure lookup! */
    if ( !def )
    { Procedure proc;

      if ( get_procedure(variant, &proc, 0, GP_RESOLVE) &&
	   ison(proc->definition, P_THREAD_LOCAL) )
      { return idg_dependency_error_dyncall(ctrie->data.IDG,
					    variant),NULL;
      }
    } else if ( ison(def, P_THREAD_LOCAL) )
    { return idg_dependency_error_dyncall(ctrie->data.IDG, variant),NULL;
    }
  } else
  { flags |= AT_PRIVATE;
  }

  if ( (atrie=get_answer_table(NULL, variant, 0, NULL, flags)) )
  { if ( !atrie->data.IDG )
    { idg_node *n;

      assert(!atrie->data.worklist || atrie->data.worklist == WL_GROUND);
      atrie->data.worklist = WL_DYNAMIC;
      atrie->data.predicate = def;
#ifdef O_PLMT
      if ( isoff(ctrie, TRIE_ISSHARED) && !update_log_subscribe() )
	return NULL;
#endif
      if ( !(n = idg_new(atrie)) )
	return NULL;
      if ( !COMPARE_AND_SWAP_PTR(&atrie->data.IDG, NULL, n) )
	idg_destroy(n);
    }

    atrie->data.IDG->falsecount = 0;	/* see (*) above */

    return atrie;
  }

  return NULL;
}


int
idg_add_dyncall(DECL_LD Definition def, trie *ctrie, term_t variant)
{ trie *atrie;

  if ( (atrie=trie_for_dynamic_predicate(def, ctrie, variant)) )
    return idg_add_edge(atrie, ctrie) != false;

  return false;
}


static
PRED_IMPL("$idg_add_dyncall", 1, idg_add_dyncall, 0)
{ PRED_LD
  trie *ctrie = idg_current();

  if ( ctrie && ctrie->data.IDG )
    return idg_add_dyncall(NULL, ctrie, A1);

  return true;
}


static bool
idg_set_current_wl(DECL_LD term_t wlref)
{ worklist *wl;

  if ( get_worklist(wlref, &wl) )
  { trie *atrie = wl->table;

    DEBUG(MSG_TABLING_IDG,
	  { term_t t = PL_new_term_ref();
	    unify_trie_term(atrie->data.variant, NULL, t);
	    Sdprintf("IDG: Set current to ");
	    PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	  });

    return set_idg_current(atrie);
  }

  return false;
}

static
PRED_IMPL("$idg_set_current", 1, idg_set_current, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie_noex(A1, &atrie) )
  { DEBUG(MSG_TABLING_IDG,
	  { term_t t = PL_new_term_ref();
	    unify_trie_term(atrie->data.variant, NULL, t);
	    Sdprintf("IDG: Set current to ");
	    PL_write_term(Serror, t, 999, PL_WRT_NEWLINE);
	  });

    return set_idg_current(atrie);
  } else
  { return set_idg_current(NULL);
  }

  return true;
}


static
PRED_IMPL("$idg_reset_current", 0, idg_reset_current, 0)
{ PRED_LD

  return set_idg_current(NULL);
}


		 /*******************************
		 *	    IDG QUERYING	*
		 *******************************/

typedef struct idg_edge_state
{ trie *	atrie;
  const idg_set *set;
  idg_set_enum	en;
  atom_t	dir;
  int		fixed_dir;
  int		allocated;
  int		monotonic;
  int		lazy;
  int		force_reeval;
  int		dyn_or_complete;
  trie	       *deptrie;
  idg_mdep     *dependencies;
} idg_edge_state;


static bool
advance_idg_edge_state(idg_edge_state *state)
{
retry:
  if ( state->monotonic &&
       state->dependencies &&
       state->dependencies->next.any &&
       state->dependencies->next.dep->magic == IDG_MDEP_MAGIC )
  { state->dependencies = state->dependencies->next.dep;
    return true;
  }

  idg_node *n;
  if ( (n=idg_set_next(&state->en)) )
  { idg_node *self = state->atrie->data.IDG;
    idg_mdep *mdep;

    if ( state->dir == ATOM_affected )	/* edge self->n */
      mdep = idg_mdeps(self, n);
    else if ( state->lazy )		/* edge n->self */
      mdep = idg_mdeps(n, self);
    else
      mdep = NULL;

    state->dependencies = NULL;
    if ( mdep )
    { state->dependencies = mdep;
      state->force_reeval = n->force_reeval;
    }

    state->deptrie = n->atrie;		/* no symbol: not a root */
    return true;
  } else
  { if ( !state->fixed_dir && state->dir == ATOM_affected )
    { idg_node *self = state->atrie->data.IDG;

      if ( !idg_set_is_empty(&self->dependent) )
      { state->dir = ATOM_dependent;
	state->set = &self->dependent;
	idg_set_enum_init(&state->en, state->set);
	goto retry;
      }
    }
  }

  return false;
}

static void
free_idg_edge_state(idg_edge_state *state)
{ if ( state->allocated )
    freeForeignState(state, sizeof(*state));
}

static idg_edge_state *
save_idg_edge_state(idg_edge_state *state)
{ if ( !state->allocated )
  { idg_edge_state *n = allocForeignState(sizeof(*n));

    *n = *state;
    n->allocated = true;
    return n;
  }

  return state;
}

#define IDG_MONO_AFFECTS 0x1


static foreign_t
idg_edge_gen(term_t from, term_t dir, term_t To, term_t dep, term_t depref,
	     term_t answers, term_t status, int flags, control_t PL__ctx)
{ PRED_LD
  idg_edge_state sbuf;
  idg_edge_state *state;
  term_t t = 0;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { trie *to;

      state = &sbuf;
      memset(state, 0, sizeof(*state));

      if ( !get_trie(from, &state->atrie) )
	return false;
      if ( !state->atrie->data.IDG )
	return false;

      if ( !dir )
      { state->fixed_dir = true;
	if ( status )			/* '$idg_false_edge'/3 */
	{ state->lazy    = false;
	  state->dir     = ATOM_dependent;
	  state->set     = &state->atrie->data.IDG->dependent;
	} else
	{ state->monotonic = true;
	  if ( answers )		/* '$idg_mono_affects_lazy'/5 */
	  { if ( !state->atrie->data.IDG->lazy )
	      return false;
	    state->lazy    = true;
	    state->dir     = ATOM_dependent;
	    state->set     = &state->atrie->data.IDG->dependent;
	  } else			/* '$idg_mono_affects[_eager]'/3 */
	  { state->lazy    = false;
	    state->dir     = ATOM_affected;
	    state->set     = &state->atrie->data.IDG->affected;
	  }
	}
      } else if ( PL_is_variable(dir) )
      { idg_node *self = state->atrie->data.IDG;

	if ( !idg_set_is_empty(&self->affected) )
	{ state->dir = ATOM_affected;
	  state->set = &self->affected;
	} else if ( !idg_set_is_empty(&self->dependent) )
	{ state->dir = ATOM_dependent;
	  state->set = &self->dependent;
	  if ( !PL_unify_atom(dir, ATOM_dependent) )
	    return false;
	  state->fixed_dir = true;
	} else
	  return false;
      } else if ( PL_get_atom_ex(dir, &state->dir) )
      { state->fixed_dir = true;
	if ( state->dir == ATOM_affected )
	  state->set = &state->atrie->data.IDG->affected;
	else if ( state->dir == ATOM_dependent )
	  state->set = &state->atrie->data.IDG->dependent;
	else
	  return PL_domain_error("idg_edge_dir", dir);
      }

      if ( !state->set || idg_set_is_empty(state->set) )
	return false;

      if ( PL_is_variable(To) )
      { idg_set_enum_init(&state->en, state->set);
	if ( advance_idg_edge_state(state) )
	  break;
	free_idg_edge_state(state);
	return false;
      } else if ( get_trie(To, &to) )
      { return to->data.IDG && idg_set_contains(state->set, to->data.IDG);
      }
    }
    case FRG_REDO:
      state = CTX_PTR;			/* counted by mdep_walk_suspend() */
      break;
    case FRG_CUTTED:
      state = CTX_PTR;
      if ( state->monotonic )
	mdep_walk_end();
      free_idg_edge_state(state);
      return true;
    default:
      assert(0);
      return false;
  }

  if ( dep && !(t = PL_new_term_ref()) )
    goto out_error;

  Mark(fli_context->mark);
  do
  { if ( dep )				/* monotonic dependency */
    { idg_mdep *mdep;

#ifdef O_PLMT
      if ( state->force_reeval && (flags & IDG_MONO_AFFECTS) &&
	   state->dependencies && state->deptrie )
      { idg_node *dn = state->deptrie->data.IDG;

	if ( dn && idg_shared(dn) )	/* see (*) */
	  idg_count_change(dn, IDG_CHANGED_NODE);
      }
#endif

      if ( (mdep=state->dependencies) &&
	   mdep->magic == IDG_MDEP_MAGIC &&	/* not dead */
	   (state->lazy == mdep->lazy || (flags & IDG_MONO_AFFECTS)) &&
	   !state->force_reeval )
      { if ( answers )
	{ int rc;

	  if ( !(flags & IDG_MONO_AFFECTS) &&
	       !(mdep->queue && !isEmptyBuffer(mdep->queue)) )
	    goto next;			/* no answers on this dependency */

	  if ( (rc=mdep_unify_answers(answers, mdep)) == -1 )
	    goto out_error;
	  if ( rc == 0 )
	    goto next;			/* no real answers */

	  if ( !PL_unify_pointer(depref, mdep) )
	    goto out_error;

	}

	if ( !put_fastheap(mdep->dependency, t) )
	  goto out_error;
	if ( !PL_unify(t, dep) )
	{ if ( PL_exception(0) )
	    goto out_error;
	  goto next;			/* dependency does not match dep */
	}
      } else
      { goto next;
      }
    }

    if ( status )			/* '$idg_false_edge'/3 */
    { trie *dtrie = state->deptrie;
      atom_t astat;

      if ( (astat=table_status_reeval_wait(dtrie)) )
      { if ( astat == ATOM_dynamic || astat == ATOM_complete )
	{ if ( state->dyn_or_complete )
	    goto next;
	  else
	    state->dyn_or_complete = true;
	}

	if ( !PL_unify_atom(status, astat) )
	  goto out_error;
      } else
      { goto out_error;			/* Deadlock */
      }
    }

    if ( PL_unify_atom(To, trie_symbol(state->deptrie)) )
    { if ( state->fixed_dir ||
	   PL_unify_atom(dir, state->dir) )
      { if ( advance_idg_edge_state(state) )
	{ if ( state->monotonic && CTX_CNTRL == FRG_FIRST_CALL )
	    mdep_walk_suspend();
	  ForeignRedoPtr(save_idg_edge_state(state));
	}
	if ( state->monotonic && CTX_CNTRL == FRG_REDO )
	  mdep_walk_end();
	free_idg_edge_state(state);
	return true;
      }
    }

    if ( PL_exception(0) )
      goto out_error;

  next:
    Undo(fli_context->mark);
  } while(advance_idg_edge_state(state));

out_fail:
  if ( state->monotonic && CTX_CNTRL == FRG_REDO )
    mdep_walk_end();
  free_idg_edge_state(state);
  return false;

out_error:
  assert(PL_exception(0));
  goto out_fail;
}


/** '$idg_edge'(+ATrie, ?Direction, -DTrie)
 *
 * Enumerate over the edges of the dependency graph.
 */

static
PRED_IMPL("$idg_edge", 3, idg_edge, PL_FA_NONDETERMINISTIC)
{ return idg_edge_gen(A1, A2, A3, 0, 0, 0, 0, 0, PL__ctx);
}

/** '$idg_false_edge'(+ATrie, -DTrie, -Status)
 *
 *  Similar to '$idg_edge'(ATrie, dependent, DTrie), but only generates
 *  one solution for dynamic and complete edges. Also produces the
 *  status for DTrie as '$tbl_reeval_wait'/2.
 */

static
PRED_IMPL("$idg_false_edge", 3, idg_false_edge, PL_FA_NONDETERMINISTIC)
{ return idg_edge_gen(A1, 0, A2, 0, 0, 0, A3, 0, PL__ctx);
}

/* (*) We do not propagate into a forced table: its next evaluation
 * computes it from scratch.  If the table is shared, another thread may
 * be evaluating it and have read the changed predicate before the
 * change.  Counting the change makes idg_eval_end() invalidate the
 * table again.  See "Shared tables and concurrent changes".
 */

/** '$idg_mono_affects_eager'(+SrcTrie, -DstTrie, -Dependency)
 */

static
PRED_IMPL("$idg_mono_affects_eager", 3, idg_mono_affects_eager,
	  PL_FA_NONDETERMINISTIC)
{ return idg_edge_gen(A1, 0, A2, A3, 0, 0, 0, IDG_MONO_AFFECTS, PL__ctx);
}

/** '$idg_mono_affects'(+SrcTrie, -DstTrie, -Dependency)
 */

static
PRED_IMPL("$idg_mono_affects", 3, idg_mono_affects,
	  PL_FA_NONDETERMINISTIC)
{ return idg_edge_gen(A1, 0, A2, A3, 0, 0, 0, IDG_MONO_AFFECTS, PL__ctx);
}

/** '$idg_mono_affects_lazy'(+DstTrie, -SrcTrie, -Dependency, -Answers)
 *
 * True when Answer needs to be propagated through Dependency to update
 * DstTrie.
 */

static
PRED_IMPL("$idg_mono_affects_lazy", 5, idg_mono_affects_lazy,
	  PL_FA_NONDETERMINISTIC)
{ return idg_edge_gen(A1, 0, A2, A3, A4, A5, 0, 0, PL__ctx);
}

/** '$idg_mono_index'(+SrcTrie, -Index) is semidet.
 *
 * Index is the trie that indexes the monotonic dependencies of SrcTrie
 * as SrcSkeleton-DstTrie, if SrcTrie has one; see mono_index_build().
 */

static
PRED_IMPL("$idg_mono_index", 2, idg_mono_index, 0)
{ PRED_LD
  trie *atrie;
  idg_node *n;

  return ( get_trie(A1, &atrie) &&
	   (n=atrie->data.IDG) && idg_mono_index(n) &&
	   PL_unify_atom(A2, idg_mono_index(n)->symbol) );
}

/** '$idg_mono_index_deps'(+SrcTrie, +Leaf, +DstTrie, ?Dependency) is nondet.
 *
 * Dependency is a monotonic dependency of DstTrie on SrcTrie stored at
 * Leaf, a leaf of SrcTrie's '$idg_mono_index'/2 as '$trie_gen_node'/3
 * returns it.  As '$idg_mono_affects_eager'/3, this skips a DstTrie that
 * is to be re-evaluated and a dependency that does not unify.
 */

static
PRED_IMPL("$idg_mono_index_deps", 4, idg_mono_index_deps,
	  PL_FA_NONDETERMINISTIC)
{ PRED_LD
  idg_mdep *mdep;
  term_t t;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { trie *atrie, *dtrie;
      idg_node *n;
      void *leaf;

      if ( !get_trie(A1, &atrie) || !(n=atrie->data.IDG) ||
	   !idg_mono_index_deps(n) ||
	   !PL_get_pointer_ex(A2, &leaf) ||
	   !get_trie(A3, &dtrie) )
	return false;
      if ( dtrie->data.IDG && dtrie->data.IDG->force_reeval )
	return false;
      mdep = lookupHTablePP(idg_mono_index_deps(n), leaf);
      break;
    }
    case FRG_REDO:
      mdep = CTX_PTR;			/* counted by mdep_walk_suspend() */
      break;
    case FRG_CUTTED:
      mdep_walk_end();
      return true;
    default:
      assert(0);
      return false;
  }

  bool rc = false;

  if ( !(t=PL_new_term_ref()) )
    goto out;
  Mark(fli_context->mark);
  for(; mdep && mdep->magic == IDG_MDEP_MAGIC; mdep = mdep->same_key)
  { if ( !put_fastheap(mdep->dependency, t) )
      goto out;
    if ( PL_unify(t, A4) )
    { if ( mdep->same_key )
      { if ( CTX_CNTRL == FRG_FIRST_CALL )
	  mdep_walk_suspend();
	ForeignRedoPtr(mdep->same_key);
      }
      rc = true;
      goto out;
    }
    if ( PL_exception(0) )
      goto out;
    Undo(fli_context->mark);
  }

out:
  if ( CTX_CNTRL == FRG_REDO )
    mdep_walk_end();
  return rc;
}


/** '$tbl_node_answer'(+NodeRef, -Answer) is det.
 *
 *  Get the answer associated with a node.  If the answer is moded,
 *  return as Primary/Moded
*/

static
PRED_IMPL("$tbl_node_answer", 2, tbl_node_answer, 0)
{ PRED_LD
  void *ptr;

  return ( PL_get_pointer_ex(A1, &ptr) &&
	   tbl_unify_answer(ptr, A2)
	 );
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) If not-changed propagation re-validates  the   table  someone may be
waiting for it and we must release   ownership  for the table and signal
possible waiters.

It is probably possible we re-validate a   table that is claimed by some
other thread. What should we do in this case?

(**) If we  have  a  normal   incremental  change  (retract  or modified
dependent table) we have to give  up   on  lazy monotonic evaluation for
affected nodes. This means we clean  the monotonic dependency queues and
set `force_reeval` to  make  reeval_node/1   do  the  normal incremental
reevaluation.  This propagates: the  monotonic   dependents  of a forced
node are forced as  well,  as  answers   found  by  its  re-evaluation are
not propagated to them.

(***) We can decrement below zero   if an internal '$mono_reeval_done'/3
completes a component after  which  a   more  external  one propagates a
no-change. Giving up this sanity check is dubious. Possibly we need some
other way to detect this situation.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct idg_propagate_state
{ size_t modified;
  trie *incomplete;				/* hit an incomplete trie */
  idg_node *child;				/* node whose affected we walk */
  idg_set_enum en;
  segstack  stack;
  idg_node  *buf[100];
} idg_propagate_state;

#ifdef O_DEBUG
static const char *
idg_flag_name(int flags)
{ static char buf[100];
  char *s = buf;

  *s = 0;
  if ( flags&IDG_CHANGED_NODE )
  { strcpy(s, "NODE"); s+= strlen(s);
  }
  if ( flags&IDG_CHANGED_MONO )
  { if ( s > buf ) *s++ = '|';
    strcpy(s, "MONO"); s+= strlen(s);
  }
  if ( flags&IDG_PROPAGATE_FORCE )
  { if ( s > buf ) *s++ = '|';
    strcpy(s, "FORCE"); s+= strlen(s);
  }

  return buf;
}
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Shared tables and concurrent changes

A thread may change a shared table, i.e., invalidate it, while another
thread evaluates or re-evaluates the table.  The evaluation may have
read the old state, so the table must be invalid after the evaluation
completes.  We cannot touch the table under evaluation: the evaluation
owns it.  Each change to a shared node increments `changes`.  The
evaluating thread saves `changes` in `eval_changes` when it starts the
evaluation (see idg_eval_start()) and invalidates the table if
`changes` has moved when the evaluation completes (see idg_eval_end()).
A change before idg_eval_start() is visible to the evaluation, so we
need no synchronization beyond a memory barrier: a change either is
seen by the evaluation or is counted after the start.  Note that this
is conservative: a table may be invalidated for a change it has seen.

The invalidation by idg_eval_end() may reach tables that the evaluating
thread is still evaluating, e.g., an outer table that consumes the
completed one.  We count the change for these tables as well
(IDG_CHANGED_DEFERRED), which invalidates them when they complete.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef O_PLMT
static inline bool
idg_shared(const idg_node *n)
{ return ison(n->atrie, TRIE_ISSHARED);
}

/* Count a change to n, which is shared or the change is deferred.  True
 * if n is under evaluation by another thread, or by this thread if the
 * change is deferred.  The evaluating thread handles the change.
 */

static bool
idg_count_change(idg_node *n, int flags)
{ ATOMIC_INC(&n->changes);
  MEMORY_BARRIER();

  if ( n->reevaluating || table_is_incomplete(n->atrie) )
    return ( (flags&IDG_CHANGED_DEFERRED) ||
	     n->atrie->tid != PL_thread_self() );

  return false;
}

static inline void
idg_eval_start(idg_node *n)
{ if ( n )
  { n->eval_changes = n->changes;
    MEMORY_BARRIER();
  }
}

/* Decrement the falsecount of a shared node, but not below zero.  The
 * evaluating thread resets falsecount when it starts re-evaluation.
 */

static bool
idg_shared_dec_falsecount(idg_node *n, size_t *fc)
{ for(;;)
  { unsigned old = n->falsecount;

    if ( old == 0 )
      return false;
    if ( COMPARE_AND_SWAP_UINT(&n->falsecount, old, old-1) )
    { *fc = old-1;
      return true;
    }
  }
}
#endif

#define idg_changed_loop(state, flags) LDFUNC(idg_changed_loop, state, flags)
static void
idg_changed_loop(DECL_LD idg_propagate_state *state, int flags)
{ typedef struct idg_node *IDGNode;

  for(;;)
  { idg_node *next;
    idg_node *n;

    while( (n=idg_set_next(&state->en)) )
    {
      DEBUG(MSG_TABLING_IDG_CHANGED,
	    print_answer_table(
		n->atrie,
		"  IDG: propagate falsecount (%s re-eval=%d, falsecount=%d)",
		(flags&IDG_PROPAGATE_FORCE) ? "->incr" :
		   (flags&IDG_CHANGED_NODE) ? "+1" : "-1",
		n->reevaluating, n->falsecount));

#ifdef O_PLMT
      if ( (flags&(IDG_CHANGED_NODE|IDG_PROPAGATE_FORCE)) &&
	   (idg_shared(n) || (flags&IDG_CHANGED_DEFERRED)) &&
	   idg_count_change(n, flags) )
	continue;				/* evaluation handles it */
#endif

      if ( n->reevaluating )
	continue;

      if ( (flags&IDG_PROPAGATE_FORCE) )	/* See (**) */
      { DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(
		  n->atrie,
		  "  Monotonic to incremental evaluation (I)"));

	if ( n->monotonic && !n->force_reeval )
	{ mdep_empty_queues(idg_mdeps(state->child, n));
	  force_reeval(n);
	  if ( !idg_set_is_empty(&n->affected) ) /* its monotonic */
	  { if ( !pushSegStack(&state->stack, n, IDGNode) ) /* dependents */
	      outOfCore();			   /* lose their source too */
	  }
	}
	continue;
      }

      if ( (flags&IDG_CHANGED_NODE) )		/* Increment falsecount */
      { if ( table_is_incomplete(n->atrie) )
	  state->incomplete = n->atrie;		/* return? */

	if ( n->monotonic && !n->force_reeval && !(flags&IDG_CHANGED_MONO) )
	{ DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(
		  n->atrie,
		  "  Monotonic to incremental evaluation (II)"));

	  mdep_empty_queues(idg_mdeps(state->child, n));
	  force_reeval(n);
	  idg_propagate_change(n, IDG_PROPAGATE_FORCE);
	}

	if ( ATOMIC_INC(&n->falsecount) == 1 )
	{ TRIE_STAT_INC(n, invalidated);
	  if ( !idg_set_is_empty(&n->affected) )
	  { if ( !pushSegStack(&state->stack, n, IDGNode) )
	      outOfCore();
	  }
	}
      } else if ( !table_is_incomplete(n->atrie) &&
		  !n->mono_reevaluating &&
		  (n->monotonic ? n->falsecount > 0 : true /* see (***) */) )
      { size_t fc;				/* Decrement falsecount */

#ifdef O_PLMT
	if ( idg_shared(n) )
	{ if ( !idg_shared_dec_falsecount(n, &fc) )
	    continue;
	} else
#endif
	  fc = ATOMIC_DEC(&n->falsecount);

	if ( fc == 0 )
	{ n->force_reeval = false;

#ifdef O_PLMT
	  if ( ison(n->atrie, TRIE_ISSHARED) && n->atrie->tid )
	  { if ( n->atrie->tid == PL_thread_self() ) /* See (*) */
	      COMPLETE_WORKLIST(n->atrie, (void)0);
	    else
	      Sdprintf("IDG falsecount propagation re-validated a table "
		       "from another thread\n");
	  }
#endif
	  if ( !idg_set_is_empty(&n->affected) )
	  { if ( !pushSegStack(&state->stack, n, IDGNode) )
	      outOfCore();
	  }
	}
      }
    }
    if ( popSegStack(&state->stack, &next, IDGNode) )
    { state->child = next;
      idg_set_enum_init(&state->en, &next->affected);
    } else
      break;
  }
}


static trie *
idg_propagate_change(idg_node *n, int flags)
{ if ( !idg_set_is_empty(&n->affected) )
  { GET_LD
    idg_propagate_state state;

    DEBUG(MSG_TABLING_IDG_CHANGED,
	  print_answer_table(n->atrie, "IDG propagate change (flags=%s)",
			     idg_flag_name(flags)));

    state.modified = 0;
    state.incomplete = NULL;
    initSegStack(&state.stack, sizeof(idg_node*), sizeof(state.buf), state.buf);
    state.child = n;
    idg_set_enum_init(&state.en, &n->affected);
    idg_changed_loop(&state, flags);
    clearSegStack(&state.stack);

    return state.incomplete;
  }

  return NULL;
}


static bool
change_incomplete_error(trie *atrie)
{ GET_LD
  term_t v;

  return ( (v=PL_new_term_ref()) &&
	   unify_trie_term(atrie->data.variant, NULL, v) &&
	   PL_permission_error("update", "variant", v) );
}


static bool
idg_need_invalidated(idg_node *n)
{ if ( n->atrie->data.worklist == WL_DYNAMIC ||
       (n->monotonic && !n->lazy) )
    return !idg_set_is_empty(&n->affected);

  return true;
}


static int
idg_changed(trie *atrie, int flags)
{ idg_node *n;

  DEBUG(MSG_TABLING_IDG_CHANGED,
	print_answer_table(atrie, "IDG: %s change",
			   flags&IDG_CHANGED_MONO ? "lazy monotonic"
						  : "dynamic"));

#ifdef O_PLMT
  if ( (n=atrie->data.IDG) && idg_shared(n) && idg_count_change(n, flags) )
    return true;				/* evaluation handles it */
#endif

  if ( (n=atrie->data.IDG) && n->falsecount == 0 && idg_need_invalidated(n) )
  { trie *incomplete;

    DEBUG(MSG_TABLING_IDG_CHANGED, Sdprintf(" (propagating)\n"));

    if ( table_is_incomplete(atrie) )
    { if ( flags&IDG_CHANGED_MONO )
      { DEBUG(MSG_TABLING_IDG_CHANGED,
	      Sdprintf("Incomplete table: stopping propagation\n"));
	return true;
      }
      return change_incomplete_error(atrie);
    }
    if ( ATOMIC_INC(&n->falsecount) == 1 )
    { TRIE_STAT_INC(n, invalidated);
      if ( (incomplete=idg_propagate_change(n, flags)) )
      { n->falsecount = 0;
	idg_propagate_change(n, 0);
	return change_incomplete_error(incomplete);
      }
    }
  } else
  { DEBUG(MSG_TABLING_IDG_CHANGED,
	  if ( n ) Sdprintf(" (already changed (%d))\n", n->falsecount);
	  else Sdprintf(" (no IDG)\n"));
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Inspecting the IDG of another thread.  idg_reader_registry() enters the
reader section (see pl-idgset.h) and finds the registry of the IDG nodes
of a thread, or of the shared tables if `thread` is `shared`.  The
caller must call idg_reader_exit().  *reg is NULL if the thread has no
IDG nodes.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define idg_reader_registry(thread, reg) \
	LDFUNC(idg_reader_registry, thread, reg)

static bool
idg_reader_registry(DECL_LD term_t thread, idg_registry **reg)
{ atom_t a;

  *reg = NULL;
#ifdef O_PLMT
  if ( PL_get_atom(thread, &a) && a == ATOM_shared )
  { idg_reader_enter();
    *reg = GD->tabling.idg_registry;
    return true;
  } else
  { int tid;
    PL_thread_info_t *info;
    PL_local_data_t *ld;

    if ( !PL_get_thread_id_ex(thread, &tid) )
      return false;
    idg_reader_enter();
    PL_LOCK(L_THREAD);
    if ( (info=GD->thread.threads[tid]) &&
	 (ld=acquire_ldata(info)) )
    { *reg = ld->tabling.idg_registry;
      release_ldata(ld);
    }
    PL_UNLOCK(L_THREAD);
    return true;
  }
#else
  (void)a;
  if ( !PL_get_thread_id_ex(thread, &(int){0}) )
    return false;
  idg_reader_enter();
  *reg = LD->tabling.idg_registry;
  return true;
#endif
}

/* Summarise the IDG nodes of the registry of thread (see
   idg_reader_registry()).  bytes is the table space they use: the
   nodes, the blocks of their edge sets and the slots of the registry.
*/

typedef struct idg_summary
{ size_t	nodes;			/* # IDG nodes */
  size_t	edges;			/* # edges to the nodes they affect */
  size_t	bytes;			/* table space used */
} idg_summary;

#define idg_thread_summary(thread, sum) LDFUNC(idg_thread_summary, thread, sum)

static bool
idg_thread_summary(DECL_LD term_t thread, idg_summary *sum)
{ idg_registry *reg;

  memset(sum, 0, sizeof(*sum));
  if ( !idg_reader_registry(thread, &reg) )
    return false;
  if ( reg )
  { size_t count = idg_registry_count(reg);

    sum->bytes = idg_registry_sizeof(reg);
    for(size_t i=0; i<count; i++)
    { idg_node *n = idg_registry_get(reg, i);

      if ( n )
      { sum->nodes++;
	sum->edges += idg_set_size(&n->affected);
	sum->bytes += ( sizeof(*n) +
			(n->mono ? sizeof(*n->mono) : 0) +
			idg_set_sizeof(&n->affected) +
			idg_set_sizeof(&n->dependent) +
			idg_set_lingering_sizeof(n->lingering) );
      }
    }
  }
  idg_reader_exit();

  return true;
}

/** '$idg_thread_summary'(+Thread, -Nodes, -Edges)
 *
 * Nodes is the number of IDG nodes of Thread and Edges the number of
 * edges from them to the nodes they affect.  Thread may be `shared`
 * for the IDG nodes of the shared tables.  This may be called for any
 * thread.
 */

static
PRED_IMPL("$idg_thread_summary", 3, idg_thread_summary, 0)
{ PRED_LD
  idg_summary sum;

  return ( idg_thread_summary(A1, &sum) &&
	   PL_unify_int64(A2, sum.nodes) &&
	   PL_unify_int64(A3, sum.edges) );
}

/** '$idg_thread_space'(+Thread, -Bytes)
 *
 * Bytes is the table space used by the IDG of Thread: its nodes, the
 * blocks of their edge sets and its registry.  Thread may be `shared`.
 * This may be called for any thread.
 */

static
PRED_IMPL("$idg_thread_space", 2, idg_thread_space, 0)
{ PRED_LD
  idg_summary sum;

  return ( idg_thread_summary(A1, &sum) &&
	   PL_unify_int64(A2, sum.bytes) );
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A map from a pair of pointers to two counters, used to aggregate the IDG
per predicate.  Open addressing, grown at 70% load.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct pair_count
{ uintptr_t	a;
  uintptr_t	b;
  size_t	count;
  size_t	invalid;
} pair_count;

typedef struct pair_map
{ size_t	size;			/* # slots (power of 2) */
  size_t	used;			/* # slots in use */
  pair_count   *entries;
} pair_map;

static inline size_t
pair_hash(uintptr_t a, uintptr_t b)
{ uint64_t h = (uint64_t)a * 0x9e3779b97f4a7c15ULL;

  h ^= (uint64_t)b * 0xc2b2ae3d27d4eb4fULL;
  return (size_t)(h ^ (h >> 29));
}

static void
pair_map_init(pair_map *m)
{ m->size = 64;
  m->used = 0;
  m->entries = allocHeapOrHalt(m->size*sizeof(pair_count));
  memset(m->entries, 0, m->size*sizeof(pair_count));
}

static void
pair_map_free(pair_map *m)
{ freeHeap(m->entries, m->size*sizeof(pair_count));
}

static pair_count *
pair_map_find(pair_count *entries, size_t size, uintptr_t a, uintptr_t b)
{ size_t mask = size-1;
  size_t i = pair_hash(a, b)&mask;

  for(;;)
  { pair_count *e = &entries[i];

    if ( (e->a == a && e->b == b) || (!e->a && !e->b) )
      return e;
    i = (i+1)&mask;
  }
}

/* The entry for (a,b), added with zero counts if it is new.  a or b is
   not NULL.
*/

static pair_count *
pair_map_get(pair_map *m, uintptr_t a, uintptr_t b)
{ pair_count *e = pair_map_find(m->entries, m->size, a, b);

  if ( !e->a && !e->b )
  { if ( (m->used+1)*10 > m->size*7 )
    { size_t nsize = m->size*2;
      pair_count *n = allocHeapOrHalt(nsize*sizeof(pair_count));

      memset(n, 0, nsize*sizeof(pair_count));
      for(size_t i=0; i<m->size; i++)
      { pair_count *o = &m->entries[i];

	if ( o->a || o->b )
	  *pair_map_find(n, nsize, o->a, o->b) = *o;
      }
      freeHeap(m->entries, m->size*sizeof(pair_count));
      m->entries = n;
      m->size = nsize;
      e = pair_map_find(m->entries, m->size, a, b);
    }
    e->a = a;
    e->b = b;
    m->used++;
  }

  return e;
}

#define unify_pred_pi(t, def) LDFUNC(unify_pred_pi, t, def)
static bool
unify_pred_pi(DECL_LD term_t t, Definition def)
{ return unify_definition(MODULE_user, t, def, 0, GP_QUALIFY|GP_NAMEARITY);
}

/** '$idg_predicate_edges'(+Thread, -Nodes, -Edges)
 *
 * Summarize the IDG of Thread (or `shared`) per predicate.  Nodes is a
 * list node(PI, Count, Invalid) holding the number of IDG nodes of the
 * predicate and how many of them are invalid (have a falsecount).
 * Edges is a list edge(From, To, Count), where Count is the number of
 * IDG edges by which a node of From affects a node of To.  Nodes of
 * other threads or of shared tables that are connected appear in Nodes
 * with Count 0.  This may be called for any thread.
 */

static
PRED_IMPL("$idg_predicate_edges", 3, idg_predicate_edges, 0)
{ PRED_LD
  static functor_t FUNCTOR_node3 = 0, FUNCTOR_edge3 = 0;
  idg_registry *reg;
  pair_map nodes, edges;
  bool rc = true;

  if ( !FUNCTOR_node3 )
  { FUNCTOR_node3 = PL_new_functor(PL_new_atom("node"), 3);
    FUNCTOR_edge3 = PL_new_functor(PL_new_atom("edge"), 3);
  }

  if ( !idg_reader_registry(A1, &reg) )
    return false;
  pair_map_init(&nodes);
  pair_map_init(&edges);
  if ( reg )
  { size_t count = idg_registry_count(reg);

    for(size_t i=0; i<count; i++)
    { idg_node *n = idg_registry_get(reg, i);
      Definition def;

      if ( n && (def=n->atrie->data.predicate) )
      { pair_count *e = pair_map_get(&nodes, (uintptr_t)def, 0);
	idg_set_enum en;
	idg_node *p;

	e->count++;
	if ( n->falsecount )
	  e->invalid++;

	idg_set_enum_init(&en, &n->affected);
	while( (p=idg_set_next(&en)) )
	{ Definition pdef = p->atrie->data.predicate;

	  if ( pdef )
	  { (void)pair_map_get(&nodes, (uintptr_t)pdef, 0);
	    pair_map_get(&edges, (uintptr_t)def, (uintptr_t)pdef)->count++;
	  }
	}
      }
    }
  }
  idg_reader_exit();

  { term_t tail = PL_copy_term_ref(A2);
    term_t head = PL_new_term_ref();
    term_t a1   = PL_new_term_ref();
    term_t a2   = PL_new_term_ref();

    for(size_t i=0; rc && i<nodes.size; i++)
    { pair_count *e = &nodes.entries[i];

      if ( e->a )
	rc = ( PL_unify_list(tail, head, tail) &&
	       PL_unify_functor(head, FUNCTOR_node3) &&
	       _PL_get_arg(1, head, a1) &&
	       unify_pred_pi(a1, (Definition)e->a) &&
	       _PL_get_arg(2, head, a1) &&
	       PL_unify_int64(a1, e->count) &&
	       _PL_get_arg(3, head, a1) &&
	       PL_unify_int64(a1, e->invalid) );
    }
    rc = rc && PL_unify_nil(tail);

    if ( rc )
    { tail = PL_copy_term_ref(A3);

      for(size_t i=0; rc && i<edges.size; i++)
      { pair_count *e = &edges.entries[i];

	if ( e->a )
	  rc = ( PL_unify_list(tail, head, tail) &&
		 PL_unify_functor(head, FUNCTOR_edge3) &&
		 _PL_get_arg(1, head, a1) &&
		 unify_pred_pi(a1, (Definition)e->a) &&
		 _PL_get_arg(2, head, a2) &&
		 unify_pred_pi(a2, (Definition)e->b) &&
		 _PL_get_arg(3, head, a1) &&
		 PL_unify_int64(a1, e->count) );
      }
      rc = rc && PL_unify_nil(tail);
    }
  }

  pair_map_free(&nodes);
  pair_map_free(&edges);

  return rc;
}


/** '$tbl_sdg'(-Components, -Tables, -Edges)
 *
 * The subgoal dependency graph of the calling thread: its incomplete
 * tables, the components they belong to and the calls between them.
 * This includes the components hidden by a break or answer completion
 * (see save_tabling_status()).  The worklists are owned by the thread,
 * so another thread reads them using call_in_thread/2.
 *
 *   - Components is a list scc(SCC, Parent, Leader) of the active
 *     components, where Parent is `null` for a root.
 *   - Tables is a list table(Trie, Variant, SCC, Answers, Flags),
 *     where Flags is a subset of `negative` (a suspended negation),
 *     `pending` (in the worklist of its component), `executing` and
 *     `delays` (it has delayed answers).
 *   - Edges is a list edge(Caller, Callee, Sign, Count): Caller has
 *     Count suspensions on the incomplete table Callee and Sign is
 *     `positive`, or `negative` for tnot/1.
 */

typedef enum
{ SDG_NULL = 0,
  SDG_POSITIVE,
  SDG_NEGATIVE,
  SDG_PENDING,
  SDG_EXECUTING,
  SDG_DELAYS,
  SDG_ATOMS
} sdg_atom;

static atom_t sdg_atoms[SDG_ATOMS];
static functor_t FUNCTOR_sdg_scc3, FUNCTOR_sdg_table5, FUNCTOR_sdg_edge4,
		 FUNCTOR_sdg_dependency5;

static void
sdg_init(void)
{ static const char *names[SDG_ATOMS] =
    { "null", "positive", "negative", "pending", "executing", "delays" };

  if ( !FUNCTOR_sdg_dependency5 )
  { for(int i=0; i<SDG_ATOMS; i++)
      sdg_atoms[i] = PL_new_atom(names[i]);
    FUNCTOR_sdg_scc3   = PL_new_functor(PL_new_atom("scc"), 3);
    FUNCTOR_sdg_table5 = PL_new_functor(PL_new_atom("table"), 5);
    FUNCTOR_sdg_edge4  = PL_new_functor(PL_new_atom("edge"), 4);
    FUNCTOR_sdg_dependency5 = PL_new_functor(ATOM_dependency, 5);
  }
}

/* Push the root of c, which is on the stack of components */

static void
sdg_push_root(segstack *stack, tbl_component *c)
{ typedef struct tbl_component *Component;

  for(; c->parent; c = c->parent)
    ;
  if ( !pushSegStack(stack, c, Component) )
    outOfCore();
}

/* Collect the active components below the roots on `stack` in
   `components` and their incomplete worklists in `tables`.
*/

static void
sdg_collect(segstack *stack, pair_map *components, pair_map *tables)
{ typedef struct tbl_component *Component;
  tbl_component *c;

  while( popSegStack(stack, &c, Component) )
  { worklist **wls;
    size_t nwl;
    pair_count *e;

    if ( c->status != SCC_ACTIVE )	/* merged or completed */
      continue;
    if ( (e=pair_map_get(components, (uintptr_t)c, 0))->count++ )
      continue;				/* a root seen twice */
    if ( c->children )
    { tbl_component **bp = baseBuffer(&c->children->members, tbl_component*);
      tbl_component **tp = topBuffer(&c->children->members, tbl_component*);

      for(; bp < tp; bp++)
      { if ( !pushSegStack(stack, *bp, Component) )
	  outOfCore();
      }
    }

    nwl = worklist_set_to_array(c->created_worklists, &wls);
    for(size_t i=0; i<nwl; i++)
    { if ( wls[i]->table )
	(void)pair_map_get(tables, (uintptr_t)wls[i], 0);
    }
  }
}

#define sdg_count_edges(wl, tables, edges) \
	LDFUNC(sdg_count_edges, wl, tables, edges)

/* Count the suspensions on the callee wl.  A suspension is a
   dependency/5 term whose 4th argument is the worklist of the caller.
   We only accept callers that are in `tables`, so we never follow a
   stale pointer.  The low bit of the callee marks a negative edge.
*/

static bool
sdg_count_edges(DECL_LD worklist *wl, pair_map *tables, pair_map *edges)
{ fid_t fid;
  term_t t, a;

  if ( !(fid=PL_open_foreign_frame()) )
    return false;
  t = PL_new_term_ref();
  a = PL_new_term_ref();

  for(cluster *c=wl->head; c; c=c->next)
  { if ( c->type == CLUSTER_SUSPENSIONS )
    { suspension *sp  = baseBuffer(&c->members, suspension);
      suspension *top = topBuffer(&c->members, suspension);

      for(; sp < top; sp++)
      { void *caller;
	bool discarded;

	if ( !PL_recorded(UNTNOT(sp->term), t) )
	{ PL_close_foreign_frame(fid);
	  return false;
	}
	if ( PL_is_functor(t, FUNCTOR_sdg_dependency5) &&
	     _PL_get_arg(4, t, a) &&
	     (caller=handle_worklist(a, &discarded)) &&
	     pair_map_find(tables->entries, tables->size,
			   (uintptr_t)caller, 0)->a )
	  pair_map_get(edges, (uintptr_t)caller,
		       (uintptr_t)wl|IS_TNOT(sp->term))->count++;
	PL_rewind_foreign_frame(fid);
      }
    }
  }

  PL_close_foreign_frame(fid);
  return true;
}

#define sdg_unify_table(t, wl) LDFUNC(sdg_unify_table, t, wl)

static bool
sdg_unify_table(DECL_LD term_t t, worklist *wl)
{ trie *atrie = wl->table;
  term_t av = PL_new_term_refs(6);
  term_t flag = av+5;
  struct { bool on; sdg_atom name; } flags[] =
    { { !isEmptyBuffer(&wl->delays), SDG_DELAYS },
      { wl->executing,               SDG_EXECUTING },
      { wl->in_global_wl,            SDG_PENDING },
      { wl->negative,                SDG_NEGATIVE }
    };

  if ( !( PL_put_atom(av+0, trie_symbol(atrie)) &&
	  (!atrie->data.variant ||
	   unify_trie_term(atrie->data.variant, NULL, av+1)) &&
	  PL_put_pointer(av+2, wl->component) &&
	  PL_put_int64(av+3, atrie->value_count) ) )
    return false;
  PL_put_nil(av+4);
  for(size_t i=0; i<sizeof(flags)/sizeof(flags[0]); i++)
  { if ( flags[i].on &&
	 !( PL_put_atom(flag, sdg_atoms[flags[i].name]) &&
	    PL_cons_list(av+4, flag, av+4) ) )
      return false;
  }

  return ( PL_cons_functor_v(av+0, FUNCTOR_sdg_table5, av) &&
	   PL_unify(t, av+0) );
}

static
PRED_IMPL("$tbl_sdg", 3, tbl_sdg, 0)
{ PRED_LD
  typedef struct tbl_component *Component;
  segstack stack;
  Component buf[32];
  pair_map components, tables, edges;
  term_t tail = PL_new_term_ref();
  term_t head = PL_new_term_ref();
  term_t av   = PL_new_term_refs(4);
  bool rc = true;

  sdg_init();
  initSegStack(&stack, sizeof(Component), sizeof(buf), buf);
  pair_map_init(&components);
  pair_map_init(&tables);
  pair_map_init(&edges);

  if ( LD->tabling.component )
    sdg_push_root(&stack, LD->tabling.component);
  for(tbl_status *s=LD->tabling.saved_status; s; s=s->prev)
  { if ( s->scc )
      sdg_push_root(&stack, s->scc);
  }
  sdg_collect(&stack, &components, &tables);
  clearSegStack(&stack);

  for(size_t i=0; rc && i<tables.size; i++)
  { if ( tables.entries[i].a )
      rc = sdg_count_edges((worklist*)tables.entries[i].a, &tables, &edges);
  }

  PL_put_term(tail, A1);
  for(size_t i=0; rc && i<components.size; i++)
  { tbl_component *c = (tbl_component*)components.entries[i].a;

    if ( c )
      rc = ( PL_unify_list(tail, head, tail) &&
	     PL_put_pointer(av+0, c) &&
	     (c->parent ? PL_put_pointer(av+1, c->parent)
			: PL_put_atom(av+1, sdg_atoms[SDG_NULL])) &&
	     (c->leader ? PL_put_atom(av+2, trie_symbol(c->leader))
			: PL_put_atom(av+2, sdg_atoms[SDG_NULL])) &&
	     PL_cons_functor_v(av+0, FUNCTOR_sdg_scc3, av) &&
	     PL_unify(head, av+0) );
  }
  rc = rc && PL_unify_nil(tail);

  PL_put_term(tail, A2);
  for(size_t i=0; rc && i<tables.size; i++)
  { worklist *wl = (worklist*)tables.entries[i].a;

    if ( wl )
      rc = ( PL_unify_list(tail, head, tail) &&
	     sdg_unify_table(head, wl) );
  }
  rc = rc && PL_unify_nil(tail);

  PL_put_term(tail, A3);
  for(size_t i=0; rc && i<edges.size; i++)
  { pair_count *e = &edges.entries[i];

    if ( e->a )
    { worklist *caller = (worklist*)e->a;
      worklist *callee = (worklist*)(e->b&~(uintptr_t)1);
      sdg_atom sign = (e->b&1) ? SDG_NEGATIVE : SDG_POSITIVE;

      rc = ( PL_unify_list(tail, head, tail) &&
	     PL_put_atom(av+0, trie_symbol(caller->table)) &&
	     PL_put_atom(av+1, trie_symbol(callee->table)) &&
	     PL_put_atom(av+2, sdg_atoms[sign]) &&
	     PL_put_int64(av+3, e->count) &&
	     PL_cons_functor_v(av+0, FUNCTOR_sdg_edge4, av) &&
	     PL_unify(head, av+0) );
    }
  }
  rc = rc && PL_unify_nil(tail);

  pair_map_free(&components);
  pair_map_free(&tables);
  pair_map_free(&edges);

  return rc;
}


/** '$tbl_incomplete'(+Thread, -Tables, -SCCs)
 *
 * Tables is the number of incomplete tables of Thread and SCCs the
 * number of its active components.  Unlike '$tbl_sdg'/3 this may be
 * called for any thread; the counters are read without stopping it.
 */

static
PRED_IMPL("$tbl_incomplete", 3, tbl_incomplete, 0)
{ PRED_LD
  size_t tables = 0, sccs = 0;
#ifdef O_PLMT
  int tid;
  PL_thread_info_t *info;
  PL_local_data_t *ld;

  if ( !PL_get_thread_id_ex(A1, &tid) )
    return false;
  PL_LOCK(L_THREAD);
  if ( (info=GD->thread.threads[tid]) &&
       (ld=acquire_ldata(info)) )
  { tables = ld->tabling.incomplete_tables;
    sccs   = ld->tabling.active_components;
    release_ldata(ld);
  }
  PL_UNLOCK(L_THREAD);
#else
  if ( !PL_get_thread_id_ex(A1, &(int){0}) )
    return false;
  tables = LD->tabling.incomplete_tables;
  sccs   = LD->tabling.active_components;
#endif

  return ( PL_unify_uint64(A2, tables) &&
	   PL_unify_uint64(A3, sccs) );
}


static
PRED_IMPL("$idg_changed", 1, idg_changed, 0)
{ trie *atrie;

  if ( get_trie(A1, &atrie) )
    return idg_changed(atrie, IDG_CHANGED_NODE);

  return false;
}


static
PRED_IMPL("$idg_falsecount", 2, idg_falsecount, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *n;

    if ( (n=atrie->data.IDG) )
      return PL_unify_integer(A2, n->falsecount);

    return false;
  }

  return false;
}


static
PRED_IMPL("$idg_set_falsecount", 2, idg_set_falsecount, 0)
{ trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *n;

    size_t fc;

    if ( (n=atrie->data.IDG) && PL_get_size_ex(A2, &fc) )
    { if ( fc > UINT_MAX )
	return PL_representation_error("falsecount");
      n->falsecount = (unsigned)fc;
      return true;
    }

    return false;
  }

  return false;
}


		 /*******************************
		 *     MONOTONIC TABLING	*
		 *******************************/

static void dep_free_queue(Buffer queue);

#define mdep_hash(dep)		   LDFUNC(mdep_hash, dep)

static unsigned int
mdep_hash(DECL_LD term_t dep)
{ termhash_t hash;

  if ( variant_hash(dep, &hash, HASH_MURMUR) )
    return hash.murmur;

  assert(0);
  return false;
}


static idg_mdep *
new_mdep(DECL_LD term_t dep)
{ fastheap_term *r;

  if ( (r=term_to_fastheap(dep)) )
  { idg_mdep *mdep = malloc(sizeof(*mdep));

    if ( mdep )
    { memset(mdep, 0, sizeof(*mdep));
      mdep->magic      = IDG_MDEP_MAGIC;
      mdep->dependency = r;
      mdep->hash       = mdep_hash(dep);

      return mdep;
    }

    free_fastheap(r);
    PL_resource_error("memory");
  }

  return false;
}

static int
find_dep(DECL_LD idg_mdep *mdep, term_t dep, idg_mdep **found)
{ if ( mdep && mdep->magic == IDG_MDEP_MAGIC )
  { unsigned int hash = mdep_hash(dep);

    for(; mdep && mdep->magic == IDG_MDEP_MAGIC; mdep = mdep->next.dep)
    { if ( mdep->hash == hash )
      { term_t dep2;
	fid_t fid;

	if ( (fid=PL_open_foreign_frame()) )
	{ if ( (dep2=PL_new_term_ref()) &&
	       put_fastheap(mdep->dependency, dep2) )
	  { if ( is_variant_ptr(valTermRef(dep), valTermRef(dep2)) )
	    { *found = mdep;
	      return true;
	    }
	    PL_discard_foreign_frame(fid);
	    continue;
	  }
	}

	return -1;				/* error */
      }
    }
  }

  return false;
}


static
PRED_IMPL("$idg_forced", 1, idg_forced, 0)
{ trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *n;

    if ( (n=atrie->data.IDG) )
      return !!n->force_reeval;
  }

  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A walk over monotonic dependencies ('$idg_mono_affects'/3 and friends,
'$idg_mono_index_deps'/4) resumes from an mdep it saved.  Running the
Prolog code for an earlier solution may re-evaluate a table, which frees
the mdeps of its edges (prepare_reeval() -> idg_clean_dependent()).  So,
while this thread has a walk that may resume, free_mdep() only releases
the dependency and the queue and marks the mdep IDG_MDEP_DEAD.  A walk
skips dead mdeps.  The mdeps of an edge are freed together, so a dead
mdep only leads to other dead mdeps or to the child node.  The dead
mdeps are freed when the last walk ends.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
free_mdep(idg_mdep *mdep)
{ GET_LD

  assert(mdep->magic == IDG_MDEP_MAGIC);
  free_fastheap(mdep->dependency);
  mdep->dependency = NULL;
  Buffer queue;

  LOCK_MONO_QUEUE();
  queue = mdep->queue;
  mdep->queue = NULL;
  UNLOCK_MONO_QUEUE();
  dep_free_queue(queue);
  if ( HAS_LD && LD->tabling.mdeps.walks > 0 )
  { mdep->magic = IDG_MDEP_DEAD;
    mdep->next_dead = LD->tabling.mdeps.dead;
    LD->tabling.mdeps.dead = mdep;
  } else
  { free(mdep);
  }
}

static void
free_dead_mdeps(PL_local_data_t *ld)
{ idg_mdep *mdep, *next;

  for(mdep=ld->tabling.mdeps.dead; mdep; mdep=next)
  { next = mdep->next_dead;
    free(mdep);
  }
  ld->tabling.mdeps.dead = NULL;
}


		 /*******************************
		 *  MONOTONIC DEPENDENCY INDEX	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A table that many calls read, such as one abstracted by subgoal_abstract(N)
or a more general table answering subsumed calls, holds a monotonic
dependency for each call with that call's own skeleton.  Kept only as one
chain per (child, parent) edge, recording N such calls from one parent
walks the chain N times in find_dep() and propagating one answer copies
and unifies all N dependencies in idg_edge_gen().

Once a table holds a second monotonic dependency, `mono_index` holds all
of them under the key SrcSkeleton-ParentTrie and `mono_index_deps` maps
each leaf to its dependencies, linked through `same_key`.  A dependency
is then found by a variant lookup, and monotonic_affects/6 in
boot/tabling.pl walks only the keys a new answer unifies with, using
'$trie_gen_node'/3.  All dependencies under a key belong to one edge, so
free_mdep_chain() deletes the key with the edge.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define mono_index_key(parent, dep, key) LDFUNC(mono_index_key, parent, dep, key)

static bool
mono_index_key(DECL_LD idg_node *parent, term_t dep, term_t key)
{ term_t skel, ptrie;

  return ( (skel=PL_new_term_ref()) &&
	   (ptrie=PL_new_term_ref()) &&
	   PL_get_arg(1, dep, skel) &&
	   PL_put_atom(ptrie, trie_symbol(parent->atrie)) &&
	   PL_cons_functor(key, FUNCTOR_minus2, skel, ptrie) );
}


/* Same protocol as find_dep(): true and *found, false, or -1 on error.
*/

static int
mono_index_find(DECL_LD idg_node *src, idg_node *parent, term_t dep,
		idg_mdep **found)
{ fid_t fid;
  term_t key;
  trie_node *node;
  int rc = false;

  if ( !(fid=PL_open_foreign_frame()) )
    return -1;
  if ( !(key=PL_new_term_ref()) ||
       !mono_index_key(parent, dep, key) )
  { rc = -1;
    goto out;
  }

  if ( trie_lookup(idg_mono_index(src), NULL, &node, valTermRef(key), false,
		   NULL) == true &&
       node->value )
  { unsigned int hash = mdep_hash(dep);
    idg_mdep *mdep = lookupHTablePP(idg_mono_index_deps(src), node);

    for(; mdep; mdep = mdep->same_key)
    { if ( mdep->hash == hash )
      { term_t dep2;

	if ( !(dep2=PL_new_term_ref()) ||
	     !put_fastheap(mdep->dependency, dep2) )
	{ rc = -1;
	  break;
	}
	if ( is_variant_ptr(valTermRef(dep), valTermRef(dep2)) )
	{ *found = mdep;
	  rc = true;
	  break;
	}
      }
    }
  }

out:
  if ( rc < 0 )
    PL_close_foreign_frame(fid);	/* keep the exception */
  else
    PL_discard_foreign_frame(fid);
  return rc;
}


static bool
mono_index_insert(DECL_LD idg_node *src, idg_node *parent, idg_mdep *mdep,
		  term_t dep)
{ fid_t fid;
  term_t key;
  trie_node *node;
  int rc;

  if ( !(fid=PL_open_foreign_frame()) )
    return false;
  if ( !(key=PL_new_term_ref()) ||
       !mono_index_key(parent, dep, key) )
  { PL_close_foreign_frame(fid);	/* keep the exception */
    return false;
  }

  rc = trie_lookup(idg_mono_index(src), NULL, &node, valTermRef(key), true, NULL);
  if ( rc != true )
  { if ( !trie_error(rc, key) && !PL_exception(0) )
      PL_resource_error("table_space");
    PL_close_foreign_frame(fid);
    return false;
  }

  if ( node->value )
  { mdep->same_key = lookupHTablePP(idg_mono_index_deps(src), node);
    updateHTablePP(idg_mono_index_deps(src), node, mdep);
  } else
  { set_trie_value_word(idg_mono_index(src), node, ATOM_true);
    addHTablePP(idg_mono_index_deps(src), node, mdep);
  }
  mdep->index_node = node;

  PL_discard_foreign_frame(fid);
  return true;
}


/* Index every monotonic dependency src holds.  On failure src keeps no
   index, so its dependencies are again found through their chains.
*/

static bool
mono_index_build(DECL_LD idg_node *src)
{ trie *t;
  idg_mono *m;
  TableEnum en;

  if ( !(t=trie_create(src->atrie->alloc_pool)) )
    return PL_resource_error("table_space");
  (void)trie_symbol(t);			/* reference until mono_index_release() */
  if ( !(m=idg_ensure_mono(src)) )
  { PL_unregister_atom(t->symbol);
    return false;
  }
  m->index = t;
  m->index_deps = newHTablePP(4);

  if ( idg_mono_deps(src) )
  { table_key_t k;
    table_value_t v;

    en = newTableEnumPP(idg_mono_deps(src));
    while(advanceTableEnum(en, &k, &v))
    { idg_node *parent = key2ptr(k);
      idg_mdep *mdep = val2ptr(v);

      for(; mdep->magic == IDG_MDEP_MAGIC; mdep = mdep->next.dep)
      { fid_t fid;
	term_t d;

	if ( !(fid=PL_open_foreign_frame()) )
	  goto error;
	if ( !(d=PL_new_term_ref()) ||
	     !put_fastheap(mdep->dependency, d) ||
	     !mono_index_insert(src, parent, mdep, d) )
	{ PL_close_foreign_frame(fid);	/* keep the exception */
	  goto error;
	}
	PL_discard_foreign_frame(fid);
      }
    }
    freeTableEnum(en);
  }

  return true;

error:
  freeTableEnum(en);
  mono_index_release(src);
  return false;
}


static void
mono_index_release(idg_node *src)
{ trie *t;

  if ( idg_mono_index_deps(src) )
  { TablePP map = idg_mono_index_deps(src);
    TableEnum en = newTableEnumPP(map);
    table_key_t k;
    table_value_t v;

    while(advanceTableEnum(en, &k, &v))
    { idg_mdep *mdep;

      for(mdep = val2ptr(v); mdep; mdep = mdep->same_key)
	mdep->index_node = NULL;
    }
    freeTableEnum(en);
    src->mono->index_deps = NULL;
    destroyHTablePP(map);
  }
  if ( (t=idg_mono_index(src)) )
  { src->mono->index = NULL;
    PL_unregister_atom(t->symbol);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The queues of lazy monotonic dependencies are shared between the threads
that add answers (mono_idg_changed()) and the thread that re-evaluates
the lazy table.  GD->tabling.queue_mutex protects the queues and the
`lazy_queued` flag of the dependent node (see LOCK_MONO_QUEUE()).  We
never call Prolog or wait for a table while holding it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Returns true if the queue went from empty to non-empty,
 * so we must propagate the IDG change event.  Must be called with
 * LOCK_MONO_QUEUE().
 */

static bool
mdep_queue_answer(idg_mdep *mdep, word ans)
{ int rc;

  if ( !mdep->queue )
  { mdep->queue = allocHeapOrHalt(sizeof(*mdep->queue));
    initBuffer(mdep->queue);
  }

  if ( isAtom(ans) )
    PL_register_atom(word2atom(ans));

  rc = !isEmptyBuffer(mdep->queue);
  addBuffer(mdep->queue, ans, word);

  return rc;
}


/* Unify t with the answers queued on mdep.  We copy the queue while
 * holding the lock as unification may need to expand the stacks.  The
 * clause references in the queue are registered atoms; they remain
 * valid until we remove them using mdep_empty_queue(), which only the
 * thread that re-evaluates the lazy table does.
 */

static int
mdep_unify_answers(term_t t, idg_mdep *mdep)
{ GET_LD
  tmp_buffer copy;
  term_t tail = PL_copy_term_ref(t);
  term_t head = PL_new_term_ref();
  int count = 0;
  int rc = -1;

  initBuffer(&copy);
  LOCK_MONO_QUEUE();
  if ( mdep->queue )
    addMultipleBuffer(&copy, baseBuffer(mdep->queue, char),
		      entriesBuffer(mdep->queue, char), char);
  UNLOCK_MONO_QUEUE();

  word *base = baseBuffer(&copy, word);
  word *top  = topBuffer(&copy, word);

  for(; base < top; base++)
  { if ( isAtom(*base) )
    { Clause cl = clause_dbref(word2atom(*base));

      if ( !ison(cl, CL_ERASED) )
      { if ( !PL_unify_list(tail, head, tail) ||
	     !PL_unify_atom(head, word2atom(*base)) )
	  goto out;
	count++;
      }
    } else
    { trie_node *an = word2ptr(trie_node*, *base);

      if ( an->value )
      { if ( !PL_unify_list(tail, head, tail) ||
	     !PL_unify_pointer(head, an) )
	  goto out;
	count++;
      }
    }
  }

  if ( PL_unify_nil(tail) )
    rc = count;

out:
  discardBuffer(&copy);
  return rc;
}


static void
mdep_empty_queue(idg_mdep *mdep, size_t del)
{ LOCK_MONO_QUEUE();
  if ( mdep->queue && !isEmptyBuffer(mdep->queue) )
  { word *base = baseBuffer(mdep->queue, word);
    word *top;
    size_t left;

    if ( del != (size_t)-1 )
      top = base+del;
    else
      top = topBuffer(mdep->queue, word);

    for(; base < top; base++)
    { if ( isAtom(*base) )
	PL_unregister_atom(word2atom(*base));
    }

    left = topBuffer(mdep->queue, word) - top;

    if ( left == 0 )
    { emptyBuffer(mdep->queue, 512);
    } else
    { memmove(baseBuffer(mdep->queue, word), top,
	      left*sizeof(*base));
      seekBuffer(mdep->queue, left, word);
    }
  }
  UNLOCK_MONO_QUEUE();
}

static void
mdep_empty_queues(idg_mdep *mdep)
{ while(mdep && mdep->magic == IDG_MDEP_MAGIC)
  { mdep_empty_queue(mdep, (size_t)-1);

    mdep = mdep->next.dep;
  }
}


static void
dep_free_queue(Buffer queue)
{ if ( queue )
  { word *base = baseBuffer(queue, word);
    word *top  = topBuffer(queue, word);

    for(; base < top; base++)
    { if ( isAtom(*base) )
	PL_unregister_atom(word2atom(*base));
    }

    discardBuffer(queue);
    freeHeap(queue, sizeof(*queue));
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) See (*) with '$idg_add_dyncall'(+Variant):  we   need  to  clean the
falsecount on a call.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define idg_add_monotonic_edge(src_trie, dst_trie, dep) LDFUNC(idg_add_monotonic_edge, src_trie, dst_trie, dep)
static bool
idg_add_monotonic_edge(DECL_LD trie *src_trie, trie *dst_trie, term_t dep)
{ Definition def = dst_trie->data.predicate;
  idg_node *sn, *dn;

  if ( (sn=src_trie->data.IDG) &&
       (dn=dst_trie->data.IDG) )
  { if ( sn->monotonic && !sn->lazy )
      sn->falsecount = 0;			/* (*) */

    if ( def->tabling && ison(def->tabling, TP_MONOTONIC) )
      return idg_add_child(dn, sn, dep, def->tabling->flags);
    else
      return true;				/* monotonic --> incremental */
  }

  if ( def->tabling &&
       ison(def->tabling, TP_OPAQUE) )
    return true;				/* monotonic --> opaque */

  return idg_dependency_error_mono(src_trie, dst_trie);
}

/** '$idg_add_monotonic_dep'(+SrcTrie, +Dep, +TargetTrie)
 */

static
PRED_IMPL("$idg_add_monotonic_dep", 3, idg_add_monotonic_dep, 0)
{ PRED_LD
  trie *src_trie, *dst_trie;

  return ( get_trie(A1, &src_trie) &&
	   get_trie(A3, &dst_trie) &&
	   idg_add_monotonic_edge(src_trie, dst_trie, A2) );
}


/** '$idg_add_mono_<dyn_dep'(:Head, +Dependency, +TargetTrie)
 */

static
PRED_IMPL("$idg_add_mono_dyn_dep", 3, idg_add_mono_dyn_dep, 0)
{ PRED_LD
  trie *ctrie;
  Procedure proc;

  if ( get_procedure(A1, &proc, 0, GP_FIND) &&
       get_trie(A3, &ctrie) )
  { trie *atrie;

    if ( (atrie=trie_for_dynamic_predicate(proc->definition,
					   ctrie, A1)) )
    { return idg_add_monotonic_edge(atrie, ctrie, A2);
    }
  }

  return false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) We must increment the target falsecount  as otherwise it is possible
that all other changed dependents evaluate  to   the  same table and the
affected table is not updated.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int
mono_idg_changed(trie *atrie, word answer)
{ idg_node *sn = atrie->data.IDG;

  if ( sn )
  { idg_set_enum en;
    idg_node *dn;

    idg_set_enum_init(&en, &sn->affected);
    while( (dn=idg_set_next(&en)) )
    { idg_mdep *mdep = idg_mdeps(sn, dn);
      int nonempty = 0;

      if ( dn->force_reeval )		/* Already marked as invalid */
      {
#ifdef O_PLMT
	if ( idg_shared(dn) && idg_count_change(dn, IDG_CHANGED_NODE) )
	  continue;			/* evaluation handles it */
#endif
	ATOMIC_INC(&dn->falsecount);	/* see (*) */
	continue;
      }

					/* only a lazy dn has lazy mdeps */
      if ( dn->lazy )
      { LOCK_MONO_QUEUE();
	while ( mdep && mdep->magic == IDG_MDEP_MAGIC )
	{ if ( mdep->lazy )
	  { nonempty += mdep_queue_answer(mdep, answer);
	    dn->lazy_queued = true;
	  }
	  mdep = mdep->next.dep;
	}
	UNLOCK_MONO_QUEUE();
	DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(dn->atrie,
				 "queued answer (nonempty=%d)", nonempty));
      }
      if ( !nonempty && (!dn->monotonic || dn->lazy) )
      { int flags = IDG_CHANGED_NODE;

	if ( dn->lazy )
	  flags |= IDG_CHANGED_MONO;
	if ( !idg_changed(dn->atrie, flags) )
	  return false;
      }
    }
  }

  return true;
}


static void
force_reeval(DECL_LD idg_node *n)
{ n->force_reeval = true;

  if ( LD->transaction.generation )
  { tt_add_table(n->atrie, TT_TBL_INVALIDATE);
    tt_abolish_table(n->atrie);			/* remove scheduled answers */
  }
}


#ifdef O_PLMT
/* Called by the thread that evaluated atrie after the evaluation
 * completed if atrie was changed during the evaluation (see
 * complete_worklist()).  Invalidate atrie.  See "Shared tables and
 * concurrent changes".
 */

static void
idg_eval_end(trie *atrie)
{ GET_LD
  idg_node *n = atrie->data.IDG;

  if ( n )				/* see complete_worklist() */
  { DEBUG(MSG_TABLING_IDG_CHANGED,
	  print_answer_table(atrie, "Changed during evaluation"));

    if ( n->monotonic && !n->force_reeval )
    { force_reeval(n);
      idg_propagate_change(n, IDG_PROPAGATE_FORCE|IDG_CHANGED_DEFERRED);
    }
    if ( ATOMIC_INC(&n->falsecount) == 1 )
    { TRIE_STAT_INC(n, invalidated);
      idg_propagate_change(n, IDG_CHANGED_NODE|IDG_CHANGED_DEFERRED);
    }
  }
}
#endif


#define MONO_NO_CHANGES ((int64_t)-1)	/* see mono_defer_answer() */

#ifdef O_PLMT
/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Monotonic propagation into shared tables under evaluation

Monotonic propagation by a thread adds answers to the tables that
depend on the changed dynamic predicate or table.  If another thread is
evaluating such a shared table, we may not touch it: the evaluating
thread owns the table and its worklist would never see the answer.  We
also may not add answers to an incomplete table of our own (see
idg_eval_end()).  Instead, we leave the answer on the IDG node of the
table (mono_defer_answer()).  The owner takes these answers when it
completes the table (mono_take_pending()), holding the shared table
lock, and adds them after completion, propagating them to the tables
that depend on it (see '$tbl_mono_pending'/1).  As the owner drops
ownership while holding the same lock, each deferred answer is either
taken by the owner or added by the propagating thread.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* A deferred answer: the answer and the change count of the table when
 * the answer was computed.  See mono_defer_answer().
 */

typedef struct mono_pending
{ fastheap_term *answer;
  int64_t	 changes;
} mono_pending;

static void
free_mono_pending(Buffer *bp)
{ Buffer b = *bp;

  if ( b )
  { mono_pending *p = baseBuffer(b, mono_pending);
    mono_pending *e = topBuffer(b, mono_pending);

    *bp = NULL;
    for(; p<e; p++)
      free_fastheap(p->answer);
    discardBuffer(b);
    freeHeap(b, sizeof(*b));
  }
}

/* Defer the monotonic answer for the shared table atrie if atrie is
 * under evaluation.  Returns 1 if the answer is deferred or not needed,
 * 0 if the caller must add it and -1 on error.  If the caller must add
 * the answer to a table without owner, we increment n->inserting.  The
 * caller must decrement it after inserting the answer into the trie (see
 * mono_insert_done()).  A thread that takes the table waits for that
 * (see take_trie()), so it does not modify the trie (e.g., prune it)
 * while we insert.  If `changes` is not
 * MONO_NO_CHANGES, the answer was computed when atrie had this change
 * count.  If atrie was changed since, the answer may be based on a
 * retracted clause or answer and we drop it: the re-evaluation that
 * handles the change finds the answer if it is still valid.
 */

#define mono_defer_answer(atrie, answer, changes, inserting) \
	LDFUNC(mono_defer_answer, atrie, answer, changes, inserting)
static int
mono_defer_answer(DECL_LD trie *atrie, term_t answer, int64_t changes,
		  bool *inserting)
{ idg_node *n = atrie->data.IDG;
  int rc = 0;

  *inserting = false;
  LOCK_SHARED_TABLE(atrie);
  if ( changes != MONO_NO_CHANGES && n->changes != (unsigned)changes )
  { DEBUG(MSG_TABLING_MONOTONIC,
	  print_answer_table(atrie, "Dropped stale monotonic answer"));
    rc = 1;
  } else if ( atrie->tid )
  { if ( atrie->tid != PL_thread_self() ||
	 table_is_incomplete(atrie) || n->reevaluating )
    { fastheap_term *fh = term_to_fastheap(answer);

      if ( fh )
      { mono_pending p = { .answer = fh, .changes = changes };

	if ( !n->mono_pending )
	{ n->mono_pending = allocHeapOrHalt(sizeof(*n->mono_pending));
	  initBuffer(n->mono_pending);
	}
	addBuffer(n->mono_pending, p, mono_pending);
	DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(atrie, "Deferred monotonic answer"));
	rc = 1;
      } else
      { rc = -1;
      }
    }
  } else if ( table_is_incomplete(atrie) )
  { rc = 1;			/* abandoned: re-evaluation sees the change */
  } else
  { ATOMIC_INC(&n->inserting);	/* see take_trie() */
    *inserting = true;
  }
  UNLOCK_SHARED_TABLE(atrie);

  return rc;
}

/* Called holding the shared table lock when we complete atrie.  Move
 * the deferred answers to LD->tabling.mono_pending, which holds
 * mono_taken entries.
 */

typedef struct mono_taken
{ trie	        *atrie;
  mono_pending	 pending;
} mono_taken;

static void
mono_take_pending(DECL_LD trie *atrie)
{ idg_node *n;
  Buffer b;

  if ( (n=atrie->data.IDG) && (b=n->mono_pending) && !isEmptyBuffer(b) )
  { mono_pending *p = baseBuffer(b, mono_pending);
    mono_pending *e = topBuffer(b, mono_pending);

    if ( !LD->tabling.mono_pending )
    { LD->tabling.mono_pending = allocHeapOrHalt(sizeof(*b));
      initBuffer(LD->tabling.mono_pending);
    }
    for(; p<e; p++)
    { mono_taken t = { .atrie = atrie, .pending = *p };

      addBuffer(LD->tabling.mono_pending, t, mono_taken);
    }
    emptyBuffer(b, 512);
  }
}

static void
free_mono_taken(Buffer b)
{ mono_taken *p = baseBuffer(b, mono_taken);
  mono_taken *e = topBuffer(b, mono_taken);

  for(; p<e; p++)
    free_fastheap(p->pending.answer);
  discardBuffer(b);
  freeHeap(b, sizeof(*b));
}

/** '$tbl_mono_pending'(-Answers) is semidet.
 *
 * Answers is a list of pending(ATrie, Answer, Changes) for the
 * monotonic answers that other threads deferred to us because we were
 * evaluating ATrie.  Changes is the change count of ATrie when the
 * answer was computed.  Fails if there are no such answers.  See
 * mono_defer_answer().
 */

static
PRED_IMPL("$tbl_mono_pending", 1, tbl_mono_pending, 0)
{ PRED_LD
  Buffer b = LD->tabling.mono_pending;

  if ( b && !isEmptyBuffer(b) )
  { term_t tail = PL_copy_term_ref(A1);
    term_t head = PL_new_term_ref();
    term_t ans  = PL_new_term_ref();
    mono_taken *p = baseBuffer(b, mono_taken);
    mono_taken *e = topBuffer(b, mono_taken);
    bool rc = true;

    LD->tabling.mono_pending = NULL;
    for(; rc && p<e; p++)
    { rc = ( put_fastheap(p->pending.answer, ans) &&
	     PL_unify_list(tail, head, tail) &&
	     PL_unify_term(head,
			   PL_FUNCTOR, FUNCTOR_pending3,
			     PL_ATOM, trie_symbol(p->atrie),
			     PL_TERM, ans,
			     PL_INT64, p->pending.changes) );
    }
    free_mono_taken(b);

    return rc && PL_unify_nil(tail);
  }

  return false;
}
#else /*O_PLMT*/
static
PRED_IMPL("$tbl_mono_pending", 1, tbl_mono_pending, 0)
{ return false;
}
#endif /*O_PLMT*/


/** '$tbl_mono_changes'(+Trie, -Changes) is det.
 *
 * Changes is the change count of Trie if it is a shared table and -1
 * otherwise.  See pdelim/4 and '$tbl_monotonic_add_answer'/3.
 */

static
PRED_IMPL("$tbl_mono_changes", 2, tbl_mono_changes, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *n = atrie->data.IDG;
    int64_t changes = MONO_NO_CHANGES;

#ifdef O_PLMT
    if ( n && ison(atrie, TRIE_ISSHARED) )
    { MEMORY_BARRIER();
      changes = n->changes;
    }
#else
    (void)n;
#endif
    return PL_unify_int64(A2, changes);
  }

  return false;
}

/** '$tbl_monotonic_add_answer'(+Trie, +Answer) is semidet.
 *  '$tbl_monotonic_add_answer'(+Trie, +Answer, +Changes) is semidet.
 *
 * Add an answer from  monotonic  propagation.   If we add a new value,
 * perform dynamic invalidation as if this was a dynamic predicate.
 * Changes is the change count of Trie when we started computing
 * Answer (see '$tbl_mono_changes'/2 and mono_defer_answer()).  If
 * Trie is changed while we add the answer, we invalidate Trie again
 * as a re-evaluation that started before we added the answer would
 * keep it.
 *
 * @tbd  Implement the tripwires. Share code with
 *       '$tbl_wkl_add_answer'/4.
 */

/* Signal we inserted the answer.  See mono_defer_answer() */

static inline void
mono_insert_done(trie *atrie, bool *inserting)
{
#ifdef O_PLMT
  if ( *inserting )
  { *inserting = false;
    ATOMIC_DEC(&atrie->data.IDG->inserting);
  }
#endif
}

/* Add answer to atrie, which is the trie of the term t.  If *inserting
 * is true we must call mono_insert_done() as soon as we inserted the
 * answer, before we do anything that may wait for a table or call
 * Prolog.
 */

#define monotonic_add_answer_(t, atrie, answer, inserting) \
	LDFUNC(monotonic_add_answer_, t, atrie, answer, inserting)
static bool
monotonic_add_answer_(DECL_LD term_t t, trie *atrie, term_t answer,
		      bool *inserting)
{ if ( atrie->data.IDG && !atrie->data.IDG->monotonic )
  { mono_insert_done(atrie, inserting);
    Sdprintf("Monotonic propagation to non-monotonic table??\n");
    idg_changed(atrie, IDG_CHANGED_NODE);
    return false;
  } else if ( ison(atrie, TRIE_ISMAP) )	/* answer subsumption */
  { trie_node *node = wkl_mode_add_answer(NULL, atrie, answer, 0);

    mono_insert_done(atrie, inserting);
    if ( node )
    { mono_idg_changed(atrie, ptr2word(node));
      return true;
    }
  } else					/* normal tabling */
  { trie_node *node;
    Word kp = valTermRef(answer);
    int rc = trie_lookup_abstract(atrie, NULL, &node, kp,
				  true, NULL, NULL);

    if ( rc > 0 )
    { if ( node->value )
      { mono_insert_done(atrie, inserting);
	return false;
      }
      tt_add_answer(atrie, node);
      set_trie_value_word(atrie, node, ATOM_trienode);
      mono_insert_done(atrie, inserting);

      if ( !mono_idg_changed(atrie, ptr2word(node)) )
	return false;
      if ( !atrie_answer_event(atrie, node) )
	return false;

      return true;
    } else
    { mono_insert_done(atrie, inserting);
      return trie_error(rc, t);
    }
  }

  return false;
}

#define monotonic_add_answer(t, answer, changes) \
	LDFUNC(monotonic_add_answer, t, answer, changes)
static bool
monotonic_add_answer(DECL_LD term_t t, term_t answer, int64_t changes)
{ trie *atrie;
  bool inserting = false;

  if ( !get_trie_nodes(t, &atrie) )
    return false;

#ifdef O_PLMT
  if ( ison(atrie, TRIE_ISSHARED) && atrie->data.IDG )
  { idg_node *n = atrie->data.IDG;
    int rc = mono_defer_answer(atrie, answer, changes, &inserting);

    if ( rc != 0 )
      return false;			/* deferred, dropped or error */
    if ( !monotonic_add_answer_(t, atrie, answer, &inserting) )
      return false;
    MEMORY_BARRIER();
    if ( changes != MONO_NO_CHANGES && n->changes != (unsigned)changes )
    { idg_changed(atrie, IDG_CHANGED_NODE);	/* see above */
      return false;
    }
    return true;
  }
#else
  (void)changes;
#endif

  return monotonic_add_answer_(t, atrie, answer, &inserting);
}

static
PRED_IMPL("$tbl_monotonic_add_answer", 2, tbl_monotonic_add_answer, 0)
{ PRED_LD

  return monotonic_add_answer(A1, A2, MONO_NO_CHANGES);
}

static
PRED_IMPL("$tbl_monotonic_add_answer", 3, tbl_monotonic_add_answer3, 0)
{ PRED_LD
  int64_t changes;

  return ( PL_get_int64_ex(A3, &changes) &&
	   monotonic_add_answer(A1, A2, changes) );
}

static
PRED_IMPL("$tbl_propagate_start", 1, tbl_propagate_start, 0)
{ PRED_LD

  return PL_unify_integer(A1, LD->tabling.in_assert_propagation++);
}

static
PRED_IMPL("$tbl_propagate_end", 1, tbl_propagate_end, 0)
{ PRED_LD

  return PL_get_integer_ex(A1, &LD->tabling.in_assert_propagation);
}

/** '$tbl_collect_mono_dep' is semidet.
 *
 * True when we are either in monotonic propagation or the inner
 * tabled predicate is monotonic.  In this case the dynamic predicate
 * call must shift/1 to establish the dependency.
 */

static bool
inner_is_monotonic(DECL_LD)
{ trie *dep;

  if ( LD->tabling.has_scheduling_component &&
       (dep=idg_current()) )
  { Definition def = dep->data.predicate;

    if ( def->tabling && ison(def->tabling, TP_MONOTONIC) )
      return true;
  }

  return false;
}


static
PRED_IMPL("$tbl_collect_mono_dep", 0, tbl_collect_mono_dep, 0)
{ PRED_LD

  if ( LD->tabling.in_assert_propagation )
    return true;

  return inner_is_monotonic();
}

/** '$mono_reeval_prepare'(+ATrie, -Size) is semidet.
 *
 *  Prepare  ATrie  for   lazy   monotonic    updates.   Together   with
 *  '$mono_reeval_done'/3, this should monitor whether   or not the trie
 *  has been modified. Without answer subsumption,  this is easy: as the
 *  trie is monotonic no answers  are  deleted   and  thus  the  trie is
 *  unchanged iff the `value_count` of the trie is unchanged.
 *
 *  With  answer  subsumption  this  is  harder  as  each  primary  node
 *  (`value_count`) has one secondary node (the _ModeArgs_) if no delays
 *  are involved. With delays  there  can   be  more,  but  as monotonic
 *  evaluation does not involve negation this is irrelevant to us.
 *
 *  We do however need to remember the final node.  We do so by marking
 *  this node using the flag TN_IDG_AS_LAST.
 */

static void *
mono_reeval_prep_node(trie_node *n, void *ctx)
{ if ( n->value && ison(n, TN_SECONDARY) )
    set(n, TN_IDG_AS_LAST);
  else
    clear(n, TN_IDG_AS_LAST);

  return NULL;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Lazy re-evaluation of a shared table

The thread that pulls the queued answers into a shared lazy monotonic
table must own the table, so only one thread consumes its queues and
updates its IDG node.  '$mono_reeval_prepare'/2 claims the table and
'$mono_reeval_done'/3 or '$mono_reeval_abandon'/1 release it.  Eager
answers that other threads propagate while we own the table are
deferred to us (see mono_defer_answer()); we take them when we release
the table and reeval_monotonic_node/2 adds them.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef O_PLMT
#define mono_reeval_claim(atrie) LDFUNC(mono_reeval_claim, atrie)
/* Returns 1 if we may re-evaluate, 0 if there is nothing to do and -1 on
 * error (deadlock).
 */
static int
mono_reeval_claim(DECL_LD trie *atrie)
{ idg_node *idg = atrie->data.IDG;
  int mytid = PL_thread_self();

  if ( isoff(atrie, TRIE_ISSHARED) || atrie->tid == mytid )
    return 1;
  if ( !claim_answer_table(atrie, NULL, 0) )
    return -1;
  if ( atrie->tid != mytid )
    return 0;				/* someone else did the work */
  idg->mono_claimed = true;

  return 1;
}

#define mono_reeval_release(atrie) LDFUNC(mono_reeval_release, atrie)
static void
mono_reeval_release(DECL_LD trie *atrie)
{ idg_node *idg = atrie->data.IDG;

  if ( idg && idg->mono_claimed )
  { idg->mono_claimed = false;
    LOCK_SHARED_TABLE(atrie);
    MONO_TAKE_PENDING(atrie);
    drop_trie(atrie);
    cv_broadcast(&GD->tabling.cvar);
    UNLOCK_SHARED_TABLE(atrie);
  }
}
#else
#define mono_reeval_claim(atrie) 1
#define mono_reeval_release(atrie) (void)0
#endif

static
PRED_IMPL("$mono_reeval_prepare", 2, mono_reeval_prepare, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *idg = atrie->data.IDG;

    if ( idg && idg->falsecount && idg->monotonic && idg->lazy )
    { int rc = mono_reeval_claim(atrie);

      if ( rc <= 0 )
	return false;			/* nothing to do or deadlock */
      if ( !idg->falsecount )		/* re-evaluated while we waited */
      { mono_reeval_release(atrie);
	return false;
      }

      if ( LD->transaction.generation )
      { switch(tt_mono_status(atrie))
	{ case M_INVALID_DEPS:
	  case M_MIXED_CLAUSES:
	    tt_add_table(atrie, TT_TBL_INVALIDATE);
	    break;
	  case M_OLD_CLAUSES:
	    idg->tt_notrail = true;
	    break;
	  case M_NEW_CLAUSES:
	    idg->tt_notrail = false;
	    break;
	}
      }

      LOCK_MONO_QUEUE();
      idg->lazy_queued = false;		/* trap that new answers are queued */
      UNLOCK_MONO_QUEUE();
#ifdef O_PLMT
      idg_eval_start(idg);		/* see '$mono_reeval_done'/3 */
#endif
      idg->mono_reevaluating = true;
      idg->tt_new_dep = false;		/* see idg_add_child() */
      if ( ison(atrie, TRIE_ISMAP) )
	map_trie_node(&atrie->root, mono_reeval_prep_node, atrie);

      return PL_unify_integer(A2, atrie->value_count);
    }
  }

  return false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The answer subsumption trie may have   answers queued for affected nodes
that have already been deleted.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
prune_deleted_mdeps(idg_node *idg)
{ idg_set_enum en;
  idg_node *dn;

  idg_set_enum_init(&en, &idg->affected);
  while( (dn=idg_set_next(&en)) )
  { idg_mdep *mdep = idg_mdeps(idg, dn);

    if ( dn->force_reeval )			/* Invalidated; no queue */
    { dn->falsecount++;				/* see mono_idg_changed() */
      continue;
    }
    if ( !dn->lazy )				/* eager: no queue */
      continue;

    while( mdep && mdep->magic == IDG_MDEP_MAGIC )
    { if ( mdep->queue )
      { word *base = baseBuffer(mdep->queue, word);
	word *top  = topBuffer(mdep->queue, word);
	word *out  = base;

	for(; base < top; base++)
	{ if ( isAtom(*base) )
	  { *out++ = *base;
	  } else
	  { trie_node *an = word2ptr(trie_node *, *base);

	    if ( an->value )
	      *out++ = *base;
	  }
	}
	mdep->queue->top = (void*)out;
      }

      mdep = mdep->next.dep;
    }
  }
}


static void *
mono_reeval_done_node(trie_node *n, void *ctx)
{ int *gc = ctx;

  if ( n->value && ison(n, TN_SECONDARY) )
  { if ( ison(n, TN_IDG_AS_LAST) )
    { clear(n, TN_IDG_AS_LAST);
      return NULL;				/* same aggregated value */
    }
    return n;					/* new aggregated value */
  }
  if ( ison(n, TN_IDG_AS_LAST) )
  { clear(n, TN_IDG_AS_LAST);			/* deleted aggregated value */
    return n;
  }

  if ( is_leaf_trie_node(n) && !n->value )
    (*gc)++;

  return NULL;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
mono_scc_is_complete() validates that a lazy monotonic node is complete.
A lazy monotonic node is complete if none of its (recursively) dependent
lazy monotonic nodes has unprocessed  queued   answers  and there are no
incremental invalid nodes or "force_reeval" nodes in the dependencies.

If the SCC is complete, all  nodes  in   the  SCC  are  marked as valid.
Otherwise it returns the found invalid dependency.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct mono_scc_state
{ idg_node *idg;				/* current node */
  idg_set_enum en;				/* Enum on its dependencies */
  TablePW visited;				/* IDGNode -> bool */
  segstack  stack;				/* agenda */
  idg_node  *buf[100];
} mono_scc_state;


static bool	mdep_is_empty_unlocked(idg_mdep *mdep);

static bool
mdep_is_empty(idg_mdep *mdep)
{ bool rc;

  LOCK_MONO_QUEUE();
  rc = mdep_is_empty_unlocked(mdep);
  UNLOCK_MONO_QUEUE();

  return rc;
}

static bool
mdep_is_empty_unlocked(idg_mdep *mdep)
{ while ( mdep && mdep->magic == IDG_MDEP_MAGIC )
  { if ( mdep->queue && !isEmptyBuffer(mdep->queue) )
    { word *base = baseBuffer(mdep->queue, word);
      word *top  = topBuffer(mdep->queue, word);

      /* There may only be deleted answers in the queue. */
      /* see also mdep_unify_answers() */
      for(; base < top; base++)
      { if ( isAtom(*base) )
	{ Clause cl = clause_dbref(word2atom(*base));

	  if ( !ison(cl, CL_ERASED) )
	    return false;
	} else
	{ trie_node *an = word2ptr(trie_node *, *base);

	  if ( an->value )
	    return false;
	}
      }
    }

    mdep = mdep->next.any;
  }

  return true;
}

#define mono_scc_is_complete_loop(state) \
	LDFUNC(mono_scc_is_complete_loop, state)

static idg_node *
mono_scc_is_complete_loop(DECL_LD mono_scc_state *state)
{ typedef struct idg_node *IDGNode;

  for(;;)
  { idg_node *dep;

    while( (dep=idg_set_next(&state->en)) )
    { idg_mdep *mdep;

      if ( (mdep=idg_mdeps(dep, state->idg)) &&
	   !mdep_is_empty(mdep) )
      { DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(dep->atrie, "  queued answers"));
	return state->idg;
      }

      if ( dep->falsecount )
      { if ( !dep->monotonic || dep->force_reeval )
	{ DEBUG(MSG_TABLING_MONOTONIC,
		print_answer_table(dep->atrie, "  not monotonic or forced"));
	  return dep;
	}

	if ( dep->lazy && !idg_set_is_empty(&dep->dependent) &&
	     !lookupHTablePW(state->visited, dep) )
	{ if ( !pushSegStack(&state->stack, dep, IDGNode) )
	    outOfCore();
	  addHTablePW(state->visited, dep, true);
	}
      }
    }

    if ( popSegStack(&state->stack, &state->idg, IDGNode) )
    { idg_set_enum_init(&state->en, &state->idg->dependent);
    } else
      break;
  }

  return NULL;
}


#define mono_scc_is_complete(idg) \
	LDFUNC(mono_scc_is_complete, idg)

static idg_node *
mono_scc_is_complete(DECL_LD idg_node *idg)
{ DEBUG(MSG_TABLING_MONOTONIC,
	print_answer_table(idg->atrie, "Checking completeness of monotonic SCC"));

  if ( idg->falsecount && !idg_set_is_empty(&idg->dependent) )
  { mono_scc_state state;
    idg_node *invalid;

    state.idg = idg;
    state.visited = newHTablePW(4);
    addHTablePW(state.visited, idg, true);
    initSegStack(&state.stack, sizeof(idg_node*), sizeof(state.buf), state.buf);

    idg_set_enum_init(&state.en, &idg->dependent);
    invalid = mono_scc_is_complete_loop(&state);

    clearSegStack(&state.stack);
    if ( !invalid )
    { FOR_TABLE(state.visited, k, v)
      { idg_node *dep = key2ptr(k);
	(void) v;

	dep->falsecount = 0;
	dep->tt_notrail = false;
      }
    }
    destroyHTablePW(state.visited);

    return invalid;
  }

  return NULL;
}

#define has_queued_answers(idg) LDFUNC(has_queued_answers, idg)
static bool
has_queued_answers(DECL_LD idg_node *idg)
{ int queued = false;

  { idg_set_enum en;
    idg_node *dep;

    idg_set_enum_init(&en, &idg->dependent);
    while( !queued && (dep=idg_set_next(&en)) )
    { idg_mdep *mdep;

      if ( (mdep=idg_mdeps(dep, idg)) &&
	   !mdep_is_empty(mdep) )
	queued = true;
    }
  }

  return queued;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Count the invalid dependencies and return a   list of the lazy monotonic
ones that have pending answers and  the invalid non-lazy-monotonic ones.
This is the list of nodes that are ready to be evaluated.

(*) The node of a dynamic predicate is never re-evaluated.  Its
falsecount only tells that the predicate changed since the last call.
New clauses reach us through the monotonic queues and a retract forces
re-evaluation of the dependent tables.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define invalid_dependencies(deps, idg, count) \
	LDFUNC(invalid_dependencies, deps, idg, count)

static int
invalid_dependencies(DECL_LD term_t deps, idg_node *idg, size_t *count)
{ term_t head = 0;
  term_t tail = 0;
  size_t cnt = 0;

  { idg_set_enum en;
    idg_node *dep;

    idg_set_enum_init(&en, &idg->dependent);
    while( (dep=idg_set_next(&en)) )
    { if ( dep->falsecount > 0 &&
	   dep->atrie->data.worklist != WL_DYNAMIC ) /* see (*) */
      { cnt++;

	if ( (dep->monotonic && !dep->force_reeval && has_queued_answers(dep)) ||
	     !(dep->monotonic && !dep->force_reeval) )
	{ if ( head == 0 )
	  { tail = PL_copy_term_ref(deps);
	    head = PL_new_term_ref();
	  }

	  if ( !PL_unify_list(tail, head, tail) ||
	       !PL_unify_atom(head, trie_symbol(dep->atrie)) )
	    return false;
	}
      }
    }
  }

  *count = cnt;

  if ( cnt == 0 )
  { if ( idg->lazy_queued )
      return PL_unify_atom(deps, ATOM_false);
    else
      return PL_unify_nil(deps);
  } else
  { return PL_unify_nil(tail ? tail : deps);
  }
}


/** '$mono_reeval_done'(+ATrie, +SizeAtStart, -InvalidDependencies)
 *
 * We are done processing queues answers  towards ATrie. This only means
 * we are done if there are no  more invalid dependencies. We return the
 * invalid dependencies of this node   such that reeval_monotonic_node/2
 * can restart the work on the dependencies if these exist.
 */

static
PRED_IMPL("$mono_reeval_done", 3, mono_reeval_done, 0)
{ PRED_LD
  trie *atrie;
  int vc;

  if ( get_trie(A1, &atrie) &&
       PL_get_integer(A2, &vc) )
  { idg_node *idg;
    int rc = true;

    if ( (idg=atrie->data.IDG) )
    { size_t invalid_deps;
      term_t deps_t = PL_new_term_ref();

      idg->mono_reevaluating = false;
      if ( idg->tt_new_dep )
	tt_add_table(atrie, TT_TBL_INVALIDATE);
      if ( !invalid_dependencies(deps_t, idg, &invalid_deps) )
	return false;

      if ( atrie->value_count == vc )
      { trie_node *n = NULL;

	DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(atrie, "%d answers (same)", vc));

	if ( ison(atrie, TRIE_ISMAP) )
	{ int gc = 0;
	  int queue;

	  n = map_trie_node(&atrie->root, mono_reeval_done_node, &gc);
	  queue = (n && n->value != 0);
	  if ( gc )
	  { prune_deleted_mdeps(idg);
	    prune_trie(atrie, &atrie->root, NULL, NULL);
	  }
	  if ( queue )
	    rc = mono_idg_changed(atrie, ptr2word(n));
	}

	if ( !n && rc && !invalid_deps )
	  rc = !idg_propagate_change(idg, 0);
      } else
      { DEBUG(MSG_TABLING_MONOTONIC,
	      print_answer_table(atrie, "%d new answers",
				 atrie->value_count - vc));
      }

      if ( invalid_deps + idg->lazy_queued )
      { idg_node *invalid;

	if ( (invalid=mono_scc_is_complete(idg)) == NULL )
	{ rc = PL_unify_nil(A3);
	} else
	{ idg->falsecount = invalid_deps + idg->lazy_queued;
	  if ( PL_get_nil(deps_t) )
	  { term_t t2;

	    rc = ( (t2=PL_new_term_ref()) &&
		    PL_put_atom(t2, trie_symbol(invalid->atrie)) &&
		   PL_cons_list(deps_t, t2, deps_t) &&
		   PL_unify(A3, deps_t) );
	  } else
	  { rc = PL_unify(A3, deps_t);
	  }
	}
      } else
      { bool queued;
#ifdef O_PLMT
	unsigned fc = idg->falsecount;

	MEMORY_BARRIER();
#endif
	LOCK_MONO_QUEUE();		/* see mono_idg_changed() */
	queued = ( idg->lazy_queued ||
		   idg->force_reeval
#ifdef O_PLMT
		   || (idg_shared(idg) && idg->changes != idg->eval_changes)
		   || !COMPARE_AND_SWAP_UINT(&idg->falsecount, fc, 0)
#endif
		 );
#ifndef O_PLMT
	if ( !queued )
	  idg->falsecount = 0;
#endif
	UNLOCK_MONO_QUEUE();
	if ( queued )			/* changed after we checked */
	{ if ( !idg->falsecount )	/* see above */
	    ATOMIC_INC(&idg->falsecount);
	  rc = PL_unify_atom(A3, ATOM_false);
	} else
	{ idg->tt_notrail = false;
	  rc = PL_unify_nil(A3);
	}
      }
    }
    mono_reeval_release(atrie);

    return rc;
  }

  return false;
}

/** '$mono_reeval_abandon'(+ATrie) is det.
 *
 * Release a shared table claimed by '$mono_reeval_prepare'/2 if
 * '$mono_reeval_done'/3 did not do so, e.g., due to an exception.
 */

static
PRED_IMPL("$mono_reeval_abandon", 1, mono_reeval_abandon, 0)
{
#ifdef O_PLMT				/* for mono_reeval_release() */
  PRED_LD
#endif
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *idg = atrie->data.IDG;

    if ( idg && idg->mono_claimed )
    { idg->mono_reevaluating = false;
      mono_reeval_release(atrie);
    }
    return true;
  }

  return false;
}

static
PRED_IMPL("$idg_mono_empty_queue", 2, idg_mono_empty_queue, 0)
{ PRED_LD
  idg_mdep *mdep;
  size_t del;

  if ( PL_get_pointer_ex(A1, (void**)&mdep ) &&
       mdep->magic == IDG_MDEP_MAGIC &&
       PL_get_size_ex(A2, &del) )
  { mdep_empty_queue(mdep, del);

    return true;
  }

  return false;
}


/** '$idg_mono_invalidate'(+Trie) is det.
 *
 *  Invalidate dependent tables after erasing a clause.  This
 *
 *    - Propagates falsecount as usual
 *    - Sets `force_reeval` on any monotonic node
 *    - Empties monotonic answer queues
 */

static
PRED_IMPL("$idg_mono_invalidate", 1, idg_mono_invalidate, 0)
{ trie *atrie;

  if ( get_trie(A1, &atrie) )
    return idg_changed(atrie, IDG_CHANGED_NODE);

  return false;
}


		 /*******************************
		 *    LAZY MONOTONIC TABLING	*
		 *******************************/

/** '$mono_idg_changed'(+ATrie, +Answer)
 *
 *  A new answer was produced  for  ATrie,   which  is  either  a normal
 *  monotonic answer trie or the  psuedo   trie  for a dynamic predicate
 *  call variant. In the first case Answer  is a trie node (integer), in
 *  the second it is a clause reference (blob).
 *
 *  Our task is to record the answer with the dependencies that point at
 *  lazy monotonic tables and to mark   dependent tries as invalid using
 *  the same logic as we use for incremental tabling.
 */

#define get_mono_answer(t, ap) LDFUNC(get_mono_answer, t, ap)
static word
get_mono_answer(DECL_LD term_t t, word *ap)
{ if ( *ap == 0 )
  { Word p = valTermRef(t);

    deRef(p);
    if ( isAtom(*p) )			/* clause reference */
    { *ap = *p;
    } else if ( isInteger(*p) )		/* trie node */
    { *ap = ptr2word(word_to_answer(*p));
    } else
      return PL_type_error("tbl_answer", t);
  }

  return *ap;
}


static int
mono_queue_answer(DECL_LD trie *atrie, term_t ans, word an)
{ get_mono_answer(ans, &an);

  return mono_idg_changed(atrie, an);
}


static
PRED_IMPL("$mono_idg_changed", 2, mono_idg_changed, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
    return mono_queue_answer(atrie, A2, 0);

  return false;
}


		 /*******************************
		 *  INCREMENTAL RE-EVALUATION	*
		 *******************************/

/** '$tbl_reeval_wait'(+Trie, -Status) is det.
 *
 * Get the status for Trie as one of `dynamic`, `monotonic`, `complete`
 * or `invalid`, but wait if another thread is evaluating the table.
 *
 * @error `deadlock` if claiming the table would cause a deadlock.
 */

static atom_t
table_status_reeval_wait(DECL_LD trie *atrie)
{ idg_node *n;

  if ( (n=atrie->data.IDG) )
  { if ( atrie->data.worklist == WL_DYNAMIC )
    { return ATOM_dynamic;
    } else if ( n->falsecount > 0 && n->lazy )
    { return ATOM_invalid;
    } else if (	n->monotonic )
    { return ATOM_monotonic;
    } else
    {
#ifdef O_PLMT
      int tid = PL_thread_self();

      if ( atrie->tid == tid )			/* remain owner */
      { return table_status(atrie);
      } else
      { atom_t status;

	if ( !claim_answer_table(atrie, NULL, 0) )
	  return false;				/* deadlock */

	status = table_status(atrie);
	COMPLETE_WORKLIST(atrie, (void)0);
	return status;
      }
#else
      return table_status(atrie);
#endif
    }
  }

  return 0;
}



static
PRED_IMPL("$tbl_reeval_wait", 2, tbl_reeval_wait, 0)
{ GET_LD
  trie *atrie;
  atom_t status;

  if ( get_trie(A1, &atrie) &&
       (status=table_status_reeval_wait(atrie)) )
    return PL_unify_atom(A2, status);

  return false;
}


/** '$tbl_reeval_prepare'(+Trie, -Variant, -Clause) is det.
 *
 * Prepare Trie for re-evaluation. If Trie is invalid, it is claimed and
 * prepared for re-evaluation and Variant is   unified  with the goal to
 * re-evaluate. If the Trie is (already)   valid,  unify Clause with its
 * answer set.
 *
 * If the trie is a monotonic  table  we   already  did  all the work in
 * reeval_lazy_monotonic_path/3, so we can  simple   set  the falsecount
 * back to 0.
 *
 * @error `deadlock` if claiming the table would cause a deadlock.
 */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Prepare the answers of a table for re-evaluation: mark them as deleted and
remove the delay list of the conditional ones.  Re-derived answers clear
TN_IDG_DELETED (see '$tbl_wkl_add_answer'/4) and get a fresh delay list.

(*) wl->undefined counts the conditional answers of this table and we just
removed the delay list of this one.  Leaving it counted makes the table
claim undefined answers it no longer has, which stops
propagate_to_answer() from ever deciding a negative delay on this table:
answers of other tables delaying on tnot(this) then remain conditional
although this table was re-evaluated to definitely false.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void *
reeval_prep_node(trie_node *n, void *ctx)
{ trie *atrie = ctx;

  if ( n->value )
  { set(n, TN_IDG_DELETED);
    clear(n, TN_IDG_ADDED);

    if ( answer_is_conditional(n) )
    { worklist *wl;

      destroy_delay_info(atrie, n, true);
      set_node_delayinfo(n, NULL);
      clear(n, TN_IDG_UNCONDITIONAL);
      if ( WL_IS_WORKLIST(wl=atrie->data.worklist) && wl->undefined > 0 )
	wl->undefined--;		/* (*) */
    } else
    { set(n, TN_IDG_UNCONDITIONAL);
    }
  }

  return NULL;
}


/* (*) We claimed the shared table when we found it invalid (in
 * '$tbl_variant_table'/6 or above).  If it became valid without being
 * completed, e.g., by lazy monotonic re-evaluation in reeval_paths/2,
 * we must release it.  do_reeval/3 adds the deferred monotonic answers.
 */

/** '$tbl_reeval_prepare_top'(+Atrie, -Clause) is det.
 *
 *   Start reevaluation for Atrie because it is invalid.  This binds
 *   Clause if the reevaluation was already done.  Else the trie is
 *   prepared for reevaluation.
 */

#define prepare_reeval(atrie) LDFUNC(prepare_reeval, atrie)
static bool
prepare_reeval(DECL_LD trie *atrie)
{ idg_node *idg = atrie->data.IDG;
  worklist *wl  = atrie->data.worklist;

  if ( !trie_ensure_nodes(atrie) )	/* see answer_nodes_discardable() */
    return false;
  clear(atrie, TRIE_DISCARDABLE);	/* completion decides again */

  DEBUG(MSG_TABLING_IDG_REEVAL,
	print_answer_table(atrie, "Preparing reeval of"));

  if ( tt_has_modified_dependencies(atrie) )
    tt_add_table(atrie, TT_TBL_INVALIDATE);

#ifdef O_PLMT
  idg_eval_start(idg);
#endif
  idg->answer_count = atrie->value_count;
  idg->new_answer = false;
  idg->falsecount = 0;
  if ( idg->monotonic && !idg->lazy )	/* Re-evaluation of an eager */
    idg->force_reeval = true;		/* monotonic table is complete: */
					/* it may be invalid without being */
					/* forced after concurrent changes */
					/* to a shared table.  Without, its */
					/* status is `complete` and the */
					/* goal would not evaluate it */
  idg_clean_dependent(idg);
  if ( !idg->aborted )
    map_trie_node(&atrie->root, reeval_prep_node, atrie);
  idg->reevaluating = true;

  if ( WL_IS_WORKLIST(wl) )
  { wl->negative    = false;
    wl->has_answers = false;
    wl->neg_delayed = false;
  }

  return true;
}

static
PRED_IMPL("$tbl_reeval_prepare_top", 2, tbl_reeval_prepare_top, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *idg = atrie->data.IDG;

#ifdef O_PLMT
    if ( ison(atrie, TRIE_ISSHARED) )
    { atom_t cref = 0;

      if ( !claim_answer_table(atrie, &cref, 0) )
	return false;				/* deadlock */
      if ( cref )
	return PL_unify_atom(A2, cref);
    }
#endif

    if ( idg->falsecount == 0 && !idg->force_reeval) /* someone else re-evaluated it */
    {
#ifdef O_PLMT
      if ( ison(atrie, TRIE_ISSHARED) )	/* see (*) */
      { LOCK_SHARED_TABLE(atrie);
	if ( atrie->tid == PL_thread_self() &&
	     ison(atrie, TRIE_COMPLETE) && !idg->reevaluating )
	{ MONO_TAKE_PENDING(atrie);
	  drop_trie(atrie);
	  cv_broadcast(&GD->tabling.cvar);
	}
	UNLOCK_SHARED_TABLE(atrie);
      }
#endif
      if ( ison(atrie, TRIE_ISMAP) )
	return PL_unify_integer(A2, 0);
      else
	return PL_unify_atom(A2, trie_symbol(atrie));
    }

#ifdef O_PLMT
    LD->tabling.update_log.skip_sync = true; /* see tbl_sync_point() */
#endif
    return prepare_reeval(atrie);
  }

  return false;
}

/** '$tbl_reeval_prepare'(+Atrie, -Variant) is semidet.
 *
 *  Prepare reevaluation of a node on a false path.  Succeeds if Atrie
 *  still needs reevaluation (preparing for this) and bind Variant to
 *  the goal that needs to be reevaluated.
 */

static
PRED_IMPL("$tbl_reeval_prepare", 2, tbl_reeval_prepare, 0)
{ PRED_LD
  trie *atrie;

  if ( get_trie(A1, &atrie) )
  { idg_node *idg = atrie->data.IDG;

    if ( idg->monotonic && !idg->force_reeval )
      return false;

#ifdef O_PLMT
    bool claimed = false;

    if ( ison(atrie, TRIE_ISSHARED) && atrie->tid != PL_thread_self() )
    { if ( !claim_answer_table(atrie, NULL, 0) )
	return false;				/* deadlock */
      if ( atrie->tid != PL_thread_self() )
	return false;				/* complete and valid */
      claimed = true;
    }
#endif

    if ( idg->falsecount == 0 )			/* someone else re-evaluated it */
    {
#ifdef O_PLMT
      if ( claimed )
      { LOCK_SHARED_TABLE(atrie);
	MONO_TAKE_PENDING(atrie);
	drop_trie(atrie);
	cv_broadcast(&GD->tabling.cvar);
	UNLOCK_SHARED_TABLE(atrie);
      }
#endif
      return false;
    }

    if ( !unify_trie_term(atrie->data.variant, NULL, A2) )
      return false;

    return prepare_reeval(atrie);
  }

  return false;
}


/** '$tbl_reeval_abandon'(+ATrie)
 *
 * Release ownership of ATrie if we cannot re-evaluate it
 */

static
PRED_IMPL("$tbl_reeval_abandon", 1, tbl_reeval_abandon, 0)
{ trie *atrie;

  if ( get_trie(A1, &atrie) )
  { DEBUG(MSG_TABLING_SHARED,
	  print_answer_table(atrie, "Abondon re-evaluation"));
    COMPLETE_WORKLIST(atrie, (void)0);

    return true;
  }

  return false;
}


static void *
reeval_complete_node(trie_node *n, void *ctx)
{ trie *atrie = ctx;
#ifdef O_DEBUG
  const char *action = NULL;
#endif

  if ( !n->value )
  { clear(n, TN_IDG_MASK);
    return NULL;
  }

  if ( ison(n, TN_IDG_DELETED) )
  { clear(n, TN_IDG_DELETED);		/* not used by trie admin */
    trie_delete(atrie, n, false);	/* pruned by reeval_complete() */
    if ( isoff(n, TN_IDG_UNCONDITIONAL) )
      simplify_answer(atrie->data.worklist, n, false, false);
    DEBUG(MSG_TABLING_IDG_REEVAL_NODE, action = "Not reappeared");
  } else if ( ison(n, TN_IDG_UNCONDITIONAL) &&
	      answer_is_conditional(n) )
  { atrie->data.IDG->new_answer = true;
    DEBUG(MSG_TABLING_IDG_REEVAL_NODE, action = "Got conditional");
  } else if ( isoff(n, TN_IDG_UNCONDITIONAL) &&
	      !answer_is_conditional(n) )
  { atrie->data.IDG->new_answer = true;
    DEBUG(MSG_TABLING_IDG_REEVAL_NODE, action = "Got UNconditional");
  } else
  { DEBUG(MSG_TABLING_IDG_REEVAL_NODE, action = "Not modified");
  }

  DEBUG(MSG_TABLING_IDG_REEVAL_NODE,
	print_answer(action, n));

  clear(n, TN_IDG_MASK);

  return NULL;
}


static void
reeval_complete(trie *atrie)
{ idg_node *n;

  if ( (n=atrie->data.IDG) && n->reevaluating )
  { int same_answers;
    map_trie_node(&atrie->root, reeval_complete_node, atrie);

    same_answers = ( n->new_answer == false &&
		     n->answer_count == atrie->value_count );

    DEBUG(MSG_TABLING_IDG_REEVAL,
	  print_answer_table(atrie,
			     "Completed reeval of (modified: %s (new: %s, Danswers = %zd))",
			     same_answers ? "false" : "true",
			     n->new_answer ? "true" : "false",
			     (size_t)(atrie->value_count - n->answer_count)));

    if ( same_answers )
    { idg_propagate_change(n, 0);
    } else
    { trie_discard_clause(atrie);
      if ( !atrie->references )		/* remove the deleted answers */
	prune_trie(atrie, &atrie->root, NULL, NULL);
    }

    TRIE_STAT_INC(n, reevaluated);

    n->force_reeval = false;
    n->aborted      = false;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
reset_reevaluation(trie *atrie)

Reset a table that is  being   reevaluated  while an exception happened.
This must ensure that a subsequent call   on  the table will restart the
re-evaluation and forward a _not-changed_ to   the affected nodes if the
table evaluates to the same values.

We set the nodes back to the   state  after the initial preparation. The
flag `aborted` is used by  the  subsequent   prepare  to  keep  the node
states.

TBD: the dependency links  to  dependent   nodes  (and  back)  have been
removed during preparation. This is ok for restoring the state. It poses
problems for propagating the falsecounts from our dependent nodes to our
affected nodes though if there are  modifications to our dependent nodes
while re-evaluation is in progress.  In-progress   here  means  the time
between the node was prepared and completed.  This period can be long if
the re-evaluation has been aborted.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void *
reset_evaluate_node(trie_node *n, void *ctx)
{ trie *atrie = ctx;

  if ( answer_is_conditional(n) )
  { destroy_delay_info(atrie, n, true);
    set_node_delayinfo(n, NULL);
  }

  if ( ison(n, TN_IDG_ADDED) )
  { trie_delete(atrie, n, false);	/* we are enumerating this node */
  } else				/* and cannot delete it (now) */
  { set(n, TN_IDG_DELETED);
  }

  return NULL;
}


static void
reset_reevaluation(trie *atrie)
{ idg_node *n = atrie->data.IDG;

  DEBUG(MSG_TABLING_EXCEPTION,
	print_answer_table(atrie, "Abort reevaluation of (%zd answers)",
			   atrie->value_count));

  map_trie_node(&atrie->root, reset_evaluate_node, atrie);
  assert(n->answer_count == atrie->value_count);

  n->new_answer = false;
  n->aborted = true;
  n->falsecount = 1;
  set(atrie, TRIE_COMPLETE);
  COMPLETE_WORKLIST(atrie, n->reevaluating = false);
}


		 /*******************************
		 *	      EVENTS		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Send an event for a new answer. Returns  false if the event hooks raised
an exception, i.e., failure is silently ignored.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
atrie_answer_event(DECL_LD trie *atrie, trie_node *answer)
{ Definition def;

  if ( (def=atrie->data.predicate) &&
       def->events )
  { term_t wrapper, skel;

    if ( (wrapper=PL_new_term_ref()) &&
	 (skel=PL_new_term_ref()) &&
	 unify_skeleton(atrie, wrapper, skel) &&
	 unify_trie_term(answer, NULL, skel) )
    { if ( table_answer_event(atrie->data.predicate,
			      ATOM_new_answer, wrapper) )
	return true;
      else
	return !PL_exception(0);
    }
  }

  return true;
}


		 /*******************************
		 *	      FLAGS		*
		 *******************************/

int
setMonotonicMode(atom_t a)
{ GET_LD

  if ( a == ATOM_eager )
    clear(&LD->tabling, TF_MONOTONIC_LAZY);
  else if ( a == ATOM_lazy )
    set(&LD->tabling, TF_MONOTONIC_LAZY);
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_table_monotonic, value);
  }

  return true;
}



		 /*******************************
		 *	     RESTRAINTS		*
		 *******************************/

int
tbl_is_predicate_attribute(atom_t key)
{ return ( key == ATOM_abstract ||
	   key == ATOM_subgoal_abstract ||
	   key == ATOM_answer_abstract ||
	   key == ATOM_max_answers ||
	   key == ATOM_monotonic ||
	   key == ATOM_incremental ||
	   key == ATOM_tshared ||
	   key == ATOM_opaque ||
	   key == ATOM_lazy ||
	   key == ATOM_tabled ||
	   key == ATOM_tabled_variant
	 );
}


static void
clear_table_props(table_props *p)
{ p->flags            = 0;
  p->abstract         = (size_t)-1;
  p->subgoal_abstract = (size_t)-1;
  p->answer_abstract  = (size_t)-1;
  p->max_answers      = (size_t)-1;
  p->lazy_queue	      = NULL;
  p->start_id	      = 0;
  p->sub_unknown      = false;
  p->sub_type	      = SUB_PATTERNS_NONE;
}


void
tbl_reset_tabling_attributes(Definition def)
{ table_props *p;

  if ( (p=def->tabling) )
  { sub_pattern_type type = p->sub_type;

    clear_table_props(p);
    if ( def->functor->arity <= SUB_PATTERN_WORD_ARITY )
      p->sub_patterns.bits = 0;
    else if ( type == SUB_PATTERNS_LIST ) /* keep for concurrent lookups */
      p->sub_type = SUB_PATTERNS_LIST;
  }
}


void
tbl_free_table_props(Definition def)
{ table_props *p = def->tabling;

  if ( def->functor->arity > SUB_PATTERN_WORD_ARITY )
  { size_t bytes = sizeof_sub_pattern_node(def->functor->arity);
    sub_pattern_node *n, *next;

    for(n = p->sub_patterns.list; n; n = next)
    { next = n->next;
      freeHeap(n, bytes);
    }
  }
  freeHeap(p, sizeof(*p));
}


int
tbl_get_predicate_attribute(Definition def, atom_t att, term_t value)
{ table_props *p;

  if ( (p=def->tabling) )
  { GET_LD

    if ( att == ATOM_monotonic )
    { return PL_unify_integer(value, !!ison(p, TP_MONOTONIC));
    } else if ( att == ATOM_incremental )
    { return PL_unify_integer(value, !!ison(p, TP_INCREMENTAL));
    } else if ( att == ATOM_tshared )
    { return PL_unify_integer(value, !!ison(p, TP_SHARED));
    } else if ( att == ATOM_opaque )
    { return PL_unify_integer(value, !!ison(p, TP_OPAQUE));
    } else if ( att == ATOM_lazy )
    { return PL_unify_integer(value, !!ison(p, TP_LAZY));
    } else if ( att == ATOM_tabled )
    { return PL_unify_integer(value, !!ison(p, TP_TABLED));
    } else if ( att == ATOM_tabled_variant )
    { return PL_unify_integer(value, !!ison(p, TP_VARIANT));
    } else
    { size_t v0;

      if ( att == ATOM_abstract )
	v0 = p->abstract;
      else if ( att == ATOM_subgoal_abstract )
	v0 = p->subgoal_abstract;
      else if ( att == ATOM_answer_abstract )
	v0 = p->answer_abstract;
      else if ( att == ATOM_max_answers )
	v0 = p->max_answers;
      else
	return -1;

      if ( v0 != (size_t)-1 )
	return PL_unify_int64(value, v0);
    }
  }

  return false;
}


#define get_size_or_inf(t, vp) LDFUNC(get_size_or_inf, t, vp)
static bool
get_size_or_inf(DECL_LD term_t t, size_t *vp)
{ size_t v;
  atom_t inf;

  if ( PL_get_atom(t, &inf) && inf == ATOM_infinite )
    v	= (size_t)-1;
  else if ( !PL_get_size_ex(t, &v) )
    return false;

  *vp = v;
  return true;
}


void
tbl_set_incremental_predicate(Definition def, int val)
{ table_props *p = get_predicate_table_props(def);
  int now = !!ison(p, TP_INCREMENTAL);

  if ( !!val != now )
  { if ( val )
      set(p, TP_INCREMENTAL);
    else
      clear(p, TP_INCREMENTAL);

    freeCodesDefinition(def, true);
  }
}


static bool
set_bool_attr(Definition def, unsigned int flag, term_t value)
{ int v;

  if ( PL_get_bool_ex(value, &v) )
  { if ( flag == TP_INCREMENTAL )
    { tbl_set_incremental_predicate(def, v);

      return true;
    } else
    { table_props *props = get_predicate_table_props(def);

      if ( v )
	set(props, flag);
      else
	clear(props, flag);

      return true;
    }
  }

  return false;
}


static table_props *
get_predicate_table_props(Definition def)
{ table_props *p;

  if ( !(p=def->tabling) )
  { p = allocHeapOrHalt(sizeof(*p));

    clear_table_props(p);
    p->sub_patterns.bits = 0;		/* also list = NULL */
    if ( !COMPARE_AND_SWAP_PTR(&def->tabling, NULL, p) )
    { freeHeap(p, sizeof(*p));
      p = def->tabling;
    }
  }

  return p;
}


int
tbl_set_predicate_attribute(Definition def, atom_t att, term_t value)
{ GET_LD

  if ( att == ATOM_monotonic )
  { return set_bool_attr(def, TP_MONOTONIC, value);
  } else if ( att == ATOM_incremental )
  { return set_bool_attr(def, TP_INCREMENTAL, value);
  } else if ( att == ATOM_tshared )
  { return set_bool_attr(def, TP_SHARED, value);
  } else if ( att == ATOM_opaque )
  { return set_bool_attr(def, TP_OPAQUE, value);
  } else if ( att == ATOM_lazy )
  { return set_bool_attr(def, TP_LAZY, value);
  } else if ( att == ATOM_tabled )
  { return set_bool_attr(def, TP_TABLED, value);
  } else if ( att == ATOM_tabled_variant )
  { return set_bool_attr(def, TP_VARIANT, value);
  } else
  { table_props *p = get_predicate_table_props(def);
    size_t v;

    if ( !get_size_or_inf(value, &v) )
      return false;

    if ( att == ATOM_abstract )
      p->abstract = v;
    else if ( att == ATOM_subgoal_abstract )
      p->subgoal_abstract = v;
    else if ( att == ATOM_answer_abstract )
      p->answer_abstract = v;
    else if ( att == ATOM_max_answers )
      p->max_answers = v;
    else
      return false;
  }

  return true;
}


int
tbl_is_restraint_flag(atom_t key)
{ return ( key == ATOM_max_table_subgoal_size_action ||
	   key == ATOM_max_table_subgoal_size ||
	   key == ATOM_max_table_answer_size_action ||
	   key == ATOM_max_table_answer_size ||
	   key == ATOM_max_answers_for_subgoal_action ||
	   key == ATOM_max_answers_for_subgoal ||
	   key == ATOM_max_incomplete_subgoals_action ||
	   key == ATOM_max_incomplete_subgoals ||
	   key == ATOM_max_scc_subgoals_action ||
	   key == ATOM_max_scc_subgoals );
}


static bool
unify_restraint(term_t t, size_t val)
{ if ( val == (size_t)-1 )
    return false;
  else
    return PL_unify_uint64(t, val);
}


int
tbl_get_restraint_flag(DECL_LD term_t t, atom_t key)
{ if ( key == ATOM_max_table_subgoal_size_action )
    return PL_unify_atom(t, LD->tabling.restraint.max_table_subgoal_size_action);
  else if ( key == ATOM_max_table_answer_size_action )
    return PL_unify_atom(t, LD->tabling.restraint.max_table_answer_size_action);
  else if ( key == ATOM_max_answers_for_subgoal_action )
    return PL_unify_atom(t, LD->tabling.restraint.max_answers_for_subgoal_action);
  else if ( key == ATOM_max_table_subgoal_size )
    return unify_restraint(t, LD->tabling.restraint.max_table_subgoal_size);
  else if ( key == ATOM_max_table_answer_size )
    return unify_restraint(t, LD->tabling.restraint.max_table_answer_size);
  else if ( key == ATOM_max_answers_for_subgoal )
    return unify_restraint(t, LD->tabling.restraint.max_answers_for_subgoal);
  else if ( key == ATOM_max_incomplete_subgoals_action )
    return PL_unify_atom(t, LD->tabling.restraint.max_incomplete_subgoals_action);
  else if ( key == ATOM_max_incomplete_subgoals )
    return unify_restraint(t, LD->tabling.restraint.max_incomplete_subgoals);
  else if ( key == ATOM_max_scc_subgoals_action )
    return PL_unify_atom(t, LD->tabling.restraint.max_scc_subgoals_action);
  else if ( key == ATOM_max_scc_subgoals )
    return unify_restraint(t, LD->tabling.restraint.max_scc_subgoals);
  else
    return -1;
}


#define set_restraint_action(t, key, valp) LDFUNC(set_restraint_action, t, key, valp)
static bool
set_restraint_action(DECL_LD term_t t, atom_t key, atom_t *valp)
{ atom_t act;

  if ( PL_get_atom_ex(t, &act) )
  { if ( act == ATOM_error || act == ATOM_warning || act == ATOM_suspend )
    { ok:
      *valp = act;
      return true;
    }

    if ( act == ATOM_complete_soundly )	/* XSB compatibility */
      act = ATOM_bounded_rationality;

    if ( key == ATOM_max_table_subgoal_size_action &&
	 ( act == ATOM_abstract ) )
      goto ok;
    if ( key == ATOM_max_table_answer_size_action &&
	 ( act == ATOM_bounded_rationality ||
	   act == ATOM_fail) )
      goto ok;
    if ( key == ATOM_max_answers_for_subgoal_action &&
	 ( act == ATOM_bounded_rationality ) )
      goto ok;

    return PL_domain_error("restraint_action", t);
  }

  return false;
}


static bool
set_restraint(term_t t, size_t *valp)
{ GET_LD
  atom_t inf;

  if ( PL_get_atom(t, &inf) && inf == ATOM_infinite )
  { *valp = (size_t)-1;
    return true;
  }
  return PL_get_size_ex(t, valp);
}


int
tbl_set_restraint_flag(DECL_LD term_t t, atom_t key)
{ if ( key == ATOM_max_table_subgoal_size_action )
    return set_restraint_action(
	       t, key,
	       &LD->tabling.restraint.max_table_subgoal_size_action);
  else if ( key == ATOM_max_table_answer_size_action )
    return set_restraint_action(
	       t, key,
	       &LD->tabling.restraint.max_table_answer_size_action);
  else if ( key == ATOM_max_answers_for_subgoal_action )
    return set_restraint_action(
	       t, key,
	       &LD->tabling.restraint.max_answers_for_subgoal_action);
  else if ( key == ATOM_max_table_subgoal_size )
    return set_restraint(t, &LD->tabling.restraint.max_table_subgoal_size);
  else if ( key == ATOM_max_table_answer_size )
    return set_restraint(t, &LD->tabling.restraint.max_table_answer_size);
  else if ( key == ATOM_max_answers_for_subgoal )
    return set_restraint(t, &LD->tabling.restraint.max_answers_for_subgoal);
  else if ( key == ATOM_max_incomplete_subgoals_action )
    return set_restraint_action(
	       t, key,
	       &LD->tabling.restraint.max_incomplete_subgoals_action);
  else if ( key == ATOM_max_incomplete_subgoals )
    return set_restraint(t, &LD->tabling.restraint.max_incomplete_subgoals);
  else if ( key == ATOM_max_scc_subgoals_action )
    return set_restraint_action(
	       t, key,
	       &LD->tabling.restraint.max_scc_subgoals_action);
  else if ( key == ATOM_max_scc_subgoals )
    return set_restraint(t, &LD->tabling.restraint.max_scc_subgoals);
  else
    return -1;
}


static atom_t
tripwire_answers_for_subgoal(DECL_LD worklist *wl)
{ table_props *ps;
  size_t limit;

  if ( ((ps=wl->predicate->tabling) &&
	(limit=ps->max_answers) != (size_t)-1) )
  { if ( wl->table->value_count >= limit )
      return ATOM_bounded_rationality;
    return NULL_ATOM;
  }

  if ( (limit=LD->tabling.restraint.max_answers_for_subgoal) != (size_t)-1 )
  { if ( wl->table->value_count == limit )
      return LD->tabling.restraint.max_answers_for_subgoal_action;
  }

  return NULL_ATOM;
}


/* Create the most general ret/N term compliant with `spec`.  We need
 * this term when the answer count restraint is exceeded.
 */

static bool
generalise_answer_substitution(DECL_LD term_t spec, term_t gen)
{ Word p = valTermRef(spec);

  deRef(p);
  if ( isTerm(*p) )
    return PL_unify_functor(gen, functorTerm(*p));
  if ( *p == ATOM_ret )
    return PL_unify_atom(gen, ATOM_ret);

  return PL_type_error("answer_substitution", spec);
}


/* Add the condition `answer_count_restraint` to the current delay list.
 * We can simply call the predicate as the constraint will be added to
 * the global delay list as a result.
 */


static bool
add_answer_count_restraint(void)
{ predicate_t pred;

  pred = _PL_predicate("answer_count_restraint", 0, "system",
		       &GD->procedures.answer_count_restraint0);

  DEBUG(MSG_TABLING_RESTRAINT,
	Sdprintf("Calling %s\n", procedureName(pred)));

  return PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, 0);
}


static bool
add_radial_restraint(void)
{ predicate_t pred;

  pred = _PL_predicate("radial_restraint", 0, "system",
		       &GD->procedures.radial_restraint0);

  DEBUG(MSG_TABLING_RESTRAINT,
	Sdprintf("Calling %s\n", procedureName(pred)));

  return PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, 0);
}


static bool
tbl_wl_tripwire(worklist *wl, atom_t action, atom_t wire)
{ GET_LD
  predicate_t pred;
  term_t av;

  pred = _PL_predicate("tripwire", 3, "$tabling", &GD->procedures.tripwire3);

  DEBUG(MSG_TABLING_RESTRAINT,
	Sdprintf("Calling %s\n", procedureName(pred)));

  return ( (av = PL_new_term_refs(3)) &&
	   PL_put_atom(av+0, wire) &&
	   PL_put_atom(av+1, action) &&
	   PL_put_atom(av+2, trie_symbol(wl->table)) &&
	   PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, av) );
}


static bool
tbl_pred_tripwire(Definition def, atom_t action, atom_t wire)
{ GET_LD
  predicate_t pred;
  term_t av;

  pred = _PL_predicate("tripwire", 3, "$tabling", &GD->procedures.tripwire3);

  DEBUG(MSG_TABLING_RESTRAINT,
	Sdprintf("Calling %s\n", procedureName(pred)));

  return ( (av = PL_new_term_refs(3)) &&
	   PL_put_atom(av+0, wire) &&
	   PL_put_atom(av+1, action) &&
	   unify_definition(MODULE_user, av+2, def, 0, GP_QUALIFY) &&
	   PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, av) );
}

/* The tripwires max_incomplete_subgoals and max_scc_subgoals.  They
   trigger once when the limit is exceeded: the first before a table is
   created that would exceed max_incomplete_subgoals, the second after
   a merge that made the component of `wl` larger than max_scc_subgoals.
*/

static bool
tripwire_incomplete_subgoals(DECL_LD Definition def)
{ size_t limit = LD->tabling.restraint.max_incomplete_subgoals;

  if ( limit != (size_t)-1 && def &&
       LD->tabling.incomplete_tables == limit )
    return tbl_pred_tripwire(def,
			     LD->tabling.restraint.max_incomplete_subgoals_action,
			     ATOM_max_incomplete_subgoals);

  return true;
}

static bool
tripwire_scc_subgoals(DECL_LD worklist *wl, size_t size0)
{ size_t limit = LD->tabling.restraint.max_scc_subgoals;

  if ( limit != (size_t)-1 && size0 <= limit &&
       wls_size(wl->component->created_worklists) > limit )
    return tbl_wl_tripwire(wl, LD->tabling.restraint.max_scc_subgoals_action,
			   ATOM_max_scc_subgoals);

  return true;
}


		 /*******************************
		 *	    CONCURRENCY		*
		 *******************************/

#if O_PLMT

static bool
table_needs_work(trie *atrie)
{ if ( ison(atrie, TRIE_COMPLETE) )
  { idg_node *n;

    if ( (n=atrie->data.IDG) )
    { if ( n->falsecount > 0 ||		/* invalid */
	   n->reevaluating )		/* fresh (re-evaluating) */
	return true;
    }

    return false;
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Claim ownership for an answer table if the table is incomplete/invalid:

  - If we alread own the table, fine
  - Else
    - If the table is incomplete, someone else is completing it
      (otherwise we were the owner).  Either throw a `deadlock`
      exception or wait.
    - If the table needs work (fresh, invalid), try to claim it.
    - If the table is complete, return its compiled trie.  As
      we are in a locked region we can do so safely.

Note that this code uses  a   mutex/condition  variable  pair. Currently
there is a single mutex. Future versions could  use an array of these to
reduce contention.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Wait for the thread that completes the shared table atrie, which is
   not us.  Must be called with the shared table lock held.  Raises
   `deadlock` if waiting would deadlock. */

static bool
wait_for_table_owner(DECL_LD trie *atrie, int mytid)
{ register_waiting(mytid, atrie);
  if ( is_deadlock(atrie) )
  { term_t ex;

    DEBUG(MSG_TABLING_SHARED,
	  print_answer_table(atrie, "DEADLOCK"));
    unregister_waiting(mytid, atrie);
    if ( (ex = PL_new_term_ref()) &&
	 PL_put_atom(ex, ATOM_deadlock) )
      PL_raise_exception(ex);
    return false;
  }
  TRIE_STAT_INC(atrie, wait);
  if ( !wait_for_table_to_complete(atrie) )
    return false;
  unregister_waiting(mytid, atrie);

  return true;
}

static bool
claim_answer_table(DECL_LD trie *atrie, atom_t *clrefp, int flags)
{ if ( ison(atrie, TRIE_ISSHARED) && !(flags&AT_NOCLAIM) )
  { int mytid = PL_thread_self();
    volatile atom_t clref = 0;

    if ( atrie->tid != mytid )
    { LOCK_SHARED_TABLE(atrie);
    retry_shared:
      if ( atrie->tid )
      { if ( !wait_for_table_owner(atrie, mytid) )
	{ UNLOCK_SHARED_TABLE(atrie);
	  return false;
	}
	if ( !atrie->tid && table_needs_work(atrie) )
	{ DEBUG(MSG_TABLING_SHARED,
		print_answer_table(atrie, "stealing abandonned trie"));
	  take_trie(atrie, mytid);
	  idg_eval_start(atrie->data.IDG);
	} else
	{ goto complete;
	}
      } else if ( table_needs_work(atrie) )
      { DEBUG(MSG_TABLING_SHARED,
	      print_answer_table(atrie, "claiming"));
	take_trie(atrie, mytid);
	idg_eval_start(atrie->data.IDG);
      } else					/* complete and valid */
      { complete:
	if ( clrefp )
	{ if ( !(clref=atrie->clause) )
	  { Procedure proc = ((flags&AT_MODED)
				      ? GD->procedures.trie_gen_compiled3
				      : GD->procedures.trie_gen_compiled2);

	    clref = compile_trie(proc->definition, atrie);
	  }
	  pushVolatileAtom(clref);		/* see (*) above */
	  if ( clref != atrie->clause )
	    goto retry_shared;
	  *clrefp = clref;
	}
      }
      UNLOCK_SHARED_TABLE(atrie);
    }
  }

  return true;
}


static trie_array *
new_trie_array(void)
{ trie_array *a = allocHeapOrHalt(sizeof(*a));

  memset(a, 0, sizeof(*a));
  for(int i=0; i<=MSB(TRIE_ARRAY_PREALLOCATED); i++)
    a->blocks[i] = a->preallocated - 1;

  return a;
}


static void
free_trie_array(trie_array *a)
{ for(int i = 0; i < MAX_BLOCKS; i++)
  { if ( a->blocks[i] && a->blocks[i] != a->preallocated - 1 )
    { size_t bs = (size_t)1<<i;

      PL_free(a->blocks[i]+bs);
    }
  }

  freeHeap(a, sizeof(*a));
}


static void
register_waiting(int tid, trie *atrie)
{ trie_array *ta;
  size_t idx = MSB(tid);

  if ( !(ta=GD->tabling.waiting) )
  { ta = new_trie_array();
    if ( !COMPARE_AND_SWAP_PTR(&GD->tabling.waiting, NULL, ta) )
    { freeHeap(ta, sizeof(*ta));
      ta = GD->tabling.waiting;
    }
  }

  if ( !ta->blocks[idx] )
  { if ( !ta->blocks[idx] )
    { size_t bs = (size_t)1<<idx;
      trie **newblock;

      if ( !(newblock=PL_malloc_uncollectable(bs*sizeof(trie*))) )
	outOfCore();

      memset(newblock, 0, bs*sizeof(trie*));
      if ( !COMPARE_AND_SWAP_PTR(&ta->blocks[idx], NULL, newblock-bs) )
	PL_free(newblock);
    }
  }

  ta->blocks[idx][tid] = atrie;
}


static void
unregister_waiting(int tid, trie *atrie)
{ size_t idx = MSB(tid);

  GD->tabling.waiting->blocks[idx][tid] = NULL;
}


static trie *
thread_waits_for_trie(int tid)
{ trie_array *ta;

  if ( (ta=GD->tabling.waiting) )
  { size_t idx = MSB(tid);

    if ( ta->blocks[idx] )
      return ta->blocks[idx][tid];
  }

  return NULL;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
is_deadlock() succeeds if  the  proposed  situation   would  lead  to  a
deadlock.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
stat_deadlock(trie *atrie)
{
#if O_TRIE_STATS
  int mytid = atrie->tid;
  trie *t = NULL;
  int tid = mytid;

  TRIE_STAT_INC(atrie, deadlock);

  for(;;)
  { t = thread_waits_for_trie(tid);
    if ( t )
    { TRIE_STAT_INC(t, deadlock);
      tid = t->tid;
    }

    if ( !t || !tid )
      return;
    if ( tid == mytid )
      return;
  }
#endif
}


static bool
is_deadlock(trie *atrie)
{ int mytid = atrie->tid;
  trie *t = NULL;
  int tid = mytid;

  for(;;)
  { t = thread_waits_for_trie(tid);
    if ( t )
      tid = t->tid;

    if ( !t || !tid )
      return false;
    if ( tid == mytid )
    { stat_deadlock(atrie);
      return true;
    }
  }
}


static bool
wait_for_table_to_complete(trie *atrie)
{ DEBUG(MSG_TABLING_SHARED,
	print_answer_table(atrie, "waiting for %d to complete", atrie->tid));

  do
  { if ( cv_wait(&GD->tabling.cvar, &GD->tabling.mutex.mutex) == CV_INTR )
    { if ( PL_handle_signals() < 0 )
      { DEBUG(MSG_TABLING_SHARED,
	      print_answer_table(atrie, "Ready (interrupted"));
	return false;
      }
    }
  } while( atrie->tid != 0 );

  DEBUG(MSG_TABLING_SHARED,
	print_answer_table(atrie,
			   table_needs_work(atrie) ? "Ready (abandonned)"
						   : "Ready (completed)"));

  return true;
}
#endif /*O_PLMT*/


		 /*******************************
		 *	   S_TABLED SUPPORT	*
		 *******************************/

/* Create M:Head in `t` for the call in the current supervisor frame.
 * Unbound arguments on the local stack are globalised.  If `abstract`
 * is true, the arguments are fresh variables.  Must be called with the
 * VM registers saved.  Used by S_TABLED and S_INCR_DYNAMIC.
 */

bool
put_supervisor_goal(DECL_LD term_t t, Definition def, bool abstract)
{ size_t arity = def->functor->arity;
  size_t cells = 3 + (arity ? arity+1 : 0);
  Word gp;

  if ( !ensureStackSpace(cells, arity) ) /* trail for LTrail() below */
    return false;
  gp = allocGlobalNoShift(cells);

  gp[0] = FUNCTOR_colon2;
  gp[1] = def->module->name;
  if ( arity == 0 )
  { gp[2] = def->functor->name;
  } else if ( abstract )
  { gp[2] = consCompound(&gp[3]);
    gp[3] = def->functor->functor;
    for(size_t i=0; i<arity; i++)
      setVar(gp[4+i]);
  } else
  { Word fp = argFrameP(LD->query->registers.fr, 0); /* may have shifted */
    Word ap = &gp[4];

    gp[2] = consCompound(&gp[3]);
    gp[3] = def->functor->functor;
    for(size_t i=0; i<arity; i++, fp++, ap++)
    { Word fa;

      deRef2(fp, fa);
      if ( isVar(*fa) && onStack(local, fa) )
      { setVar(*ap);
	LTrail(fa);
	*fa = makeRefG(ap);
      } else
      { *ap = needsRef(*fa) ? makeRefG(fa) : *fa;
      }
    }
  }

  *valTermRef(t) = consCompound(gp);
  return true;
}


/* Return the compiled answer trie of `atrie` if the table is complete
 * and valid, or 0 if start_tabling/3 must handle the call.  Shared
 * tables are only handled without locking if they are complete and
 * compiled.  Otherwise start_tabling/3 deals with claiming, waiting and
 * compiling.  Private tables are compiled here.
 */

#define complete_answer_clause(atrie) LDFUNC(complete_answer_clause, atrie)
static atom_t
complete_answer_clause(DECL_LD trie *atrie)
{ atom_t clref;

  if ( isoff(atrie, TRIE_COMPLETE) ||
       complete_or_invalid_status(atrie, true) != ATOM_complete )
    return 0;

#ifdef O_PLMT
  if ( ison(atrie, TRIE_ISSHARED) )
  { if ( atrie->tid || table_needs_work(atrie) ||
	 !(clref = atrie->clause) )
      return 0;
    pushVolatileAtom(clref);		/* see (*) at get_answer_table() */
    return clref == atrie->clause ? clref : 0;
  }
#endif

  if ( !(clref=atrie->clause) )
  { Definition def = GD->procedures.trie_gen_compiled2->definition;

    if ( tbl_single_answer(atrie) )
      return trie_symbol(atrie);
    if ( (clref=compile_trie(def, atrie)) == ATOM_error )
      return clref;
  }
  trie_maybe_discard_nodes(atrie);

  return clref;
}


/* Register calling the complete table `atrie` and return `clref`,
 * ATOM_fail or ATOM_error.
 */

#define call_complete_table(atrie, def, clref) \
	LDFUNC(call_complete_table, atrie, def, clref)
static atom_t
call_complete_table(DECL_LD trie *atrie, Definition def, atom_t clref)
{ if ( !idg_init_variant(atrie, def, 0) ||
       !idg_add_edge(atrie, NULL) )
    return PL_exception(0) ? ATOM_error : ATOM_fail;

#ifdef O_TRIE_STATS
  if ( ison(atrie, TRIE_ISSHARED) )	/* avoid the atomic for private tables */
    TRIE_STAT_INC(atrie, gen_call);
  else
    atrie->stats.gen_call++;
#endif

  return clref;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Start node cache.  The start node of a predicate in a variant table is
the node after the keys `:`/2, M and Name/Arity (see trie_lookup_flat()).
We cache it in a node_array that belongs to the variant table, indexed
by table_props.start_id.  The array is freed with the variant table
(clear_variant_table()).  Cached nodes are pinned (TN_PINNED), such that
abolishing the tables of a predicate does not prune them.  Like the
trie_array for waiting threads, blocks are never moved, so we can read
the array without locking.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static unsigned int start_node_ids = 0;

static node_array *
new_node_array(void)
{ node_array *a = allocHeapOrHalt(sizeof(*a));

  memset(a, 0, sizeof(*a));
  for(int i=0; i<=MSB(TRIE_ARRAY_PREALLOCATED); i++)
    a->blocks[i] = a->preallocated - 1;

  return a;
}


static void
free_node_array(node_array *a)
{ for(int i = 0; i < MAX_BLOCKS; i++)
  { if ( a->blocks[i] && a->blocks[i] != a->preallocated - 1 )
    { size_t bs = (size_t)1<<i;

      PL_free(a->blocks[i]+bs);
    }
  }

  freeHeap(a, sizeof(*a));
}


static unsigned int
start_node_id(table_props *tp)
{ unsigned int id;

  if ( !(id=tp->start_id) )		/* a race only loses a cache entry */
    tp->start_id = id = ATOMIC_INC(&start_node_ids);

  return id;
}


#define start_node_array(shared) LDFUNC(start_node_array, shared)
static inline node_array **
start_node_array(DECL_LD bool shared)
{
#ifdef O_PLMT
  if ( shared )
    return &GD->tabling.start_nodes;
#endif
  return &LD->tabling.start_nodes;
}


static inline trie_node *
get_start_node(const node_array *a, unsigned int id)
{ if ( a )
  { size_t idx = MSB(id);

    if ( idx < MAX_BLOCKS && a->blocks[idx] )
      return a->blocks[idx][id];
  }

  return NULL;
}


static void
set_start_node(node_array **ap, unsigned int id, trie_node *node)
{ node_array *a;
  size_t idx = MSB(id);

  if ( idx >= MAX_BLOCKS )
    return;
  if ( !(a=*ap) )
  { a = new_node_array();
    if ( !COMPARE_AND_SWAP_PTR(ap, NULL, a) )
    { freeHeap(a, sizeof(*a));
      a = *ap;
    }
  }

  if ( !a->blocks[idx] )
  { size_t bs = (size_t)1<<idx;
    trie_node **newblock;

    if ( !(newblock=PL_malloc_uncollectable(bs*sizeof(trie_node*))) )
      return;				/* just do not cache */
    memset(newblock, 0, bs*sizeof(trie_node*));
    if ( !COMPARE_AND_SWAP_PTR(&a->blocks[idx], NULL, newblock-bs) )
      PL_free(newblock);
  }

  set(node, TN_PINNED);			/* before publishing it */
  a->blocks[idx][id] = node;
}


/* Create ret(V1, ...) for the variables found by trie_lookup_flat().
 * Variables on the local stack are globalised.  The caller ensures
 * the global and trail stack have space.
 */

#define flat_skeleton(vars) LDFUNC(flat_skeleton, vars)
static word
flat_skeleton(DECL_LD TmpBuffer vars)
{ Word *pp = baseBuffer(vars, Word);
  Word *ep = topBuffer(vars, Word);
  size_t arity = ep-pp;
  Word p;
  word w;

  if ( arity == 0 )
    return atom2word(ATOM_ret);

  p = allocGlobalNoShift(arity+1);
  w = consCompound(p);
  *p++ = ret_functor(arity);
  for(; pp < ep; pp++, p++)
  { Word vp = *pp;

    if ( onStack(local, vp) )
    { setVar(*p);
      LTrail(vp);
      *vp = makeRefG(p);
    } else
    { *p = makeRefG(vp);
    }
  }

  return w;
}




/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
tbl_complete_answer_clause() is the fast path of the S_TABLED supervisor
for calling a variant tabled predicate (TP_VARIANT).  If the table for
the call exists, is complete and valid and has a compiled answer trie,
it puts this clause in argument 0 of the current frame and the answer
skeleton (ret/N) in argument 1, such that the caller can run the clause
in this frame as trie_gen_compiled/2.  This does the same as the
`Status == complete` path of start_tabling/3.

Returns
  - The clause reference of the compiled answer trie
  - The answer trie if it has a single answer (see tbl_single_answer())
  - ATOM_fail if the call must fail
  - ATOM_error if an exception was raised
  - 0 if the call must be handled by start_tabling/3.  We only globalised
    unbound arguments in this case.

Calls whose arguments are atomic or unbound variables use
trie_lookup_flat() on the frame arguments.  This does not allocate
anything if the table does not exist or is not complete.  We ensure
there is space for the skeleton beforehand, but compiling the answer
trie may move the stacks, which invalidates the variables found by the
lookup.  If this happens we do the lookup again.  Other calls create
M:Head and use trie_lookup_abstract().

Must be called from a supervisor with the VM registers saved and lTop
above the arguments.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define complete_answer_clause_term(def, variants) \
	LDFUNC(complete_answer_clause_term, def, variants)
static atom_t
complete_answer_clause_term(DECL_LD Definition def, trie *variants);

atom_t
tbl_complete_answer_clause(DECL_LD Definition def)
{ table_props *tp = def->tabling;
  size_t arity = def->functor->arity;
  bool shared = false;
  trie *variants;

  if ( ison(tp, TP_MONOTONIC) &&
       ( LD->tabling.in_assert_propagation || inner_is_monotonic() ) )
    return 0;				/* must shift/1 the dependency */
#ifdef O_PLMT
  if ( ison(tp, TP_INCREMENTAL|TP_MONOTONIC) && tbl_sync_wanted() )
    return 0;				/* apply the update log first */
  shared = tbl_use_shared(tp);
#endif
  if ( !(variants = variant_table(shared)) )
    return 0;

  if ( hasStackSpace(arity+1, arity) )
  { LocalFrame fr;
    unsigned int id = start_node_id(tp);
    node_array **sap = start_node_array(shared);
    trie_node *start = get_start_node(*sap, id);
    bool cached = !!start;
    tmp_buffer vars;
    trie_node *node;
    atom_t clref = 0;
    int rc;
    stack_epoch epoch;
    int retried = 0;

    initBuffer(&vars);
  retry_flat:
    fr = LD->query->registers.fr;
    rc = trie_lookup_flat(variants, &start, &node, def, argFrameP(fr, 0),
			  &vars);
    if ( !cached && start )
      set_start_node(sap, id, start);
    if ( rc != TRIE_LOOKUP_NOT_FLAT )
    { get_stack_epoch(&epoch);
      if ( rc == true && node->value &&
	   (clref=complete_answer_clause(value_trie(node->value))) )
      { trie *atrie = value_trie(node->value);

	if ( clref != ATOM_error &&	/* compiling the clause moved the */
	     stacks_moved(&epoch) )	/* stacks: vars is invalid */
	{ emptyBuffer(&vars, (size_t)-1);
	  clref = 0;
	  if ( !retried++ && hasStackSpace(arity+1, arity) )
	    goto retry_flat;		/* the clause is compiled now */
	  discardBuffer(&vars);
	  return 0;
	}

	word skel = flat_skeleton(&vars);

	if ( (clref = call_complete_table(atrie, def, clref)) != ATOM_fail &&
	     clref != ATOM_error )
	{ *argFrameP(fr, 0) = atom2word(clref);
	  *argFrameP(fr, 1) = skel;
	}
      }
      discardBuffer(&vars);
      return clref;
    }
    discardBuffer(&vars);
  }

  return complete_answer_clause_term(def, variants);
}


static atom_t
complete_answer_clause_term(DECL_LD Definition def, trie *variants)
{ atom_t clref = 0;
  fid_t fid;
  term_t variant, skel;
  size_abstract sa = {.from_depth = 2};
  tmp_buffer vars;
  trie *atrie;
  trie_node *node;
  int rc;
  stack_epoch epoch;
  int retried = 0;

  if ( !(fid = PL_open_foreign_frame()) )
    return ATOM_error;
  variant = PL_new_term_ref();
  skel    = PL_new_term_ref();
  if ( !put_supervisor_goal(variant, def, false) )
  { clref = ATOM_error;
    goto out;
  }

  sa.size = pred_max_table_subgoal_size(def);
  initBuffer(&vars);

retry:
  rc = trie_lookup_abstract(variants, NULL, &node, valTermRef(variant),
			    false, &sa, &vars);
  if ( rc != true || !node->value )
    goto out_buf;			/* new, abstracted or error */

  atrie = value_trie(node->value);
  get_stack_epoch(&epoch);
  if ( !(clref = complete_answer_clause(atrie)) )
    goto out_buf;
  if ( clref != ATOM_error && stacks_moved(&epoch) )
  { emptyBuffer(&vars, (size_t)-1);	/* compiling moved the stacks */
    clref = 0;
    if ( !retried++ )
      goto retry;			/* the clause is compiled now */
    goto out_buf;
  }

  if ( isEmptyBuffer(&vars) )
  { PL_put_atom(skel, ATOM_ret);
  } else if ( (rc=unify_trie_ret(skel, &vars)) != true )
  { clref = ATOM_error;
    if ( rc < 0 )
    { emptyBuffer(&vars, (size_t)-1);
      if ( makeMoreStackSpace(rc, ALLOW_GC) )
      { clref = 0;
	goto retry;
      }
    }
    goto out_buf;
  }

  clref = call_complete_table(atrie, def, clref);
  discardBuffer(&vars);

  if ( clref != ATOM_fail && clref != ATOM_error )
  { Word sp = valTermRef(skel);
    word w;
    LocalFrame fr;

    deRef(sp);
    w = *sp;
    PL_close_foreign_frame(fid);
					/* frame args may overlap fid */
    fr = LD->query->registers.fr;
    *argFrameP(fr, 0) = atom2word(clref);
    *argFrameP(fr, 1) = w;
    return clref;
  }
  goto out;

out_buf:
  discardBuffer(&vars);
out:
  PL_close_foreign_frame(fid);
  return clref;
}


		 /*******************************
		 *	     UNTABLE		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This predicate is called for clauses   from  M:'$tabled'(Head, Mode) are
deleted during reconsult. It is called from the fixup phase of reloading
a file (see pl-srcfile.c) and we may not use any error condition.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
untable_from_clause(Clause cl)
{ if ( cl->codes[0] == encode(H_FUNCTOR) )
  { GET_LD
    functor_t f = (functor_t)cl->codes[1];
    Module m = cl->predicate->module;
    Procedure proc = isCurrentProcedure(f, m);

    if ( proc && !callEventHook(PLEV_UNTABLE, proc) )
      fatalError("Failed to register untable event\n");
  } else
  { Sdprintf("WARNING: untable_from_clause(): unexpected clause\n");
  }
}

		 /*******************************
		 *	       INIT		*
		 *******************************/

void
initTabling(void)
{ GET_LD

#ifdef O_PLMT
  initSimpleMutex(&GD->tabling.mutex, "L_SHARED_TABLING");
  initSimpleMutex(&GD->tabling.queue_mutex, "L_MONO_QUEUE");
  cv_init(&GD->tabling.cvar, NULL);
  GD->tabling.idg_registry = idg_registry_new();
  GD->tabling.update_log.size = UPDATE_LOG_SIZE;
  setPrologFlag("table_update_log_size", FT_INTEGER,
		(intptr_t)GD->tabling.update_log.size);
#endif
  answer_delay_infos = newHTablePP(64);
  initIDGReaders();

  LD->tabling.restraint.max_table_subgoal_size_action  = ATOM_error;
  LD->tabling.restraint.max_table_subgoal_size	       = (size_t)-1;
  LD->tabling.restraint.max_table_answer_size_action   = ATOM_error;
  LD->tabling.restraint.max_table_answer_size	       = (size_t)-1;
  LD->tabling.restraint.max_answers_for_subgoal_action = ATOM_error;
  LD->tabling.restraint.max_answers_for_subgoal	       = (size_t)-1;
  LD->tabling.restraint.max_incomplete_subgoals_action = ATOM_error;
  LD->tabling.restraint.max_incomplete_subgoals	       = (size_t)-1;
  LD->tabling.restraint.max_scc_subgoals_action	       = ATOM_error;
  LD->tabling.restraint.max_scc_subgoals	       = (size_t)-1;

  LD->tabling.in_assert_propagation = false;

  setPrologFlag("max_table_subgoal_size_action",  FT_ATOM,    "error");
  setPrologFlag("max_table_answer_size_action",	  FT_ATOM,    "error");
  setPrologFlag("max_answers_for_subgoal_action", FT_ATOM,    "error");
  setPrologFlag("max_table_subgoal_size",	  FT_INTEGER, (intptr_t)-1);
  setPrologFlag("max_table_answer_size",	  FT_INTEGER, (intptr_t)-1);
  setPrologFlag("max_answers_for_subgoal",	  FT_INTEGER, (intptr_t)-1);
  setPrologFlag("max_incomplete_subgoals_action", FT_ATOM,    "error");
  setPrologFlag("max_incomplete_subgoals",	  FT_INTEGER, (intptr_t)-1);
  setPrologFlag("max_scc_subgoals_action",	  FT_ATOM,    "error");
  setPrologFlag("max_scc_subgoals",		  FT_INTEGER, (intptr_t)-1);
  setPrologFlag("table_monotonic",		  FT_ATOM,    "eager");
}

void
cleanupTabling(void)
{ memset(fast_ret_functor, 0, sizeof(fast_ret_functor));

#ifdef O_PLMT
  clear_variant_table(NULL,
		      &GD->tabling.variant_table, &GD->tabling.start_nodes);
  { size_t size;
    tbl_update *entries = detach_update_entries(&size);
    free_update_entries(entries, size);
  }

  deleteSimpleMutex(&GD->tabling.mutex);
  deleteSimpleMutex(&GD->tabling.queue_mutex);
  cv_destroy(&GD->tabling.cvar);

  if ( GD->tabling.node_pool )
  { free_alloc_pool(GD->tabling.node_pool);
    GD->tabling.node_pool = NULL;
  }

  if ( GD->tabling.waiting )
  { free_trie_array(GD->tabling.waiting);
    GD->tabling.waiting = NULL;
  }
#endif
}


		 /*******************************
		 *	      LINKS		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Links tell on which answers of incomplete tables an answer depends.  They
are used to explain answers (see doc/ddebug/tabling.md) and only maintained
if LD->tabling.links is not NULL, see '$tbl_links'/2.

'$tbl_wkl_work'/7 combines an answer with a suspension.  Running the
continuation produces answers and suspensions.  For each such pair we create
a link that holds the answer and the link that was current when the suspension
was created.  Following the links from an answer gives all answers of
incomplete tables that were used to derive it, last one first.  An answer that
has no link was derived without suspending.

LD->tabling.link_current is the current link.  As idg_current, it is set using
a trailed assignment, so it is restored if we backtrack.  A link only applies to
its target table.  This implies that it does not apply to a table that is
called by the continuation.

Answers and suspensions refer to a link by its index+1, where 0 means none.
The keys of the hash tables are not dereferenced and may be dangling. New
answers and suspensions always update the table, so reusing an address is
safe.  A link holds a copy of the answer because moded answers are replaced.

Answers have a serial number that tells when they became true.  A conditional
answer gets a new one, but keeps its link, if it becomes unconditional.  Tables
without answers have one as well, telling when we knew that the goal is false:
if we start simplifying the component, if its last answer is removed or when the
table is completed.  So, an answer can be explained from goals that have a
lower number.  Tables that become false without an answer becoming true in
between have the same number.  They may depend on each other.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct tbl_link
{ atom_t	source;			/* Table of the answer */
  record_t	answer;			/* Its skeleton or NULL for tnot */
  trie	       *target;			/* Table we work for */
  size_t	previous;		/* Link of the suspension */
  bool		used;			/* An answer or suspension refers to me */
} tbl_link;

typedef struct tbl_links
{ buffer	links;			/* Array of tbl_link */
  buffer	answers;		/* Serial --> link */
  TablePW	answer_serial;		/* trie_node* --> serial+1 */
  TablePW	suspension_link;	/* record_t --> link+1 */
  TablePW	false_serial;		/* trie* --> serial+1 */
  size_t	last_false;		/* Last serial+1 for a false table */
} tbl_links;

static inline tbl_link *
get_link(tbl_links *ls, size_t link)
{ return &fetchBuffer(&ls->links, link-1, tbl_link);
}

static void
discard_link(tbl_link *l)
{ PL_unregister_atom(l->source);
  if ( l->answer )
    PL_erase(l->answer);
}

static void
init_links(tbl_links *ls)
{ initBuffer(&ls->links);
  initBuffer(&ls->answers);
  ls->answer_serial   = newHTablePW(256);
  ls->suspension_link = newHTablePW(256);
  ls->false_serial    = newHTablePW(256);
  ls->last_false      = 0;
}

static void
discard_links(tbl_links *ls)
{ tbl_link *l   = baseBuffer(&ls->links, tbl_link);
  tbl_link *top = topBuffer(&ls->links, tbl_link);

  for(; l < top; l++)
    discard_link(l);
  discardBuffer(&ls->links);
  discardBuffer(&ls->answers);
  destroyHTablePW(ls->answer_serial);
  destroyHTablePW(ls->suspension_link);
  destroyHTablePW(ls->false_serial);
}

static void
clear_links(PL_local_data_t *ld)
{ tbl_links *ls = ld->tabling.links;

  if ( ls )
  { discard_links(ls);
    init_links(ls);
  }
}

static void
free_links(PL_local_data_t *ld)
{ tbl_links *ls = ld->tabling.links;

  if ( ls )
  { ld->tabling.links = NULL;
    discard_links(ls);
    freeHeap(ls, sizeof(*ls));
  }
}

/* Current link or 0.  The index may be invalid after clear_links() */

#define current_link(_) LDFUNC(current_link, _)
static size_t
current_link(DECL_LD)
{ word w = *valTermRef(LD->tabling.link_current);
  size_t link = w ? (size_t)valInt(w) : 0;

  return link <= entriesBuffer(&LD->tabling.links->links, tbl_link) ? link : 0;
}

static void
link_answer(DECL_LD worklist *wl, trie_node *node)
{ tbl_links *ls = LD->tabling.links;
  size_t link = current_link();

  if ( link )
  { tbl_link *l = get_link(ls, link);

    if ( l->target == wl->table )
      l->used = true;
    else
      link = 0;
  }

  addBuffer(&ls->answers, link, size_t);
  updateHTablePW(ls->answer_serial, node,
		 entriesBuffer(&ls->answers, size_t));
}

static void
link_true(DECL_LD trie_node *node)
{ tbl_links *ls = LD->tabling.links;
  word serial = lookupHTablePW(ls->answer_serial, node);
  size_t link = serial ? fetchBuffer(&ls->answers, serial-1, size_t) : 0;

  addBuffer(&ls->answers, link, size_t);
  updateHTablePW(ls->answer_serial, node,
		 entriesBuffer(&ls->answers, size_t));
}

static void
link_false(DECL_LD trie *atrie)
{ tbl_links *ls = LD->tabling.links;

  if ( !lookupHTablePW(ls->false_serial, atrie) )
  { if ( ls->last_false == 0 ||
	 ls->last_false != entriesBuffer(&ls->answers, size_t) )
    { size_t link = 0;

      addBuffer(&ls->answers, link, size_t);
      ls->last_false = entriesBuffer(&ls->answers, size_t);
    }
    addNewHTablePW(ls->false_serial, atrie, ls->last_false);
  }
}

/* We start evaluating atrie. This may be a new trie at the same address */

static void
link_fresh(DECL_LD trie *atrie)
{ tbl_links *ls = LD->tabling.links;

  if ( lookupHTablePW(ls->false_serial, atrie) )
    deleteHTablePW(ls->false_serial, atrie);
}

/* `dependency` is the dependency/5 term that is recorded as `susp` */

static bool
link_suspension(DECL_LD record_t susp, term_t dependency)
{ tbl_links *ls = LD->tabling.links;
  size_t link = current_link();

  if ( link )
  { term_t target = PL_new_term_ref();
    tbl_link *l = get_link(ls, link);
    worklist *wl;

    if ( !PL_get_arg(4, dependency, target) ||
	 !get_worklist(target, &wl) )
      return false;
    if ( l->target == wl->table )
      l->used = true;
    else
      link = 0;
  }
  updateHTablePW(ls->suspension_link, susp, link+1);

  return true;
}

static size_t
link_work(DECL_LD worklist *wl, const suspension *sp, trie_node *an,
	  term_t answer, term_t target)
{ tbl_links *ls = LD->tabling.links;
  worklist *twl;
  tbl_link l = {0};
  size_t link;
  word w;

  if ( !get_worklist(target, &twl) )
    return 0;
  if ( an && !IS_TNOT(sp->term) && !(l.answer = PL_record(answer)) )
    return 0;
  if ( !ensureGlobalSpace(0, ALLOW_GC) )
  { if ( l.answer )
      PL_erase(l.answer);
    return 0;
  }
  l.source = trie_symbol(wl->table);
  PL_register_atom(l.source);
  l.target = twl->table;
  if ( (w=lookupHTablePW(ls->suspension_link, UNTNOT(sp->term))) )
    l.previous = w-1;
  addBuffer(&ls->links, l, tbl_link);
  link = entriesBuffer(&ls->links, tbl_link);

  Word p = valTermRef(LD->tabling.link_current);
  TrailAssignment(p);
  *p = consInt(link);

  return link;
}

/* We backtracked into '$tbl_wkl_work'/7.  Reclaim the link if it did not
 * produce anything.
 */

static void
unlink_work(DECL_LD size_t link)
{ tbl_links *ls = LD->tabling.links;

  if ( ls && link == entriesBuffer(&ls->links, tbl_link) )
  { tbl_link *l = get_link(ls, link);

    if ( !l->used )
    { discard_link(l);
      (void)popBuffer(&ls->links, tbl_link);
    }
  }
}

/** '$tbl_links'(-Old, +New) is det.
 *
 * Query or set whether we maintain links for the tables that are created
 * by this thread or engine.  Setting this to `false` discards the links.
 * '$tbl_links'(true, true) succeeds if links are maintained.
 */

static
PRED_IMPL("$tbl_links", 2, tbl_links, 0)
{ PRED_LD
  int new;

  if ( !PL_unify_bool(A1, LD->tabling.links != NULL) ||
       !PL_get_bool_ex(A2, &new) )
    return false;

  if ( new && !LD->tabling.links )
  { if ( LD->tabling.component )
      return PL_permission_error("enable", "table_links", A2);
    tbl_links *ls = allocHeapOrHalt(sizeof(*ls));
    init_links(ls);
    LD->tabling.links = ls;
  } else if ( !new )
  { free_links(LD);
  }

  return true;
}

/** '$tbl_false_serial'(+Trie, -Serial) is semidet.
 *
 * True when Trie has no answers.  Serial is comparable to the serial numbers
 * of '$tbl_answer_link'/4 and tells when this was known.
 */

static
PRED_IMPL("$tbl_false_serial", 2, tbl_false_serial, 0)
{ PRED_LD
  tbl_links *ls = LD->tabling.links;
  trie *atrie;
  word serial;

  return ( ls && get_trie(A1, &atrie) &&
	   (serial=lookupHTablePW(ls->false_serial, atrie)) &&
	   PL_unify_uint64(A2, serial) );
}

/** '$tbl_set_false'(+Trie) is det.
 *
 * Answer completion found that Trie will have no answers.  Called for all
 * tables that depend on each other before deleting their answers.
 */

static
PRED_IMPL("$tbl_set_false", 1, tbl_set_false, 0)
{ PRED_LD
  trie *atrie;

  if ( !get_trie(A1, &atrie) )
    return false;
  if ( LD->tabling.links )
    link_false(atrie);

  return true;
}

/** '$tbl_answer_link'(+Trie, +Skeleton, -Serial, -Premises) is semidet.
 *
 * Skeleton is an answer of Trie, using Ret/ModedArgs if Trie is moded.
 * Serial numbers the answers in the order in which they became true.  Premises
 * is a list of the answers of incomplete tables used to derive this answer, in
 * the order in which they were used.  Each premise is `answer(Trie,Skeleton)`
 * or `tnot(Trie)`.  Fails if the answer or its links are not known.
 */

static
PRED_IMPL("$tbl_answer_link", 4, tbl_answer_link, 0)
{ PRED_LD
  tbl_links *ls = LD->tabling.links;
  trie *atrie;
  trie_node *node;
  word serial;
  int rc;

  if ( !ls || !get_trie_nodes(A1, &atrie) )
    return false;

  term_t tmp = PL_new_term_refs(2);
  term_t list = PL_new_term_ref();
  if ( !PL_put_term(tmp, A2) )
    return false;

  if ( ison(atrie, TRIE_ISMAP) )
  { trie_node *root;

    if ( !PL_is_functor(A2, FUNCTOR_divide2) )
      return PL_domain_error("moded_answer", A2);
    _PL_get_arg(1, A2, tmp+0);
    _PL_get_arg(2, A2, tmp+1);
    rc = trie_lookup(atrie, NULL, &root, valTermRef(tmp+0), false, NULL);
    if ( rc == true )
      rc = trie_lookup(atrie, root, &node, valTermRef(tmp+1), false, NULL);
  } else
  { rc = trie_lookup(atrie, NULL, &node, valTermRef(tmp+0), false, NULL);
  }
  if ( rc != true )
    return trie_error(rc, A2);
  if ( !(serial=lookupHTablePW(ls->answer_serial, node)) )
    return false;

  PL_put_nil(list);
  for(size_t link = fetchBuffer(&ls->answers, serial-1, size_t); link; )
  { tbl_link *l = get_link(ls, link);
    term_t av = PL_new_term_refs(2);

    if ( !PL_put_atom(av+0, l->source) ||
	 !( l->answer ? ( PL_recorded(l->answer, av+1) &&
			  PL_cons_functor_v(av+0, FUNCTOR_answer2, av) )
		      : PL_cons_functor_v(av+0, FUNCTOR_tnot1, av) ) ||
	 !PL_cons_list(list, av+0, list) )
      return false;
    PL_reset_term_refs(av);
    link = l->previous;
  }

  return ( PL_unify_uint64(A3, serial) &&
	   PL_unify(A4, list) );
}


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

#define NDET PL_FA_NONDETERMINISTIC
#define META PL_FA_TRANSPARENT

BeginPredDefs(tabling)
#ifdef O_PLMT
  PRED_DEF("$tbl_update_log",		1, tbl_update_log,	     0)
  PRED_DEF("$tbl_sync_wanted",		0, tbl_sync_wanted,	     0)
#endif
  PRED_DEF("$tbl_links",		2, tbl_links,		     0)
  PRED_DEF("$tbl_false_serial",		2, tbl_false_serial,	     0)
  PRED_DEF("$tbl_set_false",		1, tbl_set_false,	     0)
  PRED_DEF("$tbl_answer_link",		4, tbl_answer_link,	     0)
  PRED_DEF("$tbl_pop_worklist",		2, tbl_pop_worklist,	     0)
  PRED_DEF("$tbl_wkl_add_answer",	4, tbl_wkl_add_answer,	     0)
  PRED_DEF("$tbl_wkl_make_follower",    1, tbl_wkl_make_follower,    0)
  PRED_DEF("$tbl_suspend",		5, tbl_suspend,		     0)
  PRED_DEF("$tbl_wkl_done",		1, tbl_wkl_done,	     0)
  PRED_DEF("$tbl_wkl_negative",		1, tbl_wkl_negative,	     0)
  PRED_DEF("$tbl_wkl_is_false",		1, tbl_wkl_is_false,	     0)
  PRED_DEF("$tbl_wkl_answer_trie",	2, tbl_wkl_answer_trie,      0)
  PRED_DEF("$tbl_wkl_answer",		3, tbl_wkl_answer,        NDET)
  PRED_DEF("$tbl_wkl_work",		7, tbl_wkl_work,          NDET)
  PRED_DEF("$tbl_variant_table",	6, tbl_variant_table,	     0)
  PRED_DEF("$tbl_abstract_table",       6, tbl_abstract_table,       0)
  PRED_DEF("$tbl_existing_variant_table", 5, tbl_existing_variant_table, 0)
  PRED_DEF("$tbl_more_general_tables", 2, tbl_more_general_tables, 0)
  PRED_DEF("$tbl_subsumed_table", 5, tbl_subsumed_table, 0)
  PRED_DEF("$tbl_moded_variant_table",	6, tbl_moded_variant_table,  0)
#ifdef O_PLMT
  PRED_DEF("$tbl_variant_table",        1, tbl_variant_table,	  NDET)
  PRED_DEF("$tbl_update_variant_table", 1, tbl_update_variant_table, NDET)
#else
  PRED_DEF("$tbl_variant_table",        1, tbl_local_variant_table,  0)
  PRED_DEF("$tbl_update_variant_table", 1, tbl_local_variant_table,  0)
#endif
  PRED_DEF("$tbl_mono_pending",		1, tbl_mono_pending,	     0)
  PRED_DEF("$tbl_mono_changes",		2, tbl_mono_changes,	     0)
  PRED_DEF("$tbl_local_variant_table",  1, tbl_local_variant_table,  0)
  PRED_DEF("$tbl_global_variant_table", 1, tbl_global_variant_table, 0)
  PRED_DEF("$tbl_table_status",         2, tbl_table_status,         0)
  PRED_DEF("$tbl_table_status",		4, tbl_table_status,	     0)
  PRED_DEF("$tbl_table_pi",             2, tbl_table_pi,	     0)
  PRED_DEF("$tbl_table_complete_all",	3, tbl_table_complete_all,   0)
  PRED_DEF("$tbl_free_component",       1, tbl_free_component,       0)
  PRED_DEF("$tbl_table_discard_all",    1, tbl_table_discard_all,    0)
  PRED_DEF("$tbl_abolish_local_tables", 0, tbl_abolish_local_tables, 0)
  PRED_DEF("$tbl_destroy_table",        1, tbl_destroy_table,        0)
  PRED_DEF("$tbl_trienode",             1, tbl_trienode,             0)
  PRED_DEF("$tbl_is_trienode",          1, tbl_is_trienode,          0)
  PRED_DEF("$tbl_delay_list",           1, tbl_delay_list,           0)
  PRED_DEF("$tbl_set_delay_list",       1, tbl_set_delay_list,       0)
  PRED_DEF("$tbl_add_global_delays",    2, tbl_add_global_delays,    0)

  PRED_DEF("$tbl_scc",                  1, tbl_scc,                  0)
  PRED_DEF("$tbl_scc_data",             2, tbl_scc_data,             0)
  PRED_DEF("$tbl_worklist_data",        2, tbl_worklist_data,        0)
  PRED_DEF("$tbl_sdg",                  3, tbl_sdg,                  0)
  PRED_DEF("$tbl_incomplete",           3, tbl_incomplete,           0)
  PRED_DEF("$tbl_wkl_table",            2, tbl_wkl_table,	     0)
  PRED_DEF("$tbl_answer",               3, tbl_answer,            NDET)
  PRED_DEF("$tbl_answer_ac",            3, tbl_answer_ac,         NDET)
  PRED_DEF("$tbl_consumer_status",      4, tbl_consumer_status,   0)
  PRED_DEF("$tbl_answer_c",             4, tbl_answer_c,          NDET)
  PRED_DEF("$tbl_answer_dl",		3, tbl_answer_dl,         NDET)
  PRED_DEF("$tbl_answer_dl",            4, tbl_answer_dl,	  NDET)
  PRED_DEF("$tbl_answer_update_dl",     2, tbl_answer_update_dl,  NDET)
  PRED_DEF("$tbl_answer_update_dl",     3, tbl_answer_update_dl,  NDET)
  PRED_DEF("$tbl_force_truth_value",    3, tbl_force_truth_value,    0)
  PRED_DEF("$tbl_set_answer_completed", 1, tbl_set_answer_completed, 0)
  PRED_DEF("$tbl_is_answer_completed",  1, tbl_is_answer_completed,  0)
  PRED_DEF("$tbl_tnot_merged",	3, tbl_tnot_merged,	     0)
  PRED_DEF("$tnot_implementation",      2, tnot_implementation,   META)
  PRED_DEF("$tbl_tnot",			5, tbl_tnot,		  META)
  PRED_DEF("$tbl_implementation",       2, tbl_implementation,    META)
  PRED_DEF("$is_answer_trie",		2, is_answer_trie,	     0)

  PRED_DEF("$idg_add_dyncall",          1, idg_add_dyncall,          0)
  PRED_DEF("$idg_add_edge",             1, idg_add_edge,             0)
  PRED_DEF("$idg_set_current",          1, idg_set_current,          0)
  PRED_DEF("$idg_set_current",          2, idg_set_current,          0)
  PRED_DEF("$idg_reset_current",        0, idg_reset_current,        0)
  PRED_DEF("$idg_edge",                 3, idg_edge,              NDET)
  PRED_DEF("$idg_changed",              1, idg_changed,              0)
  PRED_DEF("$idg_thread_summary",       3, idg_thread_summary,       0)
  PRED_DEF("$idg_thread_space",         2, idg_thread_space,         0)
  PRED_DEF("$idg_predicate_edges",      3, idg_predicate_edges,      0)
  PRED_DEF("$idg_falsecount",           2, idg_falsecount,           0)
  PRED_DEF("$idg_forced",               1, idg_forced,               0)
  PRED_DEF("$idg_set_falsecount",       2, idg_set_falsecount,       0)
  PRED_DEF("$idg_false_edge",           3, idg_false_edge,	  NDET)

  PRED_DEF("$tbl_reeval_prepare_top",	2, tbl_reeval_prepare_top,   0)
  PRED_DEF("$tbl_reeval_prepare",       2, tbl_reeval_prepare,	     0)
  PRED_DEF("$tbl_reeval_abandon",       1, tbl_reeval_abandon,       0)
  PRED_DEF("$tbl_reeval_wait",          2, tbl_reeval_wait,          0)

  PRED_DEF("$tbl_monotonic_add_answer", 2, tbl_monotonic_add_answer, 0)
  PRED_DEF("$tbl_monotonic_add_answer", 3, tbl_monotonic_add_answer3, 0)
  PRED_DEF("$idg_add_monotonic_dep",    3, idg_add_monotonic_dep,    0)
  PRED_DEF("$idg_add_mono_dyn_dep",     3, idg_add_mono_dyn_dep,     0)
  PRED_DEF("$idg_mono_affects",         3, idg_mono_affects,      NDET)
  PRED_DEF("$idg_mono_affects_eager",   3, idg_mono_affects_eager,NDET)
  PRED_DEF("$idg_mono_affects_lazy",    5, idg_mono_affects_lazy, NDET)
  PRED_DEF("$idg_mono_index",           2, idg_mono_index,        0)
  PRED_DEF("$idg_mono_index_deps",      4, idg_mono_index_deps,   NDET)
  PRED_DEF("$tbl_propagate_start",      1, tbl_propagate_start,      0)
  PRED_DEF("$tbl_propagate_end",        1, tbl_propagate_end,        0)
  PRED_DEF("$tbl_collect_mono_dep",     0, tbl_collect_mono_dep,     0)
  PRED_DEF("$mono_idg_changed",         2, mono_idg_changed,	     0)
  PRED_DEF("$mono_reeval_prepare",      2, mono_reeval_prepare,	     0)
  PRED_DEF("$mono_reeval_done",		3, mono_reeval_done,	     0)
  PRED_DEF("$mono_reeval_abandon",	1, mono_reeval_abandon,	     0)
  PRED_DEF("$idg_mono_empty_queue",     2, idg_mono_empty_queue,     0)
  PRED_DEF("$idg_mono_invalidate",      1, idg_mono_invalidate,	     0)
  PRED_DEF("$tbl_node_answer",          2, tbl_node_answer,	     0)
EndPredDefs
