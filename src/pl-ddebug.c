/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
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
#include "pl-ddebug.h"
#include "pl-ddsearch.h"
#include "pl-rec.h"
#include "pl-comp.h"
#include "pl-dbref.h"
#include "pl-fli.h"
#include "pl-gc.h"
#include "pl-modul.h"
#include "pl-tabling.h"
#include "pl-trie.h"
#include "pl-wam.h"
#include "pl-wrap.h"
#include "pl-facts.h"

#undef LD
#define LD LOCAL_LD

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Record the proof tree of a goal for declarative debugging.  The design is
in doc/ddebug/data-collection.md.  The hooks are at the same places as
those of the profiler.

Each recorded call is a term on the global stack:

    '$proof'(Goal, Module, Clause, PC, Children, Previous, Parent,
	     Info, Id, Size, Delays)

  - Clause is the clause that was used or [] if there is none.
  - PC is the return address in the clause of Parent or 0 if the call was
    not made by this clause.
  - Children is the last child and Previous is the last sibling called
    before this one that succeeded.  Both are [] if there is none.
  - Parent is the calling '$proof' term or [].
  - Info is an integer (Depth<<PRF_BITS)|flags.
  - Id is the number of the call since recording started.
  - Size is the number of calls made below this one, including calls that
    failed.  Set on exit.
  - Delays is the delay list (WFS) at the time of the call.  On exit this
    is set to the atom `undefined` if the goal added conditions to this
    list.

The *open* calls, those that did not yet exit, form a list linked by
Parent.  The state is the innermost open call and its last child:

    Root:  '$proof_root'(State, MaxNodes, MaxDepth, Search, Hazards)
    State: '$proof_state'(Open, Tip, Count)

Count is the number of nodes in the tree.  If this exceeds the budget we
remove the deepest nodes, see shed().  Hazards are the PRF_HAZARDS of all
calls, including those that failed.  It is set if recording stops for any
reason and, as it is not trailed, remains valid if the goal failed or raised.

Failure needs no action.  All assignments are trailed if needed, so
backtracking restores the state and discards the calls that failed.

A last call destroys the frame of its parent.  We do not need it because
frames hold the depth of their open call.  Returning to a frame that has
depth D exits all open calls that are deeper than D.

If Search is not [], we also store all calls with all their answers in this
object, see pl-ddsearch.c.  The state remains the one described above,  so
it follows backtracking.  In this mode, Size of a node is the index of the
call in Search.  The index can be reused, so we must check Id.

If Search is a trie we do not create any of the above.  We only add the
goals for tabled and dynamic predicates to the trie, see collectGoal().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

enum
{ PR_GOAL = 0,
  PR_MODULE,
  PR_CLAUSE,
  PR_PC,
  PR_CHILDREN,
  PR_PREVIOUS,
  PR_PARENT,
  PR_INFO,
  PR_ID,
  PR_SIZE,
  PR_DELAYS,
  PR_ARITY
};

enum
{ ST_OPEN = 0,
  ST_TIP,
  ST_COUNT,
  ST_ARITY
};

enum
{ RT_STATE = 0,
  RT_MAX_NODES,
  RT_MAX_DEPTH,
  RT_SEARCH,
  RT_HAZARDS
};

#define PRF_TRUSTED	0x1		/* Only record calls to user code */
#define PRF_LEAF	0x2		/* Do not record anything below */
#define PRF_HAZARD_SHIFT 3		/* P_HAZARD_* of calls below */
#define PRF_HAZARDS	(0x7f<<PRF_HAZARD_SHIFT)
#define PRF_BITS	10

#define MIN_DEPTH	2		/* Keep the goal and its children */
#define MIN_SEARCH_DEPTH 3		/* Same below the call to run the goal */
#define MAX_OVERFLOW	10		/* Stop if there are max_nodes*N nodes */

#define nodeInfo(p)	((uintptr_t)valInt((p)[PR_INFO]))
#define nodeDepth(p)	(nodeInfo(p)>>PRF_BITS)
#define nodeRef(w)	(isTerm(w) ? argTermP((w), 0) : NULL)

/* Older cells must be trailed or remembered when assigned */
#define isYoung(p)	((p) >= LD->mark_bar && (p) >= LD->gen_bar)

#define rootArg(_) LDFUNC(rootArg, _)
static inline Word
rootArg(DECL_LD)
{ Word p = valTermRef(LD->ddebug.root);

  return argTermP(*p, 0);
}

#define openCall(_) LDFUNC(openCall, _)
static inline Word
openCall(DECL_LD)
{ Word st = argTermP(*rootArg(), 0);

  return nodeRef(st[ST_OPEN]);
}

/* Set the state.  Needs space for ST_ARITY+2 global cells and 2 trail
   cells.
*/

#define setState(open, tip, count) LDFUNC(setState, open, tip, count)
static void
setState(DECL_LD word open, word tip, size_t count)
{ Word rp = rootArg();
  Word st = argTermP(*rp, 0);

  if ( !isYoung(st) )
  { st = gTop;
    gTop += ST_ARITY+1;
    *st = FUNCTOR_dproof_state3;
    TrailAssignment(rp);
    *rp = consCompound(st);
    st++;
  }
  st[ST_OPEN]  = open;
  st[ST_TIP]   = tip;
  st[ST_COUNT] = consInt(count);
}

#define searchCall(node) LDFUNC(searchCall, node)
static sr_call *			/* NULL if it was removed */
searchCall(DECL_LD Word node)
{ dd_search *s = LD->ddebug.search;
  size_t i = valInt(node[PR_SIZE]);

  if ( validCall(s, i, valInt(node[PR_ID])) )
    return &s->calls[i];

  return NULL;
}

/* Setting flags needs no trailing.  Flags tell that something happened
   below a call, which remains true if we backtrack.
*/

#define setNodeFlags(node, flags) LDFUNC(setNodeFlags, node, flags)
static void
setNodeFlags(DECL_LD Word node, uintptr_t flags)
{ node[PR_INFO] = consInt(nodeInfo(node)|flags);
  if ( LD->ddebug.search )
  { sr_call *c;

    if ( (c=searchCall(node)) )
      c->flags |= (unsigned int)flags;
  }
}

/* Add hazards to an open call and its parents.  If a call has a hazard,
   its parents have it as well.
*/

#define addHazards(node, hazards) LDFUNC(addHazards, node, hazards)
static void
addHazards(DECL_LD Word node, uintptr_t hazards)
{ LD->ddebug.hazards |= hazards;
  while ( node && (nodeInfo(node)&hazards) != hazards )
  { setNodeFlags(node, hazards);
    node = nodeRef(node[PR_PARENT]);
  }
}


		 /*******************************
		 *	      BUDGET		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
shed() is called if the tree has more nodes than our budget. It finds the
depth that keeps about half of the budget, removes the children of the
nodes at this depth and limits further recording to this depth.  A node
whose children are not kept is flagged PRF_CUT.  The user of the tree gets
them by proving the goal of the node again.

The assignments are not trailed.  Backtracking may restore some of the
removed nodes.  These remain valid terms.

The finished calls hang below the open calls: those that precede an open
call are its previous siblings and the children of the innermost open call
start at the tip.  We walk them without recursion by returning through the
parent.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef void (*node_func)(Word node, void *closure);

#define walkFinished(chain, f, closure) LDFUNC(walkFinished, chain, f, closure)
static void
walkFinished(DECL_LD word chain, node_func f, void *closure)
{ Word n = nodeRef(chain);
  uintptr_t top;

  if ( !n )
    return;
  top = nodeDepth(n);
  for(;;)
  { Word next;

    (*f)(n, closure);
    if ( (next=nodeRef(n[PR_CHILDREN])) )
    { n = next;
      continue;
    }
    while( !(next=nodeRef(n[PR_PREVIOUS])) )
    { if ( nodeDepth(n) == top )
	return;
      n = nodeRef(n[PR_PARENT]);
    }
    n = next;
  }
}

#define walkTree(f, closure) LDFUNC(walkTree, f, closure)
static void
walkTree(DECL_LD node_func f, void *closure)
{ Word open;

  walkFinished(argTermP(*rootArg(), 0)[ST_TIP], f, closure);
  for(open=openCall(); open; open=nodeRef(open[PR_PARENT]))
  { (*f)(open, closure);
    walkFinished(open[PR_PREVIOUS], f, closure);
  }
}

typedef struct
{ size_t  size;				/* allocated size */
  size_t *counts;			/* #nodes at depth i */
} depth_counts;

/* Finished calls may be deeper than this size, but these are not useful */

#define initDepthCounts(dc) LDFUNC(initDepthCounts, dc)
static void
initDepthCounts(DECL_LD depth_counts *dc)
{ dc->size   = LD->ddebug.max_nodes+2;
  dc->counts = PL_malloc(dc->size*sizeof(*dc->counts));
  memset(dc->counts, 0, dc->size*sizeof(*dc->counts));
}

static void
count_node(Word node, void *closure)
{ depth_counts *dc = closure;
  size_t d = nodeDepth(node);

  if ( d < dc->size )
    dc->counts[d]++;
}

static void
cut_node(Word node, void *closure)
{ GET_LD

  if ( nodeDepth(node) == *(size_t*)closure &&
       isTerm(node[PR_CHILDREN]) )
  { node[PR_CHILDREN] = ATOM_nil;
    setNodeFlags(node, PRF_CUT);
  }
}

/* Find the depth that keeps about half of the budget */

#define newDepthLimit(dc, keptp) LDFUNC(newDepthLimit, dc, keptp)
static size_t
newDepthLimit(DECL_LD const depth_counts *dc, size_t *keptp)
{ size_t kept = 0, limit;
  size_t min_depth = LD->ddebug.search ? MIN_SEARCH_DEPTH : MIN_DEPTH;

  for(limit=0; limit+1 < dc->size && limit < LD->ddebug.max_depth; limit++)
  { if ( limit >= min_depth &&
	 kept+dc->counts[limit+1] > LD->ddebug.max_nodes/2 )
      break;
    kept += dc->counts[limit+1];
  }
  *keptp = kept;
				/* wide trees may not fit the budget */
  LD->ddebug.shed_at = kept*2 > LD->ddebug.max_nodes ?
					kept*2 : LD->ddebug.max_nodes;
  LD->ddebug.max_depth = limit;

  return limit;
}

#define shed(_) LDFUNC(shed, _)
static void
shed(DECL_LD)
{ depth_counts dc;
  size_t kept, limit;
  Word open;

  initDepthCounts(&dc);
  walkTree(count_node, &dc);
  limit = newDepthLimit(&dc, &kept);
  PL_free(dc.counts);

  walkTree(cut_node, &limit);
					/* open calls below the limit */
  for( open=openCall();			/* disappear on their exit */
       open && nodeDepth(open) > limit;
       open=nodeRef(open[PR_PARENT]) )
    open[PR_PREVIOUS] = ATOM_nil;

  { Word st = argTermP(*rootArg(), 0);

    st[ST_COUNT] = consInt(kept);
    if ( (open=openCall()) && nodeDepth(open) >= limit &&
	 isTerm(st[ST_TIP]) )
    { st[ST_TIP] = ATOM_nil;
      setNodeFlags(open, PRF_CUT);
    }
  }
}


/* Same for search mode.  Open calls that are too deep must be preserved.
   They are not reachable from their parent because this is cut.
*/

#define shedSearch(_) LDFUNC(shedSearch, _)
static void
shedSearch(DECL_LD)
{ dd_search *s = LD->ddebug.search;
  depth_counts dc;
  size_t kept, limit;
  sr_call *c;

  initDepthCounts(&dc);
  for(size_t i=1; i<s->call_top; i++)
  { c = &s->calls[i];
    c->keep = false;
    if ( c->id && c->depth < dc.size )
    { sr_index a;

      dc.counts[c->depth] += goal_cost(c->goal);
      for(a=c->first_answer; a; a=s->answers[a].next)
	dc.counts[c->depth] += goal_cost(s->answers[a].goal);
    }
  }
  limit = newDepthLimit(&dc, &kept);
  PL_free(dc.counts);

  s->cut_call = 0;
  for(Word open=openCall(); open; open=nodeRef(open[PR_PARENT]))
  { if ( (c=searchCall(open)) )
    { c->keep = true;
      if ( c->depth == limit )
	s->cut_call = (sr_index)(c-s->calls);
    }
  }
  search_drop_deep(s, limit);
  if ( s->in_use*2 > LD->ddebug.shed_at )
    LD->ddebug.shed_at = s->in_use*2;
}


		 /*******************************
		 *	    SEARCH MODE		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Record all calls and all their answers.  The status tells whether the call
has more answers than those recorded:

  - SR_ACTIVE: after the recorded goal is exhausted, the call failed.
  - SR_DET: exited without choice points.
  - SR_NONDET: exited with choice points and we never got back to it. So,
    the choice points were pruned.
  - SR_RAISED: terminated by an exception.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define recordTerm(w, groundp) LDFUNC(recordTerm, w, groundp)
static Record
recordTerm(DECL_LD word w, bool *groundp)
{ Record r;

  *valTermRef(LD->ddebug.tmp) = w;
  if ( groundp )
    *groundp = PL_is_ground(LD->ddebug.tmp);
  r = compileTermToHeap(LD->ddebug.tmp, 0);
  setVar(*valTermRef(LD->ddebug.tmp));

  return r;
}

/* Index of the current answer of the last finished call */

#define lastAnswer(tip) LDFUNC(lastAnswer, tip)
static sr_index
lastAnswer(DECL_LD word tip)
{ sr_call *c;

  if ( isTerm(tip) && (c=searchCall(argTermP(tip, 0))) )
    return c->last_answer;

  return 0;
}

#define currentChoice(_) LDFUNC(currentChoice, _)
static size_t
currentChoice(DECL_LD)
{ return LD->choicepoints ? (size_t)consTermRef(LD->choicepoints) : 0;
}

/* `node` is a new open call. */

#define searchNewCall(node) LDFUNC(searchNewCall, node)
static bool
searchNewCall(DECL_LD Word node)
{ dd_search *s = LD->ddebug.search;
  Word parent = nodeRef(node[PR_PARENT]);
  sr_index pi = 0, i;
  sr_call *c;

  if ( parent )
  { if ( !(c=searchCall(parent)) )	/* cannot happen: parent is open */
      return true;
    pi = (sr_index)(c-s->calls);
  }
  if ( !(i=search_new_call(s, pi)) )
    return PL_no_memory();
  c = &s->calls[i];
  c->id	      = valInt(node[PR_ID]);
  c->depth    = nodeDepth(node);
  c->flags    = nodeInfo(node)&((1<<PRF_BITS)-1);
  c->choice   = currentChoice();
  c->module   = node[PR_MODULE];
  PL_register_atom(c->module);
  if ( (c->pc=valInt(node[PR_PC])) )
  { c->clause = parent[PR_CLAUSE];
    PL_register_atom(c->clause);
  }
  c->previous = lastAnswer(node[PR_PREVIOUS]);
  if ( !search_set_goal(s, &c->goal, recordTerm(node[PR_GOAL], &c->ground)) )
    return PL_no_memory();
  node[PR_SIZE] = consInt(i);

  return true;
}

/* A call below `node` is too deep to be recorded.  If `node` itself is too
   deep, it was open when we changed the limit and its parent at the limit
   is `cut_call`.
*/

#define searchSkipCall(node) LDFUNC(searchSkipCall, node)
static void
searchSkipCall(DECL_LD Word node)
{ dd_search *s = LD->ddebug.search;
  sr_call *c = NULL;

  if ( nodeDepth(node) <= LD->ddebug.max_depth )
    c = searchCall(node);
  else if ( s->cut_call )
    c = &s->calls[s->cut_call];
  if ( c )
  { c->size++;
    c->flags |= PRF_CUT;
  }
}

/* `node` exits.  `tip` is its last child. */

#define searchExit(node, tip) LDFUNC(searchExit, node, tip)
static bool
searchExit(DECL_LD Word node, word tip)
{ dd_search *s = LD->ddebug.search;
  sr_call *c;

  if ( !(c=searchCall(node)) )
    return true;
  c->status = currentChoice() <= c->choice ? SR_DET : SR_NONDET;
  if ( c->answer_count++ < s->max_answers )
  { sr_index i = (sr_index)(c-s->calls);
    sr_index ai = search_new_answer(s, i);
    sr_answer *a;

    if ( !ai )
      return PL_no_memory();
    a = &s->answers[ai];
    a->tip = lastAnswer(tip);
    a->undefined = node[PR_DELAYS] == ATOM_undefined;
    if ( node[PR_CLAUSE] != ATOM_nil )
    { a->clause = node[PR_CLAUSE];
      PL_register_atom(a->clause);
    }
    if ( !c->ground &&
	 !search_set_goal(s, &a->goal, recordTerm(node[PR_GOAL], NULL)) )
      return PL_no_memory();
  } else
  { c->last_answer = 0;
  }

  return true;
}


/* We backtracked to a choice point and the state is restored.  Calls that
   exited and are open again are active.  If a call is active, so are its
   parents.
*/

void
dd_redo(DECL_LD)
{ if ( LD->ddebug.search &&
       isTerm(*rootArg()) )		/* not if we return to '$proof_start' */
  { Word open;
    sr_call *c;

    for(open=openCall(); open; open=nodeRef(open[PR_PARENT]))
    { if ( (c=searchCall(open)) )
      { if ( c->status == SR_ACTIVE )
	  break;
	c->status = SR_ACTIVE;
      }
    }
  }
}


/* Depth of the open call of `fr`.  Continuations have no info */

static uintptr_t
recordedDepth(LocalFrame fr)
{ for( ; fr; fr = parentFrame(fr) )
  { if ( ison(fr, FR_PROOF) )
      return proofFrame(fr)>>FRP_BITS;
  }

  return 0;
}


/* An exception is caught in `fr`.  Called before undoing bindings. */

void
dd_raise(DECL_LD LocalFrame fr)
{ if ( LD->ddebug.search )
  { uintptr_t depth = recordedDepth(fr);
    Word open;
    sr_call *c;

    for(open=openCall();
	open && nodeDepth(open) > depth;
	open=nodeRef(open[PR_PARENT]))
    { if ( (c=searchCall(open)) )
	c->status = SR_RAISED;
    }
  }
}


/* The current delay list: `[]` unless some goal we depend on is undefined */

#define delayList(_) LDFUNC(delayList, _)
static inline word
delayList(DECL_LD)
{ Word p = argTermP(*valTermRef(LD->tabling.delay_list), 0);

  deRef(p);
  return *p;
}

#define listTail(w) LDFUNC(listTail, w)
static inline word
listTail(DECL_LD word w)
{ Word p = argTermP(w, 1);

  deRef(p);
  return *p;
}

/* True if the exiting call `node` made the delay list longer.  `tip` is its
   last child.  Conditions are normally pushed.  In this case we find the old
   list.  Call_delays/2 copies the list, so we may have to compare the
   lengths.
*/

#define addedDelays(node) LDFUNC(addedDelays, node)
static bool
addedDelays(DECL_LD Word node)
{ word old = node[PR_DELAYS];
  word new = delayList();

  if ( likely(new == old) || !isTerm(new) )
    return false;
  if ( !isTerm(old) )
    return true;
  for(word l=new; isTerm(l); l=listTail(l))
  { if ( l == old )
      return true;
  }
  while( isTerm(old) && isTerm(new) )
  { old = listTail(old);
    new = listTail(new);
  }

  return isTerm(new);
}


		 /*******************************
		 *	       HOOKS		*
		 *******************************/

/* Trusted predicates are recorded if called from user code and record
   calls to user code, but not calls to other trusted predicates.
*/

static inline bool
isTrusted(Definition def)
{ return ( ison(def, P_FOREIGN) ||
	   def->module->class == ATOM_system ||
	   def->module->class == ATOM_library );
}

/* Hazards.  Predicates can be flagged P_HAZARD_* to tell why proving
   a goal that calls them again may not be possible or give a different
   result.  The declared hazards cover anything the predicate calls.  We
   mark the frame FRP_QUIET to ignore the hazards of its callees.  FRP_LEAF
   is passed to callees the same way.

   A predicate that is flagged both `output` and `external` writes to the
   stream that is its first argument:

     - atom(A), string(S), etc. has no hazard
     - The current output and user_error is `output`
     - Writing to other streams is `external`.
*/

#define callerFlags(fr) LDFUNC(callerFlags, fr)
static uintptr_t
callerFlags(DECL_LD LocalFrame fr)
{ if ( isoff(fr, FR_LCO) )
  { if ( !(fr=parentFrame(fr)) || isoff(fr, FR_PROOF) )
      return 0;
  }					/* else still holds old value */

  return fr->proof_info & (FRP_QUIET|FRP_LEAF);
}

#define callHazards(fr, def) LDFUNC(callHazards, fr, def)
static uintptr_t
callHazards(DECL_LD LocalFrame fr, Definition def)
{ uint64_t flags = def->flags & P_HAZARDS;
  uint64_t sink = P_HAZARD_OUTPUT|P_HAZARD_EXTERNAL;

  if ( (flags&sink) == sink && def->functor->arity > 0 )
  { term_t t = consTermRef(argFrameP(fr, 0));
    IOSTREAM *s;

    if ( PL_is_compound(t) )
    { flags &= ~sink;
    } else if ( PL_get_stream(t, &s, SIO_OUTPUT|SIO_NOERROR) )
    { flags &= ~sink;
      if ( s == Scurout || s == Suser_error )
	flags |= P_HAZARD_OUTPUT;
      else
	flags |= P_HAZARD_EXTERNAL;
      PL_release_stream_noerror(s);
    }
  }

  return (flags>>P_HAZARD_SHIFT)<<PRF_HAZARD_SHIFT;
}

/* Hazard from C, e.g., arithmetic functions */

void
dd_hazard(DECL_LD uint64_t flag)
{ LocalFrame fr = environment_frame;

  if ( !LD->ddebug.suspended &&
       !(fr && ison(fr, FR_PROOF) && (fr->proof_info&FRP_QUIET)) )
    addHazards(openCall(), (flag>>P_HAZARD_SHIFT)<<PRF_HAZARD_SHIFT);
}


/* Called instead of recording the call if we only collect goals.  This is
   used to find the tables and dynamic predicates used by a table, so we
   collect

     - goals for tabled predicates, unless we call the implementation.
     - goals for dynamic predicates, except for system and library ones.
     - tnot/1 and not_exists/1, which tell the goal is used negatively.

   We do not collect goals called by a tabled goal or negation.  Each variant
   is stored once and calls are not related to each other, so programs that
   make many calls need little memory.

   Returns `false` with an exception on a stack overflow or if there are more
   than `max_nodes` goals.
*/

static inline bool
isTabledCall(Definition def)
{ return ( def->tabling && ison(def->tabling, TP_TABLED) &&
	   isCallWrapper(*def->codes) );
}

static inline bool
isTabledNegation(Definition def)
{ return ( def->module->class == ATOM_system &&
	   ( def->functor->functor == FUNCTOR_tnot1 ||
	     def->functor->functor == FUNCTOR_not_exists1 ) );
}

static inline bool
isUserDynamic(Definition def)
{ return ( ison(def, P_DYNAMIC) && !isTrusted(def) &&
	   !(def->tabling && ison(def->tabling, TP_TABLED)) );
}

/* Set ddebug.tmp to the qualified goal of the environment or, if `general`
   is true, to the most general goal for this predicate.
*/

#define putCalledGoal(def, general) LDFUNC(putCalledGoal, def, general)
static bool
putCalledGoal(DECL_LD Definition def, bool general)
{ size_t arity = def->functor->arity;
  LocalFrame fr;
  Word p;

  if ( !ensureStackSpace(3+arity+1, arity) )
    return false;
  fr = environment_frame;		/* may be shifted */

  p = gTop;
  gTop += 3;
  p[0] = FUNCTOR_colon2;
  p[1] = ison(def, P_TRANSPARENT) ? contextModule(fr)->name
				  : def->module->name;
  if ( arity == 0 )
  { p[2] = def->functor->name;
  } else
  { Word ap = argFrameP(fr, 0);
    Word a = gTop;

    gTop += arity+1;
    p[2] = consCompound(a);
    *a++ = def->functor->functor;
    for(size_t i=0; i<arity; i++, a++, ap++)
    { if ( general )
	setVar(*a);
      else
	bArgVar(a, ap);
    }
  }
  *valTermRef(LD->ddebug.tmp) = consCompound(p);

  return true;
}

#define collectGoal(def, flags) LDFUNC(collectGoal, def, flags)
static bool
collectGoal(DECL_LD Definition def, uintptr_t flags)
{ trie *goals = LD->ddebug.goals;
  bool leaf = isTabledCall(def) || isTabledNegation(def);
  trie_node *node;
  int rc;

  setProofFrame(environment_frame, flags|(leaf ? FRP_LEAF : 0));
  if ( (flags&FRP_LEAF) || !(leaf || isUserDynamic(def)) )
    return true;

  if ( !putCalledGoal(def, false) )
    return false;
  rc = trie_lookup(goals, NULL, &node, valTermRef(LD->ddebug.tmp), true, NULL);
  if ( rc == TRIE_LOOKUP_CYCLIC )
  { if ( !putCalledGoal(def, true) )
      return false;
    rc = trie_lookup(goals, NULL, &node, valTermRef(LD->ddebug.tmp), true,
		     NULL);
  }
  if ( rc == true )
  { set_trie_value_word(goals, node, ATOM_true);
    if ( goals->value_count > LD->ddebug.max_nodes )
      rc = PL_error(NULL, 0, NULL, ERR_RESOURCE, ATOM_max_nodes);
  } else
  { rc = trie_error(rc, LD->ddebug.tmp);
  }
  setVar(*valTermRef(LD->ddebug.tmp));

  return rc == true;
}


/* Call hook.  The environment is the new frame and lTop is above its
   arguments.  `pc` points after the call instruction.  This may call GC.
   Returns `false` with an exception on a stack overflow.
*/

bool
dd_call(DECL_LD Code pc)
{ LocalFrame fr = environment_frame;
  Definition def = fr->predicate;
  size_t arity = def->functor->arity;
  Word open, p, ap;
  word goal, tip, module;
  uintptr_t depth, info = 0, quiet;
  size_t pcoffset = 0, count;

  if ( ison(fr, FR_PROOF) )		/* depart_alerted was restarted */
    return true;
  if ( LD->ddebug.undef_pc && !LD->ddebug.suspended )
  { pc = LD->ddebug.undef_pc;
    LD->ddebug.undef_pc = NULL;
  }

  open = openCall();
  depth = open ? nodeDepth(open) : 0;
  if ( isTrusted(def) )
    info |= PRF_TRUSTED;
  quiet = callerFlags(fr);
  if ( unlikely(ison(def, P_HAZARDS)) && !(quiet&FRP_QUIET) &&
       !LD->ddebug.suspended )
  { info |= callHazards(fr, def);
    addHazards(open, info&PRF_HAZARDS);
    quiet |= FRP_QUIET;
  }
  if ( LD->ddebug.goals && !LD->ddebug.suspended )
    return collectGoal(def, quiet);
  if ( LD->ddebug.suspended ||
       (open && ( (nodeInfo(open)&PRF_LEAF) ||
		  (nodeInfo(open)&info&PRF_TRUSTED) )) )
  { setProofFrame(fr, (depth<<FRP_BITS)|quiet);
    return true;
  }

  if ( LD->ddebug.search )
  { dd_search *s = LD->ddebug.search;

    if ( depth == 0 && s->calls[0].first_child )
    { setProofFrame(fr, quiet);		/* our caller: not part of the goal */
      return true;
    }
    if ( s->in_use >= LD->ddebug.shed_at )
    { shedSearch();
      if ( s->in_use/MAX_OVERFLOW >= LD->ddebug.max_nodes )
	return PL_error(NULL, 0, NULL, ERR_RESOURCE, ATOM_max_nodes);
    }
  } else if ( depth < LD->ddebug.max_depth &&
	      (size_t)valInt(argTermP(*rootArg(), 0)[ST_COUNT]) >=
						LD->ddebug.shed_at )
  { shed();
  }
  if ( depth >= LD->ddebug.max_depth )
  { if ( !(info&PRF_TRUSTED) )
    { LD->ddebug.calls++;
      if ( LD->ddebug.search )
	searchSkipCall(open);
    }
    setNodeFlags(open, PRF_CUT);
    setProofFrame(fr, (depth<<FRP_BITS)|quiet);
    return true;
  }

  /* Not if we call the implementation, see table_proof/3 */
  if ( def->tabling && ison(def->tabling, TP_TABLED) &&
       isCallWrapper(*def->codes) )
    info |= PRF_LEAF;

  if ( !ensureStackSpace((PR_ARITY+1)+(arity+1)+(ST_ARITY+2), arity+2) )
    return false;
  fr   = environment_frame;		/* may be shifted */
  open = openCall();

  if ( open && isAtom(open[PR_CLAUSE]) && open[PR_CLAUSE] != ATOM_nil )
  { Clause cl = clause_dbref(open[PR_CLAUSE]);

    if ( pc > cl->codes && pc <= cl->codes+cl->code_size )
      pcoffset = pc-cl->codes;
  }

  module = ison(def, P_TRANSPARENT) ? contextModule(fr)->name
				    : def->module->name;

  if ( arity == 0 )
  { goal = def->functor->name;
  } else
  { p = gTop;
    gTop += arity+1;
    goal = consCompound(p);
    *p++ = def->functor->functor;
    ap = argFrameP(fr, 0);
    for(size_t i=0; i<arity; i++)
      bArgVar(p++, ap++);
  }

  tip   = argTermP(*rootArg(), 0)[ST_TIP];
  count = valInt(argTermP(*rootArg(), 0)[ST_COUNT]);
  p = gTop;
  gTop += PR_ARITY+1;
  *p = FUNCTOR_dproof11;
  p[1+PR_GOAL]     = goal;
  p[1+PR_MODULE]   = module;
  p[1+PR_CLAUSE]   = ATOM_nil;
  p[1+PR_PC]       = consInt(pcoffset);
  p[1+PR_CHILDREN] = ATOM_nil;
  p[1+PR_PREVIOUS] = tip;
  p[1+PR_PARENT]   = open ? consCompound(open-1) : ATOM_nil;
  p[1+PR_INFO]     = consInt(((depth+1)<<PRF_BITS)|info);
  p[1+PR_ID]       = consInt(++LD->ddebug.calls);
  p[1+PR_SIZE]     = consInt(0);
  p[1+PR_DELAYS]   = delayList();
  setState(consCompound(p), ATOM_nil, count+1);
  setProofFrame(fr, ((depth+1)<<FRP_BITS)|FRP_RECORDED|quiet);
  if ( LD->ddebug.search )
    return searchNewCall(p+1);

  return true;
}


/* Creating a clause reference is a lookup in the shared atom table.
   Programs typically run the same few clauses, so we keep a direct mapped
   cache.  The cache holds a reference to the atom.  This also ensures that
   the address of the clause is not reused.
*/

#define CLAUSE_CACHE_SIZE 256		/* must be a power of 2 */

typedef struct dd_clause_cache
{ struct
  { Clause clause;
    atom_t ref;
  } entries[CLAUSE_CACHE_SIZE];
} dd_clause_cache;

#define clauseRef(cl) LDFUNC(clauseRef, cl)
static atom_t
clauseRef(DECL_LD Clause cl)
{ dd_clause_cache *cache = LD->ddebug.clauses;
  uintptr_t key = (uintptr_t)cl>>4;
  size_t i = (key ^ (key>>8)) & (CLAUSE_CACHE_SIZE-1);

  if ( unlikely(cache->entries[i].clause != cl) )
  { if ( cache->entries[i].clause )
      PL_unregister_atom(cache->entries[i].ref);
    cache->entries[i].ref    = lookup_clref(cl);
    cache->entries[i].clause = cl;
  }

  return cache->entries[i].ref;
}

#define freeClauseCache(_) LDFUNC(freeClauseCache, _)
static void
freeClauseCache(DECL_LD)
{ dd_clause_cache *cache = LD->ddebug.clauses;

  if ( cache )
  { LD->ddebug.clauses = NULL;
    for(size_t i=0; i<CLAUSE_CACHE_SIZE; i++)
    { if ( cache->entries[i].clause )
	PL_unregister_atom(cache->entries[i].ref);
    }
    freeHeap(cache, sizeof(*cache));
  }
}


/* The frame `fr` starts executing the body of a clause.  This needs no
   trailing: we can only backtrack to a previous clause of this call from
   a choice point that was created before the current clause was entered.
*/

void
dd_clause(DECL_LD LocalFrame fr)
{ Word open;

  if ( (proofFrame(fr) & FRP_RECORDED) && fr->clause &&
       (open=openCall()) && !(nodeInfo(open)&(PRF_TRUSTED|PRF_LEAF)) )
  { Clause cl = fr->clause->value.clause;

    if ( unlikely(ison(cl, CL_SEGMENT)) )
    { atom_t ref = segmentRowRef(fr);

      if ( ref )
      { open[PR_CLAUSE] = ref;
	PL_unregister_atom(ref);
      }
    } else
    { open[PR_CLAUSE] = clauseRef(cl);
    }
  }
}


/* Return to the frame `fr`, exiting all calls that are deeper than the
   one of this frame.  May call GC.  Returns `false` with an exception on
   a stack overflow.
*/

bool
dd_exit(DECL_LD LocalFrame fr)
{ Word open = openCall();
  uintptr_t depth;
  size_t count;
  word tip;

  if ( !open )
    return true;
  depth = recordedDepth(fr);
  if ( nodeDepth(open) <= depth )
    return true;

  count = nodeDepth(open)-depth;
  if ( !ensureStackSpace(2*count+ST_ARITY+2, 4*count+2) )
    return false;

  open = openCall();
  tip = argTermP(*rootArg(), 0)[ST_TIP];
  while ( open && nodeDepth(open) > depth )
  { word parent = open[PR_PARENT];
    bool child_undefined = ( isTerm(tip) &&
			     argTermP(tip, 0)[PR_DELAYS] == ATOM_undefined );

    if ( !LD->ddebug.search )
      open[PR_SIZE] = consInt(LD->ddebug.calls-valInt(open[PR_ID]));
    if ( nodeDepth(open) >= LD->ddebug.max_depth && tip != ATOM_nil )
    { tip = ATOM_nil;			/* tree was pruned */
      setNodeFlags(open, PRF_CUT);
    }
    /* The last child avoids walking a long list for each parent.  Nodes
       that are too deep are not kept. */
    if ( nodeDepth(open) <= LD->ddebug.max_depth &&
	 unlikely(child_undefined || addedDelays(open)) )
    { TrailAssignment(&open[PR_DELAYS]);
      open[PR_DELAYS] = ATOM_undefined;
    }
    if ( LD->ddebug.search && !searchExit(open, tip) )
      return false;
    if ( open[PR_CHILDREN] != tip )	/* old value is not used after */
    { TrailAssignment(&open[PR_CHILDREN]); /* backtracking, but must be */
      open[PR_CHILDREN] = tip;		/* valid for GC */
    }
    tip = consCompound(open-1);
    open = nodeRef(parent);
  }
  setState(open ? consCompound(open-1) : ATOM_nil, tip,
	   valInt(argTermP(*rootArg(), 0)[ST_COUNT]));

  return true;
}


/* Goals called from C run on behalf of the current open call. */

void
dd_open_query(DECL_LD LocalFrame top)
{ Word open = openCall();
  LocalFrame env = environment_frame;	/* top->parent is not yet set */
  uintptr_t quiet = 0;

  if ( env && ison(env, FR_PROOF) )
    quiet = env->proof_info & (FRP_QUIET|FRP_LEAF);
  setProofFrame(top, open ? (nodeDepth(open)<<FRP_BITS)|quiet : 0);
}


		 /*******************************
		 *	  PROLOG BINDING	*
		 *******************************/

#define startRecording(root, session) LDFUNC(startRecording, root, session)
static void
startRecording(DECL_LD term_t root, int64_t session)
{ Word p;

  PL_put_term(LD->ddebug.root, root);
  p = rootArg();
  LD->ddebug.max_nodes = valInt(p[RT_MAX_NODES]);
  LD->ddebug.max_depth = valInt(p[RT_MAX_DEPTH]);
  LD->ddebug.shed_at   = LD->ddebug.max_nodes;
  LD->ddebug.hazards   = valInt(p[RT_HAZARDS]);
  LD->ddebug.search    = p[RT_SEARCH] == ATOM_nil ? NULL
						  : get_search(p[RT_SEARCH]);
  LD->ddebug.goals     = p[RT_SEARCH] == ATOM_nil || LD->ddebug.search ?
				NULL : symbol_trie(p[RT_SEARCH]);
  if ( LD->ddebug.goals && isoff(LD->ddebug.goals, TRIE_ISMAP) )
    set(LD->ddebug.goals, TRIE_ISMAP);
  if ( LD->ddebug.search && LD->ddebug.search->shed_at )
    LD->ddebug.shed_at = LD->ddebug.search->shed_at;
  LD->ddebug.session   = session;
  LD->ddebug.undef_pc  = NULL;
  LD->ddebug.suspended = 0;
  LD->ddebug.clauses   = allocHeapOrHalt(sizeof(dd_clause_cache));
  memset(LD->ddebug.clauses, 0, sizeof(dd_clause_cache));
  LD->ddebug.active    = true;
  updateAlerted(LD);
}

#define stopRecording(_) LDFUNC(stopRecording, _)
static void
stopRecording(DECL_LD)
{ Word p = rootArg();

  p[RT_MAX_DEPTH] = consInt(LD->ddebug.max_depth);
  p[RT_HAZARDS]   = consInt(LD->ddebug.hazards);
  if ( LD->ddebug.search )
    LD->ddebug.search->shed_at = LD->ddebug.shed_at;
  LD->ddebug.active = false;
  LD->ddebug.search = NULL;
  LD->ddebug.goals  = NULL;
  freeClauseCache();
  setVar(*valTermRef(LD->ddebug.root));
  updateAlerted(LD);
}

/** '$proof_start'(+Root) is nondet.

Start recording.  Root is '$proof_root'([],MaxNodes,MaxDepth,Search,0),
where both limits are small positive integers and Search is created by
'$search_new'/2, [] or a trie to collect the goals called.  It is created by the
caller, such that it is still valid after backtracking to this predicate.
Stops recording if the recorded goal fails or raises.
*/

static
PRED_IMPL("$proof_start", 1, proof_start, PL_FA_NONDETERMINISTIC)
{ PRED_LD

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { int64_t session;
      Word p, st;
      term_t tmp = PL_new_term_ref();

#ifdef O_PROFILE
      bool profiling = LD->profile.active;
#else
      bool profiling = false;
#endif

      if ( profiling || LD->ddebug.active )
      { PL_put_atom(tmp, profiling ? ATOM_profile : ATOM_proof);
	return PL_permission_error("record", "proof", tmp);
      }
      session = ++LD->ddebug.last_session;
      if ( !PL_is_functor(A1, FUNCTOR_dproof_root5) )
	return PL_type_error("proof_root", A1);
      if ( !ensureStackSpace(ST_ARITY+2, 2) )
	return false;

      p = valTermRef(A1);
      deRef(p);
      p = argTermP(*p, 0);
      st = gTop;
      gTop += ST_ARITY+1;
      st[0]	     = FUNCTOR_dproof_state3;
      st[1+ST_OPEN]  = ATOM_nil;
      st[1+ST_TIP]   = ATOM_nil;
      st[1+ST_COUNT] = consInt(0);
      TrailAssignment(p);
      *p = consCompound(st);

      PL_put_term(tmp, A1);
      deRef2(valTermRef(A1), p);
      *valTermRef(tmp) = *p;		/* no reference pointers */
      LD->ddebug.calls = 0;
      startRecording(tmp, session);
      setProofFrame(parentFrame(environment_frame), 0);
      ForeignRedoInt((intptr_t)session);
    }
    case FRG_REDO:
    case FRG_CUTTED:
      if ( LD->ddebug.active && LD->ddebug.session == CTX_INT )
	stopRecording();
      return CTX_CNTRL == FRG_CUTTED;
    default:
      assert(0);
      return false;
  }
}


/* True if the choice point left by '$proof_start'/1 is the first of the
   clause that called us, i.e., the recorded goal was deterministic.
*/

#define goalIsDet(_) LDFUNC(goalIsDet, _)
static bool
goalIsDet(DECL_LD)
{ LocalFrame me = environment_frame;
  Choice ch;

  for(ch=LD->choicepoints; ch; ch=ch->parent)
  { if ( ch->frame != me && ch->type != CHP_DEBUG )
      return ( ch->frame->parent == me->parent &&
	       ch->frame->predicate->functor->functor ==
	       FUNCTOR_dproof_start1 );
  }

  return false;
}

/** '$proof_stop'(+Root, -Tip, -Calls, -Det) is nondet.

Stop recording.  Tip is the last goal of the proof.  Calls is the number
of recorded calls, including those that failed.  On backtracking, resume
recording and fail.
*/

static
PRED_IMPL("$proof_stop", 4, proof_stop, PL_FA_NONDETERMINISTIC)
{ PRED_LD

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { term_t tip = PL_new_term_ref();
      Word open = openCall();
      int64_t session = LD->ddebug.session;
      bool det = goalIsDet();
					/* this is the call to me */
      if ( open )
	*valTermRef(tip) = open[PR_PREVIOUS];
      else
	PL_put_atom(tip, ATOM_nil);
      stopRecording();
      if ( PL_unify(A2, tip) &&
	   PL_unify_int64(A3, LD->ddebug.calls-1) &&
	   PL_unify_bool(A4, det) )
      { if ( det )
	  return true;
	ForeignRedoInt((intptr_t)session);
      }
      return false;
    }
    case FRG_REDO:
    { term_t root = PL_new_term_ref();
      Word p = valTermRef(A1);

      deRef(p);
      *valTermRef(root) = *p;
      startRecording(root, CTX_INT);
      return false;
    }
    default:
      return true;
  }
}

BeginPredDefs(ddebug)
  PRED_DEF("$proof_start", 1, proof_start, PL_FA_NONDETERMINISTIC)
  PRED_DEF("$proof_stop",  4, proof_stop,  PL_FA_NONDETERMINISTIC)
EndPredDefs
