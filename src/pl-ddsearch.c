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
#include "pl-fli.h"
#include "pl-rec.h"

#undef LD
#define LD LOCAL_LD

#ifdef O_PROFILE

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Storage for the search recorder of pl-ddebug.c: all calls with all their
answers.  They must survive backtracking and are thus stored outside the
stacks.  The arrays may move while recording, so we use indexes.

Only the thread that records modifies the data.  Afterwards it is read
only.  It is destroyed if the blob is garbage collected.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
grow(void **array, size_t *size, size_t elem)
{ size_t new_size = *size ? *size*2 : 256;
  void *new;

  if ( new_size > UINT32_MAX || !(new=realloc(*array, new_size*elem)) )
    return false;
  *array = new;
  *size  = new_size;

  return true;
}


/* Add a call below parent.  Returns 0 if we run out of memory.  Pointers
   to calls are no longer valid.
*/

sr_index
search_new_call(dd_search *s, sr_index parent)
{ sr_index i;
  sr_call *c, *p;

  if ( (i=s->free_calls) )
  { s->free_calls = s->calls[i].next;
  } else
  { if ( s->call_top == s->call_size &&
	 !grow((void**)&s->calls, &s->call_size, sizeof(*s->calls)) )
      return 0;
    i = (sr_index)s->call_top++;
  }
  c = &s->calls[i];
  memset(c, 0, sizeof(*c));
  if ( i == 0 )				/* the root */
    return i;

  s->in_use++;
  p = &s->calls[parent];
  c->parent = parent;
  if ( p->last_child )
    s->calls[p->last_child].next = i;
  else
    p->first_child = i;
  p->last_child = i;

  return i;
}


sr_index
search_new_answer(dd_search *s, sr_index call)
{ sr_index i;
  sr_answer *a;
  sr_call *c = &s->calls[call];

  if ( (i=s->free_answers) )
  { s->free_answers = s->answers[i].next;
  } else
  { if ( s->answer_top == s->answer_size &&
	 !grow((void**)&s->answers, &s->answer_size, sizeof(*s->answers)) )
      return 0;
    i = (sr_index)s->answer_top++;
  }
  a = &s->answers[i];
  memset(a, 0, sizeof(*a));
  a->call = call;
  s->in_use++;
  if ( c->last_answer )
    s->answers[c->last_answer].next = i;
  else
    c->first_answer = i;
  c->last_answer = i;

  return i;
}


/* Set the goal of a call or answer.  Fails if `r` is NULL */

bool
search_set_goal(dd_search *s, Record *goal, Record r)
{ if ( !r )
    return false;
  s->in_use += goal_cost(r)-1;		/* 1 is added on creation */
  *goal = r;

  return true;
}


static void
free_answer(dd_search *s, sr_index i)
{ sr_answer *a = &s->answers[i];

  s->in_use -= goal_cost(a->goal);
  if ( a->goal )
    freeRecord(a->goal);
  if ( a->clause )
    PL_unregister_atom(a->clause);
  memset(a, 0, sizeof(*a));
  a->next = s->free_answers;
  s->free_answers = i;
}


static void
search_free_call(dd_search *s, sr_index i)
{ sr_call *c = &s->calls[i];
  sr_index a, next;

  for(a=c->first_answer; a; a=next)
  { next = s->answers[a].next;
    free_answer(s, a);
  }
  s->in_use -= goal_cost(c->goal);
  if ( c->goal )
    freeRecord(c->goal);
  if ( c->module )
    PL_unregister_atom(c->module);
  if ( c->clause )
    PL_unregister_atom(c->clause);
  memset(c, 0, sizeof(*c));
  c->next = s->free_calls;
  s->free_calls = i;
}


/* Remove all calls deeper than `limit`, except for those that have the
   flag `keep`.  The latter are still open, but can no longer be reached.
   Add the number of removed calls to their parent at `limit`.  We work
   from the deepest calls to the top, using `next` to link the calls that
   have the same depth.
*/

void
search_drop_deep(dd_search *s, size_t limit)
{ size_t deepest = limit;
  sr_index *by_depth;
  sr_call *c;

  for(size_t i=1; i<s->call_top; i++)
  { c = &s->calls[i];
    if ( c->id && c->depth > deepest )
      deepest = c->depth;
  }
  by_depth = PL_malloc((deepest-limit+1)*sizeof(*by_depth));
  memset(by_depth, 0, (deepest-limit+1)*sizeof(*by_depth));

  for(size_t i=1; i<s->call_top; i++)
  { c = &s->calls[i];
    if ( c->id && c->depth >= limit )
    { if ( c->first_child )
	c->flags |= PRF_CUT;
      c->first_child = c->last_child = 0;
      for(sr_index a=c->first_answer; a; a=s->answers[a].next)
	s->answers[a].tip = 0;
      if ( c->depth > limit )
      { c->previous = 0;
	c->next = by_depth[c->depth-limit];
	by_depth[c->depth-limit] = (sr_index)i;
      }
    }
  }

  for(size_t d=deepest; d>limit; d--)
  { sr_index i, next;

    for(i=by_depth[d-limit]; i; i=next)
    { c = &s->calls[i];
      next = c->next;
      c->next = 0;
      if ( !c->counted )
	s->calls[c->parent].size++;
      s->calls[c->parent].size += c->size;
      c->size = 0;
      c->counted = true;
      if ( !c->keep )
	search_free_call(s, i);
    }
  }
  PL_free(by_depth);
}


/* Number of calls below `i`, including the ones that are not recorded */

static int64_t
calls_below(const dd_search *s, sr_index root)
{ int64_t count = s->calls[root].size;
  sr_index i = s->calls[root].first_child;

  while ( i )
  { const sr_call *c = &s->calls[i];

    count += 1+c->size;
    if ( c->first_child )
    { i = c->first_child;
    } else
    { while ( !s->calls[i].next )
      { i = s->calls[i].parent;
	if ( i == root )
	  return count;
      }
      i = s->calls[i].next;
    }
  }

  return count;
}


static void
free_search(dd_search *s)
{ for(size_t i=1; i<s->call_top; i++)
  { if ( s->calls[i].id )
      search_free_call(s, (sr_index)i);
  }
  free(s->calls);
  free(s->answers);
  free(s);
}

		 /*******************************
		 *	       BLOB		*
		 *******************************/

static int
release_search(atom_t aref)
{ free_search(PL_blob_data(aref, NULL, NULL));
  return true;
}

static int
write_search(IOSTREAM *s, atom_t aref, int flags)
{ (void)flags;
  Sfprintf(s, "<proof_search>(%p)", PL_blob_data(aref, NULL, NULL));
  return true;
}

static PL_blob_t search_blob =
{ PL_BLOB_MAGIC,
  PL_BLOB_NOCOPY,
  "proof_search",
  release_search,
  NULL,
  write_search
};

dd_search *
get_search(atom_t a)
{ PL_blob_t *type;
  void *data = PL_blob_data(a, NULL, &type);

  return type == &search_blob ? data : NULL;
}

static dd_search *
get_search_ex(term_t t)
{ GET_LD
  atom_t a;
  dd_search *s;

  if ( PL_get_atom(t, &a) && (s=get_search(a)) )
    return s;
  PL_type_error("proof_search", t);
  return NULL;
}

/** '$search_new'(-Search, +MaxAnswers) is det.
*/

static
PRED_IMPL("$search_new", 2, search_new, 0)
{ PRED_LD
  size_t max_answers;
  dd_search *s;

  if ( !PL_get_size_ex(A2, &max_answers) )
    return false;
  if ( !(s=calloc(1, sizeof(*s))) )
    return PL_no_memory();
  s->max_answers = max_answers;
  s->answer_top  = 1;			/* index 0 means none */
  if ( !grow((void**)&s->calls, &s->call_size, sizeof(*s->calls)) ||
       !grow((void**)&s->answers, &s->answer_size, sizeof(*s->answers)) )
  { free(s->calls);
    free(s);
    return PL_no_memory();
  }
  search_new_call(s, 0);		/* root */

  return PL_unify_blob(A1, s, sizeof(*s), &search_blob);
}

#define get_index(t, top, ip) LDFUNC(get_index, t, top, ip)
static bool
get_index(DECL_LD term_t t, size_t top, size_t *ip)
{ if ( !PL_get_size_ex(t, ip) )
    return false;
  if ( *ip < top )
    return true;
  return PL_existence_error("proof_search_index", t);
}

/** '$search_call'(+Search, +Index, -Call) is semidet.

Call is a term call(Module, Clause, PC, FirstChild, Next, Previous,
FirstAnswer, Answers, Flags, Depth, Id, Status).
*/

static
PRED_IMPL("$search_call", 3, search_call, 0)
{ PRED_LD
  static const char *status[] = { "failed", "det", "nondet", "raised" };
  dd_search *s;
  sr_call *c;
  size_t i;

  if ( !(s=get_search_ex(A1)) || !get_index(A2, s->call_top, &i) )
    return false;
  c = &s->calls[i];
  if ( i && !c->id )
    return false;

  return PL_unify_term(A3, PL_FUNCTOR_CHARS, "call", 12,
			 PL_ATOM, c->module ? c->module : ATOM_nil,
			 PL_ATOM, c->clause ? c->clause : ATOM_nil,
			 PL_INT64, (int64_t)c->pc,
			 PL_INT64, (int64_t)c->first_child,
			 PL_INT64, (int64_t)c->next,
			 PL_INT64, (int64_t)c->previous,
			 PL_INT64, (int64_t)c->first_answer,
			 PL_INT64, (int64_t)c->answer_count,
			 PL_INT64, (int64_t)c->flags,
			 PL_INT64, (int64_t)c->depth,
			 PL_INT64, c->id,
			 PL_CHARS, status[c->status]);
}

/** '$search_calls'(+Search, +Index, -Count) is det.

Count is the number of calls below a call.  This walks these calls.
*/

static
PRED_IMPL("$search_calls", 3, search_calls, 0)
{ PRED_LD
  dd_search *s;
  size_t i;

  return ( (s=get_search_ex(A1)) &&
	   get_index(A2, s->call_top, &i) &&
	   PL_unify_int64(A3, calls_below(s, (sr_index)i)) );
}

/** '$search_answer'(+Search, +Index, -Answer) is semidet.

Answer is a term answer(Call, Clause, Next, Tip, Undefined).
*/

static
PRED_IMPL("$search_answer", 3, search_answer, 0)
{ PRED_LD
  dd_search *s;
  sr_answer *a;
  size_t i;

  if ( !(s=get_search_ex(A1)) || !get_index(A2, s->answer_top, &i) )
    return false;
  a = &s->answers[i];
  if ( !a->call )
    return false;

  return PL_unify_term(A3, PL_FUNCTOR_CHARS, "answer", 5,
			 PL_INT64, (int64_t)a->call,
			 PL_ATOM, a->clause ? a->clause : ATOM_nil,
			 PL_INT64, (int64_t)a->next,
			 PL_INT64, (int64_t)a->tip,
			 PL_BOOL, (int)a->undefined);
}

#define unify_record(t, r) LDFUNC(unify_record, t, r)
static bool
unify_record(DECL_LD term_t t, Record r)
{ term_t tmp = PL_new_term_ref();

  return ( tmp &&
	   PL_recorded(r, tmp) &&
	   PL_unify(t, tmp) );
}

/** '$search_goal'(+Search, +Call, +Answer, -Goal) is semidet.

Goal is the goal as it was called if Answer is 0 or as it is for Answer.
*/

static
PRED_IMPL("$search_goal", 4, search_goal, 0)
{ PRED_LD
  dd_search *s;
  size_t c, a;
  Record r = NULL;

  if ( !(s=get_search_ex(A1)) ||
       !get_index(A2, s->call_top, &c) ||
       !get_index(A3, s->answer_top, &a) )
    return false;
  if ( a )
    r = s->answers[a].goal;
  if ( !r )
    r = s->calls[c].goal;

  return r && unify_record(A4, r);
}

#endif /*O_PROFILE*/

BeginPredDefs(ddsearch)
#ifdef O_PROFILE
  PRED_DEF("$search_new",    2, search_new,    0)
  PRED_DEF("$search_call",   3, search_call,   0)
  PRED_DEF("$search_calls",  3, search_calls,  0)
  PRED_DEF("$search_answer", 3, search_answer, 0)
  PRED_DEF("$search_goal",   4, search_goal,   0)
#endif
EndPredDefs
