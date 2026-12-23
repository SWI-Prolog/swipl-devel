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


#ifndef PL_DDSEARCH_H_INCLUDED
#define PL_DDSEARCH_H_INCLUDED

#ifdef O_PROFILE

/* Index of a call or answer.  Zero means none.  Call 0 is the root */
typedef uint32_t sr_index;

typedef enum
{ SR_ACTIVE = 0,			/* Running.  Failed if we are done */
  SR_DET,				/* Exited without choice points */
  SR_NONDET,				/* Exited with choice points */
  SR_RAISED				/* Left by an exception */
} sr_status;

typedef struct sr_call
{ struct record *goal;			/* Goal as it was called */
  atom_t	module;			/* Qualification of the goal */
  atom_t	clause;			/* Calling clause */
  int64_t	id;			/* Number of the call. 0: free */
  int64_t	size;			/* # calls below not recorded */
  size_t	depth;
  size_t	choice;			/* Choice point at the call */
  size_t	pc;			/* Return address in clause */
  uint64_t	answer_count;		/* # answers */
  sr_index	parent;
  sr_index	first_child;
  sr_index	last_child;
  sr_index	next;			/* Next child of parent */
  sr_index	previous;		/* Answer of preceding goal */
  sr_index	first_answer;
  sr_index	last_answer;		/* 0 if the last was not kept */
  unsigned int	flags;			/* PRF_* */
  sr_status	status;
  bool		ground;			/* Goal is ground */
  bool		keep;			/* Open while shedding */
  bool		counted;		/* Added to size of the parent */
} sr_call;

typedef struct sr_answer
{ struct record *goal;			/* NULL if the same as the call */
  atom_t	clause;			/* Clause used */
  sr_index	call;			/* 0: free */
  sr_index	next;			/* Next answer of the call */
  sr_index	tip;			/* Answer of the last goal */
  bool		undefined;		/* Undefined according to the WFS */
} sr_answer;

typedef struct dd_search
{ sr_call      *calls;
  sr_answer    *answers;
  size_t	call_top, call_size;
  size_t	answer_top, answer_size;
  sr_index	free_calls, free_answers;
  size_t	in_use;			/* Cost of the calls and answers in use */
  size_t	max_answers;		/* Keep at most this per call */
  size_t	shed_at;		/* Shed if in_use reaches this */
  sr_index	cut_call;		/* Call open at the depth limit */
} dd_search;

/* Cost of a call or answer in nodes.  Goals may be big and are copied,  so
   counting the nodes does not limit the memory.
*/

#define SR_NODE_BYTES 512

static inline size_t
goal_cost(const struct record *r)
{ return r ? 1+r->size/SR_NODE_BYTES : 1;
}

dd_search *	get_search(atom_t a);
sr_index	search_new_call(dd_search *s, sr_index parent);
sr_index	search_new_answer(dd_search *s, sr_index call);
bool		search_set_goal(dd_search *s, struct record **goal,
				struct record *r);
void		search_drop_deep(dd_search *s, size_t limit);

#define validCall(s, i, cid) \
	((size_t)(i) < (s)->call_top && (s)->calls[i].id == (cid))

#endif /*O_PROFILE*/
#endif /*PL_DDSEARCH_H_INCLUDED*/
