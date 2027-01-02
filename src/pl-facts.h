/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2027, SWI-Prolog Solutions b.v.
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
#include "os/pl-table.h"

#ifndef _PL_FACTS_H
#define _PL_FACTS_H

typedef struct fact_builder *FactBuilder;
typedef struct fact_table   *FactTable;

FactBuilder	newFactBuilder(size_t arity, bool handles);
void		freeFactBuilder(FactBuilder fb);
bool		addFact(FactBuilder fb, Clause clause);
size_t		factBuilderRows(const FactBuilder fb);
void		factImage(FactBuilder fb, Buffer b);
void		addFactIndex(Definition def, Buffer b);

bool		isSwappedFactImage(const char *data, size_t size);
bool		swapFactImage(char *data, size_t size);
FactTable	openFactTable(Definition def, char *data, size_t size,
			      bool handles,
			      void (*release)(void*), void *closure);
void		freeFactTable(void *table);
void		initFacts(void);
void		cleanupFacts(void);
size_t		factTableRows(const FactTable ft);
size_t		factTableSize(FactTable ft);
size_t		factImageSize(const FactTable ft);
Clause		newSegmentClause(FactTable ft);
void		linger_segment(Definition def, ClauseRef cref);
void		relinkRetiredClauses(Definition def, ClauseRef cref);
bool		addSegmentRows(FactBuilder fb, Clause segment);
size_t		factTableDeadRows(const FactTable ft);
Clause		startMergeFacts(Definition def, FactBuilder fb,
				Clause *clauses, size_t count, gen_t created);
size_t		finishMergeFacts(Definition def, ClauseRef cref,
				 ClauseRef first, ClauseRef last,
				 void (*link)(Definition def, ClauseRef cref,
					      ClauseRef first, ClauseRef last),
				 size_t memory, size_t *erased_memory);
void		cancelMergeFacts(Clause segment);
void		referenceFactRow(Clause clause);
void		disableMergeFacts(Definition def);
void		enableMergeFacts(void);
int64_t		factTableLine(const FactTable ft, size_t row);
bool		factClause(FactTable ft, size_t row, Buffer b);
void		setFactTableSource(FactTable ft, gen_t generation,
				   srcindex_t owner_no, srcindex_t source_no);
void		beginFactConversion(FactTable ft);
void		endFactConversion(FactTable ft, bool installed);
Clause		convertFact(FactTable ft, size_t row);
void		discardClause(Clause clause);
void		dropFactTable(Definition def, FactTable ft);
bool		hasDroppedFactTable(Definition def);
void		dropFactRows(FactTable ft);
FactTable	factClauseRow(Clause clause, size_t *row);
int		releaseFactRow(Clause clause);
#define unifyFactRef(ft, row, t) LDFUNC(unifyFactRef, ft, row, t)
bool		unifyFactRef(DECL_LD FactTable ft, size_t row, term_t t);
#define solveFacts(ft, t0, out, ref, row, next, gen) \
	LDFUNC(solveFacts, ft, t0, out, ref, row, next, gen)
bool		solveFacts(DECL_LD FactTable ft, term_t t0, term_t out,
			   term_t ref, size_t *row, size_t *next, gen_t gen);
#define findFactRow(ft, argv, after, gen) \
	LDFUNC(findFactRow, ft, argv, after, gen)
size_t		findFactRow(DECL_LD FactTable ft, Word argv, size_t after,
			    gen_t gen);
#define visibleFacts(ft, upto, gen) LDFUNC(visibleFacts, ft, upto, gen)
size_t		visibleFacts(DECL_LD FactTable ft, size_t upto, gen_t gen);
#define nthVisibleFact(ft, from, n, gen) 	LDFUNC(nthVisibleFact, ft, from, n, gen)
size_t		nthVisibleFact(DECL_LD FactTable ft, size_t from, size_t n,
			       gen_t gen);
Clause		factTableSegment(FactTable ft);
bool		segmentReplaced(FactTable ft);
Clause		updateFactRow(FactTable ft, size_t row);
void		touchFactRow(Clause clause);
bool		erasedFactRow(Definition def, Clause clause);
void		eraseFactRows(Definition def, FactTable ft, gen_t gen);
void		unlinkFactRows(Definition def, FactTable ft);
size_t		cleanFactRows(Definition def, FactTable ft,
			      bool (*garbage)(Clause clause, void *closure),
			      void *closure, bool *rcp);

typedef struct adopted_rows
{ size_t dead;				/* rows without a clause */
  size_t erased;			/* rows with an erased clause */
  size_t memory;			/* of these clauses */
} adopted_rows;

void		adoptFactRows(Definition def, FactTable ft, Clause *clauses,
			      ClauseRef *crefs, Buffer discard,
			      adopted_rows *stats);
void		finishFactRows(FactTable ft);
void		discardRowClause(Clause clause);
void		accountErasedRow(Clause clause);

#define FACTS_FIRST	((size_t)-2)	/* solveFacts(): start */
#define NO_ROW		((size_t)-1)	/* solveFacts(): no more */
Definition	factTableOwner(Definition facts);
Code		factSupervisor(FactTable ft);
Definition	enterFacts(Definition facts);

typedef enum
{ FACTS_FALSE = 0,
  FACTS_TRUE,
  FACTS_MORE,				/* true and there is a next row */
  FACTS_CALL
} facts_rc;

typedef struct fact_state fact_state;	/* state of a direct call */

#define quickFacts(facts, argv, row) \
	LDFUNC(quickFacts, facts, argv, row)
#define quickRedoFacts(facts, state, argv, gen) \
	LDFUNC(quickRedoFacts, facts, state, argv, gen)
#define startFacts(facts, argv, state, row, gen) \
	LDFUNC(startFacts, facts, argv, state, row, gen)
#define redoFacts(facts, state, row, gen) \
	LDFUNC(redoFacts, facts, state, row, gen)
#define returnFact(facts, state, row, argv) \
	LDFUNC(returnFact, facts, state, row, argv)
facts_rc	quickFacts(DECL_LD Definition facts, Word argv,
			   size_t *row);
facts_rc	quickRedoFacts(DECL_LD Definition facts, fact_state *state,
			       Word argv, gen_t gen);
facts_rc	startFacts(DECL_LD Definition facts, Word argv,
			   fact_state *state, size_t *row, gen_t gen);
facts_rc	redoFacts(DECL_LD Definition facts, fact_state *state,
			  size_t *row, gen_t gen);
bool		returnFact(DECL_LD Definition facts, const fact_state *state,
			   size_t row, Word argv);
size_t		nextFactRow(const fact_state *state);
#define solveSegment(ft, t0, row, next, gen) \
	LDFUNC(solveSegment, ft, t0, row, next, gen)
bool		solveSegment(DECL_LD FactTable ft, term_t t0, size_t *row,
			     size_t *next, gen_t gen);
void		setSegmentRow(fact_state *state, size_t row, size_t next);
atom_t		segmentRowRef(LocalFrame fr);
void	       *factsChoice(fact_state *state);
Code		factsRedoCode(Definition facts);
Code		factsForeignRedoCode(Definition facts);

/* Frames that run a fact table have a hidden definition that belongs to the
   table.  realDefinition() returns the predicate for a valid frame. */

static inline Definition
realDefinition(Definition def)
{ return unlikely(ison(def, P_FACTS)) ? factTableOwner(def) : def;
}

/* As realDefinition() for GC, which also finds stale frames whose predicate
   may be an invalid pointer. */

static inline Definition
scannedDefinition(Definition def)
{ Definition owner;

  if ( GD->facts.tables && def &&
       ((uintptr_t)def&(sizeof(void*)-1)) == 0 &&
       (owner=lookupHTablePP(GD->facts.tables, def)) )
    return owner;

  return def;
}

/* The table of a CL_SEGMENT clause.  See newSegmentClause() */

#define SEGMENT_REDO 2			/* I_FACTS_REDO */
#define SEGMENT_EXIT 3			/* I_EXITFACT */

static inline FactTable
segmentTable(const struct clause *clause)
{ return code2ptr(FactTable, clause->codes[1]);
}

/* Number of visible facts for a visible clause in the clause list */

#define clauseFacts(clause, gen) LDFUNC(clauseFacts, clause, gen)
static inline size_t
clauseFacts(DECL_LD const struct clause *clause, gen_t gen)
{ if ( unlikely(ison(clause, CL_SEGMENT)) )
  { FactTable ft = segmentTable(clause);

    return visibleFacts(ft, factTableRows(ft), gen);
  }

  return 1;
}

/* Memory to account for an (erased) clause in the clause list */

static inline size_t
clauseMemory(const struct clause *clause)
{ size_t size = sizeofClause(clause->code_size) + SIZEOF_CREF_CLAUSE;

  if ( unlikely(ison(clause, CL_SEGMENT)) )
    size += factImageSize(segmentTable(clause));

  return size;
}

#endif /*_PL_FACTS_H*/
