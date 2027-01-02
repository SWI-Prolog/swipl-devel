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


#include "pl-headsel.h"
#include "pl-comp.h"
#include "pl-dbref.h"
#include "pl-fli.h"
#include "pl-index.h"
#include "pl-supervisor.h"
#include "pl-util.h"
#include "pl-proc.h"
#include "pl-wrap.h"

		 /*******************************
		 *	   HEAD PATTERNS	*
		 *******************************/

#define HSEL_MAX_NESTING 64		/* give up on deeper heads */
#define HSEL_MAX_SLOTS	 64		/* head variables with a path */

typedef struct hsel_slot
{ int		slot;			/* variable number */
  hsel_test	where;			/* depth and path of the variable */
} hsel_slot;

typedef struct hsel_walk
{ hsel_pattern *pattern;
  int		level;			/* current nesting level */
  uint16_t	arg[HSEL_MAX_NESTING];	/* argument at each level */
  bool		rlast[HSEL_MAX_NESTING];/* level entered by H_R* */
  unsigned int	nslots;
  hsel_slot	slots[HSEL_MAX_SLOTS];	/* head variables in structures */
} hsel_walk;

/* Record that variable `slot` is the subterm at the current position,
 * plus `sub` sub-argument levels (for H_LIST_FF).
 */

static void
add_slot(hsel_walk *w, int slot, int sub)
{ int depth = w->level+1+(sub >= 0);

  if ( depth > HSEL_MAX_DEPTH || w->nslots >= HSEL_MAX_SLOTS )
    return;

  hsel_slot *s = &w->slots[w->nslots++];
  memset(&s->where, 0, sizeof(s->where));
  s->slot = slot;
  s->where.depth = (uint8_t)depth;
  for(int i=0; i<=w->level; i++)
    s->where.path[i] = w->arg[i];
  if ( sub >= 0 )
    s->where.path[w->level+1] = (uint16_t)sub;
}

/* Find the path of variable `slot`.  A variable in a structure is
 * recorded by add_slot().  Other variables below the arity are the
 * arguments.
 */

static const hsel_test *
slot_path(const hsel_walk *w, int slot, size_t arity, hsel_test *tmp)
{ for(unsigned int i=0; i<w->nslots; i++)
  { if ( w->slots[i].slot == slot )
      return &w->slots[i].where;
  }

  if ( slot >= 0 && (size_t)slot < arity && slot <= UINT16_MAX )
  { memset(tmp, 0, sizeof(*tmp));
    tmp->depth = 1;
    tmp->path[0] = (uint16_t)slot;
    return tmp;
  }

  return NULL;
}

/* A test fits if the tree can encode it: its path (see HSEL_PATH_BITS)
 * and, for a constant, its key (see hselCodeKey()).  Only on systems
 * where a code is smaller than a word may a test not fit.
 */

static bool
hsel_test_fits(const hsel_test *t, hsel_test_kind kind, word value)
{ for(int i=0; i<t->depth; i++)
  { if ( t->path[i] > HSEL_PATH_MAX_ARG )
      return false;
  }

  return ( (kind != HT_CONST && kind != HT_EQ && kind != HT_NEQ &&
	    kind != HT_ACMP_VI) ||
	   hselCodeKey(value) != 0 );
}

static bool
add_guard(hsel_pattern *p, const hsel_test *where, hsel_test_kind kind,
	  word value, bool approx)
{ if ( p->ntests >= HSEL_MAX_TESTS || !hsel_test_fits(where, kind, value) )
    return false;

  hsel_test *t = &p->tests[p->ntests++];
  *t = *where;
  t->kind   = (uint8_t)kind;
  t->value  = value;
  t->approx = approx;
  t->cmp    = 0;

  return true;
}

static code	test_path(const hsel_test *t);

/* The orderings for which a comparison (LT ... EQ, see pl-incl.h)
 * succeeds.
 */

static const uint8_t cmp_ord[] =
{ 0,
  HSEL_ORD_LT,				/* LT */
  HSEL_ORD_GT,				/* GT */
  HSEL_ORD_LT|HSEL_ORD_EQ,		/* LE */
  HSEL_ORD_EQ|HSEL_ORD_GT,		/* GE */
  HSEL_ORD_LT|HSEL_ORD_GT,		/* NE */
  HSEL_ORD_EQ				/* EQ */
};

/* Add an arithmetic guard A_<cmp>_VI or A_<cmp>_VV at PC.  It only
 * selects if both sides are small integers; anything else runs the
 * clause, which raises the error.  A guard may only exclude a clause
 * if no guard before it can raise an error.  The guards after the
 * first arithmetic guard are therefore only used if they compare the
 * same variables: then they cannot raise an error if the first did not.
 * `first` holds the paths of the first, or is 0.
 */

static bool
add_acmp_guard(hsel_walk *w, Code PC, size_t arity, bool vv, code first[2])
{ hsel_test tmp1, tmp2;
  const hsel_test *where, *where2 = NULL;
  int cmp = (int)PC[1];
  word value;

  if ( cmp < LT || cmp > EQ ||
       !(where=slot_path(w, VARNUM(PC[2]), arity, &tmp1)) )
    return false;
  if ( vv )
  { if ( !(where2=slot_path(w, VARNUM(PC[3]), arity, &tmp2)) ||
	 !hsel_test_fits(where2, HT_TYPE, 0) )
      return false;
    value = (word)test_path(where2);
  } else
  { value = consInt((sword)(scode)PC[3]);
  }

  code p1 = test_path(where);
  code p2 = vv ? (code)value : 0;
  if ( first[0] )
  { if ( !(p1 == first[0] || p1 == first[1]) ||
	 !(!p2 || p2 == first[0] || p2 == first[1]) )
      return false;
  } else
  { first[0] = p1;
    first[1] = p2 ? p2 : p1;
  }

  hsel_pattern *p = w->pattern;
  if ( !add_guard(p, where, vv ? HT_ACMP_VV : HT_ACMP_VI, value, false) )
    return false;
  p->tests[p->ntests-1].cmp = cmp_ord[cmp];

  return true;
}

/* Classes for which a type test succeeds.  callable/1 also depends on
 * the name of a compound, so the class does not decide it.
 */

static unsigned int
type_test_mask(code op, bool *approx)
{ *approx = false;

  switch(op)
  { case I_VAR:	     return HSEL_C_UNBOUND;
    case I_NONVAR:   return HSEL_C_ALL & ~HSEL_C_UNBOUND;
    case I_INTEGER:  return HSEL_C_INT;
    case I_RATIONAL: return HSEL_C_INT|HSEL_C_RAT;
    case I_FLOAT:    return HSEL_C_FLOAT;
    case I_NUMBER:   return HSEL_C_INT|HSEL_C_RAT|HSEL_C_FLOAT;
    case I_ATOMIC:   return HSEL_C_ATOM|HSEL_C_BLOB|HSEL_C_INT|HSEL_C_RAT|
			    HSEL_C_FLOAT|HSEL_C_STRING;
    case I_ATOM:     return HSEL_C_ATOM;
    case I_STRING:   return HSEL_C_STRING;
    case I_COMPOUND: return HSEL_C_COMPOUND;
    case I_CALLABLE: *approx = true;
		     return HSEL_C_ATOM|HSEL_C_COMPOUND;
    default:	     return 0;
  }
}

/* Scan the guards that start the body at PC: type tests and ==/2 or
 * \==/2 against an atom or small integer, on head variables with a
 * known path.  The clause commits if these are followed by a cut.
 */

static void
scan_guards(hsel_walk *w, Code PC, size_t arity)
{ hsel_pattern *p = w->pattern;
  code first[2] = {0, 0};		/* paths of first arithmetic guard */

  for(;;)
  { code op = fetchop(PC);
    unsigned int mask;
    bool approx;
    hsel_test tmp;
    const hsel_test *where;

    switch(op)
    { CASE_A_CMP_VV:
	if ( !add_acmp_guard(w, PC, arity, true, first) )
	  return;
	PC = stepPC(PC);
	continue;
      CASE_A_CMP_VI:
	if ( !add_acmp_guard(w, PC, arity, false, first) )
	  return;
	PC = stepPC(PC);
	continue;
      default:
	break;
    }

    if ( op == I_CUT )
    { p->commits = true;
      return;
    } else if ( first[0] )
    { return;				/* see add_acmp_guard() */
    } else if ( (mask=type_test_mask(op, &approx)) )
    { if ( !(where=slot_path(w, VARNUM(PC[1]), arity, &tmp)) ||
	   !add_guard(p, where, HT_TYPE, (word)mask, approx) )
	return;
    } else if ( op == B_EQ_VC || op == B_NEQ_VC )
    { word c = code2word(PC[2]);

      if ( !(isAtom(c) || isTaggedInt(c)) ||
	   !(where=slot_path(w, VARNUM(PC[1]), arity, &tmp)) ||
	   !add_guard(p, where, op == B_EQ_VC ? HT_EQ : HT_NEQ, c, false) )
	return;
    } else
    { return;
    }
    PC = stepPC(PC);
  }
}

/* Add a test for the subterm at the current position.  Tests that do
 * not fit make the pattern inexact.
 */

static void
add_test(hsel_walk *w, hsel_test_kind kind, word value)
{ hsel_pattern *p = w->pattern;

  if ( w->level >= HSEL_MAX_DEPTH || p->ntests >= HSEL_MAX_TESTS )
  { p->exact = false;
    p->inexact = true;
    return;
  }

  hsel_test *t = &p->tests[p->ntests];
  t->depth = (uint8_t)(w->level+1);
  t->kind  = (uint8_t)kind;
  for(int i=0; i<=w->level; i++)
    t->path[i] = w->arg[i];
  for(int i=w->level+1; i<HSEL_MAX_DEPTH; i++)
    t->path[i] = 0;
  t->value = value;
  if ( hsel_test_fits(t, kind, value) )
  { p->ntests++;
  } else
  { p->exact = false;
    p->inexact = true;
  }
}

static bool
next_arg(hsel_walk *w, size_t n)
{ size_t a = w->arg[w->level] + n;

  if ( a > UINT16_MAX )
    return false;
  w->arg[w->level] = (uint16_t)a;
  return true;
}

static bool
enter_compound(hsel_walk *w, bool rlast)
{ if ( w->level+1 >= HSEL_MAX_NESTING )
    return false;
  w->level++;
  w->arg[w->level] = 0;
  w->rlast[w->level] = rlast;
  return true;
}

/* H_POP ends the compound at the current level and all compounds that
 * were entered through H_RFUNCTOR or H_RLIST as last argument of their
 * parent.
 */

static bool
pop_compound(hsel_walk *w)
{ bool r;

  do
  { if ( w->level == 0 )
      return false;
    r = w->rlast[w->level];
    w->level--;
  } while(r);

  return next_arg(w, 1);
}

/* head_pattern() derives the head pattern of `cl` from its code.  It
 * returns false if the clause cannot be handled (e.g., it is not a
 * normal clause).  If the walk must stop early, the remaining tests are
 * dropped and the pattern is not exact, which is safe.
 */

bool
head_pattern(Clause cl, hsel_pattern *p)
{ hsel_walk w;				/* large: do not clear */
  Code PC = cl->codes;
  size_t arity = cl->predicate->functor->arity;

  p->ntests    = 0;
  p->supported = true;
  p->exact     = true;
  p->inexact   = false;
  p->repeats   = 0;
  p->commits   = false;
  p->ssu       = !!ison(cl, CLAUSE_SSU_FLAGS);
  w.pattern    = p;
  w.level      = 0;
  w.nslots     = 0;
  w.arg[0]     = 0;
  w.rlast[0]   = false;

  for(;;)
  { code op = fetchop(PC);
    Code nextPC = stepPC(PC);

    switch(op)
    { case H_ATOM:
	add_test(&w, HT_CONST, code2atom(PC[1]));
	goto next;
      case H_NIL:
	add_test(&w, HT_CONST, ATOM_nil);
	goto next;
      case H_SMALLINT:
	add_test(&w, HT_CONST, consInt((scode)PC[1]));
	goto next;
#if CODES_PER_WORD > 1
      case H_SMALLINTW:
      { word m;
	code_get_word(PC+1, &m);
	add_test(&w, HT_CONST, consInt(m));
	goto next;
      }
#endif
      case H_PTRINT:
      case H_FLOAT:
      case H_MPZ:
      case H_MPQ:
      case H_STRING:
	p->exact = false;
	p->inexact = true;
	goto next;
      case H_VAR:			/* repeated variable */
	p->exact = false;
	if ( w.arg[0] < 64 )
	  p->repeats |= (uint64_t)1 << w.arg[0];
	else
	  p->inexact = true;
	goto next;
      case H_FIRSTVAR:
	add_slot(&w, VARNUM(PC[1]), -1);
	goto next;
      case H_VOID:
      next:
	if ( !next_arg(&w, 1) )
	  goto stop;
	break;
      case H_VOID_N:
	if ( !next_arg(&w, (size_t)PC[1]) )
	  goto stop;
	break;
      case H_LIST_FF:			/* [_|_] with two fresh variables */
	add_test(&w, HT_FUNCTOR, FUNCTOR_dot2);
	add_slot(&w, VARNUM(PC[1]), 0);
	add_slot(&w, VARNUM(PC[2]), 1);
	goto next;
      case H_FUNCTOR:
	add_test(&w, HT_FUNCTOR, code2functor(PC[1]));
	if ( !enter_compound(&w, false) )
	  goto stop;
	break;
      case H_LIST:
	add_test(&w, HT_FUNCTOR, FUNCTOR_dot2);
	if ( !enter_compound(&w, false) )
	  goto stop;
	break;
      case H_RFUNCTOR:
	add_test(&w, HT_FUNCTOR, code2functor(PC[1]));
	if ( !enter_compound(&w, true) )
	  goto stop;
	break;
      case H_RLIST:
	add_test(&w, HT_FUNCTOR, FUNCTOR_dot2);
	if ( !enter_compound(&w, true) )
	  goto stop;
	break;
      case H_POP:
	if ( !pop_compound(&w) )
	  goto stop;
	break;
      case I_NOP:
      case I_CHP:
	break;
      case I_ENTER:
	scan_guards(&w, nextPC, arity);
	return true;
      case I_EXIT:
      case I_EXITFACT:
	return true;
      case I_SSU_COMMIT:		/* Head => Body */
	p->commits = true;
	return true;
      case I_SSU_CHOICE:		/* Head, Guard => Body */
	scan_guards(&w, nextPC, arity);	/* commits at the I_CUT */
	return true;
      default:				/* tries, catch/reset wrappers, ... */
	p->supported = false;
	return false;
    }
    PC = nextPC;
  }

stop:
  p->exact = false;
  p->inexact = true;
  return true;
}


		 /*******************************
		 *	   DECISION TREE	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
hselSupervisor() compiles the head patterns of a static predicate into a
decision tree of S_HSEL_* instructions.  The tree is built top-down from
an agenda of nodes.  A node holds the candidate clauses and the paths
that are already tested on the way to it.  A node becomes a switch on
the path that most candidates test, or a leaf if at most one candidate
is left, no path can be tested, or the budget is used up.  A leaf may
hold too many candidates, never too few.

The code block holds the instructions, I_EXIT and the switch tables.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define HSEL_MAX_KNOWN	 (HSEL_MAX_DEPTH*HSEL_MAX_TESTS)
#define HSEL_MAX_SWITCHES(n) (4*(n)+8)

typedef struct hsel_known
{ code		path;			/* tested path */
  bool		open;			/* compound: sub-arguments testable */
  bool		var;			/* unbound: matches anything */
  bool		attvar;			/* attributed: binding may fail */
} hsel_known;

#define HSEL_MAX_PATCH	 16		/* slots per node; more: copy */
#define HSEL_MAX_FACTS	 8		/* comparisons tested on the way */

/* A fact is the outcome of S_HSEL_CMP_VI or S_HSEL_CMP_VV on the way to
 * a node: the comparison of the subterm at `p1` with `arg`, a small
 * integer or the subterm at path `arg`.  `ord` holds the orderings that
 * are still possible, or is 0 if the subterms are not both small
 * integers.
 */

typedef struct hsel_fact
{ code		p1;
  word		arg;
  uint8_t	kind;			/* HT_ACMP_VI or HT_ACMP_VV */
  uint8_t	ord;			/* HSEL_ORD_*; 0: not compared */
} hsel_fact;

typedef struct hsel_node
{ uint64_t	cand;			/* candidate clauses */
  unsigned int	nfacts;
  hsel_fact	facts[HSEL_MAX_FACTS];
  unsigned int	nknown;
  unsigned int	nunbound;		/* known[] that are unbound */
  bool		leaf;			/* do not switch below */
  size_t	patch[HSEL_MAX_PATCH];	/* table slots to point here */
  unsigned int	npatch;
  size_t	from;			/* switch the slots belong to */
  hsel_known	known[HSEL_MAX_KNOWN];	/* must be last: see copy_node() */
} hsel_node;

typedef struct hsel_fixup
{ size_t	operand;		/* instruction operand */
  size_t	ipos;			/* switch instruction */
  size_t	tpos;			/* table position */
} hsel_fixup;

typedef struct hsel_compiler
{ Definition	def;
  size_t	nclauses;
  ClauseRef    *crefs;
  hsel_pattern *patterns;
  tmp_buffer	code;			/* instructions */
  tmp_buffer	table;			/* switch tables */
  tmp_buffer	fixups;			/* hsel_fixup */
  tmp_buffer	agenda;			/* hsel_node */
  tmp_buffer	leaves;			/* hsel_leaf: emitted leaves */
  tmp_buffer	waits;			/* hsel_fixup: S_HSEL_WAIT */
  unsigned int	switches;		/* # switches emitted */
  bool		overflow;		/* a target does not fit */
  unsigned int	rebuilds;		/* # times rebuilt for a new mode */
  uint64_t	bound;			/* arguments calls bind (learned) */
} hsel_compiler;

typedef struct hsel_leaf
{ uint64_t	cand;			/* clauses run by the leaf */
  bool		ssu;			/* S_SSU_TRUSTME */
  size_t	pos;			/* its position in code */
} hsel_leaf;

static code
test_path(const hsel_test *t)
{ code p = (code)t->depth;

  for(int i=0; i<t->depth; i++)
    p |= (code)t->path[i] << (2+HSEL_PATH_BITS*i);

  return p;
}

static code
parent_path(code path)
{ int depth = HSEL_PATH_DEPTH(path);
  code p = (code)(depth-1);

  for(int i=0; i<depth-1; i++)
    p |= (code)HSEL_PATH_ARG(path, i) << (2+HSEL_PATH_BITS*i);

  return p;
}

/* Copy a node.  Most of a node is unused space in known[], which we do
 * not copy.
 */

static inline void
copy_node(hsel_node *to, const hsel_node *from)
{ memcpy(to, from,
	 offsetof(hsel_node, known) + from->nknown*sizeof(hsel_known));
}

static const hsel_known *
known_path(const hsel_node *n, code path)
{ for(unsigned int i=0; i<n->nknown; i++)
  { if ( n->known[i].path == path )
      return &n->known[i];
  }

  return NULL;
}

/* A test can be done at node `n` if its path is not yet tested and it
 * is an argument or the sub-argument of a compound that was tested.
 */

static bool
testable(const hsel_node *n, code path)
{ if ( known_path(n, path) )
    return false;
  if ( HSEL_PATH_DEPTH(path) == 1 )
    return true;

  const hsel_known *k = known_path(n, parent_path(path));
  return k && k->open;
}

/* An outcome of a switch for a bound subterm: a key of the table, or a
 * subterm of class `cls` whose key is not in the table.
 */

typedef struct hsel_outcome
{ bool		has_key;
  word		key;
  unsigned int	cls;			/* HSEL_C_* */
} hsel_outcome;

static unsigned int
key_class(word key)
{ if ( isFunctor(key) )
    return HSEL_C_COMPOUND;
  if ( isTaggedInt(key) )
    return HSEL_C_INT;
  return isTextAtom(key) ? HSEL_C_ATOM : HSEL_C_BLOB;
}

/* True if all tests of `p` at `path` accept the outcome.  Guard tests
 * on a bound subterm are decided by its class or key: head unification
 * cannot change these.
 */

static bool
accepts(const hsel_pattern *p, code path, const hsel_outcome *o)
{ for(unsigned int i=0; i<p->ntests; i++)
  { const hsel_test *t = &p->tests[i];
    bool ok;

    if ( t->code != path )
      continue;
    switch(t->kind)
    { case HT_CONST:
      case HT_FUNCTOR:
      case HT_EQ:
	ok = o->has_key && o->key == t->value;
	break;
      case HT_NEQ:
	ok = !(o->has_key && o->key == t->value);
	break;
      case HT_TYPE:
	ok = (t->value & o->cls) != 0;
	break;
      case HT_ACMP_VI:			/* a small integer key decides */
	ok = ( !(o->has_key && isTaggedInt(o->key)) ||
	       (t->cmp & (1<<hsel_ord(valInt(o->key), valInt(t->value)))) );
	break;
      default:
	ok = true;
    }
    if ( !ok )
      return false;
  }

  return true;
}

/* Choose the path to switch on.  Among the testable paths that are
 * tested by at least half as many candidates as the best one, take the
 * shallowest, leftmost path.  This prefers the first argument, as
 * classical indexing does, over e.g. an output argument that more
 * clauses test but that is usually unbound.  Returns 0 if no path can
 * be tested.
 *
 * Only paths in arguments that calls were seen to bind are considered
 * (see arg_bound()).  `wait` is set to the other arguments that could
 * be tested.
 */

static bool
arg_bound(const hsel_compiler *c, code path)
{ size_t arg = HSEL_PATH_ARG(path, 0);

  return ( arg >= SIZEOF_CODE*8 ||	/* S_HSEL_WAIT cannot wait for it */
	   (c->bound & ((uint64_t)1<<arg)) );
}

static bool
path_before(code p1, code p2)
{ int d1 = HSEL_PATH_DEPTH(p1);
  int d2 = HSEL_PATH_DEPTH(p2);

  if ( d1 != d2 )
    return d1 < d2;
  for(int i=0; i<d1; i++)
  { if ( HSEL_PATH_ARG(p1, i) != HSEL_PATH_ARG(p2, i) )
      return HSEL_PATH_ARG(p1, i) < HSEL_PATH_ARG(p2, i);
  }

  return false;
}

static code
choose_path(const hsel_compiler *c, const hsel_node *n, uint64_t *wait)
{ code paths[HSEL_MAX_CLAUSES*HSEL_MAX_TESTS];
  unsigned int counts[HSEL_MAX_CLAUSES*HSEL_MAX_TESTS];
  unsigned int npaths = 0, max = 0;

  *wait = 0;

  for(size_t i=0; i<c->nclauses; i++)
  { if ( !(n->cand & ((uint64_t)1<<i)) )
      continue;
    const hsel_pattern *pi = &c->patterns[i];

    for(unsigned int t=0; t<pi->ntests; t++)
    { code path = pi->tests[t].code;
      unsigned int k;

      if ( HT_IS_ACMP(pi->tests[t].kind) || /* see choose_cmp() */
	   pi->tests[t].dup || !testable(n, path) )
	continue;
      if ( !arg_bound(c, path) )
      { *wait |= (uint64_t)1 << HSEL_PATH_ARG(path, 0);
	continue;
      }
      for(k=0; k<npaths; k++)
      { if ( paths[k] == path )
	  break;
      }
      if ( k == npaths )
      { paths[npaths] = path;
	counts[npaths++] = 0;
      }
      if ( ++counts[k] > max )
	max = counts[k];
    }
  }

  code best = 0;
  for(unsigned int k=0; k<npaths; k++)
  { if ( 2*counts[k] >= max && (!best || path_before(paths[k], best)) )
      best = paths[k];
  }

  return best;
}

/* clause_status() decides at a leaf whether a candidate certainly runs
 * its body, certainly fails before it, or may do either.
 *
 * The head certainly unifies if its pattern is exact and each head test
 * passed: the subterm had the tested value, or the subterm or one of its
 * ancestors was unbound.  At most one test may pass through an unbound
 * subterm: the call may share a variable between two such subterms, as
 * p(X,X) does against the head p(a,b).  An attributed variable on the
 * way may refuse the binding.
 *
 * Guard tests on bound subterms were decided by the switches.  A guard on
 * an unbound subterm is only decided if the head binds no variable of
 * the call: otherwise the binding may reach the subterm through a shared
 * variable.
 *
 * A repeated variable in an argument the call leaves unbound is written
 * into the binding, which cannot fail.  Unless the occurs check is on:
 * then the binding fails if the variable's value contains the unbound
 * argument.  Such a head is HSEL_CERTAIN_NOOC.
 *
 * A clause of a single sided unification (SSU) predicate fails at its
 * commit if the head binds a variable of the call (see I_SSU_COMMIT).
 * It is excluded if a head test passes through a subterm the call left
 * unbound, and the repeated variables of its head never certainly unify.
 */

typedef enum
{ HSEL_MAYBE,
  HSEL_CERTAIN,
  HSEL_CERTAIN_NOOC,			/* certain if occurs_check=false */
  HSEL_EXCLUDED
} hsel_status;

/* True if each argument holding a repeated variable of `p` is unbound at
 * `n`.
 */

static bool
repeats_unbound(const hsel_node *n, const hsel_pattern *p)
{ uint64_t unbound = 0;

  if ( p->exact || p->inexact )
    return false;
  for(unsigned int i=0; i<n->nknown; i++)
  { const hsel_known *k = &n->known[i];

    if ( k->var && HSEL_PATH_DEPTH(k->path) == 1 &&
	 HSEL_PATH_ARG(k->path, 0) < 64 )
      unbound |= (uint64_t)1 << HSEL_PATH_ARG(k->path, 0);
  }

  return ( p->repeats & ~unbound ) == 0;
}

static const hsel_known *
known_prefix(const hsel_node *n, const hsel_test *t, int d)
{ code prefix = t->code;

  while( HSEL_PATH_DEPTH(prefix) > d )
    prefix = parent_path(prefix);

  return known_path(n, prefix);
}

/* True if a head test of `p` passes through a subterm that is unbound at
 * `n`: unifying the head binds it.
 */

static bool
ssu_binds(const hsel_node *n, const hsel_pattern *p)
{ for(unsigned int i=0; i<p->ntests; i++)
  { const hsel_test *t = &p->tests[i];

    if ( HT_IS_GUARD(t->kind) )
      continue;
    for(int d=1; d<=t->depth; d++)
    { const hsel_known *k = known_prefix(n, t, d);

      if ( !k )
	break;
      if ( k->var || k->attvar )
	return true;
    }
  }

  return false;
}

/* guard_outcome() decides an arithmetic guard from the facts of `n`.
 * The subterms it compares are bound small integers if a fact compared
 * them, so head unification cannot change them.  HSEL_G_DEAD means
 * that a fact found that they are not both small integers: testing the
 * guard again is useless.
 */

typedef enum
{ HSEL_G_UNKNOWN,
  HSEL_G_TRUE,
  HSEL_G_FALSE,
  HSEL_G_DEAD
} hsel_guard;

static int
swap_ord(int ord)
{ return ( (ord & HSEL_ORD_EQ) |
	   ((ord & HSEL_ORD_LT) ? HSEL_ORD_GT : 0) |
	   ((ord & HSEL_ORD_GT) ? HSEL_ORD_LT : 0) );
}

/* True if a fact proves that the subterm at `p` is a small integer */

static bool
proven_int(const hsel_node *n, code p)
{ for(unsigned int i=0; i<n->nfacts; i++)
  { const hsel_fact *f = &n->facts[i];

    if ( f->ord && ( f->p1 == p ||
		     (f->kind == HT_ACMP_VV && (code)f->arg == p) ) )
      return true;
  }

  return false;
}

/* The range of the small integer at `p` according to the facts that
 * compare it with a constant.
 */

static void
int_range(const hsel_node *n, code p, int64_t *lo, int64_t *hi)
{ *lo = INT64_MIN;
  *hi = INT64_MAX;

  for(unsigned int i=0; i<n->nfacts; i++)
  { const hsel_fact *f = &n->facts[i];

    if ( f->kind != HT_ACMP_VI || f->p1 != p || !f->ord )
      continue;
    int64_t c = valInt(f->arg);
    if ( !(f->ord & HSEL_ORD_LT) )
    { int64_t l = (f->ord & HSEL_ORD_EQ) ? c : c+1;
      if ( l > *lo ) *lo = l;
    }
    if ( !(f->ord & HSEL_ORD_GT) )
    { int64_t h = (f->ord & HSEL_ORD_EQ) ? c : c-1;
      if ( h < *hi ) *hi = h;
    }
  }
}

/* The possible orderings of a value in [lo1,hi1] and one in [lo2,hi2] */

static int
range_ord(int64_t lo1, int64_t hi1, int64_t lo2, int64_t hi2)
{ int ord = 0;

  if ( lo1 < hi2 )
    ord |= HSEL_ORD_LT;
  if ( (lo1 > lo2 ? lo1 : lo2) <= (hi1 < hi2 ? hi1 : hi2) )
    ord |= HSEL_ORD_EQ;
  if ( hi1 > lo2 )
    ord |= HSEL_ORD_GT;

  return ord;
}

static hsel_guard
cmp_outcome(const hsel_node *n, int kind, code p1, word arg, int cmp)
{ code p2 = ( kind == HT_ACMP_VV ? (code)arg : 0 );

  for(unsigned int i=0; i<n->nfacts; i++)
  { const hsel_fact *f = &n->facts[i];

    if ( f->ord )
      continue;
    if ( f->kind == HT_ACMP_VI )
    { if ( f->p1 == p1 || (p2 && f->p1 == p2) )
	return HSEL_G_DEAD;
    } else if ( p2 && ( (f->p1 == p1 && (code)f->arg == p2) ||
			(f->p1 == p2 && (code)f->arg == p1) ) )
    { return HSEL_G_DEAD;
    }
  }
  if ( !proven_int(n, p1) || (p2 && !proven_int(n, p2)) )
    return HSEL_G_UNKNOWN;

  int64_t lo1, hi1, lo2, hi2;
  int ord;

  int_range(n, p1, &lo1, &hi1);
  if ( p2 )
    int_range(n, p2, &lo2, &hi2);
  else
    lo2 = hi2 = valInt(arg);
  ord = range_ord(lo1, hi1, lo2, hi2);

  for(unsigned int i=0; i<n->nfacts; i++)
  { const hsel_fact *f = &n->facts[i];

    if ( f->kind != kind )
      continue;
    if ( f->p1 == p1 && f->arg == arg )
      ord &= f->ord;
    else if ( p2 && f->p1 == p2 && (code)f->arg == p1 )
      ord &= swap_ord(f->ord);
  }

  if ( !(ord & ~cmp) )
    return HSEL_G_TRUE;
  if ( !(ord & cmp) )
    return HSEL_G_FALSE;
  return HSEL_G_UNKNOWN;
}

static hsel_guard
guard_outcome(const hsel_node *n, const hsel_test *t)
{ return cmp_outcome(n, t->kind, test_path(t), t->value, t->cmp);
}

static hsel_status
clause_status(const hsel_node *n, const hsel_pattern *p)
{ const hsel_known *var_used = NULL;
  unsigned int bindings = 0;		/* distinct unbound subterms bound */
  bool nooc = !p->exact && !p->ssu && repeats_unbound(n, p);
  bool head_known = p->exact || nooc;
  bool certain = true;

  if ( p->ssu && ssu_binds(n, p) )
    return HSEL_EXCLUDED;

  for(unsigned int i=0; i<p->ntests && head_known; i++)
  { const hsel_test *t = &p->tests[i];

    if ( HT_IS_GUARD(t->kind) )
      continue;
    for(int d=1; ; d++)
    { const hsel_known *k = known_prefix(n, t, d);

      if ( !k )
      { head_known = false;
	break;
      }
      if ( k->var || k->attvar )
      { if ( k->attvar )
	  certain = false;
	if ( var_used != k )
	{ var_used = k;
	  bindings++;
	}
	break;
      }
      if ( d == t->depth )
	break;
    }
  }
  if ( !head_known || bindings > 1 )
    certain = false;

  for(unsigned int i=0; i<p->ntests; i++)
  { const hsel_test *t = &p->tests[i];

    if ( !HT_IS_GUARD(t->kind) )
      continue;
    if ( HT_IS_ACMP(t->kind) )
    { hsel_guard g = guard_outcome(n, t);

      if ( g == HSEL_G_FALSE )
	return HSEL_EXCLUDED;
      if ( g != HSEL_G_TRUE )
	certain = false;
      continue;
    }
    if ( t->approx )
      certain = false;
    for(int d=1; ; d++)
    { const hsel_known *k = known_prefix(n, t, d);

      if ( !k )
      { certain = false;
	break;
      }
      if ( k->var || k->attvar )
      { if ( head_known && bindings == 0 )
	{ bool ok = ( t->kind == HT_TYPE ? (t->value & HSEL_C_UNBOUND) != 0
					 : t->kind == HT_NEQ );
	  if ( !ok )
	    return HSEL_EXCLUDED;
	} else
	{ certain = false;
	}
	break;
      }
      if ( d == t->depth )
	break;				/* passed in the switch */
    }
  }

  return !certain ? HSEL_MAYBE : nooc ? HSEL_CERTAIN_NOOC : HSEL_CERTAIN;
}

typedef enum
{ HSEL_K_VALUE,
  HSEL_K_VAR,
  HSEL_K_ATTVAR
} hsel_kind;

		 /*******************************
		 *	    TREE TABLE		*
		 *******************************/

/* The table of a tree starts with a header that S_HSEL_WAIT finds
 * through its record (see hselNewMode()):
 *
 *	Table header:  Rebuilds Bound
 *	Wait record:   Calls HeaderOffset
 */

#define HSEL_MAX_REBUILDS 8		/* rebuilds of a tree */

#define HSEL_HDR_REBUILDS 0
#define HSEL_HDR_BOUND	  1
#define HSEL_WAIT_CALLS	  0
#define HSEL_WAIT_HEADER  1

static size_t	emit(tmp_buffer *b, code c);
static size_t	emit_new_leaf(hsel_compiler *c, uint64_t cand, bool ssu);
static uint64_t	leaf_cand(const hsel_compiler *c, const hsel_node *n,
			  bool nooc);

static void
emit_header(hsel_compiler *c)
{ emit(&c->table, (code)c->rebuilds);
  emit(&c->table, (code)c->bound);
}

/* S_HSEL_WAIT ends in jumps to the next instruction on the way to the
 * leaf.  They are emitted before the leaf, so the leaf
 * of the root comes after them, and their jumps are set later by
 * set_jump(): `nth` counts the jump operands from the last one.
 */

static void
set_jump(hsel_compiler *c, size_t ipos, int nth, size_t target)
{ code *codes = baseBuffer(&c->code, code);
  size_t end = ipos + 1 + codeTable[decode(codes[ipos])].arguments;

  codes[end-1-nth] = (code)(scode)(target - end);
}

/* S_HSEL_WAIT only continues at its leaves if the arguments it waits
 * for are unbound: at the first if none is attributed, at the second
 * otherwise.  wait_unbound() adds this to `n`, so that its leaf may
 * trust a clause that binds them (for example to a term that repeats a
 * head variable) and drops the candidates that cannot run, such as
 * those whose guard requires them to be bound.  If `attvar`, they are
 * taken to be attributed: binding them may fail.
 */

static void
wait_unbound(const hsel_compiler *c, hsel_node *n, uint64_t args,
	     bool attvar)
{ for(uint64_t m = args; m && n->nknown < HSEL_MAX_KNOWN; m &= m-1)
  { hsel_known *k = &n->known[n->nknown++];

    k->path   = (code)1 | ((code)__builtin_ctzll(m) << 2);
    k->open   = false;
    k->var    = !attvar;
    k->attvar = attvar;
  }
  n->cand = leaf_cand(c, n, false);
}

/* emit_wait() emits S_HSEL_WAIT, waiting for calls that bind one of the
 * arguments in `args`, and returns its position.  Its record holds the
 * number of such calls.  If `trust` is a clause, it emits S_HSEL_WTRUST
 * instead, or S_HSEL_WTRUST_OC if `occurs`, which the caller must follow
 * with the leaf for occurs_check true.
 */

static size_t
emit_wait(hsel_compiler *c, uint64_t args, ClauseRef trust, bool occurs)
{ vmi op = ( !trust ? S_HSEL_WAIT :
	     occurs ? S_HSEL_WTRUST_OC : S_HSEL_WTRUST );
  size_t ipos = emit(&c->code, encode(op));
  emit(&c->code, (code)args);
  size_t operand = emit(&c->code, 0);
  if ( trust )
    emit(&c->code, ptr2code(trust));
  else
    emit(&c->code, 0);			/* set_jump(): unbound */
  emit(&c->code, 0);			/* set_jump(): attributed */
  size_t tpos = emit(&c->table, 0);	/* calls */
  emit(&c->table, (code)tpos);		/* the header is at 0 */

  hsel_fixup *f = allocFromBuffer(&c->waits, sizeof(*f));
  f->operand = operand;
  f->ipos    = ipos;
  f->tpos    = tpos;

  return ipos;
}

static hsel_node *
push_child(hsel_compiler *c, const hsel_node *parent, uint64_t cand,
	   code path, bool open, hsel_kind kind,
	   size_t from, const size_t *slots, unsigned int nslots)
{ hsel_node *n = allocFromBuffer(&c->agenda, sizeof(hsel_node));

  n->cand   = cand;
  n->leaf   = false;
  n->nfacts = parent->nfacts;
  memcpy(n->facts, parent->facts, parent->nfacts*sizeof(hsel_fact));
  n->nknown = parent->nknown;
  n->nunbound = parent->nunbound + (kind != HSEL_K_VALUE);
  memcpy(n->known, parent->known, parent->nknown*sizeof(hsel_known));
  n->known[n->nknown].path   = path;
  n->known[n->nknown].open   = open;
  n->known[n->nknown].var    = (kind == HSEL_K_VAR);
  n->known[n->nknown].attvar = (kind == HSEL_K_ATTVAR);
  n->nknown++;
  n->from     = from;
  n->npatch   = nslots;
  memcpy(n->patch, slots, nslots*sizeof(*slots));

  return n;
}

static size_t
emit(tmp_buffer *b, code c)
{ size_t pos = entriesBuffer(b, code);

  addBuffer(b, c, code);
  return pos;
}

/* leaf_cand() returns the clauses a leaf at `n` must run.  The others
 * cannot run below `n` either: they are excluded, or follow a clause
 * that certainly commits.  If `nooc`, a clause that certainly unifies
 * while occurs_check is false counts as certain.
 */

static uint64_t
leaf_cand(const hsel_compiler *c, const hsel_node *n, bool nooc)
{ uint64_t cand = 0;

  for(size_t i=0; i<c->nclauses; i++)
  { if ( !(n->cand & ((uint64_t)1<<i)) )
      continue;
    const hsel_pattern *p = &c->patterns[i];
    hsel_status st = clause_status(n, p);

    if ( st == HSEL_EXCLUDED )
      continue;
    cand |= (uint64_t)1<<i;
    if ( (st == HSEL_CERTAIN || (nooc && st == HSEL_CERTAIN_NOOC)) &&
	 p->commits )
      break;				/* the cut removes the others */
  }

  return cand;
}

/* emit_leaf() emits the leaf that runs `cand` and returns its position.
 * Equal leaves are emitted once.  If `ssu`, the leaf runs its single
 * clause with S_SSU_TRUSTME.
 */

static size_t
emit_leaf(hsel_compiler *c, uint64_t cand, bool ssu)
{ hsel_leaf *l = baseBuffer(&c->leaves, hsel_leaf);
  size_t nleaves = entriesBuffer(&c->leaves, hsel_leaf);

  for(size_t i=0; i<nleaves; i++)
  { if ( l[i].cand == cand && l[i].ssu == ssu )
      return l[i].pos;
  }

  return emit_new_leaf(c, cand, ssu);
}

/* emit_new_leaf() emits the leaf that runs `cand` here */

static size_t
emit_new_leaf(hsel_compiler *c, uint64_t cand, bool ssu)
{ size_t pos = entriesBuffer(&c->code, code);
  hsel_leaf *nl = allocFromBuffer(&c->leaves, sizeof(*nl));
  nl->cand = cand;
  nl->ssu  = ssu;
  nl->pos  = pos;

  if ( !cand )
  { emit(&c->code, encode(S_HSEL_FAIL));
  } else
  { int first = __builtin_ctzll(cand);
    uint64_t rest = cand & (cand-1);

    if ( !rest )
    { emit(&c->code, encode(ssu ? S_SSU_TRUSTME : S_TRUSTME));
      emit(&c->code, ptr2code(c->crefs[first]));
    } else
    { int second = __builtin_ctzll(rest);
      uint64_t more = (rest & (rest-1)) >> (second+1);
      uint64_t all = ((uint64_t)1 << (c->nclauses-second-1)) - 1;

      if ( more && more == all )	/* all later clauses */
      { emit(&c->code, encode(S_HSEL_TRY_REST));
	emit(&c->code, ptr2code(c->crefs[first]));
	emit(&c->code, ptr2code(c->crefs[second]));
      } else
      { emit(&c->code, encode(S_HSEL_TRY));
	emit(&c->code, ptr2code(c->crefs[first]));
	emit(&c->code, ptr2code(c->crefs[second]));
	emit(&c->code, (code)more);	/* < HSEL_MAX_CLAUSES-2 bits */
      }
    }
  }

  return pos;
}

/* emit_occurs() emits S_HSEL_OCCURS, continuing at the leaf `nooc` if
 * occurs_check is false and at `oc` otherwise.
 */

static size_t
emit_occurs(hsel_compiler *c, size_t nooc, size_t oc)
{ size_t ipos = emit(&c->code, encode(S_HSEL_OCCURS));

  emit(&c->code, (code)(scode)(nooc - (ipos+3)));
  emit(&c->code, (code)(scode)(oc   - (ipos+3)));

  return ipos;
}

/* ssu_certain() is true if the leaf at `n` runs a single SSU clause
 * that certainly matches and commits.  Such a clause need not start
 * with the choicepoint of I_CHP: I_SSU_COMMIT cannot fail and there is
 * no other clause to try.
 */

static bool
ssu_certain(const hsel_compiler *c, const hsel_node *n)
{ uint64_t cand = n->cand;

  if ( !cand || (cand & (cand-1)) )
    return false;

  int i = __builtin_ctzll(cand);
  const hsel_pattern *p = &c->patterns[i];

  return ( p->ssu && p->commits && clause_status(n, p) == HSEL_CERTAIN &&
	   decode(c->crefs[i]->value.clause->codes[0]) == I_CHP );
}

/* emit_node_leaf() emits the leaf for `n` and returns its position */

static size_t
emit_node_leaf(hsel_compiler *c, const hsel_node *n)
{ uint64_t nooc = leaf_cand(c, n, true);

  if ( nooc != n->cand )
    return emit_occurs(c, emit_leaf(c, nooc, false),
			  emit_leaf(c, n->cand, false));
  else
    return emit_leaf(c, n->cand, ssu_certain(c, n));
}

/* Find a multiplier that maps all `n` keys to different slots of a
 * table of 2^bits entries.
 */

static bool
perfect_hash(const word *keys, unsigned int n, unsigned int bits,
	     uint64_t *multp)
{ uint64_t mult = 0x9e3779b97f4a7c15ULL;	/* golden ratio */
  unsigned int shift = 64-bits;
  uint64_t used[4];				/* bits <= 8 */

  for(int attempt=0; attempt<64; attempt++)
  { bool ok = true;

    memset(used, 0, sizeof(used));
    for(unsigned int i=0; i<n; i++)
    { size_t s = hselSlot(mult, shift, keys[i]);

      if ( used[s/64] & ((uint64_t)1<<(s%64)) )
      { ok = false;
	break;
      }
      used[s/64] |= (uint64_t)1<<(s%64);
    }
    if ( ok )
    { *multp = mult;
      return true;
    }
    mult = mult*6364136223846793005ULL + 1442695040888963407ULL;
    mult |= 1;
  }

  return false;
}

/* Emit the table of a switch on `keys`.  Small tables are searched
 * linearly, larger ones use a perfect hash.  `slots` is filled with the
 * position of the target of each key.  Returns the table position.
 */

static size_t
emit_table(hsel_compiler *c, const word *keys, size_t nkeys, size_t *slots)
{ unsigned int bits = 0;
  uint64_t mult = 0;

  if ( nkeys > HSEL_HASH_MIN )
  { for(bits=1; ((size_t)1<<bits) < 2*nkeys; bits++)
      ;
    for(; bits <= 8; bits++)
    { if ( perfect_hash(keys, (unsigned int)nkeys, bits, &mult) )
	break;
    }
    if ( bits > 8 )
      bits = 0;				/* no perfect hash: linear */
  }

  size_t tpos = emit(&c->table, bits ? HSEL_HASHED : (code)nkeys);
  emit(&c->table, 0);			/* HSEL_TAB_VAR */
  emit(&c->table, 0);			/* HSEL_TAB_ATTVAR */
  for(int i=0; i<HSEL_NCLASSES; i++)
    emit(&c->table, 0);			/* HSEL_TAB_CLASS */

  if ( bits )
  { size_t nslots = (size_t)1<<bits;
    unsigned int shift = 64-bits;

    emit(&c->table, (code)shift);
    for(size_t i=0; i<CODES_PER_WORD; i++)
      emit(&c->table, 0);
    memcpy(baseBuffer(&c->table, code)+tpos+HSEL_TAB_MULT, &mult,
	   sizeof(mult));
    for(size_t i=0; i<2*nslots; i++)
      emit(&c->table, 0);
    for(size_t k=0; k<nkeys; k++)
    { size_t s = tpos + HSEL_TAB_SLOTS + 2*hselSlot(mult, shift, keys[k]);

      baseBuffer(&c->table, code)[s] = hselCodeKey(keys[k]);
      slots[k] = s+1;
    }
  } else
  { for(size_t k=0; k<nkeys; k++)
    { emit(&c->table, hselCodeKey(keys[k]));
      slots[k] = emit(&c->table, 0);
    }
  }

  return tpos;
}

/* next_node() removes the node that gets the switch budget first: the
 * one with the fewest unbound arguments on its way, then the shallowest, then the oldest.  Calls usually bind
 * the arguments the clauses test, so the bound cases come first,
 * breadth first.
 */

static bool
node_before(const hsel_node *a, const hsel_node *b)
{ if ( a->nunbound != b->nunbound )
    return a->nunbound < b->nunbound;
  return a->nknown < b->nknown;
}

static void
next_node(tmp_buffer *agenda, hsel_node *node)
{ hsel_node *nodes = baseBuffer(agenda, hsel_node);
  size_t n = entriesBuffer(agenda, hsel_node);
  size_t best = 0;

  for(size_t i=1; i<n; i++)
  { if ( node_before(&nodes[i], &nodes[best]) )
      best = i;
  }
  copy_node(node, &nodes[best]);
  for(size_t i=best+1; i<n; i++)
    copy_node(&nodes[i-1], &nodes[i]);
  seekBuffer(agenda, n-1, hsel_node);
}

/* Children of a switch with the same candidates (and openness) share
 * their subtree, up to HSEL_MAX_PATCH table slots.
 */

typedef struct hsel_child
{ uint64_t	cand;
  bool		open;
  unsigned int	nslots;
  size_t	slots[HSEL_MAX_PATCH];
} hsel_child;

static void
add_child(hsel_child *children, unsigned int *nchildren,
	  uint64_t cand, bool open, size_t slot)
{ for(unsigned int i=0; i<*nchildren; i++)
  { hsel_child *ch = &children[i];

    if ( ch->cand == cand && ch->open == open &&
	 ch->nslots < HSEL_MAX_PATCH )
    { ch->slots[ch->nslots++] = slot;
      return;
    }
  }

  hsel_child *ch = &children[(*nchildren)++];
  ch->cand = cand;
  ch->open = open;
  ch->nslots = 1;
  ch->slots[0] = slot;
}

static uint64_t
accepting(const hsel_compiler *c, const hsel_node *n, code path,
	  const hsel_outcome *o)
{ uint64_t cand = 0;

  for(size_t i=0; i<c->nclauses; i++)
  { if ( (n->cand & ((uint64_t)1<<i)) &&
	 accepts(&c->patterns[i], path, o) )
      cand |= (uint64_t)1<<i;
  }

  return cand;
}

/* A patch slot is a table entry, or one half of an operand of
 * S_HSEL_KEY in the code.
 */

#define HSEL_PATCH_CODE	((size_t)1<<(sizeof(size_t)*8-1))
#define HSEL_PATCH_HI	((size_t)1<<(sizeof(size_t)*8-2))

static void
patch_slot(hsel_compiler *c, size_t slot, scode target)
{ if ( (slot & HSEL_PATCH_CODE) )
  { code *op = &baseBuffer(&c->code, code)[slot & ~(HSEL_PATCH_CODE|HSEL_PATCH_HI)];

    if ( !HSEL_PAIR_FITS(target) )
      c->overflow = true;
    else if ( (slot & HSEL_PATCH_HI) )
      *op = HSEL_PAIR(HSEL_PAIR_LO(*op), target);
    else
      *op = HSEL_PAIR(target, HSEL_PAIR_HI(*op));
  } else
  { baseBuffer(&c->table, code)[slot] = (code)target;
  }
}

/* Push the children of a switch.  The unbound and attributed cases only
 * differ if a clause may commit.  Otherwise they share their subtree.
 * Calls rarely pass an attributed variable, so its case is a leaf.  So
 * is the unbound case of an argument that mode/1 declares bound (+):
 * the declaration is not enforced, but such calls should be rare.
 */

static void
push_children(hsel_compiler *c, const hsel_node *n, code path, size_t ipos,
	      hsel_child *children, unsigned int nchildren,
	      size_t var_slot, size_t attvar_slot)
{ for(unsigned int i=0; i<nchildren; i++)
    push_child(c, n, children[i].cand, path, children[i].open, HSEL_K_VALUE,
	       ipos, children[i].slots, children[i].nslots);

  bool commits = false;
  for(size_t i=0; i<c->nclauses; i++)
  { if ( (n->cand & ((uint64_t)1<<i)) && c->patterns[i].commits )
      commits = true;
  }
  size_t vslots[2] = { var_slot, attvar_slot };
  bool bound = ( HSEL_PATH_DEPTH(path) == 1 &&
		 mode_arg_is_bound(c->def, HSEL_PATH_ARG(path, 0)) );
  hsel_node *child;
  if ( commits )
  { child = push_child(c, n, n->cand, path, false, HSEL_K_ATTVAR, ipos,
		       vslots+1, 1);
    child->leaf = true;
    child = push_child(c, n, n->cand, path, false, HSEL_K_VAR, ipos,
		       vslots, 1);
  } else
  { child = push_child(c, n, n->cand, path, false, HSEL_K_VAR, ipos,
		       vslots, 2);
  }
  child->leaf = bound;
}

/* emit_key() emits S_HSEL_KEY for a switch on at most one key whose
 * bound classes all lead to `other`.
 */

static void
emit_key(hsel_compiler *c, const hsel_node *n, code path,
	 const word *keys, size_t nkeys, uint64_t other)
{ code ckey = nkeys ? hselCodeKey(keys[0]) : 0;
  vmi op = S_HSEL_KEY;

  if ( ckey )
  { static const vmi ops[HSEL_MAX_DEPTH][2] =
      { { S_HSEL_KEY1C, S_HSEL_KEY1F },
	{ S_HSEL_KEY2C, S_HSEL_KEY2F },
	{ S_HSEL_KEY3C, S_HSEL_KEY3F }
      };
    op = ops[HSEL_PATH_DEPTH(path)-1][isFunctor(keys[0]) ? 1 : 0];
  }

  size_t ipos = emit(&c->code, encode(op));
  emit(&c->code, path);
  emit(&c->code, ckey);
  size_t unbound = emit(&c->code, 0);
  size_t bound   = emit(&c->code, 0);
  hsel_child children[2];
  unsigned int nchildren = 0;

  c->switches++;
  if ( nkeys )
  { hsel_outcome o = { .has_key = true, .key = keys[0],
		       .cls = key_class(keys[0]) };

    add_child(children, &nchildren, accepting(c, n, path, &o),
	      isFunctor(keys[0]), HSEL_PATCH_CODE|bound);
  } else
  { add_child(children, &nchildren, other, false, HSEL_PATCH_CODE|bound);
  }
  add_child(children, &nchildren, other, false,
	    HSEL_PATCH_CODE|HSEL_PATCH_HI|bound);
  push_children(c, n, path, ipos, children, nchildren,
		HSEL_PATCH_CODE|unbound, HSEL_PATCH_CODE|HSEL_PATCH_HI|unbound);
}

static void
emit_switch(hsel_compiler *c, const hsel_node *n, code path)
{ word keys[HSEL_MAX_CLAUSES*HSEL_MAX_TESTS];
  size_t nkeys = 0;

  for(size_t i=0; i<c->nclauses; i++)
  { if ( !(n->cand & ((uint64_t)1<<i)) )
      continue;
    const hsel_pattern *p = &c->patterns[i];

    for(unsigned int t=0; t<p->ntests; t++)
    { const hsel_test *tst = &p->tests[t];
      size_t k;

      if ( tst->code != path || tst->kind == HT_TYPE ||
	   HT_IS_ACMP(tst->kind) )
	continue;
      for(k=0; k<nkeys; k++)
      { if ( keys[k] == tst->value )
	  break;
      }
      if ( k == nkeys )
	keys[nkeys++] = tst->value;
    }
  }

  uint64_t classes[HSEL_NCLASSES];
  bool one_class = true;
  for(int cls=0; cls<HSEL_NCLASSES; cls++)
  { hsel_outcome o = { .has_key = false, .cls = HSEL_C_ATOM<<cls };

    classes[cls] = accepting(c, n, path, &o);
    if ( classes[cls] != classes[0] )
      one_class = false;
  }

  if ( nkeys <= 1 && one_class )
  { emit_key(c, n, path, keys, nkeys, classes[0]);
    return;
  }

  size_t ipos = emit(&c->code, encode(S_HSEL_SWITCH));
  emit(&c->code, path);
  size_t operand = emit(&c->code, 0);
  size_t slots[HSEL_MAX_CLAUSES*HSEL_MAX_TESTS];
  size_t tpos = emit_table(c, keys, nkeys, slots);

  hsel_fixup *f = allocFromBuffer(&c->fixups, sizeof(*f));
  f->operand = operand;
  f->ipos    = ipos;
  f->tpos    = tpos;
  c->switches++;

  hsel_child *children = malloc((nkeys+HSEL_NCLASSES)*sizeof(*children));
  unsigned int nchildren = 0;
  if ( !children )
    outOfCore();

  for(size_t k=0; k<nkeys; k++)
  { hsel_outcome o = { .has_key = true, .key = keys[k],
		       .cls = key_class(keys[k]) };

    add_child(children, &nchildren, accepting(c, n, path, &o),
	      isFunctor(keys[k]), slots[k]);
  }
  for(int cls=0; cls<HSEL_NCLASSES; cls++)
    add_child(children, &nchildren, classes[cls], false,
	      tpos+HSEL_TAB_CLASS+cls);

  push_children(c, n, path, ipos, children, nchildren,
		tpos+HSEL_TAB_VAR, tpos+HSEL_TAB_ATTVAR);
  free(children);
}

/* choose_cmp() chooses an arithmetic guard to test if no path can be
 * switched on: the first guard of the candidates that the facts of `n`
 * do not decide.  Its subterms must be reachable: an argument that
 * calls bind (see arg_bound()), or a sub-argument of a compound that was
 * switched on and is not known to be unbound.
 */

static bool
cmp_reachable(const hsel_compiler *c, const hsel_node *n, code path,
	      uint64_t *wait)
{ const hsel_known *k = known_path(n, path);

  if ( k && (k->var || k->attvar) )
    return false;
  if ( HSEL_PATH_DEPTH(path) == 1 )
  { if ( !arg_bound(c, path) )
    { *wait |= (uint64_t)1 << HSEL_PATH_ARG(path, 0);
      return false;
    }
    return true;
  }

  k = known_path(n, parent_path(path));
  return k && k->open;
}

/* next_cmp() returns the next guard after test `*ti` of clause `*ci`
 * that a comparison at `n` can test, or NULL.  Start with *ci = 0 and
 * *ti = 0.
 */

static const hsel_test *
next_cmp(const hsel_compiler *c, const hsel_node *n, uint64_t *wait,
	 size_t *ci, unsigned int *ti)
{ if ( n->nfacts >= HSEL_MAX_FACTS )
    return NULL;

  for(; *ci<c->nclauses; (*ci)++, *ti = 0)
  { if ( !(n->cand & ((uint64_t)1<<*ci)) )
      continue;
    const hsel_pattern *p = &c->patterns[*ci];

    while( *ti < p->ntests )
    { const hsel_test *tst = &p->tests[(*ti)++];

      if ( !HT_IS_ACMP(tst->kind) ||
	   guard_outcome(n, tst) != HSEL_G_UNKNOWN )
	continue;
      bool r1 = cmp_reachable(c, n, test_path(tst), wait);
      bool r2 = ( tst->kind == HT_ACMP_VI ||
		  cmp_reachable(c, n, (code)tst->value, wait) );
      if ( r1 && r2 )
	return tst;
    }
  }

  return NULL;
}

static void
add_fact(hsel_node *n, const hsel_test *t, int ord)
{ hsel_fact *f = &n->facts[n->nfacts++];

  f->p1   = test_path(t);
  f->arg  = t->value;
  f->kind = t->kind;
  f->ord  = (uint8_t)ord;
}

static void
push_branches(tmp_buffer *agenda, const hsel_node *n, const hsel_test *t)
{ for(int b=0; b<2; b++)
  { hsel_node *child = allocFromBuffer(agenda, sizeof(hsel_node));

    copy_node(child, n);
    add_fact(child, t, b == 0 ? t->cmp : HSEL_ORD_ALL & ~t->cmp);
  }
}

/* A comparison pays if both its outcomes for small integers exclude a
 * clause, and one of them, possibly after more comparisons, leaves at
 * most one clause: no choicepoint.  An outcome that excludes nothing
 * only adds the test, and is often the common one: the end of a loop
 * (`Y < X`) or a depth limit (`D > 0`) excludes a clause in the rare
 * outcome only.
 *
 * Outcomes are judged as their leaves will be: the arguments calls were
 * not seen to bind are unbound (see wait_unbound()) and occurs_check is
 * false.  Then a clause such as qsort's partition([X|L],Y,[X|L1],L2) :-
 * X =< Y, ! certainly commits.  The search is bounded by
 * HSEL_CMP_LOOKAHEAD nodes.
 */

static uint64_t
outcome_cand(const hsel_compiler *c, const hsel_node *n)
{ hsel_node tmp;
  size_t arity = c->def->functor->arity;
  uint64_t args = ( arity >= 64 ? ~(uint64_t)0 : ((uint64_t)1<<arity)-1 );
  uint64_t unbound = args & ~c->bound;

  copy_node(&tmp, n);
  if ( unbound )
    wait_unbound(c, &tmp, unbound, false);
  return leaf_cand(c, &tmp, true);
}

#define HSEL_CMP_LOOKAHEAD 64

static bool
cmp_pays(const hsel_compiler *c, const hsel_node *n, const hsel_test *t)
{ tmp_buffer agenda;
  bool pays = false;
  unsigned int budget = HSEL_CMP_LOOKAHEAD;
  uint64_t cand = leaf_cand(c, n, false);
  hsel_node node;

  initBuffer(&agenda);
  push_branches(&agenda, n, t);
  cand = outcome_cand(c, n);
  for(int b=0; b<2; b++)
  { if ( outcome_cand(c, &baseBuffer(&agenda, hsel_node)[b]) == cand )
    { discardBuffer(&agenda);
      return false;
    }
  }
  while( !isEmptyBuffer(&agenda) && budget-- > 0 )
  { size_t nn = entriesBuffer(&agenda, hsel_node);

    copy_node(&node, &baseBuffer(&agenda, hsel_node)[nn-1]);
    seekBuffer(&agenda, nn-1, hsel_node);
    uint64_t oc = outcome_cand(c, &node);
    if ( !(oc & (oc-1)) )
    { pays = true;
      break;
    }
    node.cand = leaf_cand(c, &node, false);

    uint64_t wait = 0;
    size_t ci = 0;
    unsigned int ti = 0;
    const hsel_test *t2;
    while( (t2=next_cmp(c, &node, &wait, &ci, &ti)) )
      push_branches(&agenda, &node, t2);
  }
  discardBuffer(&agenda);

  return pays;
}

/* choose_cmp() returns the first guard that pays (see cmp_pays()) */

static const hsel_test *
choose_cmp(const hsel_compiler *c, const hsel_node *n, uint64_t *wait)
{ size_t ci = 0;
  unsigned int ti = 0;
  const hsel_test *t;

  while( (t=next_cmp(c, n, wait, &ci, &ti)) )
  { if ( cmp_pays(c, n, t) )
      return t;
  }

  return NULL;
}

static void
push_cmp_child(hsel_compiler *c, const hsel_node *parent,
	       const hsel_test *t, int ord, size_t from,
	       const size_t *slots, unsigned int nslots)
{ hsel_node *n = allocFromBuffer(&c->agenda, sizeof(hsel_node));

  copy_node(n, parent);
  n->leaf   = false;
  n->from   = from;
  n->npatch = nslots;
  memcpy(n->patch, slots, nslots*sizeof(*slots));
  add_fact(n, t, ord);
}

/* emit_cmp() emits S_HSEL_CMP_VI(Path, Int, Ord, True/False, Other) or
 * S_HSEL_CMP_VV(Path, Path2, Ord, True/False, Other) for the guard `t`.
 * The targets True and False are taken if both subterms are small
 * integers whose ordering is or is not in Ord, Other otherwise.  If
 * facts prove that both are small integers, Other cannot be reached and
 * shares the subtree of False.
 */

static void
emit_cmp(hsel_compiler *c, const hsel_node *n, const hsel_test *t)
{ bool vv = ( t->kind == HT_ACMP_VV );
  size_t ipos = emit(&c->code, encode(vv ? S_HSEL_CMP_VV : S_HSEL_CMP_VI));

  emit(&c->code, test_path(t));
  emit(&c->code, vv ? (code)t->value : (code)(scode)valInt(t->value));
  emit(&c->code, (code)t->cmp);
  size_t tf    = emit(&c->code, 0);
  size_t other = emit(&c->code, 0);
  c->switches++;

  bool proven = ( proven_int(n, test_path(t)) &&
		  (!vv || proven_int(n, (code)t->value)) );
  size_t slots[2] = { HSEL_PATCH_CODE|HSEL_PATCH_HI|tf,
		      HSEL_PATCH_CODE|other };

  push_cmp_child(c, n, t, t->cmp, ipos,
		 (size_t[]){HSEL_PATCH_CODE|tf}, 1);
  push_cmp_child(c, n, t, HSEL_ORD_ALL & ~t->cmp, ipos, slots,
		 proven ? 2 : 1);
  if ( !proven )
    push_cmp_child(c, n, t, 0, ipos, slots+1, 1);
}

/* Drop the tests on arguments that mode/1 declares unbound: these may
 * not be used for clause selection.
 */

static void
drop_moded_tests(Definition def, hsel_pattern *p)
{ unsigned int to = 0;

  for(unsigned int i=0; i<p->ntests; i++)
  { if ( mode_arg_is_unbound(def, p->tests[i].path[0]) ||
	 ( p->tests[i].kind == HT_ACMP_VV &&
	   mode_arg_is_unbound(def,
			       HSEL_PATH_ARG((code)p->tests[i].value, 0)) ) )
    { p->exact = false;
      p->inexact = true;
    } else
      p->tests[to++] = p->tests[i];
  }
  p->ntests = to;
}

/* Set the encoded path of the tests and find those that test the same
 * path as an earlier test.
 */

static void
encode_paths(hsel_pattern *p)
{ for(unsigned int i=0; i<p->ntests; i++)
  { hsel_test *t = &p->tests[i];

    t->code = test_path(t);
    t->dup  = false;
    for(unsigned int j=0; j<i && !t->dup; j++)
    { if ( p->tests[j].code == t->code && !HT_IS_ACMP(p->tests[j].kind) )
	t->dup = true;
    }
  }
}

static bool
collect_clauses(hsel_compiler *c, Definition def)
{ size_t n = 0;

  for(ClauseRef cref = def->impl.clauses.first_clause; cref; cref = cref->next)
  { Clause cl = cref->value.clause;
    hsel_pattern *p = &c->patterns[n];

    if ( n == c->nclauses || ison(cl, CL_ERASED) ||
	 !head_pattern(cl, p) )
      return false;
    drop_moded_tests(def, p);
    encode_paths(p);
    c->crefs[n++] = cref;
  }

  return n == c->nclauses;
}

static bool
hsel_shape(Definition def)
{ size_t nclauses = def->impl.clauses.number_of_clauses;

  return ( nclauses >= 2 && nclauses <= HSEL_MAX_CLAUSES &&
	   isoff(def, P_DYNAMIC|P_FOREIGN) &&
	   def->functor->arity > 0 );
}

static bool
hsel_candidate(Definition def)
{ GET_LD

  return truePrologFlag(PLFLAG_HEAD_SELECTION) && hsel_shape(def);
}

/* The tree runs its clauses without checking that they are visible.
 * It may only be used while the definition is clean (see
 * is_clean_definition()), so its supervisor is reset when that changes:
 *
 *   - When a reload of `def` starts, startReconsultFile() resets it:
 *     the loading thread no longer sees the old clauses, but the tree
 *     would run them.  While reloading, the next call creates a
 *     supervisor without a tree.
 *   - hselDefinitionCleaned() is called when `def` may have become
 *     clean: its reload finished or its last erased clause was
 *     reclaimed.  Its supervisor may have been created while it was not
 *     clean; the next call creates one with a tree.
 *
 * Other changes of the clauses reset the supervisor already (see
 * removeClausesPredicate()).  The supervisor is replaced under
 * L_PREDICATE, as setDefaultSupervisor() does: these are also called by
 * the clause GC thread.
 *
 * MT: Caller holds neither L_PREDICATE nor LOCKDEF(def)
 */

static bool
isHselSupervisor(Code codes)
{ code op = fetchop(skipWrapperPrefix(codes));	/* S_SSU_DET, ... */

  return ( op == S_HSEL_SWITCH || isHselKeyOp(op) || op == S_HSEL_WAIT ||
	   op == S_HSEL_WTRUST || op == S_HSEL_WTRUST_OC ||
	   op == S_HSEL_CMP_VI || op == S_HSEL_CMP_VV );
}

static bool
may_have_tree(Definition def)
{ return ( isoff(def, P_LOCKED_SUPERVISOR) && hsel_shape(def) &&
	   def->codes != SUPERVISOR(virgin) );
}

static bool
needs_tree(Definition def)
{ GET_LD

  return ( truePrologFlag(PLFLAG_HEAD_SELECTION) && may_have_tree(def) &&
	   is_clean_definition(def) && !isHselSupervisor(def->codes) );
}

void
hselDefinitionCleaned(Definition def)
{ if ( needs_tree(def) )
  { PL_LOCK(L_PREDICATE);
    if ( needs_tree(def) )
      freeCodesDefinition(def, true);
    PL_UNLOCK(L_PREDICATE);
  }
}

static Code	hsel_build(Definition def, unsigned int rebuilds,
			   uint64_t bound);

/* hselSupervisor() builds the tree for the first call of `def`, whose
 * arguments are `argv`.  The tree only switches on the arguments this
 * call binds and the arguments mode/1 declares bound (+).  Its leaves
 * wait for calls that bind other arguments (see hselNewMode()).  Without
 * a call (`argv` is NULL), all arguments are taken as bound.  S_WRAP
 * does so: hsel_rebuild() cannot replace the supervisor of a wrapped
 * predicate.
 */

Code
hselSupervisor(Definition def, Word argv)
{ uint64_t bound = ~(uint64_t)0;

  if ( argv )
  { size_t arity = def->functor->arity;

    bound = 0;
    for(size_t i=0; i<arity && i<64; i++)
    { Word p = argv+i;

      deRef(p);
      if ( !canBind(*p) || mode_arg_is_bound(def, i) )
	bound |= (uint64_t)1<<i;
    }
  }

  return hsel_build(def, 0, bound);
}

static Code
hsel_build(Definition def, unsigned int rebuilds, uint64_t bound)
{ size_t nclauses = def->impl.clauses.number_of_clauses;

  if ( !hsel_candidate(def) || !is_clean_definition(def) )
    return NULL;

  hsel_compiler c = { .def = def, .nclauses = nclauses,
		      .rebuilds = rebuilds, .bound = bound };
  ClauseRef crefs[HSEL_MAX_CLAUSES];
  Code codes = NULL;

  c.crefs    = crefs;
  c.patterns = malloc(nclauses*sizeof(hsel_pattern));
  if ( !c.patterns )
    return NULL;
  initBuffer(&c.code);
  initBuffer(&c.table);
  initBuffer(&c.fixups);
  initBuffer(&c.agenda);
  initBuffer(&c.leaves);
  initBuffer(&c.waits);

  if ( !collect_clauses(&c, def) )
    goto out;
  emit_header(&c);

  hsel_node *root = allocFromBuffer(&c.agenda, sizeof(*root));
  root->cand   = (nclauses == 64 ? ~(uint64_t)0
			         : ((uint64_t)1<<nclauses)-1);
  root->nknown = 0;
  root->nfacts = 0;
  root->nunbound = 0;
  root->leaf = false;
  root->npatch = 0;
  root->from = 0;
  uint64_t wait;
  if ( !choose_path(&c, root, &wait) &&
       !choose_cmp(&c, root, &wait) &&
       !(wait && c.rebuilds < HSEL_MAX_REBUILDS) )
    goto out;				/* nothing to select on */

  hsel_node node;
  while( !isEmptyBuffer(&c.agenda) )
  { size_t pos = entriesBuffer(&c.code, code);
    code path = 0;
    next_node(&c.agenda, &node);

    node.cand = leaf_cand(&c, &node, false); /* drop dead clauses */
    uint64_t rest = node.cand & (node.cand-1);
    wait = 0;
    const hsel_test *cmp = NULL;
    bool can = ( rest && !node.leaf && (path = choose_path(&c, &node, &wait)) );
    if ( rest && !node.leaf && !path )
      cmp = choose_cmp(&c, &node, &wait);
    bool sw  = ( (can || cmp) && c.switches < HSEL_MAX_SWITCHES(nclauses) );

    if ( !sw )
    { bool learn = ( c.rebuilds < HSEL_MAX_REBUILDS );
      hsel_node *var = NULL;		/* the leaf after S_HSEL_WAIT */
      ClauseRef trust = NULL;
      bool occurs = false;
      size_t wpos = (size_t)-1;
      size_t leaf;

      if ( learn && wait )
      { var = malloc(2*sizeof(*var));
	if ( !var )
	  outOfCore();
	copy_node(&var[0], &node);
	wait_unbound(&c, &var[0], wait, false);
	if ( !ssu_certain(&c, &var[0]) )	/* fuse a leaf of one */
					/* clause, but not S_SSU_TRUSTME */
	{ uint64_t nooc = leaf_cand(&c, &var[0], true);

	  if ( nooc && !(nooc & (nooc-1)) )
	  { trust  = c.crefs[__builtin_ctzll(nooc)];
	    occurs = ( nooc != var[0].cand );
	  }
	}
	wpos = emit_wait(&c, wait, trust, occurs);
	if ( occurs )
	  emit_new_leaf(&c, var[0].cand, false);
      }
      if ( var )
      { hsel_node *att = &var[1];

	copy_node(att, &node);
	wait_unbound(&c, att, wait, true);
	set_jump(&c, wpos, 0, emit_node_leaf(&c, att));
	copy_node(&node, &var[0]);
	free(var);
      }
      if ( !trust )
      { leaf = emit_node_leaf(&c, &node);
	if ( wpos != (size_t)-1 )
	  set_jump(&c, wpos, 1, leaf);
	else
	  pos = leaf;
      }
    }
    for(unsigned int i=0; i<node.npatch; i++)
      patch_slot(&c, node.patch[i], (scode)(pos-node.from));
    if ( sw && path )
      emit_switch(&c, &node, path);
    else if ( sw )
      emit_cmp(&c, &node, cmp);
  }

  size_t ninstr = entriesBuffer(&c.code, code);
  size_t ntable = entriesBuffer(&c.table, code);
  hsel_fixup *f = baseBuffer(&c.fixups, hsel_fixup);
  size_t nfix = entriesBuffer(&c.fixups, hsel_fixup);

  for(size_t i=0; i<nfix; i++, f++)
  { code *tab = baseBuffer(&c.table, code) + f->tpos;

    baseBuffer(&c.code, code)[f->operand] =
      (code)(ninstr + 1 + f->tpos - f->ipos);
    for(int k=1; k<HSEL_NCLASSES; k++)
    { if ( tab[HSEL_TAB_CLASS+k] != tab[HSEL_TAB_CLASS] )
      { tab[HSEL_TAB_N] |= HSEL_CLASSES;
	break;
      }
    }
  }

  f = baseBuffer(&c.waits, hsel_fixup);
  nfix = entriesBuffer(&c.waits, hsel_fixup);
  for(size_t i=0; i<nfix; i++, f++)
    baseBuffer(&c.code, code)[f->operand] =
      (code)(ninstr + 1 + f->tpos - f->ipos);

  if ( c.overflow )
    goto out;

  codes = allocCodes(ninstr+1+ntable);
  memcpy(codes, baseBuffer(&c.code, code), ninstr*sizeof(code));
  codes[ninstr] = encode(I_EXIT);
  memcpy(codes+ninstr+1, baseBuffer(&c.table, code), ntable*sizeof(code));

  DEBUG(MSG_INDEX_UPDATE,
	Sdprintf("Head selection supervisor for %s: %zd switches, "
		 "%zd codes\n",
		 predicateName(def), (size_t)c.switches,
		 ninstr+1+ntable));

out:
  free(c.patterns);
  discardBuffer(&c.code);
  discardBuffer(&c.table);
  discardBuffer(&c.fixups);
  discardBuffer(&c.agenda);
  discardBuffer(&c.leaves);
  discardBuffer(&c.waits);

  return codes;
}

/* hsel_rebuild() replaces the tree holding `ip` by one built for the
 * arguments `bound`.  Nothing happens if the
 * supervisor was replaced meanwhile.
 *
 * MT: Caller holds neither L_PREDICATE nor LOCKDEF(def)
 */

static void
hsel_rebuild(Definition def, Code ip, unsigned int rebuilds,
	     uint64_t bound)
{ GET_LD

  PL_LOCK(L_PREDICATE);
  Code old = def->codes;
  if ( ip >= old && ip < old+(size_t)old[-1] &&
       truePrologFlag(PLFLAG_HEAD_SELECTION) &&
       isoff(def, P_LOCKED_SUPERVISOR) && is_clean_definition(def) )
  { Code tree = hsel_build(def, rebuilds, bound);

    if ( tree )
    { Code codes = chainPredicateSupervisor(def, tree);

      DEBUG(MSG_INDEX_UPDATE,
	    Sdprintf("Head selection supervisor for %s: rebuilt\n",
		     predicateName(def)));
      MEMORY_BARRIER();
      def->codes = codes;
      freeSupervisor(def, old, true);
    }
  }
  PL_UNLOCK(L_PREDICATE);
}

static const code *
hsel_header(const code *rec)		/* wait record */
{ return rec - rec[HSEL_WAIT_HEADER];
}

/* hselNewMode() is called by S_HSEL_WAIT at `ip` after HSEL_MODE_CALLS
 * calls that bound one of the arguments it waits for.  `bound` holds the
 * arguments the last such call bound.  Rebuild the tree, switching on
 * these arguments too.
 */

void
hselNewMode(Definition def, Code ip, uint64_t bound)
{ const code *hdr = hsel_header(ip + (scode)ip[2]);
  unsigned int rebuilds = (unsigned int)hdr[HSEL_HDR_REBUILDS];
  uint64_t old = (uint64_t)hdr[HSEL_HDR_BOUND];

  if ( rebuilds >= HSEL_MAX_REBUILDS || (bound & ~old) == 0 )
    return;
  hsel_rebuild(def, ip, rebuilds+1, old|bound);
}


		 /*******************************
		 *	     LISTING		*
		 *******************************/

/* unify_hsel_vmi() is used by '$fetch_vm'/4 to show the operands of the
 * two switch instructions at `ip`, whose tables follow the code.  The
 * other S_HSEL_* instructions have plain operands; library(vm) shows
 * their argument and clause masks as lists.  It unifies `t` and
 * returns the address of the next instruction or NULL.
 *
 *   - s_hsel_switch(Path, Cases)
 *     Path is a list of 1-based argument numbers.  Cases is a list of
 *     Case-Offset, where Offset is relative to the end of the
 *     instruction, as for jumps, and Case is one of var, attvar,
 *     key(Key), class(Class) or default (any other bound term).
 *     Key is an atom, small integer or Name/Arity.
 *   - s_hsel_key(Path, Cases)
 *     As s_hsel_switch, with at most one key(Key) case.
 */

static const char *hsel_class_names[HSEL_NCLASSES] =
{ "atom", "blob", "integer", "rational", "float", "string", "compound"
};

static bool
add_case_size(term_t tail, term_t h, term_t c, scode target, int size)
{ return ( PL_unify_list(tail, h, tail) &&
	   PL_unify_term(h, PL_FUNCTOR, FUNCTOR_minus2,
			      PL_TERM, c,
			      PL_INTPTR, (intptr_t)(target-size)) );
}

#define add_case(tail, h, c, target) add_case_size(tail, h, c, target, 3)

static bool
unify_key(term_t t, word key)
{ GET_LD

  if ( isFunctor(key) )
  { functor_t f = (functor_t)key;

    return PL_unify_term(t, PL_FUNCTOR_CHARS, "key", 1,
			      PL_FUNCTOR, FUNCTOR_divide2,
			        PL_ATOM, nameFunctor(f),
			        PL_INT, (int)arityFunctor(f));
  } else
  { term_t v = PL_new_term_ref();

    return ( PL_unify_atomic(v, key) &&
	     PL_unify_term(t, PL_FUNCTOR_CHARS, "key", 1, PL_TERM, v) );
  }
}

static bool
unify_switch_cases(term_t cases, const code *tab)
{ GET_LD
  term_t tail = PL_copy_term_ref(cases);
  term_t h    = PL_new_term_ref();
  term_t c    = PL_new_term_ref();
  code n      = tab[HSEL_TAB_N];

  if ( !PL_put_atom_chars(c, "var") ||
       !add_case(tail, h, c, (scode)tab[HSEL_TAB_VAR]) ||
       !PL_put_atom_chars(c, "attvar") ||
       !add_case(tail, h, c, (scode)tab[HSEL_TAB_ATTVAR]) )
    return false;

  if ( n & HSEL_HASHED )
  { size_t nslots = (size_t)1 << (64-(unsigned int)tab[HSEL_TAB_SHIFT]);
    const code *e = tab+HSEL_TAB_SLOTS;

    for(size_t i=0; i<nslots; i++, e += 2)
    { if ( e[1] == 0 )
	continue;			/* empty slot */
      PL_put_variable(c);
      if ( !unify_key(c, hselKeyWord(e[0])) ||
	   !add_case(tail, h, c, (scode)e[1]) )
	return false;
    }
  } else
  { const code *e = tab+HSEL_TAB_KEYS;

    for(size_t i=0, nk=HSEL_NKEYS(n); i<nk; i++, e += 2)
    { PL_put_variable(c);
      if ( !unify_key(c, hselKeyWord(e[0])) ||
	   !add_case(tail, h, c, (scode)e[1]) )
	return false;
    }
  }

  if ( n & HSEL_CLASSES )
  { for(int i=0; i<HSEL_NCLASSES; i++)
    { PL_put_variable(c);
      if ( !PL_unify_term(c, PL_FUNCTOR_CHARS, "class", 1,
			       PL_CHARS, hsel_class_names[i]) ||
	   !add_case(tail, h, c, (scode)tab[HSEL_TAB_CLASS+i]) )
	return false;
    }
  } else
  { if ( !PL_put_atom_chars(c, "default") ||
	 !add_case(tail, h, c, (scode)tab[HSEL_TAB_CLASS]) )
      return false;
  }

  return PL_unify_nil(tail);
}

static bool
unify_path(term_t t, code path)
{ GET_LD
  term_t tail = PL_copy_term_ref(t);
  term_t h    = PL_new_term_ref();

  for(int i=0; i<HSEL_PATH_DEPTH(path); i++)
  { if ( !PL_unify_list(tail, h, tail) ||
	 !PL_unify_integer(h, HSEL_PATH_ARG(path, i)+1) )
      return false;
  }

  return PL_unify_nil(tail);
}

/* S_HSEL_CMP_VI and S_HSEL_CMP_VV are rendered as
 * s_hsel_cmp(Path1 Op Int-or-Path2, [true-T, false-F, other-O])
 */

static const char *
ord_cmp_name(code ord)
{ switch(ord)
  { case HSEL_ORD_LT:		 return "<";
    case HSEL_ORD_GT:		 return ">";
    case HSEL_ORD_LT|HSEL_ORD_EQ: return "=<";
    case HSEL_ORD_EQ|HSEL_ORD_GT: return ">=";
    case HSEL_ORD_LT|HSEL_ORD_GT: return "=\\=";
    case HSEL_ORD_EQ:		 return "=:=";
    default:			 return "?";
  }
}

static Code
unify_hsel_cmp(term_t t, code op, Code ip)
{ GET_LD
  term_t av   = PL_new_term_refs(4);
  term_t tail = PL_copy_term_ref(av+1);
  term_t h    = PL_new_term_ref();
  term_t c    = PL_new_term_ref();

  if ( !unify_path(av+2, ip[1]) ||
       !( op == S_HSEL_CMP_VV ? unify_path(av+3, ip[2])
			      : PL_unify_int64(av+3, (int64_t)(scode)ip[2]) ) ||
       !PL_unify_term(av+0, PL_FUNCTOR_CHARS, ord_cmp_name(ip[3]), 2,
			      PL_TERM, av+2, PL_TERM, av+3) ||
       !PL_put_atom_chars(c, "true") ||
       !add_case_size(tail, h, c, HSEL_PAIR_LO(ip[4]), 6) ||
       !PL_put_atom_chars(c, "false") ||
       !add_case_size(tail, h, c, HSEL_PAIR_HI(ip[4]), 6) ||
       !PL_put_atom_chars(c, "other") ||
       !add_case_size(tail, h, c, HSEL_PAIR_LO(ip[5]), 6) ||
       !PL_unify_nil(tail) ||
       !PL_unify_term(t, PL_FUNCTOR_CHARS, "s_hsel_cmp", 2,
			   PL_TERM, av+0, PL_TERM, av+1) )
    return NULL;

  return ip+6;
}

Code
unify_hsel_vmi(term_t t, code op, Code ip)
{ GET_LD
  const char *name = ( op == S_HSEL_SWITCH ? "s_hsel_switch" : "s_hsel_key" );
  term_t av = PL_new_term_refs(2);

  if ( op == S_HSEL_CMP_VI || op == S_HSEL_CMP_VV )
    return unify_hsel_cmp(t, op, ip);

  if ( isHselKeyOp(op) )
  { term_t tail = PL_copy_term_ref(av+1);
    term_t h    = PL_new_term_ref();
    term_t c    = PL_new_term_ref();
    word key    = hselKeyWord(ip[2]);

    if ( !unify_path(av+0, ip[1]) ||
	 !PL_put_atom_chars(c, "var") ||
	 !add_case_size(tail, h, c, HSEL_PAIR_LO(ip[3]), 5) ||
	 !PL_put_atom_chars(c, "attvar") ||
	 !add_case_size(tail, h, c, HSEL_PAIR_HI(ip[3]), 5) )
      return NULL;
    if ( key )
    { PL_put_variable(c);
      if ( !unify_key(c, key) ||
	   !add_case_size(tail, h, c, HSEL_PAIR_LO(ip[4]), 5) )
	return NULL;
    }
    if ( !PL_put_atom_chars(c, "default") ||
	 !add_case_size(tail, h, c, HSEL_PAIR_HI(ip[4]), 5) ||
	 !PL_unify_nil(tail) ||
	 !PL_unify_term(t, PL_FUNCTOR_CHARS, name, 2,
			     PL_TERM, av+0, PL_TERM, av+1) )
      return NULL;
    return ip+5;
  } else
  { const code *tab = ip + (scode)ip[2];

    if ( !unify_path(av+0, ip[1]) ||
	 !unify_switch_cases(av+1, tab) ||
	 !PL_unify_term(t, PL_FUNCTOR_CHARS, name, 2,
			     PL_TERM, av+0, PL_TERM, av+1) )
      return NULL;
    return ip+3;
  }
}


		 /*******************************
		 *	  PROLOG INTERFACE	*
		 *******************************/

static bool
unify_test(term_t t, const hsel_test *test)
{ GET_LD
  term_t path = PL_new_term_ref();
  term_t tail = PL_copy_term_ref(path);
  term_t h    = PL_new_term_ref();
  term_t v    = PL_new_term_ref();

  for(int i=0; i<test->depth; i++)
  { if ( !PL_unify_list(tail, h, tail) ||
	 !PL_unify_integer(h, test->path[i]+1) )
      return false;
  }
  if ( !PL_unify_nil(tail) )
    return false;

  if ( test->kind == HT_CONST || test->kind == HT_EQ ||
       test->kind == HT_NEQ )
  { const char *name = ( test->kind == HT_CONST ? "const" :
			 test->kind == HT_EQ    ? "eq" : "neq" );

    if ( !PL_unify_atomic(v, test->value) )
      return false;
    return PL_unify_term(t, PL_FUNCTOR, FUNCTOR_minus2,
			      PL_TERM, path,
			      PL_FUNCTOR_CHARS, name, 1, PL_TERM, v);
  } else if ( HT_IS_ACMP(test->kind) )
  { if ( !( test->kind == HT_ACMP_VV ? unify_path(v, (code)test->value)
				     : PL_unify_atomic(v, test->value) ) )
      return false;
    return PL_unify_term(t, PL_FUNCTOR, FUNCTOR_minus2,
			      PL_TERM, path,
			      PL_FUNCTOR_CHARS, "cmp", 2,
			        PL_CHARS, ord_cmp_name(test->cmp),
			        PL_TERM, v);
  } else if ( test->kind == HT_TYPE )
  { static const char *classes[] =
      { "var", "attvar", "atom", "blob", "integer", "rational",
	"float", "string", "compound" };
    term_t ctail = PL_copy_term_ref(v);

    for(int i=0; i<9; i++)
    { if ( (test->value & ((word)1<<i)) &&
	   !(PL_unify_list(ctail, h, ctail) &&
	     PL_unify_chars(h, PL_ATOM, (size_t)-1, classes[i])) )
	return false;
    }
    return ( PL_unify_nil(ctail) &&
	     PL_unify_term(t, PL_FUNCTOR, FUNCTOR_minus2,
			        PL_TERM, path,
			        PL_FUNCTOR_CHARS,
				  test->approx ? "type_approx" : "type", 1,
				  PL_TERM, v) );
  } else
  { functor_t f = (functor_t)test->value;

    return PL_unify_term(t, PL_FUNCTOR, FUNCTOR_minus2,
			      PL_TERM, path,
			      PL_FUNCTOR_CHARS, "functor", 1,
			        PL_FUNCTOR, FUNCTOR_divide2,
			          PL_ATOM, nameFunctor(f),
			          PL_INT, (int)arityFunctor(f));
  }
}

static bool
unify_flag(term_t tail, bool set, const char *name)
{ if ( set )
  { GET_LD
    term_t h = PL_new_term_ref();

    return ( PL_unify_list(tail, h, tail) &&
	     PL_unify_chars(h, PL_ATOM, (size_t)-1, name) );
  }

  return true;
}

/** '$head_pattern'(+ClauseRef, -Pattern) is semidet.
 *
 * Pattern is head_pattern(Flags, Tests).  Flags is a subset of
 * [exact, commits, ssu].  Tests is a list of Path-Test, where Path is
 * a list of 1-based argument numbers and Test is const(Value) or
 * functor(Name/Arity) for head unification.  Guards that start the
 * body add type(Classes), type_approx(Classes), eq(Value) or
 * neq(Value).  Classes is a list of var, attvar, atom (text atom),
 * blob (other atoms, including []), integer, rational, float, string
 * and compound.  Fails if the clause is not supported.
 */

static
PRED_IMPL("$head_pattern", 2, head_pattern, 0)
{ PRED_LD
  Clause cl;
  hsel_pattern p;

  if ( PL_get_clref(A1, &cl) != true )
    return false;
  if ( !head_pattern(cl, &p) )
    return false;

  term_t flags = PL_new_term_ref();
  term_t ftail = PL_copy_term_ref(flags);
  term_t tests = PL_new_term_ref();
  term_t ttail = PL_copy_term_ref(tests);
  term_t h     = PL_new_term_ref();

  if ( !unify_flag(ftail, p.exact, "exact") ||
       !unify_flag(ftail, p.commits, "commits") ||
       !unify_flag(ftail, p.ssu, "ssu") ||
       !PL_unify_nil(ftail) )
    return false;
  for(unsigned int i=0; i<p.ntests; i++)
  { if ( !PL_unify_list(ttail, h, ttail) ||
	 !unify_test(h, &p.tests[i]) )
      return false;
  }

  return ( PL_unify_nil(ttail) &&
	   PL_unify_term(A2, PL_FUNCTOR_CHARS, "head_pattern", 2,
			       PL_TERM, flags, PL_TERM, tests) );
}

BeginPredDefs(headsel)
  PRED_DEF("$head_pattern", 2, head_pattern, 0)
EndPredDefs
