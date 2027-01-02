/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  1985-2026, University of Amsterdam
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

/*#define O_DEBUG 1*/
#define _GNU_SOURCE			/* get dladdr() */
#include "pl-incl.h"
#include "pl-comp.h"
#include "pl-arith.h"
#include "pl-dbref.h"
#include "pl-event.h"
#include "pl-inline.h"
#include "pl-tabling.h"
#include "pl-supervisor.h"
#include "pl-gvar.h"
#include "pl-fli.h"
#include "pl-write.h"
#include "pl-prims.h"
#include "pl-util.h"
#include "pl-read.h"
#include "pl-modul.h"
#include "pl-proc.h"
#include "pl-wrap.h"
#include "pl-wam.h"
#include "pl-funct.h"
#include "pl-srcfile.h"
#include "pl-gc.h"
#include "pl-index.h"
#include "pl-qlf.h"
#include "pl-facts.h"
#include "pl-setup.h"
#include "pl-termwalk.c"
#include <limits.h>
#ifdef HAVE_DLADDR
#include <dlfcn.h>
#endif

#undef LD			/* Get at most once per function */
#define LD LOCAL_LD

#define setHandle(h, w)		(*valTermRef(h) = (w))
#define valHandleP(h)		valTermRef(h)

static void	initVMIMerge(void);
#if O_VMI_FUSE
static void	initFused(void);
#endif
static void	cleanupMerge(void);

static void
checkCodeTable(void)
{ const code_info *ci;
  int n;

  for(ci = codeTable, n = 0; ci->name != NULL; ci++, n++ )
  { if ( (int)ci->code != n )
      sysError("Wrong entry in codeTable: %d", n);
  }

  if ( n != I_HIGHEST )
    sysError("Mismatch in checkCodeTable()");
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
			MAPPING VIRTUAL INSTRUCTIONS

The virtual machine interpreter can be optimised considerably by storing
the code addressen with the clauses  rather  than  the  virtual  machine
codes.  Normally the switch in translated (in pseudo assembler) to:

next_instruction:
	r1 = *PC;
	PC += sizeof(code);
	if ( r1 >= I_HIGHEST ) goto default;
	r1 = jmp_table[r1 * 4];
	goto r1;

This is rather silly.  Suppose  we  store  the  addresses  of  the  code
segments  with  the  clauses  rather than the codes themselves, than the
loop overhead can be reduced to:

next_instruction:
	r1 = *PC;
	PC += sizeof(code);
	goto r1;

With gcc-2.1 or later, we can get this result without using assembler.
All this required where a few patches in interpret(), the compiler and
the wic (intermediate code)  generation  code.  The initialisation  is
very critical:

The function PL_next_solution() (the VM   interpreter) declares a static
array holding the  label  addresses  of   the  various  virtual  machine
instructions. When it is called, it will store the address of this table
in   the   global   variable     interpreter_jmp_table.   the   function
initWamTable() than makes the two   translation  tables wam_table[] (wam
code --> label address and dewam_table[]   (label address --> wam code).

NOTE:	If the assert() fails, look at pl-wam.c: VMI(C_NOT, ... for
	more information.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#if VMCODE_IS_ADDRESS
void
initWamTable(DECL_LD)
{ unsigned int n;
  code maxcoded, mincoded;

  assert(I_HIGHEST < 0xffff);	/* dewam_table is unsigned short */

  if ( interpreter_jmp_table == NULL )
  { if ( !PL_next_solution(QID_EXPORT_WAM_TABLE) )
      sysError("Could not initialise VM jump table");
  }

  wam_table[0] = ptr2code(interpreter_jmp_table[0]);
  maxcoded = mincoded = wam_table[0];

  for(n = 1; n < I_HIGHEST; n++)
  { wam_table[n] = ptr2code(interpreter_jmp_table[n]);
    if ( wam_table[n] > maxcoded )
      maxcoded = wam_table[n];
    if ( wam_table[n] < mincoded )
      mincoded = wam_table[n];
  }
  dewam_table_offset = mincoded;

  dewam_table = PL_malloc_atomic(((maxcoded-dewam_table_offset) + 1) *
				 sizeof(*dewam_table));

  for(n = 0; n < I_HIGHEST; n++)
  { size_t index = wam_table[n]-dewam_table_offset;
    dewam_table[index] = 0;
  }
  for(n = 0; n < I_HIGHEST; n++)
  { size_t index = wam_table[n]-dewam_table_offset;
    if ( dewam_table[index] )		/* See SEPARATE_VMI */
      fatalError("WAM Table mismatch: wam_table[%d(%s)] == wam_table[%d(%s)]\n",
		 dewam_table[index], codeTable[dewam_table[index]].name,
		 n,		     codeTable[n].name);
    dewam_table[index] = (unsigned short) n;
  }
					/* fused instructions decode to */
					/* their first instruction */
#define FUSED_DEWAM(f, n, a, ...) \
	dewam_table[wam_table[f]-dewam_table_offset] = (unsigned short)a;
  FOREACH_FUSED_CALL(FUSED_DEWAM)
#undef FUSED_DEWAM

  checkCodeTable();
  initFused();
  initSupervisors();
  initVMIMerge();
}

void
cleanupWamTable(void)
{ free(dewam_table);
  dewam_table = NULL;
  cleanupMerge();
}

/* See SEPARATE_VMI */

void
separate_vmi(int nop)
{
}

#else /* VMCODE_IS_ADDRESS */

#if O_VMI_FUSE
const code fused_first[VMI_FUSED_COUNT] =
{
#define FUSED_FIRST(f, n, a, ...) a,
  FOREACH_FUSED_CALL(FUSED_FIRST)
#undef FUSED_FIRST
};
#endif

void
initWamTable(DECL_LD)
{ checkCodeTable();
#if O_VMI_FUSE
  initFused();
#endif
  initSupervisors();
  initVMIMerge();
}

void
cleanupWamTable(void)
{ cleanupMerge();
}

#endif /* VMCODE_IS_ADDRESS */

		 /*******************************
		 *     WARNING DECLARATIONS	*
		 *******************************/

#define CW_MAX_ARGC 3

typedef struct cw_def
{ const char *name;
  int	      argc;
} cw_def;

#define CW(name, argc) { name, argc }

const static cw_def cw_defs[] =
{ CW("eq_vv",              2),		/* Var == Var */
  CW("eq_singleton",       2),		/* SingleTon == ? */
  CW("neq_vv",             2),		/* Var \== Var */
  CW("neq_singleton",	   2),		/* SingleTon \== ? */
  CW("unify_singleton",    2),		/* SingleTon = ? */
  CW("always",             1),		/* always(Bool, pred(Arg)) */
  CW("nonvar_false",       1),		/* nonvar(SingleTonOrFirst) */
  CW("unbalanced_var",     1),		/* Var initialised in some disjunctions */
  CW("branch_singleton",   1),		/* Singleton in some branch */
  CW("negation_singleton", 1),		/* Singleton in \+(Goal) */
  CW("multiton",	   1),		/* Multiple _Name variables */
  CW("integer_false",      1),		/* integer(VarOrNonInt) */
  CW("integer_true",       1),		/* integer(Integer) */
  CW(NULL,                 0)
};


typedef struct c_warning
{ const cw_def* def;	/* Warning definition */
  size_t	pc;	/* PC offset in clause */
  int		argc;	/* Argument count */
  Word		argv[CW_MAX_ARGC]; /* context arguments */
  term_t	av;	  /* handle argument vector */
  struct c_warning *next; /* next warning */
} c_warning;


		 /*******************************
		 *	  PORTABLE CHECK	*
		 *******************************/

#define is_portable_smallint(w) LDFUNC(is_portable_smallint, w)
#define is_portable_constant(w) LDFUNC(is_portable_constant, w)

/* Integer constant fits on (portable) code */
static inline bool
is_portable_smallint(DECL_LD word w)
{ if ( isTaggedInt(w) )
  { if ( truePrologFlag(PLFLAG_PORTABLE_VMI) )
    { sword i = valInt(w);

      return i >= INT32_MIN && i <= INT32_MAX;
    }
    return true;
  } else
    return false;
}

/* w doesn't change when put in code (anyway) or 32-bit code (portable) */
static inline bool
is_portable_constant(DECL_LD word w)
{ if ( isAtom(w) )
    return true;

  if ( isTaggedInt(w) )
  {
#if SIZEOF_CODE < SIZEOF_WORD
    code c = word2code(w);
    return code2word(c) == w;
#else
    if ( truePrologFlag(PLFLAG_PORTABLE_VMI) )
    { uint32_t c = (uint32_t)w;
      return (word)(sword)(int32_t)c == w;
    }
    return true;
#endif
  }

  return false;
}

		 /*******************************
		 *	     COMPILER		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This module forms together  with  the  module  'pl-wam.c'  the  complete
kernel  of  SWI-Prolog.   It  contains  the  compiler, the predicates to
interface the compiler to Prolog and the  decompiler.   SWI-Prolog  does
not  offer  a  Prolog  interpreter,  which  implies that common database
predicates such as assert/1 and retract/1 have to do  compilation  resp.
decompilation between the term representation used on the runtime stacks
and the compiled representation used in the heap.

Compiling a clause takes three different stages.  First the variables of
the clause are analysed.   This  phases  determines  `void'  (singleton)
variables  and assigns offsets in the environment frame to each variable
occurring in the clause that is not  singleton.   Variables  serving  on
their  own as an argument in the head are allocated in the corresponding
argument entry of the environment frame.  The others are allocated above
the arguments in the environment frame.   Singleton  variables  are  not
allocated at all.

Second  unification  code  for  the  head  is  produced.   Finally   the
subclauses  are  translated.   Most  vital  from  the  point  of view of
performance is to distinguish between the first time an  entry  from the
variable  array  is addressed and the following times: the first time we
KNOW the field should be a variable and copying the value  or  making  a
reference  is  the  appropriate action.  This both saves us the variable
test and the need to turn the variable array of  the  environment  frame
really into an array of variables.

			ANALYSING VARIABLES

First of all the clause is scanned and all  variables  are  instantiated
with  a  structure  that  mimics  a term, but isn't one.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* TAGEX_VARINFO cells are never 0 and are never Prolog data.
   This value is also used by read_term/2,3 and friends.
*/

#define isVarInfo(w)	(tagex(w) == TAGEX_VARINFO)
#define setVarInfo(w,i)	(w = consTagged(i, TAGEX_VARINFO))
#define varIndex(w)	((size_t)valTagged(w))
#define varInfo(w)	(LD->comp.vardefs[varIndex(w)])


typedef struct _varDef
{ word		functor;		/* mimic a functor (FUNCTOR_dvard1) */
  word		saved;			/* saved value */
  Word		address;		/* address of the variable */
  Word		arg_value;		/* Value unified against */
  atom_t	name;			/* name (if available) */
  clsize_t	offset;			/* offset in environment frame */
  int		times;			/* occurrences */
  int		an_node;		/* Branch node (see an_node) */
  int		an_last;		/* Last node it was seen in */
  int		head_arg;		/* Head argument of first occurrence */
  int		arg_slot;		/* Lives in this argument slot */
  unsigned int	flags;			/* VD_* */
} vardef;

#define VD_MAYBE_SINGLETON  0x01
#define VD_SINGLETON        0x02
#define VD_MAYBE_UNBALANCED 0x04
#define VD_UNBALANCED	    0x08
#define VD_ARGUMENT	    0x10	/* Unified against an argument */
#define VD_ARGUMENT_DONE    0x20	/* Generated unification code */
#define VD_NOSHARE	    0x40	/* Cannot share its slot */

/* Branch-local slot sharing.

   The body is seen as a tree of branch nodes.  Node 0 is the clause.
   Each alternative of a disjunction ((A;B), (C->T;E), (C*->T;E)) is a
   node whose parent is the node holding the disjunction.  A variable
   whose occurrences are all in the same branch node (other than the
   clause) is "branch-local".  Branch-local variables of different
   alternatives of the same disjunction can share a slot because
   alternatives never run concurrently: the next alternative starts
   only after the previous one has no more solutions.  Different
   disjunctions in the same node use disjoint slots: backtracking into
   an earlier disjunction may resume code that reads its variables.

   Branch-local variables are given the slots from clause->shared_base.
   The decompiler uses this to create a new variable for such slots when
   it enters an alternative (see decompileBodyIter()).

   The same tree provides, for each alternative, the sorted set of slots
   used inside it.  compileBody() uses these sets to balance the
   variables of the alternatives (see balanceSlots()).  Computing them
   bottom-up costs the number of slots times the nesting depth, where
   scanning the alternatives costs the term size times the nesting depth.
*/

typedef struct an_node
{ int		parent;			/* Node holding the disjunction */
  int		disj;			/* Disjunction I am an alternative of */
  clsize_t	own;			/* # branch-local variables */
  clsize_t	acc;			/* Size of nested disjunctions */
  clsize_t	size;			/* own + acc */
  clsize_t	own_next;		/* Next slot for own variables */
  clsize_t	disj_next;		/* Next slot for nested disjunctions */
  size_t	slots;			/* Offset in ci->an_slots */
  size_t	nslots;			/* # slots used in the subtree */
} an_node;

typedef struct an_disj
{ Word		term;			/* The (A;B) term */
  int		parent;			/* Node holding the disjunction */
  int		first;			/* First alternative node */
  int		second;			/* Second alternative node */
  clsize_t	size;			/* Max size of the alternatives */
  clsize_t	start;			/* First slot */
  bool		placed;			/* start is assigned */
} an_disj;

typedef struct an_occ
{ int		node;			/* Node the variable appears in */
  VarDef	vd;			/* The variable */
} an_occ;

typedef struct slot_set			/* Sorted set of slots */
{ const clsize_t *slots;
  size_t	size;
} slot_set;

typedef struct an_ref			/* Find a disjunction from its term */
{ Word		term;
  int		first;			/* First alternative node */
  int		second;			/* Second alternative node */
} an_ref;

typedef struct
{ unsigned int	isize;
  unsigned int	entry[];
} var_table, *VarTable;

#define sizeofVarTable(isize) (offsetof(var_table, entry[isize]))

/* Var tables are allocated on the C stack only if they are small.  This
   keeps compiling clauses with many variables safe in threads with a
   small C stack.
*/
#define VARTABLE_ALLOCA_MAX 256
#define BITSPERINT (int)(sizeof(int)*8)

typedef struct branch_var
{ VarDef	vdef;			/* Definition record */
  int		saved_times;		/* Times saved from left branch */
  int		saved_flags;		/* Flags saved from left branch */
} branch_var;

typedef struct
{ size_t	var;			/* Variable for local cuts */
  size_t	nextvar;
  code		instruction;		/* Instruction to use: C_CUT/C_LCUT */
} cutInfo;

typedef struct merge_state
{ const vmi_merge *candidates;		/* Merge candidates */
  size_t	merge_pos;		/* The merge candidate location */
} merge_state;

typedef enum target_module_type
{ TM_NONE = 0,				/* No explicit target */
  TM_MODULE,				/* Explicit module target */
  TM_VAR				/* Explicit variable target */
} target_module_type;

typedef struct target_module
{ target_module_type type;		/* Type of target module */
  int		     var_index;		/* Index of var if TM_VAR */
  Module	     module;		/* Module = TM_MODULE */
} target_module;

typedef struct
{ Module	module;			/* module to compile into */
  Clause	clause;			/* clause we are constructing */
  Procedure	procedure;		/* Procedure it belongs to */
  size_t	arity;			/* arity of top-goal */
  unsigned int	vartablesize;		/* size of the vartable */
  bool		islocal;		/* Temporary local clause */
  bool		local_atoms;		/* Atoms stay local (P_LOCALISED) */
  bool		subclausearg;		/* processing subclausearg */
  bool		head_unify;		/* In unifications against arguments */
  unsigned int	args_reused;		/* Mask of argument slots with vars */
  int		argvars;		/* islocal argument pseudo vars */
  int		argvar;			/* islocal current pseudo var */
  int		singletons;		/* Marked singletons in disjunctions */
  int		progress;		/* Periodically check for interrupts */
  cutInfo	cut;			/* how to compile ! */
  merge_state	mstate;			/* Instruction merging state */
  VarTable	used_var;		/* boolean array of used variables */
  Buffer	branch_vars;		/* We are in a branch */
  target_module colon_context;		/* Context:Goal */
#ifdef O_CALL_AT_MODULE
  target_module	at_context;		/* Call@Context */
#endif
  term_t	warning_list;		/* see compiler_warning() */
  c_warning    *warnings;
  tmp_buffer	branch_varbuf;		/* Store for branch_vars */
  tmp_buffer	an_nodes;		/* an_node array (slot sharing) */
  tmp_buffer	an_disjs;		/* an_disj array (slot sharing) */
  tmp_buffer	an_occs;		/* an_occ array (slot sets) */
  tmp_buffer	an_slots;		/* clsize_t array (slot sets) */
  an_ref	*an_index;		/* Disjunctions sorted on term */
  size_t	an_nindex;		/* # entries in an_index */
  int		an_cur;			/* Current an_node */
  bool		an_valid;		/* Slot sets are available */
  tmp_buffer	codes;			/* scratch code table */
  tmp_buffer	procs;			/* Referenced procedures; see */
					/* release_compile_procs() */
} compileInfo, *CompileInfo;

/* Add the references of a new clause to its atoms and functors.  The
 * clauses of a thread-local predicate are only accessible to their
 * thread, so its atoms may stay local (see clause_dbref()).  See
 * for_atoms_in_codes() and freeClause().
 */

static int
register_clause_atom(atom_t a, void *ctx)
{ PL_register_atom(a);
  (void)ctx;
  return true;
}

static int
register_local_clause_atom(atom_t a, void *ctx)
{ registerAtomLocally(a);
  (void)ctx;
  return true;
}

void
register_clause_symbols(Clause clause, bool local)
{ forAtomsAndFunctorsInClause(clause,
			      local ? register_local_clause_atom
				    : register_clause_atom,
			      NULL, acquireFunctor, acquireProcedureRef,
			      acquireModulePtr);
}


		 /*******************************
		 *          PROTOTYPES          *
		 *******************************/


#if USE_LD_MACROS
#define output_indirect(ci, op, ptr) LDFUNC(output_indirect, ci, op, ptr)
#define link_local_var(v, iv, ci) LDFUNC(link_local_var, v, iv, ci)
#define make_atoms_reachable(p, sz, code) LDFUNC(make_atoms_reachable, p, sz, code)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS
static bool	output_indirect(compileInfo *ci, code op, Word p);
static boolex_t	link_local_var(Word v, int iv, CompileInfo ci);
#if SIZEOF_CODE < SIZEOF_WORD
static Word	make_atoms_reachable(Word p, size_t size, const Code code);
#endif
#undef LDFUNC_DECLARATIONS


		 /*******************************
		 *	      WARNINGS		*
		 *******************************/

static boolex_t
compiler_warning(CompileInfo ci, const char *name, ...)
{ c_warning *w;
  const cw_def *def;

  if ( !ci->warning_list )
    return true;

  for(def = cw_defs; def->name; def++)
  { if ( strcmp(def->name,name) == 0 )
      break;
  }

  if ( !def->name )
  { sysError("Undefined compiler warning: %s", name);
    return false;				/* not reached */
  }

  if ( (w=allocHeap(sizeof(*w))) )
  { va_list args;
    int i;

    memset(w, 0, sizeof(*w));
    w->def = def;
    w->pc  = entriesBuffer(&ci->codes, code);
    va_start(args, name);
    if ( strcmp(name, "always") == 0 )
    { GET_LD
      Word val, pred;

      if ( gTop + 2 > gMax )
	return GLOBAL_OVERFLOW;

      val  = gTop++;
      pred = gTop++;
      *val  = va_arg(args, atom_t);
      *pred = PL_new_atom(va_arg(args, const char *));
      w->argv[w->argc++] = val;
      w->argv[w->argc++] = pred;
    }
    for(i=0; i<def->argc; i++)
      w->argv[w->argc++] = va_arg(args, Word);
    va_end(args);

    w->next = ci->warnings;
    ci->warnings = w;
  }

  return true;
}


static void
free_compiler_warnings(CompileInfo ci)
{ c_warning *cw, *next;

  for(cw=ci->warnings; cw; cw=next)
  { next = cw->next;

    free(cw);
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
push_compiler_warnings() turns compiler warning  terms   into  a  Prolog
list. We do this in two steps.  First, we create term-references for the
Word pointers. From that moment, we can perform   GC,  so we can use all
normal functionality.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define push_compiler_warnings(ci) LDFUNC(push_compiler_warnings, ci)
static boolex_t
push_compiler_warnings(DECL_LD CompileInfo ci)
{ PL_put_nil(ci->warning_list);

  if ( ci->warnings )
  { c_warning *cw;
    term_t tmp = PL_new_term_ref();

    for(cw=ci->warnings; cw; cw=cw->next)
    { if ( (cw->av=PL_new_term_refs(cw->argc)) )
      { int i;

	for(i=0; i<cw->argc; i++)
	  *valTermRef(cw->av+i) = linkValI(cw->argv[i]);
      } else
      { free_compiler_warnings(ci);
	return LOCAL_OVERFLOW;
      }
    }

    for(cw=ci->warnings; cw; cw=cw->next)
    { functor_t f;
      atom_t name = PL_new_atom(cw->def->name);
      int rc;

      rc = ((f=PL_new_functor(name, cw->argc)) &&
	    PL_cons_functor_v(tmp, f, cw->av) &&
	    PL_cons_list(ci->warning_list, tmp, ci->warning_list));

      PL_unregister_atom(name);
      if ( !rc )
      { free_compiler_warnings(ci);
	return false;
      }
    }

    free_compiler_warnings(ci);
  }

  return true;
}


		 /*******************************
		 *	    VARIABLES		*
		 *******************************/

#define resetVars(_) LDFUNC(resetVars, _)
static void	resetVars(DECL_LD);

#define getVarDef(i) LDFUNC(getVarDef, i)
static VarDef
getVarDef(DECL_LD size_t i)
{ VarDef vd;
  VarDef *vardefs = LD->comp.vardefs;
  size_t nvd = LD->comp.nvardefs;

  if ( i >= nvd )
  { VarDef *vdp;
    size_t onvd = nvd, n;

    while ( i >= nvd )
      nvd = nvd > 0 ? (nvd*2) : 32;

    if ( onvd > 0 )
      vardefs = realloc(vardefs, sizeof(VarDef) * nvd);
    else
      vardefs = malloc(sizeof(VarDef) * nvd);

    if ( !vardefs )
      outOfCore();

    for(vdp = &vardefs[onvd], n=onvd; n++ < nvd; )
      *vdp++ = NULL;

    LD->comp.nvardefs = nvd;
    LD->comp.vardefs = vardefs;
  }

  if ( !(vd = vardefs[i]) )
  { vd = vardefs[i] = allocHeapOrHalt(sizeof(vardef));
    memset(vd, 0, sizeof(*vd));
    vd->functor = FUNCTOR_dvard1;
  }

  return vd;
}


#define resetVarDefs(n) LDFUNC(resetVarDefs, n)
static void
resetVarDefs(DECL_LD size_t n)		/* set addresses of first N to NULL */
{ VarDef *vd;
  size_t nvd = LD->comp.nvardefs;

  if ( n > nvd )			/* allocates them */
    getVarDef(n-1);

  vd = LD->comp.vardefs;
  for( ; n-- > 0; vd++ )
  { VarDef v;

    if ( (v = *vd) )
    { v->address = NULL;
    } else
    { *vd = v = allocHeapOrHalt(sizeof(vardef));
      memset(v, 0, sizeof(vardef));
      v->functor = FUNCTOR_dvard1;
    }
  }
}


void
freeVarDefs(PL_local_data_t *ld)
{ if ( ld->comp.vardefs )
  { VarDef *vardefs = ld->comp.vardefs;
    size_t count    = ld->comp.nvardefs;

    ld->comp.vardefs = NULL;
    ld->comp.nvardefs = 0;
    ld->comp.filledVars = 0;

    for(size_t i=0; i<count; i++)
    { if ( vardefs[i] )
	freeHeap(vardefs[i], sizeof(vardef));
    }

    free(vardefs);
  }
}


static void
pushBranchVar(CompileInfo ci, VarDef v)
{ branch_var bv;

  bv.vdef = v;
  bv.saved_times = 0;
  bv.saved_flags = 0;
  addBuffer(ci->branch_vars, bv, branch_var);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
get_variable_names() fetches the  global   variable  $variable_names and
updates the vardef records that match.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define get_variable_names(ci) LDFUNC(get_variable_names, ci)
static int
get_variable_names(DECL_LD CompileInfo ci)
{ word w;
  int found = 0;

  if ( gvar_value(ATOM_dvariable_names, &w) )
  { Word p = &w;

    deRef(p);
    while(isList(*p))
    { Word b = argTermP(*p, 0);

      deRef(b);
      if ( hasFunctor(*b, FUNCTOR_equals2) )
      { Word n = argTermP(*b, 0);
	Word v = argTermP(*b, 1);

	deRef(n);
	deRef(v);
	if ( isAtom(*n) && isVarInfo(*v) )
	{ VarDef vd = varInfo(*v);
	  vd->name = word2atom(*n);
	  found++;
	}
      }

      p = argTermP(*p, 1);
      deRef(p);
    }
  }

  return found;
}


#define is_neck(t, flags) LDFUNC(is_neck, t, flags)
static bool
is_neck(DECL_LD term_t t, int *flags)
{ Word p = valTermRef(t);

  deRef(p);
  if ( isTerm(*p) )
  { functor_t f = functorTerm(*p);

    if ( f == FUNCTOR_prove2 )      { return true; }
    if ( f == FUNCTOR_ssu_commit2 ) { *flags = SSU_COMMIT_CLAUSE; return true; }
    if ( f == FUNCTOR_ssu_choice2 ) { *flags = SSU_CHOICE_CLAUSE; return true; }
  }

  return false;
}


bool
get_head_and_body_clause(DECL_LD term_t clause,
			 term_t head, term_t body, Module *m,
			 int *flags)
{ Module m0;

  if ( !m )
  { m0 = NULL;
    m = &m0;
  }

  if ( is_neck(clause, flags) )
  { _PL_get_arg(1, clause, head);
    _PL_get_arg(2, clause, body);
    if ( !PL_strip_module_ex(head, m, head) )
      return false;
  } else
  { PL_put_term(head, clause);		/* facts */
    PL_put_atom(body, ATOM_true);
    *flags = UNIT_CLAUSE;
  }

  DEBUG(9, pl_write(clause); Sdprintf(" --->\n\t");
	   Sdprintf("%s:", *m ? stringAtom((*m)->name) : "(nil)");
	   pl_write(head); Sdprintf(" :- "); pl_write(body); Sdprintf("\n"));

  return true;
}


#define is_argument_var(p, ci) LDFUNC(is_argument_var, p, ci)
static VarDef
is_argument_var(DECL_LD Word p, CompileInfo ci)
{ deRef(p);

  if ( isVarInfo(*p) )
  { size_t index = varIndex(*p);

    if ( index < ci->arity )
      return varInfo(*p);
  }

  return NULL;
}

#define annotate_unify(p1, p2, ci) LDFUNC(annotate_unify, p1, p2, ci)
static bool
annotate_unify(DECL_LD Word p1, Word p2, CompileInfo ci)
{ VarDef vd;

  if ( (vd=is_argument_var(p1, ci)) )
  { deRef(p2);

    if ( isoff(vd, VD_ARGUMENT) && !isVarInfo(*p2) && !isVar(*p2) )
    { set(vd, VD_ARGUMENT);
      vd->arg_value = p2;

      DEBUG(MSG_COMP_ARG_UNIFY,
	    { Word p;
	      deRef2(p1, p);

	      Sdprintf("Annotated unification against arg %d\n",
		       varIndex(*p)+1);
	    });

      return true;
    }
  }

  return false;
}

#define annotate_unification(f, ci) LDFUNC(annotate_unification, f, ci)
static bool
annotate_unification(DECL_LD Functor f, CompileInfo ci)
{ return ( annotate_unify(&f->arguments[0], &f->arguments[1], ci) ||
	   annotate_unify(&f->arguments[1], &f->arguments[0], ci) );
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Analyse the variables of a clause.  `term' is the term to  be  analysed,
which  is  either  a  fact  or  a  clause (:-/2) term.  First of all the
functor and arity of the predicate are determined.   The  first  `arity'
elements  of  the variable definition array are then cleared.  This part
is used for sharing variables that occur  on their own in the head  with
the  argument  part  of the environment frame instead of putting them in
the variable part.

AnalyseVariables2() just scans the term, fills the  variable  definition
array  and  binds  found  variables  to entries of this array.  The last
argument indicates which plain argument we are processing.  It is set to
-1 when called with the head.  While scaning the head  arguments  it  is
set  to  the argument number.  For all other code it is arity (body code
and nested terms of the head).  This is used for  the  argument/variable
block merging.

After this scan the variable definition records are  scanned  to  assign
offsets  and delete singleton variables.  We cannot leave out singletons
that are sharing with the argument block.  Offset `0' is the first entry
of the argument block, offset `arity' of the variable block.  Singletons
are made variables again.

When compiling in `islocal' mode, we  count the compound terms appearing
as arguments to subclauses in ci->argvars and   there is no need to look
inside these terms.

Returns the number  of  variables  found   or  one  of  AVARS_CYCLIC  or
AVARS_MAX

@param control indicates we are processing toplevel control structures
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define MAX_VARIABLES 1000000000	/* stay safely under signed int */
#define AVARS_CYCLIC    -1
/*	MEMORY_OVERFLOW -5 */
/*      CHECK_INTERRUPT -7 */
#define AVARS_MAX      -12

static bool
in_branch(const branch_var *from, const branch_var *to, const Word v)
{ for(; from<to; from++)
  { if ( from->vdef->address == v )
      return true;
  }

  return false;
}


static inline an_node *
an_node_ptr(CompileInfo ci, int n)
{ return &baseBuffer(&ci->an_nodes, an_node)[n];
}

static inline an_disj *
an_disj_ptr(CompileInfo ci, int d)
{ return &baseBuffer(&ci->an_disjs, an_disj)[d];
}

static bool
an_new_node(CompileInfo ci, int parent, int disj)
{ an_node *n = allocFromBuffer(&ci->an_nodes, sizeof(an_node));

  if ( !n )
    return false;
  memset(n, 0, sizeof(*n));
  n->parent = parent;
  n->disj   = disj;
  ci->an_cur = (int)entriesBuffer(&ci->an_nodes, an_node)-1;

  return true;
}

/* Enter the first alternative of a disjunction in the current node */
static bool
an_enter_disjunction(CompileInfo ci, Word term)
{ an_disj *d = allocFromBuffer(&ci->an_disjs, sizeof(an_disj));
  int di;

  if ( !d )
    return false;
  memset(d, 0, sizeof(*d));
  d->term   = term;
  d->parent = ci->an_cur;
  di = (int)entriesBuffer(&ci->an_disjs, an_disj)-1;
  if ( !an_new_node(ci, ci->an_cur, di) )
    return false;
  an_disj_ptr(ci, di)->first = ci->an_cur;

  return true;
}

/* Leave the current alternative and enter the next one */
static bool
an_next_alternative(CompileInfo ci)
{ an_node *n = an_node_ptr(ci, ci->an_cur);
  int disj = n->disj;

  if ( !an_new_node(ci, n->parent, disj) )
    return false;
  an_disj_ptr(ci, disj)->second = ci->an_cur;

  return true;
}

/* Leave the current (last) alternative */
static void
an_leave_disjunction(CompileInfo ci)
{ ci->an_cur = an_node_ptr(ci, ci->an_cur)->parent;
}

/* Record that `vd` appears in the current node.  Occurrences in the
   clause node are not needed.  Recording the same variable more than
   once for a node is harmless.
*/

static inline bool
an_record(CompileInfo ci, VarDef vd)
{ if ( vd->an_last != ci->an_cur )
  { vd->an_last = ci->an_cur;
    if ( ci->an_cur > 0 )
    { an_occ *o = allocFromBuffer(&ci->an_occs, sizeof(an_occ));

      if ( !o )
	return false;
      o->node = ci->an_cur;
      o->vd   = vd;
    }
  }

  return true;
}

static inline bool
an_var_occurs(CompileInfo ci, VarDef vd)
{ if ( vd->an_node != ci->an_cur )
    set(vd, VD_NOSHARE);

  return an_record(ci, vd);
}

#define analyseVariables2(head, nvars, argn, ci, depth, control) \
	LDFUNC(analyseVariables2, head, nvars, argn, ci, depth, control)

#if O_TIGHT_CSTACK
#define CYCLE_CHECK_AT 1000
#else
#define CYCLE_CHECK_AT 10000
#endif

/* Iterative variant: the shape of analyseVariables2() is folded into an
   explicit segstack state machine to avoid C-stack overflow on deeply
   nested terms (typically left-heavy commas or disjunctions).  Each
   descent pushes an av_frame carrying the state to resume with when the
   sub-term is finished.  On segstack allocation failure the outer
   analyse_variables() layer converts MEMORY_OVERFLOW into an ERR_NOMEM
   resource_error. */

typedef enum
{ AV_ARG_LOOP,		/* general N-arg descent (default term) */
  AV_SUBCLAUSE_LOOP,	/* islocal && !subclausearg && !CONTROL_F */
  AV_SEMI_AFTER_LEFT,	/* (A;B) after A: middle-work then B */
  AV_SEMI_AFTER_RIGHT,	/* (A;B) after B: branch-var analysis */
  AV_NOT_AFTER		/* (\+ A) after A: singleton marking */
} av_kind;

typedef struct av_frame
{ av_kind    kind;
  Word       head_next;		/* &arg[i] for the next iteration */
  ssize_t    argn_next;		/* argn to pass for the next iteration */
  size_t     remaining;		/* args still to process (incl. current) */
  int	     control;		/* control flag to pass down */
  int	     depth_before_entry;/* depth to restore on final pop */
  Functor    f;			/* enclosing term (for SEMI/NOT) */
  Buffer     obv;		/* previous ci->branch_vars (SEMI/NOT) */
  ssize_t    start_vars;	/* entries when frame was pushed (SEMI/NOT) */
  ssize_t    at_branch_vars;	/* entries after left branch (SEMI only) */
} av_frame;

static ssize_t
analyseVariables2(DECL_LD Word head, ssize_t nvars, ssize_t argn,
		  CompileInfo ci, int depth, int control)
{ segstack  stack;
  double    sbuf[512];
  av_frame  frame;
  av_frame *top;

  initSegStack(&stack, sizeof(av_frame), sizeof(sbuf), sbuf);

next_head:
  deRef(head);

  if ( isVar(*head) || (isAttVar(*head) && !ci->islocal) )
  { VarDef vd;
    ssize_t index;

    if ( argn >= 0 && argn < ci->arity )
    { index = argn;
    } else
    { if ( nvars >= MAX_VARIABLES )
      { LD->comp.filledVars = ci->arity+nvars;
	nvars = AVARS_MAX;
	goto error_unwind;
      }

      index = ci->arity + nvars++;
    }

    vd = getVarDef(index);
    vd->saved   = *head;
    vd->address = head;
    vd->name    = (atom_t)0;
    vd->flags   = 0;
    vd->times   = 1;
    vd->an_node = ci->an_cur;
    vd->an_last = -1;
    vd->head_arg = -1;
    vd->arg_slot = -1;
    setVarInfo(*head, index);
    if ( !an_record(ci, vd) )
    { LD->comp.filledVars = ci->arity+nvars;
      nvars = MEMORY_OVERFLOW;
      goto error_unwind;
    }
    if ( ci->branch_vars )
      pushBranchVar(ci, vd);
    if ( control )			/* variable goal: call/1 */
      ci->head_unify = false;

    goto resume;
  }

  if ( isVarInfo(*head) )
  { VarDef vd = varInfo(*head);

    if ( !an_var_occurs(ci, vd) )
    { LD->comp.filledVars = ci->arity+nvars;
      nvars = MEMORY_OVERFLOW;
      goto error_unwind;
    }
    if ( control )			/* variable goal: call/1 */
      ci->head_unify = false;

    if ( vd->times++ == 0 && ci->branch_vars )
    { pushBranchVar(ci, vd);
    } else
    { if ( (debugstatus.styleCheck&VARBRANCH_CHECK) )
      { if ( ison(vd, VD_MAYBE_UNBALANCED) && isoff(vd, VD_UNBALANCED) )
	{ set(vd, VD_UNBALANCED);
	  compiler_warning(ci, "unbalanced_var", vd->address);
	}
      }
      if ( (debugstatus.styleCheck&SEMSINGLETON_CHECK) )
      { if ( ison(vd, VD_MAYBE_SINGLETON) )
	{ assert(vd->times > 1);
	  DEBUG(MSG_COMP_VARS,
		Sdprintf("Not a singleton: %p\n", vd->address));
	  clear(vd, VD_MAYBE_SINGLETON);
	  ci->singletons--;
	}
      }
    }

    goto resume;
  }

  if ( isTerm(*head) )
  { Functor f = valueTerm(*head);
    FunctorDef fd = valueFunctor(f->definition);
    ssize_t rc;

    if ( ++depth == CYCLE_CHECK_AT && (rc=is_acyclic(head)) != true )
    { LD->comp.filledVars = ci->arity+nvars;
      nvars = rc == false ? AVARS_CYCLIC : rc;
      goto error_unwind;
    }
    if ( (++ci->progress%32768) == 0 && is_signalled() && !LD->critical )
    { nvars = CHECK_INTERRUPT;
      goto error_unwind;
    }

    if ( ci->islocal )
    { if ( ci->subclausearg )
      { DEBUG(MSG_COMP_ARGVAR,
	      Sdprintf("argvar for %s\n",
		       functorName(word2functor(f->definition))));
	ci->argvars++;

	depth--;			/* term done, no args processed */
	goto resume;
      } else if ( isoff(fd, CONTROL_F) )
      { if ( fd->arity == 0 )
	{ depth--;
	  goto resume;
	}

	ci->subclausearg = true;
	frame.kind		 = AV_SUBCLAUSE_LOOP;
	frame.head_next		 = &f->arguments[0];
	frame.argn_next		 = ci->arity;
	frame.remaining		 = fd->arity;
	frame.control		 = false;
	frame.depth_before_entry = depth - 1;
	if ( !pushSegStack(&stack, frame, av_frame) )
	{ LD->comp.filledVars = ci->arity+nvars;
	  nvars = MEMORY_OVERFLOW;
	  goto error_unwind;
	}
	goto resume;
      } /* ci->local && control functor --> fall through to normal case */
    }

    /* Check for singletons in branches (A;B).  These are variables
       introduced in a branch, used only once in the branch and not
       used in code after the branches re-unite.
    */

    if ( (f->definition == FUNCTOR_semicolon2 ||
	  f->definition == FUNCTOR_bar2) && control && !ci->islocal )
    { Buffer obv;
      ssize_t start_vars;

      ci->head_unify = false;
      if ( !an_enter_disjunction(ci, (Word)f) )
      { LD->comp.filledVars = ci->arity+nvars;
	nvars = MEMORY_OVERFLOW;
	goto error_unwind;
      }

      if ( (obv=ci->branch_vars) == NULL )
      { initBuffer(&ci->branch_varbuf);
	ci->branch_vars = (Buffer)&ci->branch_varbuf;
	start_vars = 0;
      } else
	start_vars = entriesBuffer(ci->branch_vars, branch_var);

      DEBUG(MSG_COMP_VARS, Sdprintf("Branch; start_vars = %d\n", start_vars));

      frame.kind		 = AV_SEMI_AFTER_LEFT;
      frame.f			 = f;
      frame.obv			 = obv;
      frame.start_vars		 = start_vars;
      frame.argn_next		 = argn;
      frame.control		 = control;
      frame.depth_before_entry = depth - 1;
      if ( !pushSegStack(&stack, frame, av_frame) )
      { LD->comp.filledVars = ci->arity+nvars;
	nvars = MEMORY_OVERFLOW;
	goto error_unwind;
      }

      head = &f->arguments[0];
      goto next_head;
    }

    /* check \+ Goal for singletons on Goal.  These are variables introduced
       inside the goal and only used once.
    */

    if ( f->definition == FUNCTOR_not_provable1 && control && !ci->islocal)
    { Buffer obv;
      ssize_t start_vars;

      ci->head_unify = false;

      if ( (obv=ci->branch_vars) == NULL )
      { initBuffer(&ci->branch_varbuf);
	ci->branch_vars = (Buffer)&ci->branch_varbuf;
	start_vars = 0;
      } else
	start_vars = entriesBuffer(ci->branch_vars, branch_var);

      frame.kind		 = AV_NOT_AFTER;
      frame.f			 = f;
      frame.obv			 = obv;
      frame.start_vars		 = start_vars;
      frame.argn_next		 = argn;
      frame.control		 = control;
      frame.depth_before_entry = depth - 1;
      if ( !pushSegStack(&stack, frame, av_frame) )
      { LD->comp.filledVars = ci->arity+nvars;
	nvars = MEMORY_OVERFLOW;
	goto error_unwind;
      }

      head = &f->arguments[0];
      goto next_head;
    }

    /* Find leading unifications against head arguments */

    if ( control && ci->head_unify )
    { if ( f->definition == FUNCTOR_equals2 )
	annotate_unification(f, ci);
      else if ( f->definition != FUNCTOR_comma2 )
	ci->head_unify = false;
    }

    /* The default term processing case */

    if ( fd->arity > 0 )
    { int	new_control  = control;
      ssize_t	next_argn    = ( argn < 0 ? 0 : ci->arity );

      if ( new_control && isoff(fd, CONTROL_F) )
	new_control = false;

      frame.kind		 = AV_ARG_LOOP;
      frame.head_next		 = &f->arguments[0];
      frame.argn_next		 = next_argn;
      frame.remaining		 = fd->arity;
      frame.control		 = new_control;
      frame.depth_before_entry = depth - 1;
      if ( !pushSegStack(&stack, frame, av_frame) )
      { LD->comp.filledVars = ci->arity+nvars;
	nvars = MEMORY_OVERFLOW;
	goto error_unwind;
      }
      goto resume;
    }

    depth--;				/* arity 0: term done */
  }

  if ( control && *head != ATOM_true )	  /* e.g. atomic goals */
    ci->head_unify = false;

  if ( ci->subclausearg && (isString(*head) || isAttVar(*head)) )
  { DEBUG(MSG_COMP_ARGVAR,
	  Sdprintf("argvar for %s\n", isString(*head) ? "string" : "attvar"));
    ci->argvars++;
  }
  /*FALLTHROUGH*/

resume:
  if ( nvars < 0 )
    goto error_unwind;

  top = topOfSegStack(&stack);
  if ( top == NULL )
    goto exit;

  switch( top->kind )
  { case AV_ARG_LOOP:
    case AV_SUBCLAUSE_LOOP:
      if ( top->remaining > 0 )
      { head    = top->head_next;
	argn    = top->argn_next;
	control = top->control;
	depth   = top->depth_before_entry + 1;
	top->head_next++;
	top->argn_next++;
	top->remaining--;
	goto next_head;
      } else
      { depth = top->depth_before_entry;
	if ( top->kind == AV_SUBCLAUSE_LOOP )
	  ci->subclausearg = false;
	popTopOfSegStack(&stack);
	goto resume;
      }

    case AV_SEMI_AFTER_LEFT:
    { Functor f		     = top->f;
      ssize_t at_branch_vars = entriesBuffer(ci->branch_vars, branch_var);

      if ( at_branch_vars > top->start_vars )
      { branch_var *bv = baseBuffer(ci->branch_vars, branch_var);
	branch_var *bve;

	DEBUG(MSG_COMP_VARS, Sdprintf("Reset %d vars after left branch\n",
				      at_branch_vars - top->start_vars));

	bve = bv + at_branch_vars;
	for(bv += top->start_vars; bv < bve; bv++)
	{ bv->saved_times = bv->vdef->times;
	  bv->saved_flags = bv->vdef->flags;
	  DEBUG(MSG_COMP_VARS, Sdprintf("times=%d, flags = 0x%x\n",
					bv->vdef->times, bv->vdef->flags));
	  bv->vdef->times = 0;
	  bv->vdef->flags = 0;
	}
      } else
      { DEBUG(MSG_COMP_VARS, Sdprintf("No vars in left branch\n"));
      }

      top->kind	         = AV_SEMI_AFTER_RIGHT;
      top->at_branch_vars = at_branch_vars;
      if ( !an_next_alternative(ci) )
      { LD->comp.filledVars = ci->arity+nvars;
	nvars = MEMORY_OVERFLOW;
	goto error_unwind;
      }

      head    = &f->arguments[1];
      argn    = top->argn_next;
      control = top->control;
      depth   = top->depth_before_entry + 1;
      goto next_head;
    }

    case AV_SEMI_AFTER_RIGHT:
    { ssize_t at_end_vars = entriesBuffer(ci->branch_vars, branch_var);
      Buffer  obv         = top->obv;

      if ( at_end_vars > top->start_vars )
      { branch_var *bv0 = baseBuffer(ci->branch_vars, branch_var);
	branch_var *bv, *bve;

	DEBUG(MSG_COMP_VARS, Sdprintf("Analyse %d vars\n",
				      at_end_vars - top->start_vars));

	bve = bv0 + at_end_vars;
	for(bv = bv0+top->start_vars; bv < bve; bv++)
	{ VarDef vd = bv->vdef;

	  DEBUG(MSG_COMP_VARS,
		Sdprintf("\t %p: saved: t/f=%d/%d; t/f=%d/%d\n",
			 vd->address,
			 bv->saved_times, bv->saved_flags,
			 vd->times, vd->flags));

	  if ( (debugstatus.styleCheck&VARBRANCH_CHECK) )
	  { if ( bv->saved_times > 0 && vd->times == 0 )
	      set(vd, VD_MAYBE_UNBALANCED); /* in left, not in right */
	    if ( vd->times > 0 &&
		 !in_branch(bv0+top->start_vars,
			    bv0+top->at_branch_vars, vd->address) )
	      set(vd, VD_MAYBE_UNBALANCED); /* in right, not in left */
	  }
	  if ( (debugstatus.styleCheck&SEMSINGLETON_CHECK) )
	  { if ( (bv->saved_times == 1) || (vd->times == 1) )
	    { if ( isoff(vd, VD_MAYBE_SINGLETON) )
	      { set(vd, VD_MAYBE_SINGLETON);
		DEBUG(MSG_COMP_VARS,
		      Sdprintf("Possible singleton: %p\n", vd->address));
		ci->singletons++;
	      }
	    }
	  }
	  if ( vd->times < bv->saved_times )
	    vd->times = bv->saved_times;
	  vd->flags |= bv->saved_flags;		/* TBD: Dubious */
	  bv->saved_times = 0;
	  bv->saved_flags = 0;
	}
      }

      if ( obv == NULL )
      { discardBuffer(ci->branch_vars);
	ci->branch_vars = NULL;
      }
      an_leave_disjunction(ci);

      depth = top->depth_before_entry;
      popTopOfSegStack(&stack);
      goto resume;
    }

    case AV_NOT_AFTER:
    { ssize_t at_end_vars = entriesBuffer(ci->branch_vars, branch_var);
      Buffer  obv         = top->obv;

      if ( at_end_vars > top->start_vars )
      { branch_var *bv = baseBuffer(ci->branch_vars, branch_var);
	branch_var *bve;

	bve = bv + at_end_vars;
	for(bv += top->start_vars; bv < bve; bv++)
	{ VarDef vd = bv->vdef;

	  if ( vd->times == 1 )
	  { set(vd, VD_SINGLETON);
	    ci->singletons++;
	  }
	}
      }

      if ( obv == NULL )
      { discardBuffer(ci->branch_vars);
	ci->branch_vars = NULL;
      } else
      { seekBuffer(ci->branch_vars, top->start_vars, branch_var);
      }

      depth = top->depth_before_entry;
      popTopOfSegStack(&stack);
      goto resume;
    }
  }

  assert(0);				/* unreachable */

error_unwind:
  resetVars();				/* undoes setVarInfo() on stack cells */
  while( (top = topOfSegStack(&stack)) != NULL )
  { switch( top->kind )
    { case AV_SUBCLAUSE_LOOP:
	ci->subclausearg = false;
	break;
      case AV_SEMI_AFTER_LEFT:
      case AV_SEMI_AFTER_RIGHT:
	if ( top->obv == NULL )
	{ discardBuffer(ci->branch_vars);
	  ci->branch_vars = NULL;
	}
	break;
      case AV_NOT_AFTER:
	if ( top->obv == NULL )
	{ discardBuffer(ci->branch_vars);
	  ci->branch_vars = NULL;
	} else
	{ seekBuffer(ci->branch_vars, top->start_vars, branch_var);
	}
	break;
      case AV_ARG_LOOP:
	break;
    }
    popTopOfSegStack(&stack);
  }

exit:
  clearSegStack(&stack);
  return nvars;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Returns true on success and CYCLIC_* or *_OVERFLOW on errors (*_OVERFLOW
has not been implemented yet)
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/*	MEMORY_OVERFLOW -5 */
#define CYCLIC_HEAD    -10
#define CYCLIC_BODY    -11
/*	AVARS_MAX      -12 */

static inline bool
is_branch_local(VarDef vd)
{ return vd->an_node > 0 && isoff(vd, VD_NOSHARE);
}

/* assign_shared_slots() assigns the slots from `base` to the branch-local
   variables.  It returns the number of slots used.  Node and
   disjunction records are created in depth-first order.  This implies
   a node has a lower index than the nodes and disjunctions inside it
   and the alternatives of a disjunction are created in order.
*/

#define assign_shared_slots(ci, nvars, base) \
	LDFUNC(assign_shared_slots, ci, nvars, base)

static clsize_t
assign_shared_slots(DECL_LD CompileInfo ci, size_t nvars, clsize_t base)
{ an_node *nodes = baseBuffer(&ci->an_nodes, an_node);
  an_disj *disjs = baseBuffer(&ci->an_disjs, an_disj);
  int nn = (int)entriesBuffer(&ci->an_nodes, an_node);

  for(size_t n=ci->arity; n<nvars; n++)	/* count branch-local vars */
  { VarDef vd = LD->comp.vardefs[n];

    if ( vd->address && is_branch_local(vd) )
      nodes[vd->an_node].own++;
  }
					/* sizes, bottom-up */
  for(int i=nn-1; i>=0; i--)
  { an_node *n = &nodes[i];

    n->size = n->own + n->acc;
    if ( i > 0 )
    { an_disj *d = &disjs[n->disj];

      if ( n->size > d->size )
	d->size = n->size;
      if ( d->first == i )		/* all alternatives are done */
	nodes[d->parent].acc += d->size;
    }
  }
					/* start slots, top-down */
  nodes[0].own_next  = base;		/* the clause has no own variables */
  nodes[0].disj_next = base;
  for(int i=1; i<nn; i++)
  { an_node *n = &nodes[i];
    an_disj *d = &disjs[n->disj];

    if ( !d->placed )
    { an_node *p = &nodes[d->parent];

      d->start      = p->disj_next;
      d->placed     = true;
      p->disj_next += d->size;
    }
    n->own_next  = d->start;
    n->disj_next = d->start + n->own;
  }

  for(size_t n=ci->arity; n<nvars; n++)
  { VarDef vd = LD->comp.vardefs[n];

    if ( vd->address && is_branch_local(vd) )
      vd->offset = nodes[vd->an_node].own_next++;
  }

  return nodes[0].size;
}

#define analyse_variables2(ci, nvars, arity) \
	LDFUNC(analyse_variables2, ci, nvars, arity)
static ssize_t analyse_variables2(DECL_LD CompileInfo ci, ssize_t nvars,
				  size_t arity);

#define resetBuffer(b) do { discardBuffer(b); initBuffer(b); } while(0)

static void
discard_branch_info(CompileInfo ci)
{ resetBuffer(&ci->an_nodes);
  resetBuffer(&ci->an_disjs);
  resetBuffer(&ci->an_occs);
  resetBuffer(&ci->an_slots);
  if ( ci->an_index )
  { tmp_free(ci->an_index);
    ci->an_index = NULL;
  }
  ci->an_valid = false;
}

static int
compare_slots(const void *p1, const void *p2)
{ clsize_t s1 = *(const clsize_t*)p1;
  clsize_t s2 = *(const clsize_t*)p2;

  return s1 < s2 ? -1 : s1 > s2 ? 1 : 0;
}

static int
compare_an_refs(const void *p1, const void *p2)
{ const an_ref *r1 = p1;
  const an_ref *r2 = p2;

  return r1->term < r2->term ? -1 : r1->term > r2->term ? 1 : 0;
}

/* an_slot_sets() computes the sorted set of slots used by each
   alternative node from the recorded occurrences.  This must run after
   the slots are assigned.  Nodes are created depth-first, so a nested
   alternative has a higher index than the node holding it and we can
   compute the sets bottom-up from the sets of the nested alternatives.
*/

static bool
an_slot_sets(CompileInfo ci)
{ an_node *nodes = baseBuffer(&ci->an_nodes, an_node);
  an_disj *disjs = baseBuffer(&ci->an_disjs, an_disj);
  size_t nn      = entriesBuffer(&ci->an_nodes, an_node);
  size_t nd      = entriesBuffer(&ci->an_disjs, an_disj);
  an_occ *occs   = baseBuffer(&ci->an_occs, an_occ);
  size_t no      = entriesBuffer(&ci->an_occs, an_occ);
  size_t *start  = NULL;		/* [nn+1] occurrences per node */
  size_t *cstart = NULL;		/* [nn+1] children per node */
  clsize_t *own  = NULL;		/* [no] slots, grouped by node */
  int *children  = NULL;		/* [nn] children, grouped by node */
  tmp_buffer gather;
  bool rc = false;

  if ( nn <= 1 )
    return true;

  initBuffer(&gather);
  if ( !(start    = tmp_malloc((nn+1)*sizeof(*start))) ||
       !(cstart   = tmp_malloc((nn+1)*sizeof(*cstart))) ||
       !(own      = tmp_malloc((no+1)*sizeof(*own))) ||
       !(children = tmp_malloc(nn*sizeof(*children))) ||
       !(ci->an_index = tmp_malloc(nd*sizeof(*ci->an_index))) )
    goto out;

  memset(start,  0, (nn+1)*sizeof(*start));
  memset(cstart, 0, (nn+1)*sizeof(*cstart));
  for(size_t i=0; i<no; i++)		/* bucket the occurrences */
  { if ( occs[i].vd->address )		/* not a void variable */
      start[occs[i].node+1]++;
  }
  for(size_t i=1; i<nn; i++)
    cstart[disjs[nodes[i].disj].parent+1]++;
  for(size_t i=0; i<nn; i++)
  { start[i+1]  += start[i];
    cstart[i+1] += cstart[i];
  }
  for(size_t i=0; i<no; i++)		/* uses start[n] as fill pointer */
  { if ( occs[i].vd->address )
      own[start[occs[i].node]++] = occs[i].vd->offset;
  }
  for(size_t i=1; i<nn; i++)
    children[cstart[disjs[nodes[i].disj].parent]++] = (int)i;
  for(size_t i=nn; i>0; i--)		/* restore the start positions */
  { start[i]  = start[i-1];
    cstart[i] = cstart[i-1];
  }
  start[0] = cstart[0] = 0;

  for(size_t i=nn-1; i>0; i--)
  { an_node *n = &nodes[i];
    clsize_t *slots, *out;
    size_t count;

    seekBuffer(&gather, 0, clsize_t);
    addMultipleBuffer(&gather, &own[start[i]], start[i+1]-start[i],
		      clsize_t);
    for(size_t c=cstart[i]; c<cstart[i+1]; c++)
    { an_node *cn = &nodes[children[c]];

      addMultipleBuffer(&gather,
			baseBuffer(&ci->an_slots, clsize_t)+cn->slots,
			cn->nslots, clsize_t);
    }

    slots = baseBuffer(&gather, clsize_t);
    count = entriesBuffer(&gather, clsize_t);
    if ( count > 1 )
    { qsort(slots, count, sizeof(*slots), compare_slots);
      out = slots;
      for(size_t j=1; j<count; j++)
      { if ( slots[j] != *out )
	  *++out = slots[j];
      }
      count = out-slots+1;
    }
    n->slots  = entriesBuffer(&ci->an_slots, clsize_t);
    n->nslots = count;
    addMultipleBuffer(&ci->an_slots, slots, count, clsize_t);
  }

  for(size_t i=0; i<nd; i++)
  { an_ref *r = &ci->an_index[i];

    r->term   = disjs[i].term;
    r->first  = disjs[i].first;
    r->second = disjs[i].second;
  }
  qsort(ci->an_index, nd, sizeof(*ci->an_index), compare_an_refs);
  ci->an_nindex = nd;
  ci->an_valid  = true;
  rc = true;

out:
  discardBuffer(&gather);
  if ( start )    tmp_free(start);
  if ( cstart )   tmp_free(cstart);
  if ( own )      tmp_free(own);
  if ( children ) tmp_free(children);

  return rc;
}

/* Find the slot sets of the alternatives of the disjunction `term`.
   Fails if the analysis did not see the disjunction.
*/

static bool
an_find_slot_sets(CompileInfo ci, Word term, slot_set *a, slot_set *b)
{ if ( ci->an_valid )
  { an_ref key = { .term = term };
    an_ref *r = bsearch(&key, ci->an_index, ci->an_nindex,
			sizeof(*ci->an_index), compare_an_refs);

    if ( r && r->second > 0 )
    { const clsize_t *base = baseBuffer(&ci->an_slots, clsize_t);
      an_node *na = an_node_ptr(ci, r->first);
      an_node *nb = an_node_ptr(ci, r->second);

      a->slots = base+na->slots;
      a->size  = na->nslots;
      b->slots = base+nb->slots;
      b->size  = nb->nslots;

      return true;
    }
  }

  return false;
}

/* moved_unify_vars() handles unifications against head arguments
   that the compiler moves into the head (see annotate_unify()).  The
   variables of such a value have their first occurrence in the head
   argument it is unified against, so choose_arg_slots() may not move
   them to the slot of an argument that is unified later.
*/

#define moved_unify_vars(ci) LDFUNC(moved_unify_vars, ci)
static bool
moved_unify_vars(DECL_LD CompileInfo ci)
{ for(int j=0; j<ci->arity; j++)
  { VarDef avd = LD->comp.vardefs[j];
    term_agenda agenda;
    Word p;

    if ( !avd->address ||		/* not a variable of this clause */
	 isoff(avd, VD_ARGUMENT) || !avd->arg_value )
      continue;
    initTermAgenda(&agenda, 1, avd->arg_value);
    while( (p=nextTermAgenda(&agenda)) )
    { if ( isVarInfo(*p) )
      { VarDef vd = varInfo(*p);

	if ( vd->head_arg < 0 || vd->head_arg > j )
	  vd->head_arg = j;
      } else if ( isTerm(*p) )
      { if ( !pushWorkAgenda(&agenda, arityTerm(*p), argTermP(*p, 0)) )
	{ clearTermAgenda(&agenda);
	  return false;
	}
      }
    }
    clearTermAgenda(&agenda);
  }

  return true;
}

/* choose_arg_slots() implements the argument slot reuse of clauses
   compiled with the flag `optimise`.  The slot of a head argument that
   is not a variable is dead after the head unified it.  If the last
   call of the body needs a variable at the same argument position, we
   store the variable in that slot.  The last call then needs no L_VAR
   move for this argument.  This requires the first occurrence of the
   variable to be after the head unified the argument, i.e., in the
   same or a later head argument or in the body.

   Clauses for which this applies have CL_ARGS_REUSED.  Choicepoints and
   the debugger need the original arguments.  See saveArgsFrame().  A
   clause with a cut in its body is typically started while there is a
   choicepoint for its frame.  Saving the arguments then costs more than
   the moves we avoid, so we do not reuse argument slots in such
   clauses.
*/

#define choose_arg_slots(ci, head, body) \
	LDFUNC(choose_arg_slots, ci, head, body)

static void
choose_arg_slots(DECL_LD CompileInfo ci, Word head, Word body)
{ Definition def = ci->clause->predicate;
  size_t arity = ci->arity;
  Word g = body;
  Word h = head;

  deRef(h);
  if ( ci->islocal ||
       !truePrologFlag(PLFLAG_OPTIMISE) ||
       ison(def, P_DYNAMIC) ||
       ison(ci->clause, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
    return;

  deRef(g);
  while( isTerm(*g) && functorTerm(*g) == FUNCTOR_comma2 )
  { Word c = argTermP(*g, 0);

    deRef(c);
    if ( *c == ATOM_cut )		/* expects alternatives: saving the */
      return;				/* arguments costs more than it gains */
    g = argTermP(*g, 1);
    deRef(g);
  }
  if ( !isTerm(*g) )
    return;

  FunctorDef fd = valueFunctor(functorTerm(*g));
  if ( ison(fd, CONTROL_F) || fd->functor == FUNCTOR_colon2 )
    return;
  if ( !moved_unify_vars(ci) )		/* no memory: do not reuse */
    return;

  size_t n = fd->arity < arity ? fd->arity : arity;

  if ( n > MAX_REUSED_ARGS )		/* see reusedArgsClause() */
    n = MAX_REUSED_ARGS;
  Word harg = argTermP(*h, 0);
  Word garg = argTermP(*g, 0);

  for(size_t i=0; i<n; i++)
  { Word hp = harg+i;
    Word gp = garg+i;

    deRef(hp);
    deRef(gp);
    if ( isVarInfo(*hp) || !isVarInfo(*gp) )
      continue;				/* slot used or no variable */
    if ( varIndex(*gp) < arity )
      continue;				/* a head argument variable */

    VarDef vd = varInfo(*gp);
    if ( vd->times < 2 || vd->arg_slot >= 0 )
      continue;
    if ( vd->head_arg >= 0 ? vd->head_arg < (int)i
			   : (vd->an_node > 0 || ison(vd, VD_NOSHARE)) )
      continue;

    vd->arg_slot = (int)i;
    ci->args_reused |= 1U<<i;
  }
}

#define analyse_variables(head, body, ci) LDFUNC(analyse_variables, head, body, ci)
static ssize_t
analyse_variables(DECL_LD Word head, Word body, CompileInfo ci)
{ ssize_t nvars = 0;
  size_t arity = ci->arity;
  ssize_t rc;

  resetVarDefs(arity);

  ci->branch_vars = NULL;
  ci->singletons  = 0;
  initBuffer(&ci->an_nodes);
  initBuffer(&ci->an_disjs);
  initBuffer(&ci->an_occs);
  initBuffer(&ci->an_slots);
  ci->an_index = NULL;
  ci->an_nindex = 0;
  ci->an_valid = false;
  if ( !an_new_node(ci, -1, -1) )	/* node 0: the clause */
  { discard_branch_info(ci);
    return MEMORY_OVERFLOW;
  }

  if ( head )
  { Word h = head;

    deRef(h);
    if ( arity > 0 )		/* argument by argument: see head_arg */
    { Word arg = argTermP(*h, 0);

      for(size_t i=0; i<arity; i++, arg++)
      { ssize_t nv0 = nvars;

	if ( (nvars = analyseVariables2(arg, nvars, i, ci, 1, false)) < 0 )
	{ rc = nvars == AVARS_CYCLIC ? CYCLIC_HEAD : nvars;
	  goto out;
	}
	for(ssize_t n=nv0; n<nvars; n++)
	  LD->comp.vardefs[arity+n]->head_arg = (int)i;
      }
    } else if ( (nvars = analyseVariables2(h, 0, -1, ci, 0, false)) < 0 )
    { rc = nvars == AVARS_CYCLIC ? CYCLIC_HEAD : nvars;
      goto out;
    }
  }
  if ( body )
  { if ( (nvars = analyseVariables2(body, nvars, arity, ci, 0, true)) < 0 )
    { rc = nvars == AVARS_CYCLIC ? CYCLIC_BODY : nvars;
      goto out;
    }
  }
  ci->args_reused = 0;
  if ( head && body && arity > 0 )
    choose_arg_slots(ci, head, body);
  rc = analyse_variables2(ci, nvars, arity);
  if ( rc == true && !an_slot_sets(ci) )
  { resetVars();
    rc = MEMORY_OVERFLOW;
  }

out:
  if ( rc != true )
    discard_branch_info(ci);
  else
    resetBuffer(&ci->an_occs);
  return rc;
}

static ssize_t
analyse_variables2(DECL_LD CompileInfo ci, ssize_t nvars, size_t arity)
{ ssize_t nv;
  size_t body_voids = 0;
  bool share = ( !ci->islocal &&
		 entriesBuffer(&ci->an_nodes, an_node) > 1 );
  clsize_t nshared = 0;			/* # branch-local variables */
  size_t saved = POPCOUNT64(ci->args_reused); /* see saveArgsFrame() */
  clsize_t next_slot = (clsize_t)(arity+saved); /* next non-shared slot */
  size_t moved = 0;			/* # vars in argument slots */

  if ( ci->warning_list	)
    get_variable_names(ci);

  for(size_t n=0; n<arity+nvars; n++)
  { VarDef vd = LD->comp.vardefs[n];

    assert(vd->functor == FUNCTOR_dvard1);
    if ( !vd->address )
      continue;
    if ( vd->name && (debugstatus.styleCheck&SEMSINGLETON_CHECK) )
    { if ( ison(vd, VD_MAYBE_SINGLETON|VD_SINGLETON) &&
	   atom_is_named_var(vd->name) > 0 )
      { const char *type = ( ison(vd, VD_MAYBE_SINGLETON) ?
				  "branch_singleton" : "negation_singleton" );
	compiler_warning(ci, type, vd->address);
      } else if ( vd->times > 1 && atom_is_named_var(vd->name) < 0 )
	compiler_warning(ci, "multiton", vd->address);
    }
    if ( vd->times == 1 && !ci->islocal ) /* ISVOID */
    { *vd->address = vd->saved;
      vd->address = (Word) NULL;
      if (n >= arity)
	body_voids++;
    } else if ( vd->arg_slot >= 0 )	/* see choose_arg_slots() */
    { vd->offset = (clsize_t)vd->arg_slot;
      moved++;
    } else if ( share && n >= arity )
    { if ( is_branch_local(vd) )
	nshared++;			/* see assign_shared_slots() */
      else
	vd->offset = next_slot++;
    } else if ( n >= arity )
      vd->offset = (clsize_t)(n + ci->argvars - body_voids - moved + saved);
    else
      vd->offset = (clsize_t)(n + ci->argvars - body_voids);
  }

  LD->comp.filledVars = arity + nvars;

  if ( share )
  { clsize_t base = next_slot;

    nv = base;
    if ( nshared > 0 )
    { nv += assign_shared_slots(ci, arity+nvars, base);
      ci->clause->flags |= CL_SHARED_SLOTS;
      ci->clause->shared_base = base;
    }
  } else
  { nv = nvars + arity + ci->argvars - body_voids - moved + saved;
  }
  ci->clause->flags |= ci->args_reused << CL_ARGS_REUSED_SHIFT;
  if ( nv > MAX_VARIABLES )
    return AVARS_MAX;

  // Safe as nv < MAX_VARIABLES
  ci->clause->prolog_vars = (clsize_t)nv;
  ci->clause->variables   = (clsize_t)nv;
  ci->cut.nextvar	  = nv;
  ci->vartablesize	  = (int)((nv + BITSPERINT-1)/BITSPERINT);

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The compiler  itself.   First  it  calls  analyseVariables().  Next  the
arguments  of  the  head  and  the subclauses are compiled.  Finally the
bindings made by analyseVariables() are undone and the clause  is  saved
in the heap.

compileClause() maintains an array of  `used_var' (used variables). This
is to( determine when a variable is used   for the first time and thus a
FIRSTVAR instruction is to be generated instead of a VAR one.

Note that the `variables' field of a clause is filled with the number of
variables in the frame AND the arity.   This  saves  us  the  frame-size
calculation at runtime.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define isConjunction(w) hasFunctor(w, FUNCTOR_comma2)

#define A_HEAD		0x01		/* argument in head */
#define A_BODY		0x02		/* argument in body */
#define A_ARG		0x04		/* sub-argument */
#define A_RIGHT		0x08		/* rightmost argument */
#define A_NOARGVAR	0x10		/* do not compile using ci->argvar */

#define BLOCK(s) do { s; } while (0)

static void Output_0(CompileInfo ci, vmi c);

#define Output_a(ci,c)		addBuffer(&(ci)->codes, c, code)
#define Output_an(ci,p,n)	addMultipleBuffer(&(ci)->codes, p, n, code)
#define Output_1(ci,c,a)	BLOCK(Output_0(ci, c); \
				      Output_a(ci, a))
#define Output_2(ci,c,a0,a1)	BLOCK(Output_1(ci, c, a0); \
				      Output_a(ci, a1))
#define Output_3(ci,c,a0,a1,a2) BLOCK(Output_2(ci, c, a0, a1); \
				      Output_a(ci, a2))
#define Output_n(ci,c,p,n)	BLOCK(Output_0(ci, c); \
				      Output_an(ci,p,n))

#define PC(ci)		entriesBuffer(&(ci)->codes, code)
#define OpCode(ci, pc)	(baseBuffer(&(ci)->codes, code)[pc])

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Variable table operations.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#if USE_LD_MACROS
#define	compileBody(Word, code, compileInfo)		LDFUNC(compileBody, Word, code, compileInfo)
#define	compileArgument(Word, int, compileInfo)		LDFUNC(compileArgument, Word, int, compileInfo)
#define	compileListFF(arg, ci)				LDFUNC(compileListFF, arg, ci)
#define	compileSimpleAddition(Word, compileInfo)	LDFUNC(compileSimpleAddition, Word, compileInfo)
#define	compileArith(Word, compileInfo)			LDFUNC(compileArith, Word, compileInfo)
#define	arithCompilable(Word)				LDFUNC(arithCompilable, Word)
#define	compileArithArgument(Word, compileInfo)		LDFUNC(compileArithArgument, Word, compileInfo)
#define	compileBodyUnify(arg, ci)			LDFUNC(compileBodyUnify, arg, ci)
#define	compileBodyEQ(arg, ci)				LDFUNC(compileBodyEQ, arg, ci)
#define	compileBodyNEQ(arg, ci)				LDFUNC(compileBodyNEQ, arg, ci)
#define	compileBodyArg3(arg, ci)			LDFUNC(compileBodyArg3, arg, ci)
#define	compileBodyMember4(arg, ci)			LDFUNC(compileBodyMember4, arg, ci)
#define	compileBodyVar1(arg, ci)			LDFUNC(compileBodyVar1, arg, ci)
#define	compileBodyNonVar1(arg, ci)			LDFUNC(compileBodyNonVar1, arg, ci)
#define	compileBodyTypeTest(functor, arg, ci)		LDFUNC(compileBodyTypeTest, functor, arg, ci)
#define	compileBodyCallContinuation(arg, ci)		LDFUNC(compileBodyCallContinuation, arg, ci)
#define	compileBodyShift(arg, ci, for_copy)		LDFUNC(compileBodyShift, arg, ci, for_copy)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static boolex_t	compileBody(Word, code, compileInfo *);
static boolex_t	compileArgument(Word, int, compileInfo *);
static boolex_t	compileSubClause(Word, code, compileInfo *);
static bool	isFirstVarSet(VarTable vt, int n);
static clsize_t	balanceVars(VarTable, VarTable, compileInfo *);
static void	orVars(VarTable, VarTable);
static bool	compileListFF(word arg, compileInfo *ci);
static bool	compileSimpleAddition(Word, compileInfo *);
#if O_COMPILE_ARITH
static boolex_t	compileArith(Word, compileInfo *);
static bool	arithCompilable(Word);
static bool	compileArithArgument(Word, compileInfo *);
#endif
#if O_COMPILE_IS
static boolex_t	compileBodyUnify(Word arg, compileInfo *ci);
static boolex_t	compileBodyEQ(Word arg, compileInfo *ci);
static boolex_t	compileBodyNEQ(Word arg, compileInfo *ci);
static boolex_t	compileBodyArg3(Word arg, compileInfo *ci);
static boolex_t	compileBodyMember4(Word arg, compileInfo *ci);
#endif
static boolex_t	compileBodyVar1(Word arg, compileInfo *ci);
static boolex_t	compileBodyNonVar1(Word arg, compileInfo *ci);
static boolex_t	compileBodyTypeTest(functor_t functor, Word arg,
				    compileInfo *ci);
static boolex_t	compileBodyCallContinuation(Word arg, compileInfo *ci);
static boolex_t	compileBodyShift(Word arg, compileInfo *ci, int for_copy);
static void	initMerge(CompileInfo ci);
static bool	mergeInstructions(CompileInfo ci, const vmi_merge *m, vmi c);
static bool	try_fast_condition(CompileInfo ci, size_t tc_or);

#undef LDFUNC_DECLARATIONS

#define isIndexedVarTerm(w) LDFUNC(isIndexedVarTerm, w)
static inline int
isIndexedVarTerm(DECL_LD word w)
{ if ( isVarInfo(w) )
  { VarDef v = varInfo(w);
    return v->offset;
  }

  return -1;
}

static void
clearVarTable(compileInfo *ci)
{ unsigned int *pi = ci->used_var->entry;
  unsigned int n   = ci->vartablesize;

  ci->used_var->isize = n;
  while(n-- > 0)
    *pi++ = 0;
}

static bool
isFirstVarSet(VarTable vt, int n)
{ unsigned int m  = 1U << (n % BITSPERINT);
  unsigned int *p = &vt->entry[n / BITSPERINT];

  if ( (*p & m) )
    return false;
  *p |= m;
  return true;
}


static bool
isFirstVar(VarTable vt, int n)
{ unsigned int m  = 1U << (n % BITSPERINT);
  unsigned int *p = &vt->entry[n / BITSPERINT];

  return (*p & m) == 0;
}


#define argUnifiedTo(w) LDFUNC(argUnifiedTo, w)
static bool
argUnifiedTo(DECL_LD word w)
{ VarDef v = varInfo(w);

  if ( ison(v, VD_ARGUMENT) )
    return !!v->arg_value;

  return false;
}

#define argMoveUnify(w) LDFUNC(argMoveUnify, w)
static Word
argMoveUnify(DECL_LD word w)
{ VarDef v = varInfo(w);

  if ( ison(v, VD_ARGUMENT) && isoff(v, VD_ARGUMENT_DONE) )
  { set(v, VD_ARGUMENT_DONE);
    return v->arg_value;
  }

  return NULL;
}



/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Emit  C_VAR  statements  for  all  variables  that  are  claimed  to  be
uninitialised in valt1 and initialised in valt2.   It is quite common to
have sequences C_VAR(5), C_VAR(6),  ...   Such  sequences are translated
into C_VAR_N(5,4), where the example 4 represents the sequence length.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct c_var_state
{ size_t at;
  size_t count;
} c_var_state;

static void
c_var(c_var_state *s, size_t at, compileInfo *ci)
{ if ( s->count == 0 )
  { s->count = 1;
    s->at = at;
  } else if ( at == s->at+1 )
  { s->count++;
  } else
  { if ( s->count == 1 )
      Output_1(ci, C_VAR, s->at);
    else
      Output_2(ci, C_VAR_N, s->at, s->count);
    s->at = at;
    s->count = 1;
  }
}


static clsize_t
balanceVars(VarTable valt1, VarTable valt2, compileInfo *ci)
{ unsigned int *p1 = &valt1->entry[0];
  unsigned int *p2 = &valt2->entry[0];
  unsigned int vts = ci->vartablesize;
  unsigned int n;
  clsize_t done = 0;
  c_var_state vstate = {0};

  for( n = 0; n < vts; p1++, p2++, n++ )
  { unsigned int m = (~(*p1) & *p2);

    if ( m )
    { unsigned int i;

      for(i = 0; i < BITSPERINT; i++)
      { if ( m & (1U << i) )
	{ c_var(&vstate, VAROFFSET(n * BITSPERINT + i), ci);
	  done++;
	}
      }
    }
  }
  if ( vstate.count )
    c_var(&vstate, 0, ci);

  return done;
}

/* balanceSlots() is balanceVars() for the slot sets of two alternatives
   of a disjunction.  It emits C_VAR for the slots in `need` that are not
   in `have` and not in `entry`, the variables initialised before the
   disjunction.
*/

static void
balanceSlots(VarTable entry, slot_set *have, slot_set *need,
	     compileInfo *ci)
{ const clsize_t *h = have->slots, *he = h+have->size;
  const clsize_t *n = need->slots, *ne = n+need->size;
  c_var_state vstate = {0};

  for(; n < ne; n++)
  { while( h < he && *h < *n )
      h++;
    if ( (h < he && *h == *n) || !isFirstVar(entry, *n) )
      continue;
    c_var(&vstate, VAROFFSET(*n), ci);
  }
  if ( vstate.count )
    c_var(&vstate, 0, ci);
}

static void
setSlots(VarTable vt, slot_set *set)
{ for(size_t i=0; i<set->size; i++)
    isFirstVarSet(vt, set->slots[i]);
}

static void
orVars(VarTable valt1, VarTable valt2)
{ unsigned int *p1 = &valt1->entry[0];
  unsigned int *p2 = &valt2->entry[0];
  unsigned int n;

  for( n = 0; n < valt1->isize; n++ )
    *p1++ |= *p2++;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
setVars() marks all variables that appear in the argument term.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define setVars(t, vt) LDFUNC(setVars, t, vt)
static void
setVars(DECL_LD Word t, VarTable vt)
{ segstack stack;
  Word     sbuf[512];
  int      index;

  initSegStack(&stack, sizeof(Word), sizeof(sbuf), sbuf);

  for(;;)
  { deRef(t);
    if ( (index = isIndexedVarTerm(*t)) >= 0 )
    { isFirstVarSet(vt, index);
    } else if ( isTerm(*t) )
    { ssize_t arity = arityTerm(*t);

      if ( arity > 0 )
      { Word a = argTermP(*t, 0);
	ssize_t i;

	for(i = arity-1; i >= 1; i--)
	{ Word ap = a + i;
	  if ( !pushSegStack(&stack, ap, Word) )
	    outOfCore();
	}
	t = a;
	continue;
      }
    }

    if ( !popSegStack(&stack, &t, Word) )
      break;
  }

  clearSegStack(&stack);
}


static VarTable
copyVarTable(VarTable to, VarTable from)
{ unsigned int *t = to->entry;
  unsigned int *f = from->entry;
  unsigned int n  = from->isize;

  to->isize = n;
  while(n-- > 0)
    *t++ = *f++;

  return to;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Reset all variables we initialised to the variable analysis  functor  to
become variables again.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
resetVars(DECL_LD)
{ int n;

  for(n=0; n < LD->comp.filledVars; n++)
  { VarDef vd = LD->comp.vardefs[n];

    if ( vd->address )
    { *vd->address = vd->saved;
    }
  }

  LD->comp.filledVars = 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
True if p points to a first-var allocated at *i.  P is dereferenced.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define isFirstVarP(p, ci, i) LDFUNC(isFirstVarP, p, ci, i)
static bool
isFirstVarP(DECL_LD Word p, compileInfo *ci, int *i)
{ int idx;

  deRef(p);
  if ( (idx=isIndexedVarTerm(*p)) >= 0 &&
       varIndex(*p) >= (size_t)ci->arity &&
       isFirstVar(ci->used_var, idx) )
  { *i = idx;
    succeed;
  }

  fail;
}


static size_t
allocChoiceVar(CompileInfo ci)
{
#if 0
  int var = VAROFFSET(ci->cut.nextvar);

  if ( ++ci->cut.nextvar > ci->clause->variables )
  { ci->clause->variables = ci->cut.nextvar;
    if ( ci->clause->variables == 0 )
      return PL_error(NULL, 0, NULL, ERR_REPRESENTATION,
		      ATOM_max_frame_size);
  }
#else
  size_t var = VAROFFSET(ci->clause->variables++);

  if ( ci->clause->variables == 0 )
    return PL_error(NULL, 0, NULL, ERR_REPRESENTATION,
		    ATOM_max_frame_size);
#endif

  return var;
}


		 /*******************************
		 *	   TARGET MODULES	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Get the target module for Module:Term or Goal@Module. This is only valid
if Module is either an atom  or   a  non-first-var. Other cases raise an
error.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define getTargetModule(tm, t, ci) LDFUNC(getTargetModule, tm, t, ci)
static int
getTargetModule(DECL_LD target_module *tm, Word t, CompileInfo ci)
{ int iv;

  deRef(t);
  if ( (iv=isIndexedVarTerm(*t)) >= 0 )
  { if ( ci->islocal || !isFirstVar(ci->used_var, iv) )
    { if ( ci->islocal )
      { int rc;

	if ( (rc=link_local_var(t, iv, ci)) != true )
	  return rc;
      }
      tm->var_index = iv;
      tm->type = TM_VAR;
    } else
    { PL_error(NULL, 0, NULL, ERR_INSTANTIATION);
      return false;
    }
  } else if ( isTextAtom(*t) )
  { tm->module = lookupModule(word2atom(*t));
    tm->type = TM_MODULE;
    if ( !ci->islocal && tm->module->class == ATOM_temporary )
      return PL_error(NULL, 0, "temporary module", ERR_PERMISSION,
		      ATOM_reference, ATOM_module, pushWordAsTermRef(t));

  } else
  { resetVars();
    PL_error(NULL, 0, NULL,
	     ERR_TYPE, ATOM_module, pushWordAsTermRef(t));
    popTermRef();
    return false;
  }

  return true;
}


static bool
pushTargetModule(target_module *tm, CompileInfo ci)
{ if ( tm->type == TM_MODULE )
  { Output_1(ci, B_ATOM, tm->module->name);
    PL_register_atom(tm->module->name);
  } else					/* TBD: Handle islocal */
  { int index = tm->var_index;

    Output_1(ci, B_ARGVAR, VAROFFSET(index));   /* Writing to a @ or : term */
  }

  return true;
}



		 /*******************************
		 *     FUSING INSTRUCTIONS	*
		 *******************************/

/* fuseClauseCodes() replaces the opcode of A by F_A__B__... for each
 * chain declared as FUSE(Level, A, B, ...) in pl-vmi.c, preferring the
 * longest chain.  The code keeps B, ... and their positions, so jumps
 * into B, code walkers and saved code are not affected: decode() maps
 * F_A__B__... to A.  The instruction at B is fused on its own, which
 * is used if B is reached otherwise.  setBreak() undoes the fusing of
 * the chains that contain a breakpoint.
 *
 * Clauses are fused lazily: fuseDefinition() fuses the clauses of a
 * predicate when it gets its first supervisor (S_VIRGIN, see
 * setDefaultSupervisor()) and sets P_FUSED, after which
 * assertDefinition_() fuses each new clause before it is published.
 * Loading thus does not pay for predicates that never run.
 */

#if O_VMI_FUSE
typedef struct
{ vmi	f;				/* Fused instruction */
  int	count;				/* Instructions in the chain */
  vmi	vmis[FUSED_MAX_CHAIN];		/* The chain */
} fused_vmi;

static const fused_vmi fused_vmis[] =
{
#define FUSED_ENTRY(f, n, ...) { f, n, { __VA_ARGS__ } },
  FOREACH_FUSED_CALL(FUSED_ENTRY)
#undef FUSED_ENTRY
  { I_HIGHEST, 0, { 0 } }
};

/* For each instruction, the chains that start with it, longest first */

static const fused_vmi **fused_by_first[I_HIGHEST];

static int
cmp_fused_length(const void *p1, const void *p2)
{ const fused_vmi *f1 = *(const fused_vmi **)p1;
  const fused_vmi *f2 = *(const fused_vmi **)p2;

  return f2->count - f1->count;
}

static void
initFused(void)
{ static const fused_vmi *index[VMI_FUSED_COUNT + I_HIGHEST];
  size_t n = 0;

  for(vmi op = 0; op < I_HIGHEST; op++)
  { size_t start = n;

    for(const fused_vmi *f = fused_vmis; f->f != I_HIGHEST; f++)
    { if ( f->vmis[0] == op )
	index[n++] = f;
    }
    if ( n > start )
    { qsort(&index[start], n-start, sizeof(index[0]), cmp_fused_length);
      index[n++] = NULL;
      fused_by_first[op] = &index[start];
    }
  }
}

void
fuseClauseCodes(Code PC, Code end)
{ while( PC < end )
  { vmi op = decode(*PC);
    Code next = stepPC(PC);
    const fused_vmi **fp = fused_by_first[op];

    if ( fp && next < end )
    { vmi ops[FUSED_MAX_CHAIN];
      Code pc = next;
      int nops = 1;

      ops[0] = op;
      for( ; *fp; fp++)
      { const fused_vmi *f = *fp;

	while( nops < f->count && pc < end )
	{ ops[nops++] = decode(*pc);
	  pc = stepPC(pc);
	}
	if ( nops >= f->count &&
	     memcmp(ops, f->vmis, sizeof(vmi)*f->count) == 0 )
	{ *PC = encode(f->f);
	  break;
	}
      }
    }

    PC = next;
  }
}

/* Fuse the clauses of `def` (see above).  The clauses may be running,
 * which is safe as a fused opcode runs the same instructions.  We hold
 * L_BREAK, so setBreak() cannot place a breakpoint inside a chain
 * between our test and our store.  Clauses that have breakpoints stay
 * unfused (stepPC() would need L_BREAK).  A clause added while we set
 * P_FUSED may be missed: it then runs unfused.
 */

void
fuseDefinition(Definition def)
{
#if O_PLMT
  GET_LD
#endif

  if ( ison(def, P_FUSED|P_FOREIGN|P_THREAD_LOCAL) )
    return;
  ATOMIC_OR(&def->flags, P_FUSED);

  acquire_def(def);
  PL_LOCK(L_BREAK);
  for(ClauseRef c = def->impl.clauses.first_clause; c; c = c->next)
  { Clause cl = c->value.clause;

    if ( isoff(cl, HAS_BREAKPOINTS) )
      fuseClauseCodes(cl->codes, cl->codes+cl->code_size);
  }
  PL_UNLOCK(L_BREAK);
  release_def(def);
}

/* The length of the chain executed by the encoded instruction `op` or
 * 1 if `op` is not fused.
 */

static int
fusedChainLength(code op)
{ if ( op != encode(decode(op)) )
  { for(const fused_vmi *f = fused_vmis; f->f != I_HIGHEST; f++)
    { if ( encode(f->f) == op )
	return f->count;
    }
  }

  return 1;
}

#else /*O_VMI_FUSE*/

void
fuseClauseCodes(Code PC, Code end)
{ (void)PC;
  (void)end;
}

void
fuseDefinition(Definition def)
{ (void)def;
}

static int
fusedChainLength(code op)
{ (void)op;
  return 1;
}

#endif /*O_VMI_FUSE*/


		 /*******************************
		 *      INSTRUCTION MERGING	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
These  functions  provide  a  small    state-machine   that  merges  new
instructions with the previous one. The  declarations of which sequences
to merge are defined in initVMIMerge().

TBD: After reduction, we should try reducing   with the previous one, as
in: X, Y, Z --> X, YZ --> XYZ.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static vmi_merge *merge_def[I_HIGHEST];

static size_t
mergeCount(vmi_merge *m)
{ size_t count = 0;

  while(m->code != I_HIGHEST)
    m++, count++;

  return count;
}

static void
addMerge(vmi c, vmi_merge *m)
{ if ( merge_def[c] )
  { size_t n = mergeCount(merge_def[c]);

    merge_def[c] = realloc(merge_def[c], sizeof(*m)*(n+2));
    merge_def[c][n] = *m;
    merge_def[c][n+1].code = I_HIGHEST;
  } else
  { merge_def[c] = malloc(sizeof(*m)*2);
    merge_def[c][0] = *m;
    merge_def[c][1].code = I_HIGHEST;
  }
}

static void
mergeSeq(vmi c1, vmi c2, vmi op, int ac, ...)
{ va_list args;
  vmi_merge m;
  int i;

  m.code     = c2;
  m.how      = VMI_REPLACE;
  m.merge_op = op;
  m.merge_ac = ac;

  va_start(args, ac);
  for(i=0; i<ac; i++)
    m.merge_av[i] = va_arg(args, code);
  va_end(args);

  addMerge(c1, &m);
}

static void
mergeStep(vmi c1, vmi c2)
{ vmi_merge m;

  memset(&m, 0, sizeof(m));
  m.code = c2;
  m.how  = VMI_STEP_ARGUMENT;

  addMerge(c1, &m);
}


static void
initVMIMerge(void)
{ mergeStep(H_VOID_N, H_VOID);

  mergeSeq(H_VOID,   H_VOID,	   H_VOID_N,	 1, (code)2);
  mergeSeq(H_VOID,   I_ENTER,	   I_ENTER,	 0);
  mergeSeq(H_VOID_N, I_ENTER,	   I_ENTER,	 0);
  mergeSeq(H_VOID,   I_EXITFACT,   I_EXITFACT,	 0);
  mergeSeq(H_VOID_N, I_EXITFACT,   I_EXITFACT,	 0);
  mergeSeq(H_VOID,   I_SSU_COMMIT, I_SSU_COMMIT, 0);
  mergeSeq(H_VOID_N, I_SSU_COMMIT, I_SSU_COMMIT, 0);
  mergeSeq(H_VOID,   I_SSU_CHOICE, I_SSU_CHOICE, 0);
  mergeSeq(H_VOID_N, I_SSU_CHOICE, I_SSU_CHOICE, 0);
  mergeSeq(H_VOID,   H_POP,	   H_POP,	 0);
  mergeSeq(H_VOID_N, H_POP,	   H_POP,	 0);
}


static void
cleanupMerge(void)
{ for(int i=0; i<I_HIGHEST; i++)
  { if ( merge_def[i] )
    { free(merge_def[i]);
      merge_def[i] = NULL;
    }
  }
}


static void
initMerge(CompileInfo ci)
{ ci->mstate.candidates = NULL;
}


static bool
mergeInstructions(CompileInfo ci, const vmi_merge *m, vmi c)
{ for(; m->code != I_HIGHEST; m++)
  { if ( m->code == c )
    { switch(m->how)
      { case VMI_REPLACE:
	{ DEBUG(2,
		Sdprintf("Replacing %s at %d due to %s)\n",
			 codeTable[decode(OpCode(ci,ci->mstate.merge_pos))].name,
			 ci->mstate.merge_pos,
			 codeTable[c].name));
	  seekBuffer(&ci->codes, ci->mstate.merge_pos, code);
	  ci->mstate.candidates = NULL;
	  Output_n(ci, m->merge_op, m->merge_av, m->merge_ac);
	  return true;
	}
	case VMI_STEP_ARGUMENT:
	{ DEBUG(2,
		Sdprintf("Stepping argument of %s from %ld\n",
			 codeTable[decode(OpCode(ci, ci->mstate.merge_pos))].name,
			 OpCode(ci, ci->mstate.merge_pos+1)));
	  OpCode(ci, ci->mstate.merge_pos+1)++;
	  return true;
	}
      }
      break;
    }
  }

  return false;
}


static void				/* inline is slower! */
Output_0(CompileInfo ci, vmi c)
{ const vmi_merge *m;

  if ( (m=ci->mstate.candidates) )
  { if ( mergeInstructions(ci, m, c) )
      return;
    ci->mstate.candidates = NULL;
  }

  if ( (m = merge_def[c]) )
  { ci->mstate.candidates = m;
    ci->mstate.merge_pos = PC(ci);
  }

  addBuffer(&(ci)->codes, encode(c), code);
}


		 /*******************************
		 *	CODE GENERATION		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
compileClause()

This is the entry-point of the compiler. The `head' and `body' arguments
are dereferenced pointers to terms. `proc' is the procedure to which the
clause should be added and `module' the compilation context module. This
may be different from the definition-module of `proc' if a clause of the
form `module1:head :- body' is compiled,  `module1' is used to determine
`proc', while the currently loading module is in `module' and is used to
relate terms to procedures in the body.

A special consideration is the compilation   of  goals to support call/1
(see I_CALL1 in pl-wam.c). When compiling  such clauses, lTop points
to the location to build the new   clause and `head' is the NULL-pointer
to indicate our clause has no head.   After compilation, the stack looks
as below:

	Old lTop --> LocalFrame
		     Pseudo arguments
		     Normal body variables
		     VM instructions
		     Clause structure
		     ClauseRef struct
	lTop     -->

This routine fills all from  the  `Pseudo   arguments'  and  part of the
LocalFrame structure:

	FR->clause	Point to the ClauseRef struct
	FR->context	Module argument
	FR->predicate	getProcDefinition(proc)

Using `local' compilation, all variables are   shared  with the original
goal-term and therefore initialised. This implies   there  is no need to
play around with variable tables.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* The compiler holds a reference to each procedure it calls (see
   lookupBodyProcedureRef()) until the clause is registered, which adds
   a reference for each call (register_clause_symbols()).  Local clauses
   are not registered.  Their code lives on the local stack, which
   procedure GC cannot safely scan, so they call permanent procedures
   (lookupBodyProcedure()).
*/

static void
release_compile_procs(CompileInfo ci)
{ Procedure *p = baseBuffer(&ci->procs, Procedure);
  Procedure *e = topBuffer(&ci->procs, Procedure);

  for(; p < e; p++)
    releaseProcedureRef(*p);
  discardBuffer(&ci->procs);
}

ssize_t
compileClause(DECL_LD Clause *cp, Word head, Word body,
	      Procedure proc, Module module, term_t warnings,
	      int flags)
{ compileInfo   _ci;			/* data base for the compiler */
  CompileInfo   ci = &_ci;
  struct clause clause = {0};
  Clause cl;
  Definition def = getProcDefinition(proc);
  VarTable used_var_heap = NULL;	/* used_var if allocated */
  ssize_t rc;

  ci->progress = 0;
  initBuffer(&ci->codes);
  initBuffer(&ci->procs);

  if ( head )
  { ci->islocal       = false;
    ci->local_atoms   = ison(def, P_LOCALISED);
    ci->subclausearg  = false;
    ci->arity         = (int)def->functor->arity;
    ci->procedure     = proc;
    ci->argvars       = 0;
    ci->head_unify    = ( (flags&SSU_CHOICE_CLAUSE) ||
			  ( !(flags & (SSU_COMMIT_CLAUSE)) &&
			    isoff(def, P_DYNAMIC) &&
			    truePrologFlag(PLFLAG_OPTIMISE_UNIFY)
			  )
			);
    clause.flags     = flags & (SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE);
  } else
  { Word g = varFrameP(lTop, VAROFFSET(1));

    ci->islocal      = true;
    ci->local_atoms  = false;
    ci->subclausearg = false;
    ci->argvars	     = 1;
    ci->argvar       = 1;
    ci->arity        = 0;
    ci->procedure    = NULL;		/* no LCO */
    ci->head_unify   = false;
    clause.flags     = GOAL_CLAUSE;
    *g		     = *body;
  }

  clause.predicate  = def;

  ci->clause = &clause;
  ci->module = module;
  ci->colon_context.type = TM_NONE;
#ifdef O_CALL_AT_MODULE
  ci->at_context.type = TM_NONE;
#endif
  ci->warning_list    = warnings;
  ci->warnings        = NULL;

  rc = analyse_variables(head, body, ci);

  if ( rc < 0 )
  { switch ( rc )
    { case CYCLIC_HEAD:
      case CYCLIC_BODY:
	return PL_error(NULL, 0, NULL,
			ERR_REPRESENTATION, ATOM_cyclic_term);
      case AVARS_MAX:
	return PL_error(NULL, 0, NULL,
			ERR_REPRESENTATION, ATOM_max_frame_size);
      case MEMORY_OVERFLOW:
	return PL_error(NULL, 0, NULL, ERR_NOMEM);
      case CHECK_INTERRUPT:
	return rc;
      default:
	assert(0);
    }
  }
  ci->cut.var = 0;
  ci->cut.instruction = 0;
  if ( !ci->islocal )
  { size_t vsize = sizeofVarTable(ci->vartablesize);

    if ( vsize <= VARTABLE_ALLOCA_MAX )
    { ci->used_var = alloca(vsize);
    } else if ( !(ci->used_var = used_var_heap = tmp_malloc(vsize)) )
    { resetVars();
      discard_branch_info(ci);
      discardBuffer(&ci->codes);
      discardBuffer(&ci->procs);
      return PL_error(NULL, 0, NULL, ERR_NOMEM);
    }
    clearVarTable(ci);
  } else
    ci->used_var = NULL;

  initMerge(ci);

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
First compile  the  head  of  the  term.   The  arguments  are  compiled
left-to-right.  A compound in the last argument is compiled as a "right"
term (H_RFUNCTOR or H_RLIST): as nothing follows, it needs no H_POP.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  if ( flags & (SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE) )
    Output_0(ci, I_CHP);

  if ( head && ci->arity)
  { size_t n;
    Word arg;

    for ( arg = argTermP(*head, 0), n = 0; n < ci->arity; n++, arg++ )
    { int where = (n == ci->arity-1 ? A_HEAD|A_RIGHT : A_HEAD);

      if ( (rc=compileArgument(arg, where, ci)) < 0 )
	goto exit_fail;
    }
  }

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Now compile the body. After the  I_ENTER,   we  check whether we need to
insert an I_CONTEXT instruction to change the context. This is the case,
for predicates for which the body is  defined from another module as the
head and the predicate is not a   meta-predicate. In principle, we could
delay this until we decided there may be a meta-call, but this will harm
automatic update if a predicate is later defined as meta-predicate.

Not that this is also the case for predicates that have previous clauses
that have an I_CONTEXT because we need to reset the context.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  if ( body && *body != ATOM_true )
  { size_t bi;

    if ( head )
    { Definition def = proc->definition;

      switch(flags & (SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE))
      { case 0:
	  Output_0(ci, I_ENTER);
	  break;
	case SSU_COMMIT_CLAUSE:
	  Output_0(ci, I_SSU_COMMIT);
	  break;
	case SSU_CHOICE_CLAUSE:
	  Output_0(ci, I_SSU_CHOICE);
	  break;
	default:
	  assert(0);
      }
					/* ok; all live in the same module */
      if ( isoff(def, P_MFCONTEXT) &&
	   ( ci->module != def->module ||
	     ison(proc->definition, P_MULTIFILE)
	   ) )
	set(def, P_MFCONTEXT);

      if ( ison(def, P_MFCONTEXT) )
      { set(&clause, CL_BODY_CONTEXT);
	pinModulePtr(ci->module);	/* see module GC */
	Output_1(ci, I_CONTEXT, ptr2code(ci->module));
      }
    }

    bi = PC(ci);
    if ( (rc=compileBody(body, I_DEPART, ci)) != true )
    { if ( rc == MEMORY_OVERFLOW || rc <= NOT_CALLABLE )
      {	resetVars();		/* reset stack cells before any allocating */
	switch(rc)		/* call that might GC/stack-shift */
	{ case NOT_CALLABLE:
	    rc = PL_error(NULL, 0, NULL, ERR_TYPE,
			  ATOM_callable, pushWordAsTermRef(body));
	    popTermRef();
	    break;
	  case MAX_ARITY_OVERFLOW:
	    rc = PL_error(NULL, 0, NULL,
			  ERR_REPRESENTATION, ATOM_max_procedure_arity);
	    break;
	  case MEMORY_OVERFLOW:
	    rc = PL_error(NULL, 0, NULL, ERR_NOMEM);
	    break;
	  default:
	    assert(0);
	}
      }

      goto exit_fail;
    }
    Output_0(ci, I_EXIT);
    if ( OpCode(ci, bi) == encode(I_CUT) )
    { set(&clause, COMMIT_CLAUSE);
    }
  } else if ( (flags & (SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE)) )
  { Output_0(ci, (flags&SSU_COMMIT_CLAUSE) ? I_SSU_COMMIT : I_SSU_CHOICE);
    Output_0(ci, I_EXIT);
  } else
  { set(&clause, UNIT_CLAUSE);		/* fact (for decompiler) */
    Output_0(ci, I_EXITFACT);
  }

  resetVars();

  if ( ci->warning_list && (rc=push_compiler_warnings(ci)) != true )
    goto exit_fail;

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Finish up the clause.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */
  clause.code_size = entriesBuffer(&ci->codes, code);

  if ( head )
  { size_t size  = sizeofClause(clause.code_size);
    Module m = proc->definition->module;
    size_t clsize = size + SIZEOF_CREF_CLAUSE;

    if ( m->code_limit && clsize + m->code_size > m->code_limit )
    { rc = PL_error(NULL, 0, NULL, ERR_RESOURCE, ATOM_program_space);
      goto exit_fail;
    }

    cl = PL_malloc_atomic(size);
    ATOMIC_ADD(&m->code_size, clsize);
    memcpy(cl, &clause, sizeofClause(0));
    memcpy(cl->codes, baseBuffer(&ci->codes, code), sizeOfBuffer(&ci->codes));
    register_clause_symbols(cl, ci->local_atoms);

    ATOMIC_ADD(&GD->statistics.codes, clause.code_size);
    ATOMIC_INC(&GD->statistics.clauses);
  } else
  { size_t space;
    LocalFrame fr = lTop;
    Word p0 = argFrameP(fr, clause.variables);
    Word p = p0;
    ClauseRef cref = (ClauseRef)p;

    DEBUG(MSG_COMP_ARGVAR,
	  Sdprintf("%d argvars; %d prolog vars; %d vars",
		   ci->argvars, clause.prolog_vars, clause.variables));
    assert(ci->argvars == ci->argvar);

					/* check space */
    space = ( clause.variables*sizeof(word) +
	      sizeofClause(clause.code_size) +
	      SIZEOF_CREF_CLAUSE +
	      sizeof(uintptr_t)*2 +     /* possible alignment */
	      LOCAL_MARGIN +
	      sizeof(struct choice)
	    );
    if ( !hasLocalSpace(space) )
    { rc = LOCAL_OVERFLOW;
      goto exit_fail;
    }

    p = addPointer(p, SIZEOF_CREF_CLAUSE);
#if ALIGNOF_INT64_T != ALIGNOF_VOIDP
    if ( (uintptr_t)p % sizeof(gen_t) != 0 )
    { p = addPointer(p, sizeof(void*));
      assert((uintptr_t)p % sizeof(gen_t) == 0);
    }
#endif
    cref->next = NULL;
    cref->value.clause = cl = (Clause)p;
    memcpy(cl, &clause, sizeofClause(0));
    memcpy(cl->codes, baseBuffer(&ci->codes, code), sizeOfBuffer(&ci->codes));
    p = addPointer(p, sizeofClause(clause.code_size));

#if SIZEOF_CODE != ALIGNOF_WORD
    if ( (uintptr_t)p % sizeof(word) != 0 )
    { p = addPointer(p, sizeof(void*));
      IS_WORD_ALIGNED(p);
    }
#endif

#if SIZEOF_CODE < SIZEOF_WORD
    p = make_atoms_reachable(p, clause.code_size,
			     baseBuffer(&ci->codes, code));
    if ( !p )
    { rc = LOCAL_OVERFLOW;
      goto exit_fail;
    }
#endif

    cl->variables += (unsigned int)(p-p0);
    fr->clause = cref;
    fr->predicate = getProcDefinition(proc);
    setNextFrameFlags(fr, environment_frame);
    setContextModule(fr, module);

    DEBUG(MSG_COMP_ARGVAR, Sdprintf("; now %d vars\n", clause.variables));
    DEBUG(MSG_COMP_ARGVAR, vm_list(cl->codes, NULL));

    lTop = (LocalFrame)p;
    DEBUG(0, assert(argFrameP(fr, fr->clause->value.clause->variables)
		    == (Word)lTop));
  }

  release_compile_procs(ci);		/* after registering or pushing cl */
  discardBuffer(&ci->codes);
  discard_branch_info(ci);
  if ( used_var_heap )
    tmp_free(used_var_heap);

  *cp = cl;
  return true;

exit_fail:
  resetVars();
  discard_branch_info(ci);
  release_compile_procs(ci);
  discardBuffer(&ci->codes);
  if ( used_var_heap )
    tmp_free(used_var_heap);
  return rc;
}


#if SIZEOF_CODE < SIZEOF_WORD
/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
If we  compile a  clause to the  local stack we  must ensure  that all
atoms  in this  clause are  reachable by  the atom  garbage collector.
This is fine if `sizeof(word)  == sizeof(code)` as the normal scanning
does its work.   If not though, AGC  won't find them.  We  fix this by
pushing these atoms  to the local stack just below  the clause itself.
So, we get:W

  Old lTop
     frame
     clause
     atom_1
     ...
     atom_n
  New lTop

The function make_atoms_reachable()  pushes the atoms as  long as they
fit and returns the number of atoms.  If the total size computation is
ok, `lTop`  is moved and the  clause is added.  Otherwise  this is all
simply discarded.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct
{ Word here;
  Word max;
} mkatom_reach_t;

static int
make_atom_reachable(atom_t a, void *ctx)
{ mkatom_reach_t *r = ctx;

  if ( !isBuiltInAtom(a) )
  { if ( r->here < r->max )
    { *r->here++ = atom2word(a);
      return true;
    }
    return false;
  }
  return true;
}


static Word
make_atoms_reachable(DECL_LD Word base, size_t size, const Code code)
{ mkatom_reach_t ctx = {.here = base, .max = (Word)lMax};

  if ( forAtomsInCodes(size, code, make_atom_reachable, &ctx) )
    return ctx.here;

  return NULL;
}
#endif /*SIZEOF_CODE < SIZEOF_WORD*/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
compileBody() compiles the clause's body.  Within a body,  a  number  of
constructs are recognised:

SUBGOAL
    For a subgoal we generate code to push the  arguments  on  the  next
    stack  frame  and finally generate either I_CALL for normal calls or
    I_DEPART for the last subgoal  of  the  clause  to  allow  for  tail
    recursion optimisation.

VARIABLE or META CALL
    Single variables or constructs  of  the  form  term:term  imply  the
    generation of a metacall.

A ; B, A -> B, A -> B ; C, \+ A
    The compilation of these statements are  a  bit  more  tricky.   Two
    mechanisms support this compilation:

	C_IFTHEN var	Mark for `soft-cut'
	C_CUT  var	Cut alternatives generated since C_IFTHEN var

    and

	C_OR jmp	Generate a choicepoint.  It the continuation
			fails skip `jmp' instructions and continue
			there.
	C_JMP jmp	Just skip `jmp' instructions.

    This set  is  augmented  with  some  compound  statements  and  some
    statements  with  different  names,  but equal semantics to help the
    decompiler.  See pl-wam.c for more details.

    NOTE: A tricky bit now is that we  can  reach  the  same  point  via
    different  paths.   Each of these paths may result in another set of
    variables  already  instantiated.   This  gives  troubles  with  the
    FIRSTVAR  type  of instructions.  to avoid such trouble the compiler
    generates  SETVAR  instructions  to  balance  both  branches.    See
    balanceVars();

    If you add anything to this, please ensure registerControlFunctors()
    remains consistent.

\+
    NOT is a bit tricky too.  If it succeeds (i.e. the argument fails),
    there are no variable-bindings done. Unfortunately, variables
    introduced inside the not that are set using B_ARGFIRSTVAR create
    references to terms above the (now unwinded) global stack, but
    the GC clearUninitialisedVarsFrame() won't see any initialisation of
    these variables, leaving them invalid. Same holds for the
    source-level debugger using the same function. Therefore we
    explicitely reset these variables at the end of the code created by
    \+.

    For optimisation-reasons however we can consider them uninitialised
    --- I thought :-( When compiling ( A ; \+ B ) the compilation of ;/2
    examines the variables in both branches using setVars() and or's
    them. Using this simple-minded causes the variables inside B to be
    considered initialised at the end of the ;/2 while they are not.
    For this reason, setVars() does not count variables inside \+/1
    when encountered as a control-structure.

    After 5.2.7: Still more tricky than anticipated.  Consider the clause

	foo :- garbage_collect, (a ; \+ foo(A,A)).

    Here the variable A is allocated, clearUninitialisedVarsFrame() takes
    the first (a) branch and doesn't see it, handling an uninitialised
    slot in the frame to GC.  For the moment we consider \+ the same as
    G->fail;true.  This leads to a bit longer and slower code in some
    cases, but at least it works.  Time to rethink the entire issue around
    uninitialised variables ...
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* The recursive shape of compileBody() is folded into an explicit
   segmented-stack state machine.  Each recursive call becomes a frame
   describing (a) the state to restore and (b) the post-processing
   step to run when the sub-compilation finishes.  This avoids a C
   stack overflow on deeply nested terms such as left-heavy commas or
   deep disjunctions.  On stack allocation failure a resource_error
   exception is raised. */

typedef enum
{ CB_COMMA_RHS,		/* (A, B): compile B after A */
  CB_SEMI_A,		/* (A ; B): resume after A */
  CB_SEMI_B,		/* (A ; B): resume after B */
  CB_ITE_COND,		/* (A -> B ; C) / (A *-> B ; C): resume after A */
  CB_ITE_THEN,		/* (A -> B ; C) / (A *-> B ; C): resume after B */
  CB_ITE_ELSE,		/* (A -> B ; C) / (A *-> B ; C): resume after C */
  CB_IT_COND,		/* (A -> B) / (A *-> B): resume after A */
  CB_IT_THEN,		/* (A -> B) / (A *-> B): resume after B */
  CB_NOT_INNER,		/* (\+ A) / ($ A): resume after A */
  CB_COLON,		/* (M:G): restore colon_context */
  CB_ATSIGN		/* (G@M): restore at_context */
} cb_kind;

typedef struct cb_frame
{ cb_kind        kind;
  code           call;		/* 'call' passed to the pending sub-compilation */
  Word           body;		/* pointer to enclosing control term */
  Word           a0;		/* dereffed pointer to (A -> B) inside (;) */
  size_t         var;		/* choice-point variable */
  size_t         tc_or;		/* patch offset of C_OR / C_IFTHENELSE / ... */
  size_t         tc_jmp;	/* patch offset of forward C_JMP */
  VarTable       vsave;
  VarTable       valt1;
  VarTable       valt2;
  slot_set	 sa;		/* slots used in A of (A;B) */
  slot_set	 sb;		/* slots used in B of (A;B) */
  bool		 sets;		/* Use sa and sb rather than valt1/2 */
  int            ntables;	/* # var tables allocated on vtstack */
  cutInfo        cutsave;
  target_module  tmsave;
  bool           hard;		/* -> vs *-> */
  bool           isnot;		/* \+ vs $ */
} cb_frame;

/* push_var_table() copies `from` to a new var table on `vtstack`.  Var
   tables are needed for nested disjunctions, if-then-else and negation.
   They are released in LIFO order when the control construct is
   completed.  Using alloca() would make the C stack grow with the
   nesting depth.
*/

static VarTable
push_var_table(segstack *vtstack, VarTable from)
{ void *p = pushSegStack_(vtstack, NULL);

  return p ? copyVarTable(p, from) : NULL;
}

static void
pop_var_tables(segstack *vtstack, int n)
{ while( n-- > 0 )
    popTopOfSegStack(vtstack);
}

static void
balance_after_a(cb_frame *frame, compileInfo *ci)
{ if ( frame->sets )
    balanceSlots(frame->vsave, &frame->sa, &frame->sb, ci);
  else
    balanceVars(frame->valt1, frame->valt2, ci);
}

static void
balance_after_b(cb_frame *frame, compileInfo *ci)
{ if ( frame->sets )
    balanceSlots(frame->vsave, &frame->sb, &frame->sa, ci);
  else
    balanceVars(frame->valt2, frame->valt1, ci);
}

/* After (A;B), the variables of both alternatives are initialised */

static void
join_vars(cb_frame *frame, compileInfo *ci)
{ if ( frame->sets )
  { copyVarTable(ci->used_var, frame->vsave);
    setSlots(ci->used_var, &frame->sa);
    setSlots(ci->used_var, &frame->sb);
  } else
  { orVars(frame->valt1, frame->valt2);
    copyVarTable(ci->used_var, frame->valt1);
  }
}

static boolex_t
compileBody(DECL_LD Word body, code call, compileInfo *ci)
{ segstack   stack;
  segstack   vtstack;
  double     sbuf[512];		/* ~4 KB initial in-line chunk */
  cb_frame   frame;
  boolex_t   rc;

  initSegStack(&stack, sizeof(cb_frame), sizeof(sbuf), sbuf);
  initSegStack(&vtstack,
	       ROUND(sizeofVarTable(ci->vartablesize), sizeof(void*)),
	       0, NULL);
  frame.ntables = 0;

next_body:
  deRef(body);

  if ( isTerm(*body) )
  { functor_t fd = functorTerm(*body);
    FunctorDef fdef = valueFunctor(fd);

    if ( ison(fdef, CONTROL_F) )
    { if ( fd == FUNCTOR_comma2 )			/* A , B */
      { frame.kind = CB_COMMA_RHS;
	frame.call = call;
	frame.body = argTermP(*body, 1);
	if ( !pushSegStack(&stack, frame, cb_frame) )
	{ rc = MEMORY_OVERFLOW;
	  goto resume;
	}
	body = argTermP(*body, 0);
	call = I_CALL;
	goto next_body;
#if O_COMPILE_OR
      } else if ( fd == FUNCTOR_semicolon2 ||
		  fd == FUNCTOR_bar2 )		/* A ; B and (A -> B ; C) */
      { Word a0 = argTermP(*body, 0);
	VarTable vsave, valt1, valt2;

	frame.sets = false;
	if ( ci->islocal )
	{ vsave = valt1 = valt2 = NULL;
	  frame.ntables = 0;
	} else if ( an_find_slot_sets(ci, (Word)valueTerm(*body),
				      &frame.sa, &frame.sb) )
	{ if ( !(vsave = push_var_table(&vtstack, ci->used_var)) )
	  { rc = MEMORY_OVERFLOW;
	    goto resume;
	  }
	  valt1 = valt2 = NULL;
	  frame.ntables = 1;
	  frame.sets = true;
	} else
	{ if ( !(vsave = push_var_table(&vtstack, ci->used_var)) ||
	       !(valt1 = push_var_table(&vtstack, ci->used_var)) ||
	       !(valt2 = push_var_table(&vtstack, ci->used_var)) )
	  { rc = MEMORY_OVERFLOW;
	    goto resume;
	  }
	  frame.ntables = 3;

	  setVars(argTermP(*body, 0), valt1);
	  setVars(argTermP(*body, 1), valt2);
	}

	deRef(a0);
	if ( hasFunctor(*a0, FUNCTOR_ifthen2) ||	/* A  -> B ; C */
	     hasFunctor(*a0, FUNCTOR_softcut2) )	/* A *-> B ; C */
	{ bool hard = hasFunctor(*a0, FUNCTOR_ifthen2);
	  size_t var;

	  if ( !(var=allocChoiceVar(ci)) )
	  { rc = false;
	    goto resume;
	  }

	  Output_2(ci, hard ? C_IFTHENELSE : C_SOFTIF, var, (code)0);

	  frame.kind    = CB_ITE_COND;
	  frame.call    = call;
	  frame.body    = body;
	  frame.a0      = a0;
	  frame.var     = var;
	  frame.tc_or   = PC(ci);
	  frame.cutsave = ci->cut;
	  frame.vsave   = vsave;
	  frame.valt1   = valt1;
	  frame.valt2   = valt2;
	  frame.hard    = hard;
	  if ( !pushSegStack(&stack, frame, cb_frame) )
	  { rc = MEMORY_OVERFLOW;
	    goto resume;
	  }

	  ci->cut.var         = var;	/* Cut locally in the condition */
	  ci->cut.instruction = hard ? C_LCUT : C_LSCUT;

	  body = argTermP(*a0, 0);
	  call = I_CALL;
	  goto next_body;
	} else					/* A ; B */
	{ Output_1(ci, C_OR, (code)0);

	  frame.kind  = CB_SEMI_A;
	  frame.call  = call;
	  frame.body  = body;
	  frame.tc_or = PC(ci);
	  frame.vsave = vsave;
	  frame.valt1 = valt1;
	  frame.valt2 = valt2;
	  if ( !pushSegStack(&stack, frame, cb_frame) )
	  { rc = MEMORY_OVERFLOW;
	    goto resume;
	  }

	  body = argTermP(*body, 0);
	  call = I_CALL;
	  goto next_body;
	}
      } else if ( fd == FUNCTOR_ifthen2 ||		/* A -> B */
		  fd == FUNCTOR_softcut2 )		/* A *-> B */
      { bool hard = (fd == FUNCTOR_ifthen2);
	size_t var;

	if ( !(var=allocChoiceVar(ci)) )
	{ rc = false;
	  goto resume;
	}

	Output_1(ci, hard ? C_IFTHEN : C_SOFTIFTHEN, var);

	frame.kind    = CB_IT_COND;
	frame.call    = call;
	frame.body    = body;
	frame.var     = var;
	frame.cutsave = ci->cut;
	frame.hard    = hard;
	if ( !pushSegStack(&stack, frame, cb_frame) )
	{ rc = MEMORY_OVERFLOW;
	  goto resume;
	}

	ci->cut.var         = var;		/* Cut locally in the condition */
	ci->cut.instruction = C_LCUTIFTHEN;

	body = argTermP(*body, 0);
	call = I_CALL;
	goto next_body;
      } else if ( fd == FUNCTOR_not_provable1 ||	/* \+/1 */
		  fd == FUNCTOR_dollar1 )		/* $/1 */
      { bool isnot = (fd == FUNCTOR_not_provable1);
	size_t var;
	VarTable vsave;

	if ( !(var=allocChoiceVar(ci)) )
	{ rc = false;
	  goto resume;
	}

	if ( !ci->islocal )
	{ if ( !(vsave = push_var_table(&vtstack, ci->used_var)) )
	  { rc = MEMORY_OVERFLOW;
	    goto resume;
	  }
	  frame.ntables = 1;
	} else
	{ vsave = NULL;
	  frame.ntables = 0;
	}

	Output_2(ci, isnot ? C_NOT : C_DET, var, (code)0);

	frame.kind    = CB_NOT_INNER;
	frame.call    = call;
	frame.var     = var;
	frame.tc_or   = PC(ci);
	frame.vsave   = vsave;
	frame.cutsave = ci->cut;
	frame.isnot   = isnot;
	if ( !pushSegStack(&stack, frame, cb_frame) )
	{ rc = MEMORY_OVERFLOW;
	  goto resume;
	}

	ci->cut.var         = var;
	ci->cut.instruction = C_LCUT;

	body = argTermP(*body, 0);
	call = I_CALL;
	goto next_body;
#endif /* O_COMPILE_OR */
      } else if ( fd == FUNCTOR_colon2 )	/* Module:Goal */
      { target_module tmsave = ci->colon_context;

	if ( (rc=getTargetModule(&ci->colon_context,
				 argTermP(*body, 0), ci)) != true )
	  goto resume;

	frame.kind   = CB_COLON;
	frame.tmsave = tmsave;
	if ( !pushSegStack(&stack, frame, cb_frame) )
	{ ci->colon_context = tmsave;
	  rc = MEMORY_OVERFLOW;
	  goto resume;
	}

	body = argTermP(*body, 1);
	goto next_body;
#ifdef O_CALL_AT_MODULE
      } else if ( fd == FUNCTOR_at_sign2 )	/* Call@Module */
      { target_module atsave = ci->at_context;

	if ( (rc=getTargetModule(&ci->at_context,
				 argTermP(*body, 1), ci)) != true )
	  goto resume;

	frame.kind   = CB_ATSIGN;
	frame.tmsave = atsave;
	if ( !pushSegStack(&stack, frame, cb_frame) )
	{ ci->at_context = atsave;
	  rc = MEMORY_OVERFLOW;
	  goto resume;
	}

	body = argTermP(*body, 0);
	goto next_body;
#endif /*O_CALL_AT_MODULE*/
      }
      assert(0);
    }
  }

  rc = compileSubClause(body, call, ci);

resume:
  if ( rc != true )
  { /* Restore contexts saved on outer frames so the caller observes
       consistent state, mirroring the original recursive unwind. */
    while( popSegStack(&stack, &frame, cb_frame) )
    { if ( frame.kind == CB_COLON )
	ci->colon_context = frame.tmsave;
#ifdef O_CALL_AT_MODULE
      else if ( frame.kind == CB_ATSIGN )
	ci->at_context = frame.tmsave;
#endif
    }
    goto exit;
  }

  if ( !popSegStack(&stack, &frame, cb_frame) )
    goto exit;					/* rc is true */

  switch( frame.kind )
  { case CB_COMMA_RHS:
      body = frame.body;
      call = frame.call;
      goto next_body;

#if O_COMPILE_OR
    case CB_SEMI_A:				/* (A ; B) after A */
    { size_t tc_jmp;

      if ( !ci->islocal )
	balance_after_a(&frame, ci);
      Output_1(ci, C_JMP, (code)0);
      tc_jmp = PC(ci);
      OpCode(ci, frame.tc_or-1) = (code)(PC(ci) - frame.tc_or);
      if ( !ci->islocal )
	copyVarTable(ci->used_var, frame.vsave);

      frame.kind   = CB_SEMI_B;
      frame.tc_jmp = tc_jmp;
      if ( !pushSegStack(&stack, frame, cb_frame) )
      { rc = MEMORY_OVERFLOW;
	goto resume;
      }

      body = argTermP(*frame.body, 1);
      call = frame.call;
      goto next_body;
    }

    case CB_SEMI_B:				/* (A ; B) after B */
      if ( !ci->islocal )
	balance_after_b(&frame, ci);
      OpCode(ci, frame.tc_jmp-1) = (code)(PC(ci) - frame.tc_jmp);
      if ( !ci->islocal )
	join_vars(&frame, ci);
      pop_var_tables(&vtstack, frame.ntables);
      goto resume;

    case CB_ITE_COND:				/* (A -> B ; C) after A */
    { bool fast = false;

      if ( frame.hard )
	fast = try_fast_condition(ci, frame.tc_or);
      ci->cut = frame.cutsave;
      Output_1(ci, fast ? C_FASTCUT : frame.hard ? C_CUT : C_SOFTCUT,
	       frame.var);

      frame.kind = CB_ITE_THEN;
      if ( !pushSegStack(&stack, frame, cb_frame) )
      { rc = MEMORY_OVERFLOW;
	goto resume;
      }

      body = argTermP(*frame.a0, 1);
      call = frame.call;
      goto next_body;
    }

    case CB_ITE_THEN:				/* (A -> B ; C) after B */
    { size_t tc_jmp;

      if ( !ci->islocal )
	balance_after_a(&frame, ci);
      Output_1(ci, C_JMP, (code)0);
      tc_jmp = PC(ci);
      OpCode(ci, frame.tc_or-1) = (code)(PC(ci) - frame.tc_or);
      if ( !ci->islocal )
	copyVarTable(ci->used_var, frame.vsave);

      frame.kind   = CB_ITE_ELSE;
      frame.tc_jmp = tc_jmp;
      if ( !pushSegStack(&stack, frame, cb_frame) )
      { rc = MEMORY_OVERFLOW;
	goto resume;
      }

      body = argTermP(*frame.body, 1);
      call = frame.call;
      goto next_body;
    }

    case CB_ITE_ELSE:				/* (A -> B ; C) after C */
      if ( !ci->islocal )
	balance_after_b(&frame, ci);
      OpCode(ci, frame.tc_jmp-1) = (code)(PC(ci) - frame.tc_jmp);
      if ( !ci->islocal )
	join_vars(&frame, ci);
      pop_var_tables(&vtstack, frame.ntables);
      goto resume;

    case CB_IT_COND:				/* (A -> B) after A */
      ci->cut = frame.cutsave;
      if ( frame.hard )
	Output_1(ci, C_CUT, frame.var);
      else
	Output_0(ci, C_SCUT);

      frame.kind = CB_IT_THEN;
      if ( !pushSegStack(&stack, frame, cb_frame) )
      { rc = MEMORY_OVERFLOW;
	goto resume;
      }

      body = argTermP(*frame.body, 1);
      call = frame.call;
      goto next_body;

    case CB_IT_THEN:				/* (A -> B) after B */
      Output_0(ci, C_END);
      goto resume;

    case CB_NOT_INNER:				/* (\+ A) / ($ A) after A */
    { size_t tc_det = 0;

      ci->cut = frame.cutsave;
      if ( frame.isnot )
      { Output_1(ci, C_CUT, frame.var);
	Output_0(ci, C_FAIL);
      } else
      { Output_1(ci, C_DETTRUE, frame.var);
	Output_1(ci, C_JMP, (code)0);
	tc_det = PC(ci);
      }
      if ( ci->islocal )
      { OpCode(ci, frame.tc_or-1) = (code)(PC(ci) - frame.tc_or);
      } else if ( frame.isnot )
      { size_t tc_jmp;

	Output_1(ci, C_JMP, (code)0);
	tc_jmp = PC(ci);
	OpCode(ci, frame.tc_or-1) = (code)(PC(ci) - frame.tc_or);
	if ( balanceVars(frame.vsave, ci->used_var, ci) > 0 )
	{ /*copyVarTable(ci->used_var, vsave);   see comment above */
	  OpCode(ci, tc_jmp-1) = (code)(PC(ci) - tc_jmp);
	} else				/* delete the jmp */
	{ seekBuffer(&ci->codes, tc_jmp-2, code);
	  OpCode(ci, frame.tc_or-1) = (code)(PC(ci) - frame.tc_or);
	}
      } else				/* $(Goal) */
      { balanceVars(frame.vsave, ci->used_var, ci);
	OpCode(ci, frame.tc_or-1) = (code)(PC(ci) - frame.tc_or);
      }

      if ( !frame.isnot )
      { Output_0(ci, C_DETFALSE);
	OpCode(ci, tc_det-1) = (code)(PC(ci) - tc_det);
      }
      pop_var_tables(&vtstack, frame.ntables);
      goto resume;
    }
#endif /*O_COMPILE_OR*/

    case CB_COLON:
      ci->colon_context = frame.tmsave;
      goto resume;

#ifdef O_CALL_AT_MODULE
    case CB_ATSIGN:
      ci->at_context = frame.tmsave;
      goto resume;
#endif

    default:
      assert(0);
      rc = false;
      goto exit;
  }

exit:
  clearSegStack(&stack);
  clearSegStack(&vtstack);
  return rc;
}


static bool
try_fast_condition(CompileInfo ci, size_t tc_or)
{ Code pc  = &OpCode(ci, tc_or);
  Code end = &OpCode(ci, PC(ci));

  while(pc < end)
  { switch( decode(*pc) )
    { case I_INTEGER:
      case I_FLOAT:
      case I_NUMBER:
      case I_ATOMIC:
      case I_ATOM:
      case I_STRING:
      case I_COMPOUND:
      case I_CALLABLE:
      case I_VAR:
      case I_NONVAR:
      case B_EQ_VV:
      case B_EQ_VC:
      case B_NEQ_VV:
      case B_NEQ_VC:
      case A_ENTER:
      case A_VAR0:
      case A_VAR1:
      case A_VAR2:
      case A_VAR:
      case A_INTEGER:
      case A_INTEGERW:
      case A_MPZ:
      case A_MPQ:
      case A_DOUBLE:
      case A_ROUNDTOWARDS_A:
      case A_ROUNDTOWARDS_V:
      case A_FUNC0:
      case A_FUNC1:
      case A_FUNC2:
      case A_FUNC:
      case A_ADD:
      case A_MUL:
      case A_LT:
      case A_LE:
      case A_GT:
      case A_GE:
      case A_EQ:
      case A_NE:
      CASE_A_CMP_VV:
      CASE_A_CMP_VI:
	break;
      default:
	return false;
    }

    pc = stepPC(pc);
  }

  pc = &OpCode(ci, tc_or);
  assert(decode(pc[-3]) == C_IFTHENELSE);
  pc[-3] = encode(C_FASTCOND);

  return true;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
compileArgument() is the key function of the compiler.  Its function  is
to   generate  the  term  matching/construction  instructions  both  for
arguments of the head as for arguments to subclauses.   It  distinguises
three  different  places:  compiling plain arguments to the head (HEAD),
arguments of terms occurring in the head (HEADARG) and body arguments
(BODY).

The  isIndexedVar()  macro  detects  a   term   has   been   filled   by
analyseVariables()  and  returns the offset of the variable, or -1 if it
is not produced by this function.

When doing `islocal' compilation,  compound  terms   are  copied  to the
current localframe and a B_VAR instruction is  generated for it. In this
case it can return LOCAL_OVERFLOW.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static boolex_t
link_local_var(DECL_LD Word v, int iv, CompileInfo ci)
{ VarDef vd = LD->comp.vardefs[varIndex(*v)];
  int voffset = VAROFFSET(iv);
  Word k = varFrameP(lTop, voffset);

  DEBUG(MSG_COMP_ARGVAR,
	{ char vname[32];
	  Sdprintf("Linking b_var(%d) to %s\n",
		   iv, var_name_ptr(vd->address, vname));
	});

  if ( k >= (Word) lMax )
    return LOCAL_OVERFLOW;
  DEBUG(0, assert(vd->address < (Word)lBase));
  *k = makeRefG(vd->address);

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile argument to a goal in the   clause. The `islocal' compilation is
one of the complicating factors: atoms   should not be registered (there
is no need as they are  held  by   the  term  anyway). For `big' objects
(strings and compounds) the system should create `argvar' references.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Iterative variant.  The recursion walked compound arguments left-to-
   right; on left-heavy compounds the C stack grew with the tree depth.
   The state machine below keeps a segstack of resume frames:

   - CA_MIDDLE tracks progress through args[0..N-2] of a compound: on
     resume it advances to the next arg, or (once the middle is
     exhausted) transitions to the last-arg handling.
   - CA_LAST_POP emits the closing H_POP / B_POP after the last-arg
     sub-compilation in the non-right, non-var branch.

   The list right-chain tail-jump (was `goto right_recursion`) becomes
   a `goto next_arg` with the same `arg`.  Deep arg-tree walks now cost
   heap frames on the segstack rather than C-stack frames.
*/

typedef enum
{ CA_MIDDLE,				/* iterating args[0..N-2] */
  CA_LAST_POP				/* emit H_POP/B_POP after last arg */
} ca_kind;

typedef struct ca_frame
{ ca_kind    kind;
  int        where;			/* args' where flag (A_ARG set) */
  bool       isright;			/* isright from OLD where */
  Word       args_base;			/* for CA_MIDDLE: &args[0] */
  ssize_t    next_idx;			/* for CA_MIDDLE: next arg index */
  ssize_t    last_idx;			/* for CA_MIDDLE: arity-1 */
} ca_frame;

static boolex_t
compileArgument(DECL_LD Word arg, int where, compileInfo *ci)
{ segstack  stack;
  double    sbuf[256];
  ca_frame  frame;
  boolex_t  rc;
  int       index;
  bool      first;
  int       isright;
  int       voffset;
  Word      k;

  initSegStack(&stack, sizeof(ca_frame), sizeof(sbuf), sbuf);

next_arg:
  deRef(arg);

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A void.  Generate either B_VOID or H_VOID.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  switch(tag(*arg))
  { case TAG_VAR:
      if ( isVarInfo(*arg) )
	goto isvar;
    var:
      Output_0(ci, (where & A_BODY) ? B_VOID : H_VOID);
      rc = true;
      goto resume;
    case TAG_ATTVAR:
      if ( ci->islocal )
	goto argvar;
      goto var;
    case TAG_INTEGER:
      if ( unlikely(isPtrInt(*arg)) )
      { Output_1(ci, (where & A_BODY) ? B_PTRINT : H_PTRINT,
		 (code)valInt(*arg));
      } else if ( isInlineInt(*arg) )
      { sword i = valInt(*arg);

#if CODES_PER_WORD == 1
	Output_1(ci, (where & A_BODY) ? B_SMALLINT : H_SMALLINT, (scode)i);
#else
	if ( (scode)i == i )
	{ Output_1(ci, (where & A_BODY) ? B_SMALLINT : H_SMALLINT, (scode)i);
	} else
	{ Output_n(ci, (where & A_BODY) ? B_SMALLINTW : H_SMALLINTW, &i, CODES_PER_WORD);
	}
#endif
      } else
      { int op;

	if ( isMPQNum(*arg) )
	  op = (where & A_HEAD) ? H_MPQ : B_MPQ;
	else
	  op = (where & A_HEAD) ? H_MPZ : B_MPZ;

	output_indirect(ci, op, addressIndirect(*arg));
      }
      rc = true;
      goto resume;
    case TAG_ATOM:
      if ( isNil(*arg) )
      {	Output_0(ci, (where & A_BODY) ? B_NIL : H_NIL);
      } else
      { Output_1(ci, (where & A_BODY) ? B_ATOM : H_ATOM, word2code(*arg));
      }
      rc = true;
      goto resume;
    case TAG_FLOAT:
    { Word p = valIndirectP(*arg);
      int c =  (where & A_BODY) ? B_FLOAT : H_FLOAT;

      Output_n(ci, c, p, CODES_PER_DOUBLE);
      rc = true;
      goto resume;
    }
    case TAG_STRING:
      if ( ci->islocal )
      { goto argvar;
      } else
      { rc = output_indirect(ci,
			     (where & A_HEAD) ? H_STRING : B_STRING,
			     addressIndirect(*arg));
	goto resume;
      }
  }

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Non-void variables. There are many cases for this.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

isvar:
  if ( (index = isIndexedVarTerm(*arg)) >= 0 )
  { if ( ci->islocal )
    { boolex_t lrc;

      if ( (lrc=link_local_var(arg, index, ci)) != true )
      { rc = lrc;
	goto exit_unwind;
      }

      if ( index < 3 )
      { Output_0(ci, B_VAR0 + index);
      } else
      { Output_1(ci, B_VAR, VAROFFSET(index));
      }

      rc = true;
      goto resume;
    }

    first = isFirstVarSet(ci->used_var, index);

    if ( varIndex(*arg) < (size_t)ci->arity ) /* variable on its own in the head */
    { if ( where & A_BODY )
      { if ( argUnifiedTo(*arg) )
	  set(ci->clause, CL_HEAD_TERMS);

	if ( where & A_ARG )
	{ Output_0(ci, B_ARGVAR);
	} else
	{ if ( index < 3 )
	  { Output_0(ci, B_VAR0 + index);
	    rc = true;
	    goto resume;
	  }
	  Output_0(ci, B_VAR);
	}
      } else				/* head */
      { if ( !(where & A_ARG) )
	{ Word p;

	  if ( (p=argMoveUnify(*arg)) )
	  { set(ci->clause, CL_HEAD_TERMS);
	    arg = p;
	    goto next_arg;		/* tail-call */
	  }
	  if ( first )
	  { Output_0(ci, H_VOID);
	    rc = true;
	    goto resume;
	  }
	}
	if ( argUnifiedTo(*arg) )
	  set(ci->clause, CL_HEAD_TERMS);

	Output_0(ci, H_VAR);
      }
      Output_a(ci, VAROFFSET(index));

      rc = true;
      goto resume;
    }

    /* normal variable (i.e. not shared in the head and non-void) */
    if( where & A_BODY )
    { if ( where & A_ARG )
      { Output_0(ci, first ? B_ARGFIRSTVAR : B_ARGVAR);
      } else
      { if ( index < 3 && !first )
	{ Output_0(ci, B_VAR0 + index);
	  rc = true;
	  goto resume;
	}
	Output_0(ci, first ? B_FIRSTVAR : B_VAR);
      }
    } else
    { Output_0(ci, first ? H_FIRSTVAR : H_VAR);
    }

    Output_a(ci, VAROFFSET(index));

    rc = true;
    goto resume;
  }

  assert(isTerm(*arg));

  if ( ci->islocal && !(where&A_NOARGVAR) )
  {
  argvar:
    voffset = VAROFFSET(ci->argvar);
    k = varFrameP(lTop, voffset);

    if ( k >= (Word)lMax )
    { rc = LOCAL_OVERFLOW;
      goto exit_unwind;
    }

    if ( isAttVar(*arg) )		/* attributed variable: must make */
      *k = makeRefG(arg);		/* a reference to avoid binding a */
    else				/* copy! */
      *k = *arg;
    if ( ci->argvar < 3 )
    { Output_0(ci, B_VAR0 + ci->argvar);
    } else
    { Output_1(ci, B_VAR, voffset);
    }
    DEBUG(MSG_COMP_ARGVAR,
	  Sdprintf("Using argvar %d\n", ci->argvar));
    ci->argvar++;

    rc = true;
    goto resume;
  } else
  { ssize_t ar;
    functor_t fdef;
    code c;
    Word args;

    isright = (where & A_RIGHT);
    fdef = functorTerm(*arg);
    if ( fdef == FUNCTOR_dot2 )
    { if ( (where & A_HEAD) )		/* index in array! */
      { if ( compileListFF(*arg, ci) )
	{ rc = true;
	  goto resume;
	}
	c = (isright ? H_RLIST : H_LIST);
      } else
      { c = (isright ? B_RLIST : B_LIST);
      }

      Output_0(ci, c);
    } else
    { if ( (where & A_HEAD) )		/* index in array! */
	c = (isright ? H_RFUNCTOR : H_FUNCTOR);
      else
	c = (isright ? B_RFUNCTOR : B_FUNCTOR);

      Output_1(ci, c, (word)fdef);
    }
    ar = arityFunctor(fdef);
    where &= ~(A_RIGHT|A_NOARGVAR);
    where |= A_ARG;
    args = argTermP(*arg, 0);

    if ( ar >= 2 )
    { frame.kind      = CA_MIDDLE;
      frame.where     = where;
      frame.isright   = isright;
      frame.args_base = args;
      frame.next_idx  = 1;		/* args[0] handled inline */
      frame.last_idx  = ar - 1;
      if ( !pushSegStack(&stack, frame, ca_frame) )
      { rc = MEMORY_OVERFLOW;
	goto exit_unwind;
      }
      arg = args;			/* recurse on args[0] */
      goto next_arg;
    }

    if ( ar == 1 )			/* only one arg = last arg */
    { arg = args;
      goto last_arg;
    }

    /* ar <= 0: skip loop and last-arg handling; mirror the original
       code that only emitted the closing pop in the non-right branch. */
    if ( !isright )
      Output_0(ci, (where & A_HEAD) ? H_POP : B_POP);
    rc = true;
    goto resume;
  }

last_arg:
  /* arg is args[N-1].  where has A_ARG (no A_RIGHT).  isright is
     from the ORIGINAL where before it was masked. */
  where |= A_RIGHT;
  deRef(arg);

  if ( isVar(*arg) && !(where & (A_BODY|A_ARG)) )
  { if ( !isright )
      Output_0(ci, H_POP);
    rc = true;
    goto resume;
  }

  if ( isright )
    goto next_arg;			/* tail-jump on last arg */

  /* Non-right: recurse on the last arg, then emit the pop. */
  frame.kind  = CA_LAST_POP;
  frame.where = where;
  if ( !pushSegStack(&stack, frame, ca_frame) )
  { rc = MEMORY_OVERFLOW;
    goto exit_unwind;
  }
  goto next_arg;

resume:
  if ( rc < 0 )
    goto exit_unwind;
  if ( !popSegStack(&stack, &frame, ca_frame) )
  { clearSegStack(&stack);
    return true;
  }

  switch( frame.kind )
  { case CA_MIDDLE:
    { ssize_t idx = frame.next_idx;

      arg     = frame.args_base + idx;
      where   = frame.where;
      isright = frame.isright;
      if ( idx < frame.last_idx )	/* still a middle arg */
      { frame.next_idx = idx + 1;
	if ( !pushSegStack(&stack, frame, ca_frame) )
	{ rc = MEMORY_OVERFLOW;
	  goto exit_unwind;
	}
	goto next_arg;
      }
      /* idx == last_idx: this is the last arg */
      goto last_arg;
    }

    case CA_LAST_POP:
      Output_0(ci, (frame.where & A_HEAD) ? H_POP : B_POP);
      rc = true;
      goto resume;
  }

  assert(0);				/* unreachable */

exit_unwind:
  clearSegStack(&stack);
  return rc;
}


static bool
compileListFF(DECL_LD word arg, compileInfo *ci)
{ Word p = argTermP(arg, 0);
  int i1, i2;

  if ( isFirstVarP(p+0, ci, &i1) &&
       isFirstVarP(p+1, ci, &i2) &&
       i1 != i2 )
  { isFirstVarSet(ci->used_var, i1);
    isFirstVarSet(ci->used_var, i2);
    Output_2(ci, H_LIST_FF, VAROFFSET(i1), VAROFFSET(i2));
    return true;
  }

  return false;
}


static inline code
mcall(code call)
{ switch(call)
  { case I_CALL:
      return I_CALLM;
    case I_DEPART:
      return I_DEPARTM;
    default:
      assert(0);
      return (code)0;
  }
}


#ifdef O_CALL_AT_MODULE
static inline code
callatm(code call)
{ switch(call)
  { case I_CALL:
      return I_CALLATM;
    case I_DEPART:
      return I_DEPARTATM;
    default:
      assert(0);
      return (code)0;
  }
}

static inline code
callatmv(code call)
{ switch(call)
  { case I_CALL:
      return I_CALLATMV;
    case I_DEPART:
      return I_DEPARTATMV;
    default:
      assert(0);
      return (code)0;
  }
}
#endif


/* True if a call to proc can be compiled to I_CALLLIGHT, which checks
   at runtime that the predicate is still light.  If proc is not yet
   defined, the first call is likely to import it from `system`; after
   that, I_CALLLIGHT finds the light system definition.  If the flag
   vmi_builtin is false, we compile normal calls.
*/

static bool
light_call(Procedure proc)
{ GET_LD
  Definition def = proc->definition;

  if ( !truePrologFlag(PLFLAG_VMI_BUILTIN) )
    return false;

  if ( ison(def, P_LIGHT) )
    return true;
  if ( !isDefinedProcedure(proc) && def->module != MODULE_system )
  { Procedure sp = isCurrentProcedure(def->functor->functor, MODULE_system);

    return sp && ison(sp->definition, P_LIGHT);
  }

  return false;
}


/* The light procedure '$current_prolog_flag'/2 if a call to proc,
   current_prolog_flag/2, with flag name `key` can be compiled to it:
   the name is an atom and proc is the system predicate.  The decompiler
   maps the call back to current_prolog_flag/2.
*/

static Procedure
flag_call_procedure(Procedure proc, Word key, Module tm, compileInfo *ci)
{ GET_LD
  Definition def = proc->definition;
  Procedure lproc;

  deRef(key);
  if ( !isTextAtom(*key) ||
       !truePrologFlag(PLFLAG_VMI_BUILTIN) ||
       (isDefinedProcedure(proc) && def->module != MODULE_system) )
    return NULL;

  if ( ci->islocal )
  { lproc = lookupBodyProcedure(FUNCTOR_dcurrent_prolog_flag2, tm);
  } else
  { lproc = lookupBodyProcedureRef(FUNCTOR_dcurrent_prolog_flag2, tm);
    addBuffer(&ci->procs, lproc, Procedure);
  }

  return light_call(lproc) ? lproc : NULL;
}


/* The functor of the goal of catch(Goal, Catcher, Recover) if the call
   can be compiled to I_CALLCATCH, else 0.  Goal must be callable with
   a known predicate: not a variable, a control structure or a module
   qualified goal.  A transparent predicate meta-calls Goal in its
   context module, so it needs the normal call.
*/

static functor_t
catch_goal_functor(Word g, compileInfo *ci)
{ GET_LD

  if ( !truePrologFlag(PLFLAG_VMI_BUILTIN) ||
       !ci->procedure ||
       ison(ci->procedure->definition, P_TRANSPARENT) )
    return 0;

  deRef(g);
  if ( isTerm(*g) )
  { functor_t f = functorTerm(*g);

    if ( ison(valueFunctor(f), CONTROL_F) || f == FUNCTOR_colon2 )
      return 0;
    return f;
  }
  if ( isTextAtom(*g) && *g != ATOM_cut )
    return lookupFunctorDef(word2atom(*g), 0);

  return 0;
}


Procedure
lookupBodyProcedure(functor_t functor, Module tm)
{ GET_LD
  Procedure proc;

  if ( (proc = isCurrentProcedure(functor, tm)) &&
       ( isDefinedProcedure(proc) ||
	 ison(proc->definition, P_REDEFINED)
       )
     )
    return proc;

  if ( tm != MODULE_system &&
       (proc = isCurrentProcedure(functor, MODULE_system)) &&
       ison(proc->definition, P_ISO) &&
       !GD->bootsession )
    return proc;

  return lookupProcedure(functor, tm);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile a single subclause. compileBody() already   took care of control
structures, including :/2 and @/2. This means that the goal is one of:

    - unbound (variable in the body)
    - Some compiler reserved goal (true, !, ...)
    - A normal Prolog goal
    - Not callable (an error)

The context left operators @/2 and   :/2 are available as ci->at_context
and ci->colon_context.

If the goal needs to be translated   into a meta-call, (e.g., calls like
Var:g(x)), we must be aware that   the variable-analyser considers g/1 a
goal and does not make this term a   candidate for the argvar trick used
for `local' compilation.  Therefore, we use A_NOARGVAR.

TBD: A remaining problem is  that   calls  to  non-meta-predicate system
predicates is still subject to  meta-calling   if  the  colon-context is
unbound (e.g. Var:is_list(X)).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void lco(CompileInfo ci, size_t pc0);

static boolex_t
compileSubClause(Word arg, code call, compileInfo *ci)
{ GET_LD
  functor_t functor;
  FunctorDef fdef;
  Procedure proc;
  Module tm;				/* lookup module */
  size_t pc0;
  Word catch_goal = NULL;		/* catch/3: its goal */
  Word flag_key = NULL;			/* current_prolog_flag/2: its key */

  deRef(arg);
/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
A non-void variable. Create a I_CALL1 instruction for it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */
  if ( isIndexedVarTerm(*arg) >= 0 )
  { boolex_t rc;

  metacall:
#ifdef O_CALL_AT_MODULE
    if ( ci->at_context.type != TM_NONE )
    { Output_1(ci, B_FUNCTOR, FUNCTOR_at_sign2);
    }
#endif
    if ( ci->colon_context.type != TM_NONE )
    { Output_1(ci, B_FUNCTOR, FUNCTOR_colon2);
      pushTargetModule(&ci->colon_context, ci);
      if ( (rc=compileArgument(arg, A_BODY|A_RIGHT|A_NOARGVAR, ci)) < 0 )
	return rc;
      Output_0(ci, B_POP);
    } else
    { if ( (rc=compileArgument(arg, A_BODY|A_NOARGVAR, ci)) < 0 )
	return rc;
    }
#ifdef O_CALL_AT_MODULE
    if ( ci->at_context.type != TM_NONE )
    { pushTargetModule(&ci->at_context, ci);
      Output_0(ci, B_POP);
    }
#endif

    Output_0(ci, I_CALL1);
    return true;
  }

  if ( isTerm(*arg) )
  { functor = functorTerm(*arg);
    fdef = valueFunctor(functor);

    if ( fdef->arity > MAXARITY )
      return MAX_ARITY_OVERFLOW;

    if ( !isTextAtom(fdef->name) && fdef->name != ATOM_nil )
      return NOT_CALLABLE;

    if ( ison(fdef, ARITH_F) && !ci->islocal )
    { if ( functor == FUNCTOR_is2 &&
	   compileSimpleAddition(arg, ci) )
	succeed;
#if O_COMPILE_ARITH
      if ( truePrologFlag(PLFLAG_OPTIMISE) && arithCompilable(arg) )
	 return compileArith(arg, ci);
#endif
    }

#ifdef O_COMPILE_IS
    if ( !ci->islocal )
    { int rc;

      if ( functor == FUNCTOR_equals2 )	/* =/2 */
      { if ( (rc=compileBodyUnify(arg, ci)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_strict_equal2 )	/* ==/2 */
      { if ( (rc=compileBodyEQ(arg, ci)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_not_strict_equal2 ) /* \==/2 */
      { if ( (rc=compileBodyNEQ(arg, ci)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_var1 )
      { if ( (rc=compileBodyVar1(arg, ci)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_nonvar1 )
      { if ( (rc=compileBodyNonVar1(arg, ci)) != false )
	  return rc;
      } else if ( (rc=compileBodyTypeTest(functor, arg, ci)) != false )
      { return rc;
      } else if ( functor == FUNCTOR_dcall_continuation1 )
      { if ( (rc=compileBodyCallContinuation(arg, ci)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_dshift1 )
      { if ( (rc=compileBodyShift(arg, ci, false)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_dshift_for_copy1 )
      { if ( (rc=compileBodyShift(arg, ci, true)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_arg3 )
      { if ( (rc=compileBodyArg3(arg, ci)) != false )
	  return rc;
      } else if ( functor == FUNCTOR_dmember4 )
      { if ( (rc=compileBodyMember4(arg, ci)) != false )
	  return rc;
      }
    }
#endif
  } else if ( isTextAtom(*arg) )
  { if ( *arg == ATOM_cut )
    { if ( ci->cut.var )			/* local cut for \+ */
	Output_1(ci, ci->cut.instruction, ci->cut.var);
      else
	Output_0(ci, I_CUT);
      succeed;
    } else if ( *arg == ATOM_true )
    { Output_0(ci, I_TRUE);
      succeed;
    } else if ( *arg == ATOM_fail )
    { Output_0(ci, I_FAIL);
      succeed;
    } else if ( *arg == ATOM_dcatch )		/* $catch */
    { Output_0(ci, I_CATCH);
      Output_0(ci, I_EXITCATCH);
      succeed;
    } else if ( *arg == ATOM_dreset )		/* $reset */
    { Output_0(ci, I_RESET);
      Output_0(ci, I_EXITRESET);
      succeed;
    } else if ( *arg == ATOM_dtbl_run )		/* $tbl_run */
    { Output_0(ci, I_TBL_RUN);
      Output_0(ci, I_TBL_ANSWER);
      succeed;
    } else if ( *arg == ATOM_dtbl_complete )	/* $tbl_complete */
    { Output_0(ci, I_TBL_COMPLETE);
      succeed;
    } else if ( *arg == ATOM_dcall_cleanup )	/* $call_cleanup */
    { Output_0(ci, I_CALLCLEANUP);
      Output_0(ci, I_EXITCLEANUP);
      succeed;
    } else if ( *arg == ATOM_dcut )		/* $cut */
    { Output_0(ci, I_CUTCHP);
      succeed;
    } else if ( *arg == ATOM_dyield )		/* $yield */
    { Output_0(ci, I_YIELD);
      succeed;
    } else if ( *arg == ATOM_dollar )		/* $ */
    { Output_0(ci, I_DET);
      succeed;
    } else
    { functor = lookupFunctorDef(word2functor(*arg), 0);
      fdef = NULL;				/* NULL --> no arguments */
    }
  } else
  { return NOT_CALLABLE;
  }

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Var:Goal call. Handle using meta-calls. TBD:  push this further down the
line; if Goal is  a  reserved  system   predicate  that  is  not a meta-
predicate we can deal with it anyway.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  if ( ci->colon_context.type == TM_VAR )
    goto metacall;

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Calling  a  normal  predicate:  push  the  arguments  and  generate  the
appropriate calling instruction.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  pc0 = PC(ci);
  if ( functor == FUNCTOR_catch3 )
    catch_goal = argTermP(*arg, 0);
  else if ( functor == FUNCTOR_current_prolog_flag2 )
    flag_key = argTermP(*arg, 0);
  if ( fdef )				/* term: there are arguments */
  { size_t ar = fdef->arity;

    for(arg = argTermP(*arg, 0); ar > 0; ar--, arg++)
    { int rc;

      if ( (rc=compileArgument(arg, A_BODY, ci)) < 0 )
	return rc;
    }

    if ( fdef->name == ATOM_call )
    { if ( ci->colon_context.type == TM_NONE
#ifdef O_CALL_AT_MODULE
	   && ci->at_context.type == TM_NONE
#endif
	 )
      { if ( fdef->arity == 1 )
	  Output_0(ci, I_CALL1);
	else
	  Output_1(ci, I_CALLN, (code)(fdef->arity - 1));
	return true;
      }
    }
  }

  tm = (ci->colon_context.type == TM_MODULE ? ci->colon_context.module
					    : ci->module);
  if ( ci->islocal )			/* see release_compile_procs() */
  { proc = lookupBodyProcedure(functor, tm);
  } else
  { proc = lookupBodyProcedureRef(functor, tm);
    addBuffer(&ci->procs, proc, Procedure);
  }

#ifdef O_CALL_AT_MODULE
  if ( ci->at_context.type != TM_NONE )
  { if ( ci->at_context.type == TM_MODULE )
    { Module cm = ci->at_context.module;
      code ctm = (tm==ci->module) ? (code)0 : ptr2code(tm);

      Output_3(ci, callatm(call), ctm, ptr2code(cm), ptr2code(proc));
    } else
    { int idx = ci->at_context.var_index;
      code ctm = (tm==ci->module) ? (code)0 : ptr2code(tm);

      Output_3(ci, callatmv(call), ctm, VAROFFSET(idx), ptr2code(proc));
    }
  } else
#endif
  { functor_t gf;

    if ( tm == ci->module )
    { Procedure lproc;

      if ( light_call(proc) )
      { Output_1(ci, I_CALLLIGHT, ptr2code(proc));
      } else if ( flag_key &&
		  (lproc=flag_call_procedure(proc, flag_key, tm, ci)) )
      { Output_1(ci, I_CALLLIGHT, ptr2code(lproc));
      } else if ( catch_goal && (gf=catch_goal_functor(catch_goal, ci)) )
      { Procedure gproc;

	if ( ci->islocal )
	{ gproc = lookupBodyProcedure(gf, tm);
	} else
	{ gproc = lookupBodyProcedureRef(gf, tm);
	  addBuffer(&ci->procs, gproc, Procedure);
	}
	Output_2(ci, I_CALLCATCH, ptr2code(proc), ptr2code(gproc));
      } else
      { Output_1(ci, call, ptr2code(proc));
	if ( call == I_DEPART &&
	     ci->procedure )
	  lco(ci, pc0);
      }
    } else
    { Output_2(ci, mcall(call), ptr2code(tm), ptr2code(proc));
    }
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
compileSimpleAddition() compiles NewVar is Var   +/- SmallInt. At entry,
vc is known to be a dereferenced pointer to term is/2.  For addition, it
allows for swapping the arguments.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
compileSimpleAddition(DECL_LD Word sc, compileInfo *ci)
{ Word a = argTermP(*sc, 0);
  int rvar;

  if ( isFirstVarP(a, ci, &rvar) ) /* NewVar is ? */
  { int neg = false;

    a++;
    deRef(a);

    if ( hasFunctor(*a, FUNCTOR_plus2) ||
	 (neg=hasFunctor(*a, FUNCTOR_minus2)) )
    { Word a1 = argTermP(*a, 0);
      Word a2 = a1 + 1;
      int vi, swapped = 0;

      deRef(a1);
      deRef(a2);

      while(swapped++ < 2)
      { Word tmp;

	if ( (vi=isIndexedVarTerm(*a1)) >= 0 &&
	     !isFirstVar(ci->used_var, vi) &&
	     is_portable_smallint(*a2) )
	{ sword i = valInt(*a2);

	  if ( neg )
	    i = -i;			/* tagged int: cannot overflow */

	  isFirstVarSet(ci->used_var, rvar);
	  Output_3(ci, A_ADD_FC, VAROFFSET(rvar), VAROFFSET(vi), (code)i);
	  succeed;
	}

	if ( neg )
	  break;			/* do not swap X is 10 - Y */

	tmp = a1;
	a1 = a2;
	a2 = tmp;
      }
    }
  }

  fail;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Perform LCO optimization  when possible.  `pc0` is the  PC offset that
starts  the  instructions preparing  the  last  call and  ending  with
I_DEPART <proc>

This code analyses  the code that sets up the  arguments to <proc> and
emits code  to deal  with the  LCO case, ending  either in  I_TCALL or
I_LCALL <proc>.  Finally, we swap the LCO and non-LCO code using three
calls to reverse_code().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
reverse_code(Code a, Code z)
{ z--;

  while(a<z)
  { code t = *a;
    *a++ = *z;
    *z-- = t;
  }
}


static void
lco(CompileInfo ci, size_t pc0)
{ size_t pcz = PC(ci);
  Code base  = baseBuffer(&(ci)->codes, code);
  Code s0    = base+pc0;
  Code s     = s0;
  Code e     = base+pcz;
  int oarg   = 0;
  uint64_t moved = 0;			/* positions that got a move */
  Code z;

#define FIX_BUFFER_SHIFT() \
	do \
	{ intptr_t shift; \
	  if ( (shift=(baseBuffer(&(ci)->codes, code)-base)) ) \
	  { s    += shift; \
	    s0   += shift; \
	    e    += shift; \
	    base += shift; \
	  } \
	} while(0)

  assert(decode(e[-2]) == I_DEPART);
  Output_1(ci, L_NOLCO, (code)0);
  FIX_BUFFER_SHIFT();

  for(; s < e-2; oarg++ )
  { code c = decode(*s++);
    const code_info *vmi = &codeTable[c];
    int bv;

    if ( isoff(vmi, VIF_LCO) )
    { no_lco:
      seekBuffer(&(ci)->codes, pcz, code);
      return;
    }

    switch(c)
    { case B_VAR0: bv = 0; goto common_bv;
      case B_VAR1: bv = 1; goto common_bv;
      case B_VAR2: bv = 2; goto common_bv;
      case B_VAR:
      { bv = VARNUM(*s++);
      common_bv:
	if ( bv < oarg &&		/* would read an overwritten slot */
	     ( bv >= 64 || (moved & ((uint64_t)1<<bv)) ) )
	  goto no_lco;
	if ( bv != oarg )
	{ Output_2(ci, L_VAR, VAROFFSET(oarg), VAROFFSET(bv));
	} else
	{ FIX_BUFFER_SHIFT();
	  continue;			/* no move */
	}
	break;
      }
      case B_VOID:
	Output_1(ci, L_VOID, VAROFFSET(oarg));
	break;
      case B_SMALLINT:
      { code a = *s++;
	Output_2(ci, L_SMALLINT, VAROFFSET(oarg), a);
	break;
      }
#if CODES_PER_WORD > 1
      case B_SMALLINTW:
      { word a;
	s = code_get_word(s, &a);
	Output_1(ci, L_SMALLINTW, VAROFFSET(oarg));
	Output_an(ci, &a, CODES_PER_WORD);
	break;
      }
#endif
      case B_ATOM:
      { code a = *s++;
	Output_2(ci, L_ATOM, VAROFFSET(oarg), a);
	break;
      }
      case B_NIL:
	Output_1(ci, L_NIL, VAROFFSET(oarg));
	break;
      default:
	assert(0);
    }

    if ( oarg < 64 )
      moved |= (uint64_t)1<<oarg;
    FIX_BUFFER_SHIFT();
  }

  Procedure depart_proc = code2ptr(Procedure, e[-1]);

  if ( ci->procedure ==	depart_proc )
    Output_0(ci, I_TCALL);
  else
    Output_1(ci, I_LCALL, ptr2code(depart_proc));

  FIX_BUFFER_SHIFT();

  z = topBuffer(&(ci)->codes, code);
  e[1] = (code)(z-e-2);			/* fill L_NOLCO argument */

  reverse_code(s0, e);
  reverse_code(e,  z);
  reverse_code(s0, z);
}


#if O_COMPILE_ARITH
/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Arithmetic compilation compiles is/2, >/2, etc.  Instead of building the
compound terms holding the arithmetic expression as  a  whole  and  then
calling  is/2,  etc.  to evaluate the result, a stack machine is used to
compute the value.  The ARGP virtual machine register, normally used  in
body  mode to push the arguments to the next functioncall now is used to
push the arguments to the arithmetic functions.  Normally, a term f(a,b)
is translated to:

	* Create f and set ARGP to point to first argument of f
	* Push a and b via ARGP
	* pop ARGP

This constructs a term.  In arithmetic mode, we generate:

	* Push a and b via ARGP
	* Call f/2 to pick the top two words from the stack and push
	  the result back onto it.

This has two advantages: No term is created on the global stack and  the
mapping  between  the  term  and  the arithmetic function is done by the
compiler rather than the evaluation routine.

OUT-OF-DATE: now pushes *numbers* rather then tagged Prolog data structures.

Note. This function assumes the functors   of  all arithmetic predicates
are tagged using the functor ARITH_F. See registerArithFunctors().

Returns one of true or *_OVERFLOW
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
arithCompilable() is true if  the  arithmetic   goal  `arg`  can  be
compiled.  This is not the case if it contains  a "char" list [X] whose
element or tail is unbound at compile time,  as in `[C] =:= 0'a`.  Such
a  list  is  evaluated  at  runtime.   As  we  must  decide  this  before
emitting any code, we scan the expression rather than trying to compile
it.  The scan is iterative as arithmetic expressions may be deep.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
arithCompilable(DECL_LD Word arg)
{ segstack stack;
  Word sbuf[64];
  bool rc = true;

  initSegStack(&stack, sizeof(Word), sizeof(sbuf), sbuf);

  for(;;)
  { deRef(arg);

    if ( isTerm(*arg) )
    { functor_t fdef = functorTerm(*arg);
      Word a = argTermP(*arg, 0);

      if ( fdef == FUNCTOR_dot2 )
      { Word h, t;

	deRef2(a, h);
	deRef2(a+1, t);
	if ( canBind(*h) || canBind(*t) )
	{ rc = false;
	  break;
	}
      } else
      { size_t ar = arityFunctor(fdef);

	for(size_t i=0; i<ar; i++)
	{ Word ap = a+i;

	  if ( !pushSegStack(&stack, ap, Word) )
	    outOfCore();
	}
      }
    }

    if ( !popSegStack(&stack, &arg, Word) )
      break;
  }

  clearSegStack(&stack);

  return rc;
}


#define arithVarOffset(arg, ci, offp) \
	LDFUNC(arithVarOffset, arg, ci, offp)
static int arithVarOffset(DECL_LD Word arg, compileInfo *ci, int *offp);

/* Compile Var1 <cmp> Var2 and Var <cmp> SmallInt as A_<cmp>_VV and
 * A_<cmp>_VI.  Returns true if compiled, false if not and -1 on an error.
 */

static const vmi a_cmp_vv[] =		/* indexed by LT..EQ */
{ 0, A_LT_VV, A_GT_VV, A_LE_VV, A_GE_VV, A_NE_VV, A_EQ_VV };
static const vmi a_cmp_vi[] =
{ 0, A_LT_VI, A_GT_VI, A_LE_VI, A_GE_VI, A_NE_VI, A_EQ_VI };

#define compileArithCmpVar(arg, cmp, ci) \
	LDFUNC(compileArithCmpVar, arg, cmp, ci)

static int
compileArithCmpVar(DECL_LD Word arg, int cmp, compileInfo *ci)
{ Word a1 = argTermP(*arg, 0);
  Word a2 = a1+1;
  int i1, i2, rc;

  deRef(a1);
  deRef(a2);
  if ( (rc=arithVarOffset(a1, ci, &i1)) != true )
    return rc;
  if ( (rc=arithVarOffset(a2, ci, &i2)) == true )
  { Output_3(ci, a_cmp_vv[cmp], cmp, VAROFFSET(i1), VAROFFSET(i2));
    return true;
  }
  if ( rc < 0 )
    return rc;
  if ( isTaggedInt(*a2) )
  { sword i = valInt(*a2);

    if ( (scode)i == i )
    { Output_3(ci, a_cmp_vi[cmp], cmp, VAROFFSET(i1), (code)i);
      return true;
    }
  }

  return false;
}

static boolex_t
compileArith(DECL_LD Word arg, compileInfo *ci)
{ code a_func;
  int cmp;
  functor_t fdef = functorTerm(*arg);

  if      ( fdef == FUNCTOR_ar_equals2 )	a_func = A_EQ, cmp = EQ; /* =:= */
  else if ( fdef == FUNCTOR_ar_not_equal2 )	a_func = A_NE, cmp = NE; /* =\= */
  else if ( fdef == FUNCTOR_smaller2 )		a_func = A_LT, cmp = LT; /* < */
  else if ( fdef == FUNCTOR_larger2 )		a_func = A_GT, cmp = GT; /* > */
  else if ( fdef == FUNCTOR_smaller_equal2 )	a_func = A_LE, cmp = LE; /* =< */
  else if ( fdef == FUNCTOR_larger_equal2 )	a_func = A_GE, cmp = GE; /* >= */
  else if ( fdef == FUNCTOR_is2 )				/* is */
  { size_t tc_a1 = PC(ci);
    code isvar;
    bool rc;

    rc=compileArgument(argTermP(*arg, 0), A_BODY, ci);
    if ( rc != true )
      return rc;
    if ( PC(ci) == tc_a1 + 2 &&	OpCode(ci, tc_a1) == encode(B_FIRSTVAR) )
    { isvar = OpCode(ci, tc_a1+1);
      seekBuffer(&ci->codes, tc_a1, code);
    } else
      isvar = 0;
    Output_0(ci, A_ENTER);
    rc = compileArithArgument(argTermP(*arg, 1), ci);
    if ( rc != true )
      return rc;
    if ( isvar )
      Output_1(ci, A_FIRSTVAR_IS, isvar);
    else
      Output_0(ci, A_IS);
    return true;
  } else
  { assert(0);			/* see pl-func.c, registerArithFunctors() */
    fail;
  }

  int rc;
  if ( (rc=compileArithCmpVar(arg, cmp, ci)) )
    return rc > 0;

  Output_0(ci, A_ENTER);
  if ( !compileArithArgument(argTermP(*arg, 0), ci) ||
       !compileArithArgument(argTermP(*arg, 1), ci) )
    fail;

  Output_0(ci, a_func);

  return true;
}


/* The comparison functor for the `cmp` operand of A_<cmp>_VV and A_<cmp>_VI
 */

functor_t
cmpFunctor(int cmp)
{ switch(cmp)
  { case LT: return FUNCTOR_smaller2;
    case GT: return FUNCTOR_larger2;
    case LE: return FUNCTOR_smaller_equal2;
    case GE: return FUNCTOR_larger_equal2;
    case NE: return FUNCTOR_ar_not_equal2;
    case EQ: return FUNCTOR_ar_equals2;
    default: assert(0); return 0;
  }
}

static int /* true, false, -1 (error) */
arithVarOffset(DECL_LD Word arg, compileInfo *ci, int *offp)
{ int index;

  if ( (index = isIndexedVarTerm(*arg)) >= 0 )
  { int first = isFirstVarSet(ci->used_var, index);

    if ( varIndex(*arg) < (size_t)ci->arity || !first ) /* shared in the head or not first */
    { *offp = index;
      return true;
    } else
    { resetVars();		/* get clean Prolog data, assume */
					/* calling twice is ok */
      PL_error(NULL, 0, "Unbound variable in arithmetic expression",
	       ERR_TYPE, ATOM_evaluable, pushWordAsTermRef(arg));
      popTermRef();
      return -1;
    }
  }

  if ( isVar(*arg) )			/* void variable */
  { PL_error(NULL, 0, "Unbound variable in arithmetic expression",
	     ERR_TYPE, ATOM_evaluable, pushWordAsTermRef(arg));
    popTermRef();
    return -1;
  }

  return false;
}


/* Iterative variant.  Each function-application pushes an aa_frame
   that captures the operator to emit and how many operand
   sub-compilations are still pending.  Operands are pushed
   right-to-left just like the original loop; when the last operand
   has been compiled the frame emits A_ADD / A_MUL / A_FUNCn.
   For FUNCTOR_roundtoward2, only the first arg is recursed on (the
   second, the rounding mode, is emitted inline) and — matching the
   original — a failure of that sub-compilation is swallowed. */

typedef struct aa_frame
{ Word       next_arg;		/* next operand to compile (decremented) */
  ssize_t    remaining;		/* operands still to compile, incl. current */
  functor_t  fdef;
  int	     func_index;	/* indexArithFunction(fdef) */
  size_t     ar;		/* total arity (for A_FUNCn switch) */
  bool	     ignore_error;	/* true for roundtoward2's lone operand */
} aa_frame;

static bool
compileArithArgument(DECL_LD Word arg, compileInfo *ci)
{ segstack  stack;
  double    sbuf[128];
  aa_frame  frame;
  bool      rc;
  int       index;
  int       vrc;

  initSegStack(&stack, sizeof(aa_frame), sizeof(sbuf), sbuf);

next_arg:
  deRef(arg);

  if ( isRational(*arg) )
  { if ( isInlineInt(*arg) )
    { sword i = valInt(*arg);
#if CODES_PER_WORD == 1
      Output_1(ci, A_INTEGER, i);
#else
      if ( (scode)i == i )
      { Output_1(ci, A_INTEGER, (scode)i);
      } else
      { Output_n(ci, A_INTEGERW, &i, CODES_PER_WORD);
      }
#endif
    } else
    { int op = isMPQNum(*arg) ? A_MPQ : A_MPZ;

      output_indirect(ci, op, addressIndirect(*arg));
    }
    rc = true;
    goto resume;
  }
  if ( isFloat(*arg) )
  { Word p = valIndirectP(*arg);

    Output_n(ci, A_DOUBLE, p, CODES_PER_DOUBLE);
    rc = true;
    goto resume;
  }

  if ( (vrc=arithVarOffset(arg, ci, &index)) == true )
  { if ( index < 3 )
      Output_0(ci, A_VAR0 + index);
    else
      Output_1(ci, A_VAR, VAROFFSET(index));

    rc = true;
    goto resume;
  } else if ( vrc < 0 )
  { rc = false;
    goto exit;
  }

						/* callable (function) */
  { functor_t fdef;
    size_t ar;
    Word a;

    if ( isTextAtom(*arg) )
    { fdef = lookupFunctorDef(word2functor(*arg), 0);
      ar = 0;
      a = NULL;
    } else if ( isTerm(*arg) )
    { fdef = functorTerm(*arg);
      ar = arityFunctor(fdef);
      a = argTermP(*arg, 0);
    } else if ( isString(*arg) )
    { number n;

    case_char_constant:
      if ( !getCharExpression(arg, &n) )
      { rc = false;
	goto exit;
      }
      Output_1(ci, A_INTEGER, (code)n.value.i);
      rc = true;
      goto resume;
    } else
    { PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_evaluable, pushWordAsTermRef(arg));
      popTermRef();
      rc = false;
      goto exit;
    }

    if ( fdef == FUNCTOR_dot2 )		/* "char" */
      goto case_char_constant;

    if ( (index = indexArithFunction(fdef)) < 0 )
    { PL_error(NULL, 0, "No such arithmetic function",
	       ERR_TYPE, ATOM_evaluable, pushWordAsTermRef(arg));
      popTermRef();
      rc = false;
      goto exit;
    }

    if ( fdef == FUNCTOR_roundtoward2 )
    { Word m;
      int mode;
      int vindex;

      deRef2(a+1, m);
      if ( isAtom(*m) && atom_to_rounding(word2atom(*m), &mode) )
      { Output_1(ci, A_ROUNDTOWARDS_A, mode);
      } else if ( (vrc=arithVarOffset(m, ci, &vindex)) == true )
      { Output_1(ci, A_ROUNDTOWARDS_V, VAROFFSET(vindex));
      } else if ( vrc < 0 )
      { rc = false; goto exit;
      } else if ( isAtom(*m) )
      { PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_round, pushWordAsTermRef(m));
	popTermRef();
	rc = false; goto exit;
      } else
      { PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_atom, pushWordAsTermRef(m));
	popTermRef();
	rc = false; goto exit;
      }

      frame.next_arg     = a;		/* recurse on args[0] only */
      frame.remaining    = 1;
      frame.fdef	 = fdef;
      frame.func_index   = index;
      frame.ar		 = ar;
      frame.ignore_error = true;
      if ( !pushSegStack(&stack, frame, aa_frame) )
	outOfCore();
      arg = a;
      goto next_arg;
    }

    if ( ar )
    { frame.next_arg     = a + ar - 1;	/* right-to-left over all args */
      frame.remaining    = ar;
      frame.fdef	 = fdef;
      frame.func_index   = index;
      frame.ar		 = ar;
      frame.ignore_error = false;
      if ( !pushSegStack(&stack, frame, aa_frame) )
	outOfCore();
      arg = frame.next_arg;
      goto next_arg;
    }

    /* ar == 0: no operands; emit the nullary function directly. */
    Output_1(ci, A_FUNC0, index);
    rc = true;
    goto resume;
  }

resume:
  if ( !popSegStack(&stack, &frame, aa_frame) )
    goto exit;				/* stack empty: return rc */

  if ( rc != true && !frame.ignore_error )
    goto exit;

  frame.remaining--;
  if ( frame.remaining > 0 )
  { frame.next_arg--;
    if ( !pushSegStack(&stack, frame, aa_frame) )
      outOfCore();
    arg = frame.next_arg;
    goto next_arg;
  }

  /* All operands compiled; emit the operator. */
  if ( frame.fdef == FUNCTOR_plus2 )
  { Output_0(ci, A_ADD);
  } else if ( frame.fdef == FUNCTOR_star2 )
  { Output_0(ci, A_MUL);
  } else
  { switch( frame.ar )
    { case 0: Output_1(ci, A_FUNC0, frame.func_index); break;
      case 1: Output_1(ci, A_FUNC1, frame.func_index); break;
      case 2: Output_1(ci, A_FUNC2, frame.func_index); break;
      default: Output_2(ci, A_FUNC,  frame.func_index, (code) frame.ar); break;
    }
  }
  rc = true;
  goto resume;

exit:
  clearSegStack(&stack);
  return rc;
}
#endif /* O_COMPILE_ARITH */


#ifdef O_COMPILE_IS
/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile unifications (=/2) in the body into inline instructions.

Returns one of true, false or *_OVERFLOW
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
skippedVar() must be called for arguments that are not inspected because
the result of the goal is already   determined  by the predicate and the
other argument. If the argument is a firstvar,   it emits a C_VAR on the
variable to guarantee consistency of  the   frame.  The test-case is the
code below, "Y = _". It decides that X   = _ is always true, but it must
initialise Y! Keri Harris.

t(X) :-
	(   X == a
	->  Y = _
	;   Y = x
	),
	writeln(Y).

In addition, if arg is a term,  we   must  recurse down into the term to
deal with variables that are only used there. This is needed for e.g.

foo(bar) :-
	foo(_),
	L = [X|X].

Although X is allocated on the stack, no  code will be generated for it,
causing clearUninitialisedVarsFrame() to ignore this variable. Of course
it would be better to shrink the frame,   but  I doubt that is worth the
trouble.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define skippedVar(arg, ci) LDFUNC(skippedVar, arg, ci)
static bool
skippedVar(DECL_LD Word arg, compileInfo *ci)
{ int i;

right_recursion:
  deRef(arg);
  i = isIndexedVarTerm(*arg);

  if ( i >= 0 && isFirstVarSet(ci->used_var, i) )
    Output_1(ci, C_VAR, VAROFFSET(i));
  if ( isTerm(*arg) && !ci->islocal )
  { size_t ar = arityFunctor(functorTerm(*arg));

    if ( ar > 0 )
    { for(ar--, arg = argTermP(*arg, 0); ar-- > 0; arg++)
	skippedVar(arg, ci);
      goto right_recursion;
    }
  }

  return true;
}


/**
 * Test whether the unification already took place because it
 * as moved to the head.
 */

#define isUnifiedArg(a1, a2) LDFUNC(isUnifiedArg, a1, a2)
static bool
isUnifiedArg(DECL_LD Word a1, Word a2)
{ if ( isVarInfo(*a1) )
  { VarDef vd = varInfo(*a1);

    if ( ison(vd, VD_ARGUMENT) &&
	 vd->arg_value == a2 )
      return true;
  }

  return false;
}


static boolex_t
compileBodyUnify(DECL_LD Word arg, compileInfo *ci)
{ Word a1, a2;
  int i1, i2;

  a1 = argTermP(*arg, 0); deRef(a1);
  a2 = argTermP(*arg, 1); deRef(a2);

  if ( isVar(*a1) || isVar(*a2) )	/* Singleton = ? --> true */
  { skippedVar(a1, ci);
    skippedVar(a2, ci);

/* always results in a singleton warning anyway
    if ( (debugstatus.styleCheck&NOEFFECT_CHECK) )
      compiler_warning(ci, "unify_singleton", a1, a2);
*/
    Output_0(ci, I_TRUE);
    return true;
  }

  i1 = isIndexedVarTerm(*a1);
  i2 = isIndexedVarTerm(*a2);

  if ( i1 >= 0 && i2 >= 0 )		/* unify two variables */
  { int f1, f2;

    if ( i1 == i2 )			/* unify a var with itself? */
    { skippedVar(a1, ci);
      Output_0(ci, I_TRUE);
      return true;
    }

    f1 = isFirstVarSet(ci->used_var, i1);
    f2 = isFirstVarSet(ci->used_var, i2);
    if ( argUnifiedTo(*a1) || argUnifiedTo(*a2) )
      set(ci->clause, CL_HEAD_TERMS);

    if ( f1 && f2 )
      Output_2(ci, B_UNIFY_FF, VAROFFSET(i1), VAROFFSET(i2));
    else if ( f1 )
      Output_2(ci, B_UNIFY_FV, VAROFFSET(i1), VAROFFSET(i2));
    else if ( f2 )			/* same, but args swapped */
      Output_2(ci, B_UNIFY_VF, VAROFFSET(i2), VAROFFSET(i1));
    else
      Output_2(ci, B_UNIFY_VV, VAROFFSET(i1), VAROFFSET(i2));

    return true;
  }

  /* check for unifications moved to the head */
  if ( i1 >= 0 && isUnifiedArg(a1, a2) )
    return true;
  if ( i2 >= 0 && isUnifiedArg(a2, a1) )
    return true;

  if ( i1 >= 0 )			/* Var = Term */
  { int first;
    int rc;

  unify_term:
    first = isFirstVarSet(ci->used_var, i1);
    if ( is_portable_constant(*a2) )
    { Output_2(ci, first ? B_UNIFY_FC : B_UNIFY_VC, VAROFFSET(i1), word2code(*a2));
    } else
    { int where = (first ? A_BODY : A_HEAD|A_ARG)|A_RIGHT;
      Output_1(ci, first ? B_UNIFY_FIRSTVAR : B_UNIFY_VAR, VAROFFSET(i1));
      if ( (rc=compileArgument(a2, where, ci)) < 0 )
	return rc;
      Output_0(ci, B_UNIFY_EXIT);
    }

    return true;
  }
  if ( i2 >= 0 )			/* (Term = Var): as (Var = Term)! */
  { i1 = i2;
    a2 = a1;
    goto unify_term;
  }

  return false;				/* Term = Term */
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile ==/2. Note that if either  side   is  a  firstvar, the test will
always fail. When doing optimized compilation we simply generate fail/0.
otherwise we generate a balancing instruction and the normal equivalence
test.  Likewise, an == on a singleton fails.

Returns true if compiled; false if not compiled. Reserved *_OVERFLOW for
errors.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static boolex_t
compileBodyEQ(DECL_LD Word arg, compileInfo *ci)
{ Word a1, a2;
  int i1, i2;

  a1 = argTermP(*arg, 0); deRef(a1);
  a2 = argTermP(*arg, 1); deRef(a2);

  if ( isVar(*a1) || isVar(*a2) )	/* Singleton == ?: always fail */
  { if ( (debugstatus.styleCheck&NOEFFECT_CHECK) )
    { boolex_t rc = compiler_warning(ci, "eq_singleton", a1, a2);
      if ( rc != true )
	return rc;
    }
    if ( truePrologFlag(PLFLAG_OPTIMISE) )
    { skippedVar(a1, ci);
      skippedVar(a2, ci);
      Output_0(ci, I_FAIL);
      return true;
    }

    return false;			/* debugging: compile as normal code */
  }

  i1 = isIndexedVarTerm(*a1);
  i2 = isIndexedVarTerm(*a2);

  if ( i1 >=0 && i2 >= 0 )		/* Var1 == Var2 */
  { int f1 = isFirstVar(ci->used_var, i1);
    int f2 = isFirstVar(ci->used_var, i2);

    if ( f1 || f2 )
    { if ( (debugstatus.styleCheck&NOEFFECT_CHECK) )
	compiler_warning(ci, "eq_vv", a1, a2);
      if ( truePrologFlag(PLFLAG_OPTIMISE) )
      {	code op = (i1 == i2) ? I_TRUE : I_FAIL;;

	skippedVar(a1, ci);
	skippedVar(a2, ci);
	Output_0(ci, op);

	return true;
      }
    }

    if ( f1 && isFirstVarSet(ci->used_var, i1) )
      Output_1(ci, C_VAR, VAROFFSET(i1));
    if ( f2 && isFirstVarSet(ci->used_var, i2) )
      Output_1(ci, C_VAR, VAROFFSET(i2));

    Output_2(ci, B_EQ_VV, VAROFFSET(i1), VAROFFSET(i2));

    return true;
  }

  if ( i1 >= 0 && is_portable_constant(*a2) )	/* Var == const */
  { int f1 = isFirstVar(ci->used_var, i1);

    if ( f1 && isFirstVarSet(ci->used_var, i1) )
      Output_1(ci, C_VAR, VAROFFSET(i1));
    Output_2(ci, B_EQ_VC, VAROFFSET(i1), word2code(*a2));
    return true;
  }
  if ( i2 >= 0 && is_portable_constant(*a1) )	/* const == Var */
  { int f2 = isFirstVar(ci->used_var, i2);

    if ( f2 && isFirstVarSet(ci->used_var, i2) )
      Output_1(ci, C_VAR, VAROFFSET(i2));
    Output_2(ci, B_EQ_VC, VAROFFSET(i2), word2code(*a1));
    return true;
  }

  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile \==/2. Note that if either  side   is  a firstvar, the test will
always succeed. When doing  optimized   compilation  we  simply generate
true/0. otherwise we generate a  balancing   instruction  and the normal
equivalence test. Likewise, an \== on a singleton succeeds.

Returns true if compiled; false if not compiled. Reserved *_OVERFLOW for
errors.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static boolex_t
compileBodyNEQ(DECL_LD Word arg, compileInfo *ci)
{ Word a1, a2;
  int i1, i2;

  a1 = argTermP(*arg, 0); deRef(a1);
  a2 = argTermP(*arg, 1); deRef(a2);

  if ( isVar(*a1) || isVar(*a2) )	/* Singleton \== ?: always true */
  { if ( (debugstatus.styleCheck&NOEFFECT_CHECK) )
    { boolex_t rc = compiler_warning(ci, "neq_singleton", a1, a2);
      if ( rc != true )
	return rc;
    }
    if ( truePrologFlag(PLFLAG_OPTIMISE) )
    { skippedVar(a1, ci);
      skippedVar(a2, ci);
      Output_0(ci, I_TRUE);
      return true;
    }

    return false;			/* debugging: compile as normal code */
  }

  i1 = isIndexedVarTerm(*a1);
  i2 = isIndexedVarTerm(*a2);

  if ( i1 >=0 && i2 >= 0 )		/* Var1 == Var2 */
  { int f1 = isFirstVar(ci->used_var, i1);
    int f2 = isFirstVar(ci->used_var, i2);

    if ( f1 || f2 )
    { if ( (debugstatus.styleCheck&NOEFFECT_CHECK) )
	compiler_warning(ci, "neq_vv", a1, a2);
      if ( truePrologFlag(PLFLAG_OPTIMISE) )
      {	skippedVar(a1, ci);
	skippedVar(a2, ci);
	Output_0(ci, i1 == i2 ? I_FAIL : I_TRUE);
	return true;
      }
    }

    if ( f1 && isFirstVarSet(ci->used_var, i1) )
      Output_1(ci, C_VAR, VAROFFSET(i1));
    if ( f2 && isFirstVarSet(ci->used_var, i2) )
      Output_1(ci, C_VAR, VAROFFSET(i2));

    Output_2(ci, B_NEQ_VV, VAROFFSET(i1), VAROFFSET(i2));

    return true;
  }

  if ( i1 >= 0 && is_portable_constant(*a2) )	/* Var == const */
  { int f1 = isFirstVar(ci->used_var, i1);

    if ( f1 && isFirstVarSet(ci->used_var, i1) )
      Output_1(ci, C_VAR, VAROFFSET(i1));
    Output_2(ci, B_NEQ_VC, VAROFFSET(i1), word2code(*a2));
    return true;
  }
  if ( i2 >= 0 && is_portable_constant(*a1) )	/* const == Var */
  { int f2 = isFirstVar(ci->used_var, i2);

    if ( f2 && isFirstVarSet(ci->used_var, i2) )
      Output_1(ci, C_VAR, VAROFFSET(i2));
    Output_2(ci, B_NEQ_VC, VAROFFSET(i2), word2code(*a1));
    return true;
  }

  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile

  - arg(Int, Var, FirstVar)
  - arg(Var, Var, FirstVar)

TBD: we can also handle the error cases here (illegal first or
second argument)
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static boolex_t
compileBodyArg3(DECL_LD Word arg, compileInfo *ci)
{ Word av;
  Word a3;
  int v3;

  av = argTermP(*arg, 0);

  deRef2(&av[2], a3);
  if ( (v3=isIndexedVarTerm(*a3)) >= 0 &&
       isFirstVar(ci->used_var, v3) )
  { Word a2;
    int v2;

    deRef2(&av[1], a2);
    if ( (v2=isIndexedVarTerm(*a2)) >= 0 &&
	 !isFirstVar(ci->used_var, v2) )
    { Word a1;
      int v1;

      deRef2(&av[0], a1);
      if ( isTaggedInt(*a1) )
      { scode i = (scode)valInt(*a1); /* TBD: check negative/overflow? */
	isFirstVarSet(ci->used_var, v3);
	Output_3(ci, B_ARG_CF, i, VAROFFSET(v2), VAROFFSET(v3));
	return true;
      }
      if ( (v1=isIndexedVarTerm(*a1)) >= 0 &&
	   !isFirstVar(ci->used_var, v1) )
      { isFirstVarSet(ci->used_var, v3);
	Output_3(ci, B_ARG_VF, VAROFFSET(v1), VAROFFSET(v2), VAROFFSET(v3));
	return true;
      }
    }
  }

  return false;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Compile '$member'(Var, Var, FirstVar, FirstVar) to B_MEMBER
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static boolex_t
compileBodyMember4(DECL_LD Word arg, compileInfo *ci)
{ Word av = argTermP(*arg, 0);
  int v[4];

  for(int i=0; i<4; i++)
  { Word a;

    deRef2(&av[i], a);
    if ( (v[i]=isIndexedVarTerm(*a)) < 0 ||
	 isFirstVar(ci->used_var, v[i]) != (i >= 2) )
      return false;
  }
  if ( v[2] == v[3] )
    return false;

  isFirstVarSet(ci->used_var, v[2]);
  isFirstVarSet(ci->used_var, v[3]);
  Output_0(ci, B_MEMBER);
  for(int i=0; i<4; i++)
    Output_a(ci, VAROFFSET(v[i]));

  return true;
}


#endif /*O_COMPILE_IS*/

#define always(val, pred, arg, ci) LDFUNC(always, val, pred, arg, ci)
static boolex_t
always(DECL_LD atom_t val, const char *pred, Word arg, compileInfo *ci)
{ if ( (debugstatus.styleCheck&NOEFFECT_CHECK) )
  { boolex_t rc;

    if ( (rc=compiler_warning(ci, "always", val, pred, arg)) != true )
      return rc;
  }
  if ( truePrologFlag(PLFLAG_OPTIMISE) )
  { Output_0(ci, val == ATOM_true ? I_TRUE : I_FAIL);
    return true;
  }

  return false;
}

/* As always(), for a test on the first occurrence of variable `i`.  If
   the test is replaced by I_TRUE or I_FAIL we must still initialise the
   variable, as code after a disjunction may assume the branch with the
   test has set it.  This notably applies to a test inside \+.
*/

#define alwaysFirstVar(val, pred, arg, i, ci) \
	LDFUNC(alwaysFirstVar, val, pred, arg, i, ci)

static boolex_t
alwaysFirstVar(DECL_LD atom_t val, const char *pred, Word arg, int i,
	       compileInfo *ci)
{ boolex_t rc;

  if ( (rc=always(val, pred, arg, ci)) == true )
  { isFirstVarSet(ci->used_var, i);
    Output_1(ci, C_VAR, VAROFFSET(i));
  }

  return rc;
}


static boolex_t
compileBodyVar1(DECL_LD Word arg, compileInfo *ci)
{ Word a1;
  int i1;

  a1 = argTermP(*arg, 0);
  deRef(a1);
  if ( isVar(*a1) )			/* Singleton: always true */
    return always(ATOM_true, "var", a1, ci);

  i1 = isIndexedVarTerm(*a1);
  if ( i1 >=0 )
  { int f1 = isFirstVar(ci->used_var, i1);

    if ( f1 )				/* first var */
      return alwaysFirstVar(ATOM_true, "var", a1, i1, ci);

    Output_1(ci, I_VAR, VAROFFSET(i1));
    return true;
  }

  return always(ATOM_false, "var", a1, ci);
}


static boolex_t
compileBodyNonVar1(DECL_LD Word arg, compileInfo *ci)
{ Word a1;
  int i1;

  a1 = argTermP(*arg, 0);
  deRef(a1);
  if ( isVar(*a1) )			/* Singleton: always false */
    return always(ATOM_false, "nonvar", a1, ci);

  i1 = isIndexedVarTerm(*a1);
  if ( i1 >=0 )
  { int f1 = isFirstVar(ci->used_var, i1);

    if ( f1 )
      return alwaysFirstVar(ATOM_false, "nonvar", a1, i1, ci);

    Output_1(ci, I_NONVAR, VAROFFSET(i1));
    return true;
  }

  return always(ATOM_true, "nonvar", a1, ci);
}

#define compileTypeTest(arg, instruction, name, test, ci) \
	LDFUNC(compileTypeTest, arg, instruction, name, test, ci)

static boolex_t
compileTypeTest(DECL_LD Word arg,
		code instruction, const char *name, bool (*test)(word),
		compileInfo *ci)
{ Word a1;
  int i1;

  a1 = argTermP(*arg, 0);
  deRef(a1);
  if ( isVar(*a1) )			/* Singleton: always false */
    return always(ATOM_false, name, a1, ci);

  i1 = isIndexedVarTerm(*a1);
  if ( i1 >=0 )
  { int f1 = isFirstVar(ci->used_var, i1);

    if ( f1 )
      return alwaysFirstVar(ATOM_false, name, a1, i1, ci);

    Output_1(ci, instruction, VAROFFSET(i1));
    return true;
  }

  if ( (*test)(*a1) )
    return always(ATOM_true, name, a1, ci);
  else
    return always(ATOM_false, name, a1, ci);
}

typedef struct type_test
{ functor_t	functor;
  code		instruction;
  const char *  name;
  bool		(*test)(word);
} type_test;

static bool fisInteger(word w)  { return isInteger(w);  }
static bool fisRational(word w) { return isRational(w);  }
static bool fisFloat(word w)    { return isFloat(w);    }
static bool fisNumber(word w)   { return isNumber(w);   }
static bool fisAtomic(word w)   { return isAtomic(w);   }
static bool fisAtom(word w)     { return isTextAtom(w); }
static bool fisString(word w)   { return isString(w);   }
static bool fisCompound(word w) { return isTerm(w);     }
static bool fisCallable(word w) { GET_LD return isCallable(w); }

const type_test type_tests[] =
{ { FUNCTOR_integer1,  I_INTEGER,  "integer",  fisInteger  },
  { FUNCTOR_rational1, I_RATIONAL, "rational", fisRational },
  { FUNCTOR_float1,    I_FLOAT,	   "float",    fisFloat    },
  { FUNCTOR_number1,   I_NUMBER,   "number",   fisNumber   },
  { FUNCTOR_atomic1,   I_ATOMIC,   "atomic",   fisAtomic   },
  { FUNCTOR_atom1,     I_ATOM,     "atom",     fisAtom     },
  { FUNCTOR_string1,   I_STRING,   "string",   fisString   },
  { FUNCTOR_compound1, I_COMPOUND, "compound", fisCompound },
  { FUNCTOR_callable1, I_CALLABLE, "callable", fisCallable },
  { 0, 0, NULL, NULL }
};

static boolex_t
compileBodyTypeTest(DECL_LD functor_t functor, Word arg, compileInfo *ci)
{ const type_test *tt;

  for(tt = type_tests; tt->functor; tt++)
  { if ( functor == tt->functor )
      return compileTypeTest(arg, tt->instruction, tt->name, tt->test,
			     ci);
  }

  return false;
}

static boolex_t
compileBodyCallContinuation(DECL_LD Word arg, compileInfo *ci)
{ Word a1;
  int i1;

  a1 = argTermP(*arg, 0);
  deRef(a1);

  if ( (i1 = isIndexedVarTerm(*a1)) >= 0 &&
       !isFirstVar(ci->used_var, i1) )
  { Output_1(ci, I_CALLCONT, VAROFFSET(i1));
    return true;
  }

  return false;
}

static boolex_t
compileBodyShift(DECL_LD Word arg, compileInfo *ci, int for_copy)
{ Word a1;
  int i1;

  a1 = argTermP(*arg, 0);
  deRef(a1);

  if ( (i1 = isIndexedVarTerm(*a1)) >= 0 &&
       !isFirstVar(ci->used_var, i1) )
  { Output_1(ci, for_copy ? I_SHIFTCP : I_SHIFT, VAROFFSET(i1));
    return true;
  }

  return false;
}

		 /*******************************
		 *       INDIRECT IN CODE       *
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Add an indirect to the code.  It is not clear how this should be done.
Typically, the alignment requirements of  the stacks are now different
than in the code space.

Note  that we  could also  consider  adding such  terms "outside"  the
stacks, notably if we have unconstrained 64 bit pointers.

For now, we copy the indirect using  the layout of the stacks into the
code space.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
output_indirect(DECL_LD compileInfo *ci, code op, Word p)
{ word m = *p;
  size_t wn = wsizeofInd(m);
  size_t codesize = (wn+1)*sizeof(word)/sizeof(code);
  Output_0(ci, op);
  Output_an(ci, p, codesize);
  return true;
}

		 /*******************************
		 *	     ATOM-GC		*
		 *******************************/

#ifdef O_ATOMGC

/* Walk the atoms and functors in VM code.  Atoms are in CA1_DATA
   arguments, functors in CA1_FUNC arguments.  Instructions with a
   variable number of arguments only hold indirect data.  Clauses hold a
   reference to their atoms and functors.  These are added after the
   clause is compiled (see register_clause_symbols()) and removed by
   freeClause(), both using this function, so they always agree.
*/

static bool
for_atoms_in_codes(size_t size, Code PC, int (func)(atom_t a, void*),
		   void *ctx, void (*ffunc)(functor_t f),
		   void (*pfunc)(Procedure proc),
		   void (*mfunc)(Module m))
{ Code ep = PC + size;

  for( ; PC < ep; PC = stepPC(PC) )
  { const code_info *vmi = &codeTable[fetchop(PC)];

    if ( vmi->arguments == VM_DYNARGC )
      continue;
    const char *ats = VM_ARGTYPES(vmi);
    for(int an=0; ats[an]; an++)
    { switch(ats[an])
      { case CA1_DATA:
	{ word w = code2word(PC[an+1]);

	  if ( isAtom(w) && func && !(*func)(word2atom(w), ctx) )
	    return false;
	  break;
	}
	case CA1_FUNC:
	  if ( ffunc )
	    (*ffunc)((functor_t)PC[an+1]);
	  break;
	case CA1_PROC:
	case CA1_LPROC:
	  if ( pfunc )
	    (*pfunc)(code2ptr(Procedure, PC[an+1]));
	  break;
	case CA1_MODULE:
	  if ( mfunc )
	    (*mfunc)(code2ptr(Module, PC[an+1]));
	  break;
      }
    }
  }

  return true;
}

bool
forAtomsInCodes(size_t size, Code PC, int (func)(atom_t a, void*), void *ctx)
{ return for_atoms_in_codes(size, PC, func, ctx, NULL, NULL, NULL);
}

bool
forAtomsInClause(Clause clause, int (func)(atom_t a, void*), void *ctx)
{ return forAtomsInCodes(clause->code_size, clause->codes, func, ctx);
}

/* As forAtomsInClause(), also calling ffunc() on the functors and
   pfunc() on the procedures.
*/

bool
forAtomsAndFunctorsInClause(Clause clause,
			    int (func)(atom_t a, void*), void *ctx,
			    void (*ffunc)(functor_t f),
			    void (*pfunc)(Procedure proc),
			    void (*mfunc)(Module m))
{ return for_atoms_in_codes(clause->code_size, clause->codes,
			    func, ctx, ffunc, pfunc, mfunc);
}

#endif /*O_ATOMGC*/


		 /*******************************
		 *	     VMI LOGIC		*
		 *******************************/

Code
stepDynPC(Code PC, const code_info *ci)
{ const char *ats = VM_ARGTYPES(ci);

  for(; *ats; ats++)
  { switch(*ats)
    { case CA1_STRING:
      case CA1_MPZ:
      case CA1_MPQ:
      { word m;
	Word data;
	PC = code_get_indirect(PC, &m, &data);
	(void)m;
	(void)data;
	break;
      }
      case CA1_FLOAT:
	PC += CODES_PER_DOUBLE;
	break;
      case CA1_WORD:
	PC += CODES_PER_WORD;
	break;
      default:
	PC++;
    }
  }

  return PC;
}

const Code
prevPC(const Clause clause, const Code pc)
{ const Code end = &clause->codes[clause->code_size];

  if ( pc >= clause->codes && pc < end )
  { for(Code p = clause->codes; p < end; )
    { Code n = stepPC(p);
      if ( n == pc )
	return p;
      p = n;
    }
  }

  return NULL;
}


		/********************************
		*  PROLOG DATA BASE MANAGEMENT  *
		*********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Assert is used by assert[az] and record_clause/2 (used by  the  compiler
toplevel).  It asserts a term in the database, either at the start or at
the  end  of  the predicate and if a file is present, updates the source
administration, checks for reconsults, etc.

The warnings should help explain what is going on here.

If `ref` is not 0, assert[az]/2 is asserting a dynamic clause and `ref`
is unified with a reference to the new clause.  Once the clause is
visible, another thread may retract it and clause GC may reclaim it, so
we must not access it after adding it.  The clause reference blob keeps
the clause alive, so we create it before adding the clause.  The
returned clause may only be compared against NULL, except for the
source (`owner`) case.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define assert_proc(proc, mhead, module, head, body, where, owner, \
		    loc, flags, ref, warnings, hflags) \
	LDFUNC(assert_proc, proc, mhead, module, head, body, where, owner, \
	       loc, flags, ref, warnings, hflags)
static Clause assert_proc(DECL_LD Procedure proc, Module mhead, Module module,
			  term_t head, term_t body, ClauseRef where,
			  atom_t owner, SourceLoc loc, int flags,
			  term_t ref, term_t warnings, int hflags);

/* Loading a file (`loc`) pins the procedure: the source administration
   keeps it.  Otherwise we use a counted reference, such that abolishing
   the predicate allows reclaiming it.  See procedure GC in pl-proc.c.
*/

Clause
assert_term(DECL_LD term_t term, Module module, ClauseRef where,
	    atom_t owner, SourceLoc loc,
	    int flags, term_t ref)
{ Clause clause;
  Procedure proc;
  Module source_module = (loc ? LD->modules.source : (Module) NULL);
  Module mhead;
  term_t tmp      = PL_new_term_refs(4);
  term_t head     = tmp+1;
  term_t body     = tmp+2;
  term_t warnings = (owner ? tmp+3 : 0);
  functor_t fdef;
  int hflags = 0;
  Module mref;

  if ( !module )
    module = source_module;

  if ( !PL_strip_module_ex_ref(term, &module, tmp, &mref) )
    return NULL;
  mhead = module;
  if ( !get_head_and_body_clause(tmp, head, body, &mhead, &hflags) ||
       !get_head_functor(head, &fdef, 0) ) /* not callable, arity too high */
  { clause = NULL;
    goto out;
  }
  if ( loc )
  { if ( !(proc = isCurrentProcedure(fdef, mhead)) )
    { if ( checkModifySystemProc(fdef) )
	proc = lookupProcedure(fdef, mhead);
      if ( !proc )
      { clause = NULL;
	goto out;
      }
    }
  } else
  { if ( !(proc = isCurrentProcedureRef(fdef, mhead)) )
    { if ( checkModifySystemProc(fdef) )
	proc = lookupProcedureRef(fdef, mhead);
      if ( !proc )
      { clause = NULL;
	goto out;
      }
    }
  }

  clause = assert_proc(proc, mhead, module, head, body, where, owner,
		       loc, flags, ref, warnings, hflags);
  if ( !loc )
    releaseProcedureRef(proc);

out:
  releaseModuleRef(mref);		/* see module GC */
  return clause;
}


static Clause
assert_proc(DECL_LD Procedure proc, Module mhead, Module module,
	    term_t head, term_t body, ClauseRef where,
	    atom_t owner, SourceLoc loc, int flags,
	    term_t ref, term_t warnings, int hflags)
{ Clause clause;
  ClauseRef cref;
  Definition def;
  Word h, b;

  if ( !ensureLoaded(proc->definition) )
    return NULL;

  if ( flags && !isDefinedProcedure(proc) )
  { if ( (flags&PL_CREATE_INCREMENTAL) )
      tbl_set_incremental_predicate(proc->definition, true);
    if ( (flags&PL_CREATE_THREAD_LOCAL) )
      setAttrDefinition(proc->definition, P_THREAD_LOCAL, true);
  }

#ifdef O_PROLOG_HOOK
  if ( mhead->hook && isDefinedProcedure(mhead->hook) )
  { fid_t fid = PL_open_foreign_frame();
    term_t t = PL_new_term_ref();
    int rval;
    functor_t f = (where == CL_START ? FUNCTOR_asserta1 : FUNCTOR_assert1);

    if ( *b == ATOM_true )
      PL_unify_term(t,
		    PL_FUNCTOR, f,
		      PL_TERM, head);
    else
      PL_unify_term(t,
		    PL_FUNCTOR, f,
		      PL_FUNCTOR, FUNCTOR_prove2,
			PL_TERM, head,
			PL_TERM, body);

    rval = PL_call_predicate(mhead, PL_Q_NORMAL, mhead->hook, t);

    PL_discard_foreign_frame(fid);
    if ( rval )
      return (Clause)-1;
  }
#endif /*O_PROLOG_HOOK*/

  DEBUG(2,
	Sdprintf("compiling ");
	PL_write_term(Serror, head, 1200, PL_WRT_QUOTED);
	Sdprintf(" ... "););

/* (*) A clause loaded from a file may define a local version of an
   imported predicate.  This replaces the definition of `proc`, so we
   must do so before compiling the clause, which records the definition
   in clause->predicate and decides on I_CONTEXT based on it.
*/

  if ( loc && !overruleImportedProcedure(proc, mhead) )	/* See (*) */
    return NULL;

  for(;;)
  { ssize_t rc;

    h = valTermRef(head);
    b = valTermRef(body);
    deRef(h);
    deRef(b);
    rc = compileClause(&clause, h, b, proc, module, warnings, hflags);
    if ( rc == CHECK_INTERRUPT )
    { if ( PL_handle_signals() < 0 )
	return NULL;
      assert(!is_signalled());
      continue;
    }
    if ( rc != true )
      return NULL;
    break;
  }
  DEBUG(2, Sdprintf("ok\n"));
  def = getProcDefinition(proc);
  if ( !loc &&				/* see releaseDefinition() */
       !(LOAD_SEQ_CST(proc->flags)&PROC_PINNED) &&
       def == proc->definition &&
       def == clause->predicate &&	/* freeClause() releases this */
       LOAD_SEQ_CST(def->clause_refs) > 0 )
  { ATOMIC_INC(&def->clause_refs);
    set(clause, CL_DEF_REF);
  }

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
If loc is defined, we  are   called  from  '$record_clause'/2. This code
takes care of reconsult, redefinition, etc.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

  if ( loc )
  { SourceFile sf, of;

    if ( !loc->file )
    { loc->file = owner;
      Sdprintf("No source location!?\n");
    }

    sf = lookupSourceFile(loc->file, true);
    clause->line_no   = loc->line;
    clause->source_no = sf->index;
    if ( owner == loc->file )
    { of = sf;
    } else
    { of = lookupSourceFile(owner, true);
    }
    clause->owner_no  = of->index;

    if ( proc != of->current_procedure )
    { if ( def->impl.any.defined )
      { if ( !redefineProcedure(proc, of, 0) )
	{ freeClause(clause);
	  return NULL;
	}
      }

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This `if` locks predicates as system  predicates   if  we  are in system
mode, the predicate is still undefined and is not dynamic or multifile.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

      if ( !isDefinedProcedure(proc) )
      { if ( SYSTEM_MODE )
	{ if ( isoff(def, P_LOCKED) )
	    set(def, HIDE_CHILDS|P_LOCKED);
	} else
	{ if ( truePrologFlag(PLFLAG_DEBUGINFO) )
	    clear(def, HIDE_CHILDS);
	  else
	    set(def, HIDE_CHILDS);
	}
      }

      addProcedureSourceFile(of, proc);
      of->current_procedure = proc;
    }

    if ( (cref=assertProcedureSource(of, proc, clause)) )
    { clause = cref->value.clause;

      if ( warnings && !PL_get_nil(warnings) )
      { int rc;
	fid_t fid = PL_open_foreign_frame();
	term_t cl = PL_new_term_ref();

	PL_put_clref(cl, clause);
	rc = printMessage(ATOM_warning,
			  PL_FUNCTOR_CHARS, "compiler_warnings", 2,
			    PL_TERM, cl,
			    PL_TERM, warnings);
	PL_discard_foreign_frame(fid);
	if ( !rc )
	  clause = NULL;
      }
    } else
      clause = NULL;

    return clause;
  }

  /* assert[az]/1 */

  if ( isoff(def, P_DYNAMIC) && !implicitDynamicProcedure(proc) )
  { derror:
    freeClause(clause);
    return NULL;
  }

  if ( ref && !PL_unify_clref(ref, clause) )
    goto derror;

  if ( assertDynamicProcedure(proc, clause, where) )
    return clause;			/* do not access; see above */

  return NULL;
}


static
PRED_IMPL("assertz", 1, assertz1, PL_FA_TRANSPARENT)
{ PRED_LD

  return assert_term(A1, NULL, CL_END, NULL_ATOM, NULL, 0, 0) != NULL;
}


static
PRED_IMPL("asserta", 1, asserta1, PL_FA_TRANSPARENT)
{ PRED_LD

  return assert_term(A1, NULL, CL_START, NULL_ATOM, NULL, 0, 0) != NULL;
}


#define mustBeVar(t) LDFUNC(mustBeVar, t)
static bool
mustBeVar(DECL_LD term_t t)
{ if ( !PL_is_variable(t) )
    return PL_error(NULL, 0, NULL, ERR_UNINSTANTIATION, 2, t);

  succeed;
}


static
PRED_IMPL("assertz", 2, assertz2, PL_FA_TRANSPARENT)
{ PRED_LD

  if ( !mustBeVar(A2) )
    fail;
  return assert_term(A1, NULL, CL_END, NULL_ATOM, NULL, 0, A2) != NULL;
}


static
PRED_IMPL("asserta", 2, asserta2, PL_FA_TRANSPARENT)
{ PRED_LD

  if ( !mustBeVar(A2) )
    fail;
  return assert_term(A1, NULL, CL_START, NULL_ATOM, NULL, 0, A2) != NULL;
}


/** '$record_clause'(+Term, +Owner, +Source)
    '$record_clause'(+Term, +Owner, +Source, -Ref)

Compile a clause from loading a file. Term is the clause to be compiled.
Source defines the origin of the clause.

*/

#define record_clause(term, owner, source, ref) LDFUNC(record_clause, term, owner, source, ref)
static int
record_clause(DECL_LD term_t term, term_t owner, term_t source, term_t ref)
{ Clause clause;
  sourceloc loc;
  atom_t a_owner;
  atom_t a;

  if ( !PL_get_atom_ex(owner, &a_owner) )
    return false;

  if ( PL_get_atom(source, &a) && a == ATOM_minus )
  { loc.file = source_file_name;
    loc.line = source_line_no;
    assert(source_line_no != -1);
  } else if ( PL_is_functor(source, FUNCTOR_colon2) )
  { term_t arg = PL_new_term_ref();	/* file:line */

    _PL_get_arg(1, source, arg);
    if ( !PL_get_atom_ex(arg, &loc.file) )
      return false;
    _PL_get_arg(2, source, arg);
    if ( !PL_get_integer_ex(arg, &loc.line) )
      return false;
  } else
  { return PL_type_error("source-location", source);
  }

  if ( ref )
  { bool rc;

    disableMergeFacts(NULL);		/* keep `clause` */
    if ( (rc=!!(clause = assert_term(term, NULL, CL_END, a_owner,
				     &loc, 0, 0))) )
    { assert(isoff(clause, CL_ERASED));
      rc = PL_unify_clref(ref, clause);
    }
    enableMergeFacts();

    return rc;
  }

  return assert_term(term, NULL, CL_END, a_owner, &loc, 0, 0) != NULL;
}


static
PRED_IMPL("$record_clause", 3, record_clause, 0)
{ PRED_LD

  return record_clause(A1, A2, A3, 0);
}


static
PRED_IMPL("$record_clause", 4, record_clause, 0)
{ PRED_LD

  return record_clause(A1, A2, A3, A4);
}


/** '$start_aux'(+File, -CurrentPred) is det.
    '$end_aux'(+File, +CurrentPred) is det.
*/

static
PRED_IMPL("$start_aux", 2, start_aux, 0)
{ PRED_LD
  atom_t filename;
  SourceFile sf;
  Procedure proc;

  if ( !PL_get_atom_ex(A1, &filename) )
    return false;

  sf = lookupSourceFile(filename, true);
  if ( (proc=sf->current_procedure) &&
       isDefinedProcedure(proc) )
    return unify_definition(NULL, A2, proc->definition,
			    0, GP_QUALIFY|GP_NAMEARITY);
  else
    return PL_unify_nil(A2);
}


static
PRED_IMPL("$end_aux", 2, end_aux, 0)
{ PRED_LD
  atom_t filename;
  SourceFile sf;
  Procedure proc;
  int rc = true;

  if ( !PL_get_atom_ex(A1, &filename) )
    fail;

  sf = lookupSourceFile(filename, true);
  if ( PL_get_nil(A2) )
  { sf->current_procedure = NULL;
  } else
  { if ( get_procedure(A2, &proc, 0, GP_NAMEARITY) )
      sf->current_procedure = proc;
    else
      rc = false;
  }
  releaseSourceFile(sf);
  releaseSourceFile(sf);		/* for $start_aux/2 */

  return rc;
}


static
PRED_IMPL("redefine_system_predicate",  1, redefine_system_predicate,
	  PL_FA_TRANSPARENT)
{ PRED_LD
  Procedure proc;
  Module m = NULL;
  functor_t fd;
  term_t head = PL_new_term_ref();
  term_t pred = A1;

  if ( !PL_strip_module(pred, &m, head) )
    return false;
  if ( !PL_get_functor(head, &fd) )
    return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_callable, pred);

  if ( (proc = lookupProcedure(fd, m)) )
  { abolishProcedure(proc, m);
    set(proc->definition, P_REDEFINED);	/* flag as redefined */
    return true;
  } else
  { return false;
  }
}


/** '$predefine_foreign'(+PI) is det.

Registers a PI as a foreign predicate   without providing a function for
it. This is used by qsave_program/2 to make sure that foreign predicates
are not left  undefined  and  possibly   auto-imported  from  the  wrong
location.
*/

static
PRED_IMPL("$predefine_foreign",  1, predefine_foreign, PL_FA_TRANSPARENT)
{ Procedure proc;

  if ( !get_procedure(A1, &proc, 0, GP_NAMEARITY|GP_DEFINE) )
    return false;
  set(proc->definition, P_FOREIGN);
  MCALL_CACHE_INVALIDATE();

  return true;
}


static
PRED_IMPL("compile_predicates",  1, compile_predicates, PL_FA_TRANSPARENT)
{ PRED_LD
  term_t tail = PL_new_term_ref();
  term_t head = PL_new_term_ref();
  term_t desc = PL_new_term_ref();
  term_t modm = PL_new_term_ref();
  Module m = NULL;

  if ( !PL_strip_module_ex(A1, &m, tail) )
    return false;
  PL_put_atom(modm, m->name);

  while( PL_get_list(tail, head, tail) )
  { Procedure proc;

    if ( !PL_cons_functor(desc, FUNCTOR_colon2, modm, head) ||
	 !get_procedure(desc, &proc, 0,
			GP_NAMEARITY|GP_FINDHERE|GP_EXISTENCE_ERROR) )
      return false;

    if ( !ensureClauses(proc->definition) ||
	 !setDynamicDefinition(proc->definition, false) )
      return false;
  }

  return PL_get_nil_ex(tail);
}




		/********************************
		*          DECOMPILER           *
		*********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
skipArgs() skips  arguments. When  used inside  a clause-head  and the
skip is into the middle of a  H_VOID_N, it returns the location of the
H_VOID_N.

@param in_hvoid must initially  be set to a pointer to  0.  It is used
to skip H_VOID_N in small steps.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Code
skipArgs(Code PC, ssize_t skip, ssize_t *in_hvoid)
{ int nested = 0;
  Code nextPC;

  if ( *in_hvoid )
  { assert(decode(*PC) == H_VOID_N);	/* may be fused */
    if ( skip > *in_hvoid )
    { skip -= *in_hvoid;
      *in_hvoid = 0;
    } else
    { (*in_hvoid) -= skip;
      if ( *in_hvoid == 0 )
	return stepPC(PC);
      return PC;
    }
  }

  for(;; PC=nextPC)
  { code c = decode(*PC);
    nextPC = stepPC(PC);

#if O_DEBUGGER
  again:
#endif
    switch(c)
    { case H_FUNCTOR:
      case H_LIST:
      case B_FUNCTOR:
      case B_LIST:
	nested++;
	continue;
      case H_RFUNCTOR:
      case H_RLIST:
      case B_RFUNCTOR:
      case B_RLIST:
	continue;
      case H_POP:
      case B_POP:
	if ( --nested == 0 && --skip == 0 )
	  return nextPC;
	if ( nested >= 0 )
	  continue;
	return PC;
      case H_ATOM:
      case H_SMALLINT:
      case H_SMALLINTW:
      case H_PTRINT:
      case H_NIL:
      case H_FLOAT:
      case H_STRING:
      case H_MPZ:
      case H_MPQ:
      case H_FIRSTVAR:
      case H_VAR:
      case H_VOID:
      case H_LIST_FF:
      case B_ATOM:
      case B_SMALLINT:
      case B_SMALLINTW:
      case B_PTRINT:
      case B_NIL:
      case B_FLOAT:
      case B_STRING:
      case B_MPZ:
      case B_MPQ:
      case B_ARGVAR:
      case B_ARGFIRSTVAR:
      case B_FIRSTVAR:
      case B_VAR0:
      case B_VAR1:
      case B_VAR2:
      case B_VAR:
      case B_VOID:
	if ( nested )
	  continue;
	if ( --skip == 0 )
	  return nextPC;
	continue;
      case H_VOID_N:
	if ( nested )
	  continue;
	skip -= PC[1];
	if ( skip < 0 )
	{ *in_hvoid = -skip;
	  return PC;
	} else if ( skip == 0 )
	{ return nextPC;
	}
	continue;
      case I_EXITFACT:
      case I_FACTS:
      case I_EXIT:
      case I_ENTER:			/* fix H_VOID, H_VOID, I_ENTER */
      case T_TRIE_GEN2:
      case T_TRIE_GEN3:
      case I_SSU_CHOICE:
      case I_SSU_COMMIT:
	return PC;
      case I_NOP:
      case I_CHP:
	continue;
#ifdef O_DEBUGGER
      case D_BREAK:
	c = decode(replacedBreak(PC));
	goto again;
#endif
      default:
	assert(0);
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
argKey() determines the indexing key for the  argument at the given code
position after skipping skip argument terms   by  inspecting the virtual
machine code.

NOTE: this function must  be  kept   consistent  with  indexOfWord()  in
pl-index.c.

@return `true` when argument can be indexed
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
argKey(Code PC, size_t skip, word *key)
{ if ( skip > 0 )
  { ssize_t h_void = 0;
    PC = skipArgs(PC, skip, &h_void);
  }

  for(;;)
  { code c = decode(*PC++);

#if O_DEBUGGER
  again:
#endif
    switch(c)
    { case H_FUNCTOR:
      case H_RFUNCTOR:
	*key = code2functor(*PC);
	return true;
      case H_ATOM:
	*key = code2atom(*PC);
	return true;
      case H_SMALLINT:
      { scode i = *PC;
	*key = consInt(i);
	return true;
      }
      case H_PTRINT:
	*key = consPtrInt((uint64_t)*PC);
	return true;
#if CODES_PER_WORD > 1
      case H_SMALLINTW:
      { word m;
	code_get_word(PC, &m);
	*key = consInt(m);
	return true;
      }
#endif
      case H_NIL:
	*key = ATOM_nil;
	return true;
      case H_LIST_FF:
      case H_LIST:
      case H_RLIST:
	*key = FUNCTOR_dot2;
	return true;
      case H_FLOAT:
	*key = murmur_key(PC, sizeof(double));
	return true;
      case H_STRING:
      { word m;
	Word data;
	PC = code_get_indirect(PC, &m, &data);
	size_t n = wsizeofInd(m);

	*key = murmur_key(data, n*sizeof(word));
	return true;
      }
#if O_BIGNUM
      case H_MPZ:
      case H_MPQ:
	*key = bignum_index((Word)PC);
	return true;
#endif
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
      case T_TRIE_GEN2:
      case T_TRIE_GEN3:
      case I_SSU_COMMIT:
      case I_SSU_CHOICE:
	*key = 0;
	return false;
      case I_NOP:
      case I_CHP:
	continue;
#ifdef O_DEBUGGER
      case D_BREAK:
	c = decode(replacedBreak(PC-1));
	goto again;
#endif
      default:
	Sdprintf("Unexpected VM code %" PRIuPTR " at %p\n", c, PC);
	Sdprintf("\topcode=%s\n", codeTable[c].name);
	assert(0);
	return false;
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Similar to argKey(), but does not do   imprecise  keys and only does the
first argument. This is used  by   listSupervisor().  This used to share
with argKey(), but argKey() is time critical and merging complicates it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
arg1Key(Code PC, word *key)
{ for(;;)
  { code c = decode(*PC++);

#if O_DEBUGGER
  again:
#endif
    switch(c)
    { case H_FUNCTOR:
      case H_RFUNCTOR:
	*key = code2functor(*PC);
	return true;
      case H_ATOM:
	*key = code2atom(*PC);
	return true;
      case H_SMALLINT:
      { scode i = *PC;
	*key = consInt(i);
	return true;
      }
      case H_PTRINT:
	*key = consPtrInt((uint64_t)*PC);
	return true;
#if CODES_PER_WORD > 1
      case H_SMALLINTW:
      { word w;
	code_get_word(PC, &w);
	*key = consInt((sword)w);
	return true;
      }
#endif
      case H_NIL:
	*key = ATOM_nil;
	return true;
      case H_LIST_FF:
      case H_LIST:
      case H_RLIST:
	*key = FUNCTOR_dot2;
	return true;
      case H_FLOAT:
      case H_STRING:
      case H_MPZ:
      case H_MPQ:
      case H_FIRSTVAR:
      case H_VAR:
      case H_VOID:
      case H_VOID_N:
      case I_EXITCATCH:
      case I_EXITRESET:
      case I_EXITFACT:
      case I_FACTS:
      case I_EXIT:			/* fact */
      case I_ENTER:			/* fix H_VOID, H_VOID, I_ENTER */
      case I_SSU_CHOICE:
      case I_SSU_COMMIT:
	*key = 0;
	return false;
      case I_NOP:
      case I_CHP:
	continue;
#ifdef O_DEBUGGER
      case D_BREAK:
	c = decode(replacedBreak(PC-1));
	goto again;
#endif
      default:
	assert(0);
	return false;
    }
  }

}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Return the context module  in  which  the   body  of  a  clause  will be
executed. This can  be  different  from   the  predicate's  module  when
compiling a clause into a different module, as in

    target:head :- body.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

Module
clauseBodyContext(const Clause cl)
{ if ( ison(cl, CL_BODY_CONTEXT) )
  { Code PC = cl->codes;

    for(;; PC = stepPC(PC))
    { code op = fetchop(PC);

      switch(op)
      { case I_CONTEXT:
	  return code2ptr(Module, PC[1]);
	case I_EXIT:
	case I_EXITFACT:
	  assert(0);
	  break;
      }
    }
  }

  return cl->predicate->module;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The decompiler is rather straightforwards.  First it  will  construct  a
term  with  variables  for  the  head  and an array of variables for all
variables in  the  clause.   Next  the  head  arguments  are  filled  by
decompiling  the head code.  Finally the body is decompiled.  The latter
is slightly more complex as it is given in reverse polish notation.   We
first  will  skip  the  argument  filling  code,  looking for the actual
calling code.  This provides us the functor and arity of the  subclause.
Then we create a term, back up and fill the arguments.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#undef PC
#define PC	(di->pc)
#define ARGP	(di->argp)
#define XR(c)	((word)(c))

typedef struct
{ Code	 pc;			/* pc for decompilation */
  Word   argp;			/* argument pointer */
  size_t arity;			/* Arity of the predicate */
  size_t nvars;			/* size of var block */
  bit_vector *bvar_access;	/* Accessed as b_var<0..arity-1> */
  term_t bvar_args;		/* Arity size vector for moved unifications */
  term_t variables;		/* variable table (PL_new_term_refs() array) */
  term_t bindings;		/* [Offset = Var, ...] */
  size_t shared_base;		/* First shared slot (CL_SHARED_SLOTS) */
  size_t shared_count;		/* # shared slots (0: none) */
  uint64_t *touched;		/* Last access of shared slots */
  uint64_t clock;		/* Access counter */
} decompileInfo;

#if USE_LD_MACROS
#define	decompile_head(Clause, term_t, decompileInfo)		LDFUNC(decompile_head, Clause, term_t, decompileInfo)
#define	decompileBody(body, decompileInfo, code, Code)		LDFUNC(decompileBody, body, decompileInfo, code, Code)
#define	decompileBodyNoShift(decompileInfo, code, Code)		LDFUNC(decompileBodyNoShift, decompileInfo, code, Code)
#define	build_term(f, di, dir)					LDFUNC(build_term, f, di, dir)
#define	put_functor(p, f)					LDFUNC(put_functor, p, f)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool decompile_head(Clause, term_t, decompileInfo *);
static int decompileBody(term_t body, decompileInfo *, code, Code);
static int decompileBodyNoShift(decompileInfo *, code, Code);
static int build_term(functor_t f, decompileInfo *di, int dir);
static int put_functor(Word p, functor_t f);

#undef LDFUNC_DECLARATIONS

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Mark all variables in the head  that   are  accessed  using B_VAR<N>. If
these variables are not marked as H_VOID in the head code they are refer
to body unifications that have been moved to the head.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define add_bvar_access(di, i, m) LDFUNC(add_bvar_access, di, i, m)

static void
add_bvar_access(DECL_LD decompileInfo *di, int index, int *max)
{ if ( index < di->arity )
  { DEBUG(MSG_COMP_ARG_UNIFY,
	  Sdprintf("Found access to argument %d\n", index+1));

    set_bit(di->bvar_access, index);
    if ( index > *max )
      *max = index;
  }
}

#define mark_bvar_access(cl, di) LDFUNC(mark_bvar_access, cl, di)
static bool
mark_bvar_access(DECL_LD Clause cl, decompileInfo *di)
{ Code pc, ep;
  int max = -1;

  pc = cl->codes;
  ep = pc + cl->code_size;

  for( ; pc < ep; pc = stepPC(pc) )
  { code c = fetchop(pc);
    const code_info *info = &codeTable[c];

    switch(c)
    { case B_VAR0:
      case A_VAR0:
	add_bvar_access(di, 0, &max);
	continue;
      case B_VAR1:
      case A_VAR1:
	add_bvar_access(di, 1, &max);
	continue;
      case B_VAR2:
      case A_VAR2:
	add_bvar_access(di, 2, &max);
	continue;
      case B_UNIFY_FF:
      case B_UNIFY_FV:
      case B_UNIFY_VF:
	add_bvar_access(di, VARNUM(pc[1]), &max);
	add_bvar_access(di, VARNUM(pc[2]), &max);
	continue;
    }

    if ( info->arguments != VM_DYNARGC )
    { Code ap = pc+1;

      for(const char *ats = VM_ARGTYPES(info); *ats; ats++)
      { switch(*ats)
	{ case CA1_VAR:			/* CA1_FVAR is a write */
	    add_bvar_access(di, VARNUM(*ap), &max);
	    ap++;
	    break;
	  case CA1_FLOAT:
	    ap += CODES_PER_DOUBLE;
	    break;
	  case CA1_WORD:
	    ap += CODES_PER_WORD;
	    break;
	  default:
	    ap++;
	}
      }
    }
  }

  if ( max < 0 )			/* moved, but not used in the body */
  { di->bvar_access = NULL;
    return true;
  }
  if ( !(di->bvar_args = PL_new_term_refs(max+1)) )
    return false;

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
decompileHead()  is  public  as  it  is   needed  to  update  the  index
information for clauses if this changes   when  the predicate is already
defined.  Also for intermediate  code  file   loaded  clauses  the index
information is recalculated as the constants   may  be different accross
runs.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* valHandle(term_t r) moved to pl-inline.h */

bool
decompileHead(Clause clause, term_t head)
{ GET_LD
  decompileInfo di;
  int rc;

  di.nvars       = VAROFFSET(1) + clause->prolog_vars;
  di.arity       = clause->predicate->functor->arity;
  di.bindings    = 0;
  di.bvar_access = NULL;
  di.shared_base = 0;
  di.shared_count = 0;
  di.touched     = NULL;
  di.clock       = 0;
  if ( clause->prolog_vars )
  { if ( !(di.variables = PL_new_term_refs(clause->prolog_vars)) )
      return false;
  } else
    di.variables = 0;

  rc = decompile_head(clause, head, &di);
  if ( di.variables )
    PL_reset_term_refs(di.variables);
  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The `argument pointer' is a pair of  term-references. The lower one is a
reference to the current argument. The higher  one is a reference to the
last argument. We need that to avoid that the argument pointer points to
the first cell after the term, producing an illegal term.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define get_arg_ref(term, argp) LDFUNC(get_arg_ref, term, argp)
static void
get_arg_ref(DECL_LD term_t term, term_t argp)
{ word w = valHandle(term);
  Word p = argTermP(w, 0);
  size_t ar = arityTerm(w);
  Word ap = valTermRef(argp);

  if ( ar > 0 )
  { ap[0] = makeRefG(p);		/* points to first argument */
    ap[1] = makeRefG(p+ar-1);		/* points to last argument */
  }
}


#define next_arg_ref(argp) LDFUNC(next_arg_ref, argp)
static void
next_arg_ref(DECL_LD term_t argp)
{ Word ap = valTermRef(argp);

  if ( ap[0] != ap[1] )
  { Word p = unRef(ap[0]);

    ap[0] = makeRefG(p+1);
  }
}


#define set_bvar_argp(bv) LDFUNC(set_bvar_argp, bv)
static term_t
set_bvar_argp(DECL_LD term_t bv)
{ term_t argp;
  Word vp;

  if ( (argp=PL_new_term_refs(2)) &&
       (vp=allocGlobal(1)) )
  { Word ap = valTermRef(argp);
    word w = makeRefG(vp);

    setVar(*vp);
    *valTermRef(bv) = w;
    ap[1] = ap[0] = w;

    return argp;
  }

  return 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Note:  unifyVar()  is  used  to    (re-)create  sharing  variables  when
decompiling.  Because  compiled  clauses    cannot   contain  attributed
variables, these to not exist in this context.

The vars argument is an array of  term_t types (di->variables). TBD: Use
PL_new_term_refs() here! The var itself is always (?) a pointer into the
global stack. This means that the   term-reference  is trailed. This may
seem wasteful, but is  needed  for   the  stack-resizing  loop  used for
body-compilation. Even undoing the  head-unification   is  not an option
because this is a true unification that may share with older variables.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define unifyVar(var, di, i) LDFUNC(unifyVar, var, di, i)
static int
unifyVar(DECL_LD Word var, decompileInfo *di, size_t i)
{ Word v;
  term_t vars = di->variables;

  i -= VAROFFSET(0);
  DEBUG(3, Sdprintf("unifyVar(%p, %ld(=%ld))\n", var, i, vars+i));
  if ( i >= di->shared_base && i - di->shared_base < di->shared_count )
    di->touched[i-di->shared_base] = ++di->clock;

  if ( tTop+1 >= tMax )
    return TRAIL_OVERFLOW;

  v = valTermRef(vars+i);
  deRef(v);
  deRef(var);
  if ( isVar(*v) && isVar(*var) )
  { if ( v < var )
    { Trail(var, makeRefG(v));
    } else
    { Trail(v, makeRefG(var));
    }
  } else if ( isVar(*var) )		/* retract called with bounded var */
  { Trail(var, *v);
  } else
  { assert(0);
  }

  return true;
}


#define unifyVarGC(var, vars, i) LDFUNC(unifyVarGC, var, vars, i)
static int
unifyVarGC(DECL_LD Word var, term_t vars, size_t i)
{ i -= VAROFFSET(0);

  DEBUG(3, Sdprintf("unifyVarGC(%p, %ld(=%ld))\n", var, i, vars+i));

  return unify_ptrs(var, valTermRef(vars+i), ALLOW_GC|ALLOW_SHIFT);
}


static bool
decompile_head(DECL_LD Clause clause, term_t head, decompileInfo *di)
{ term_t argp = 0;
  int argn = 0;
  int pushed = 0;
  int write_bvar = false;
  bool rlast = false;			/* in a last-arg H_R* compound */
  Definition def = clause->predicate;

  if ( di->bindings )
  { term_t head, tail;
    unsigned int n;

    if ( !(tail = PL_copy_term_ref(di->bindings)) ||
	 !(head = PL_new_term_ref()) )
      return false;

    for(n=0; n<clause->prolog_vars; n++)
    { if ( !PL_unify_list(tail, head, tail) ||
	   !PL_unify_term(head, PL_FUNCTOR, FUNCTOR_equals2,
				    PL_INT, n,
				    PL_TERM, di->variables+n) )
	fail;
    }
    TRY(PL_unify_nil(tail));
  }

  PC = clause->codes;

  if ( ison(clause, GOAL_CLAUSE) )
    return PL_unify_atom(head, ATOM_dcall);

  DEBUG(5, Sdprintf("Decompiling head of %s\n", predicateName(def)));
  if ( di->arity > 0 )
  { if ( !PL_unify_functor(head, def->functor->functor) ||
	 !(argp = PL_new_term_refs(2)) )
      return false;
    get_arg_ref(head, argp);
  } else
  { if ( !PL_unify_atom(head, def->functor->name) )
      return false;
  }

#define INCARG() \
	do \
	{ argn++;			\
	  if ( write_bvar )		\
	  { PL_reset_term_refs(argp);	\
	    argp -= 2;			\
	    write_bvar = false;		\
	  }				\
	} while(0)

#define NEXTARG \
	do \
	{ if ( !pushed )		\
	    INCARG();			\
	  next_arg_ref(argp);	\
	} while(0)

  if ( decode(*PC) == I_CHP )		/* Upsets move unification as we */
    PC++;				/* see the same arg twice */

  for(;;)
  { code c = decode(*PC++);

#if O_DEBUGGER
  again:
#endif

    if ( !pushed && di->bvar_access &&
	 true_bit(di->bvar_access, argn) )
    { if ( c == D_BREAK )
	c = decode(replacedBreak(PC-1));

      if ( c != H_VOID && c != H_VOID_N &&
	   c != I_ENTER && c != I_SSU_COMMIT && c != I_SSU_CHOICE )
      { term_t t2;

	DEBUG(MSG_COMP_ARG_UNIFY,
	      Sdprintf("Found moved var for arg %d\n", argn+1));

					/* is H_VOID */
	TRY(unifyVarGC(valTermRef(argp), di->variables,
		       VAROFFSET(argn)) );

					/* Move output to di->bvar_args */
	if ( (t2=set_bvar_argp(di->bvar_args+argn)) )
	{ assert(t2 == argp+2);
	  argp = t2;
	  write_bvar = true;
	}
      } else
      { clear_bit(di->bvar_access, argn);
      }
    }

    switch(c)
    { case I_NOP:
      case I_CHP:
	continue;
#if O_DEBUGGER
      case D_BREAK:
	c = decode(replacedBreak(PC-1));
	goto again;
#endif
      case H_NIL:
	TRY(PL_unify_nil(argp));
	break;
      case H_STRING:
      case H_MPZ:
      case H_MPQ:
	{ word copy = globalIndirectFromCode(&PC);
	  if ( !copy || !PL_unify_atomic(argp, copy) )
	    return false;
	  break;
	}
      case H_FLOAT:
	{ Word p = allocGlobal(2+WORDS_PER_DOUBLE);
	  word w;

	  if ( p )
	  { w = consIndirect(p, TAG_FLOAT);
	    *p++ = mkIndHdr(WORDS_PER_DOUBLE, TAG_FLOAT);
	    cpDoubleData(p, PC);
	    *p   = mkIndHdr(WORDS_PER_DOUBLE, TAG_FLOAT);
	    TRY(PL_unify_atomic(argp, w));
	    break;
	  } else
	    return false;
	}
      case H_ATOM:
	  TRY(PL_unify_atomic(argp, XR(*PC++)));
	  break;
      case H_SMALLINT:
        { scode i = *PC++;
	  TRY(PL_unify_atomic(argp, consInt(i)));
	  break;
	}
      case H_PTRINT:
	  TRY(PL_unify_atomic(argp, consPtrInt((uint64_t)*PC++)));
	  break;
      case H_SMALLINTW:
        { word w;
	  PC = code_get_word(PC, &w);
	  TRY(PL_unify_atomic(argp, consInt((sword)w)));
	  break;
	}
      case H_FIRSTVAR:
      case H_VAR:
	  TRY(unifyVarGC(valTermRef(argp), di->variables,
			 *PC++) );
	  break;
      case H_VOID:
	{ if ( !pushed )		/* FIRSTVAR in the head */
	    TRY(unifyVarGC(valTermRef(argp), di->variables,
			   VAROFFSET(argn)) );
	  break;
	}
      case H_VOID_N:
	{ int n = (int)*PC++;

	  while(n-- > 0)
	  { if ( !pushed )		/* FIRSTVAR in the head */
	    { TRY(unifyVarGC(valTermRef(argp), di->variables,
			     VAROFFSET(argn)) );
	      if ( di->bvar_access )	/* not moved */
		clear_bit(di->bvar_access, argn);
	    }
	    NEXTARG;
	  }

	  continue;
	}
      case H_FUNCTOR:
	{ functor_t fdef;
	  term_t t2;

	  fdef = (functor_t) XR(*PC++);
      common_functor:
	  if ( !(t2 = PL_new_term_refs(2)) ||
	       !PL_unify_compound(argp, fdef) )
	    return false;
	  get_arg_ref(argp, t2);
	  assert(t2 == argp+2);
	  argp = t2;
	  pushed++;
	  continue;
      case H_LIST:
	  fdef = FUNCTOR_dot2;
	  goto common_functor;
	}
      case H_RFUNCTOR:
	{ functor_t fdef;

	  fdef = (functor_t) XR(*PC++);
      common_rfunctor:
	  if ( !pushed )		/* last head argument */
	  { pushed++;
	    rlast = true;
	  }
	  TRY(PL_unify_compound(argp, fdef));
	  get_arg_ref(argp, argp);
	  continue;
      case H_RLIST:
	  fdef = FUNCTOR_dot2;
	  goto common_rfunctor;
	}
      case H_POP:
      case B_POP:
	  PL_reset_term_refs(argp);
	  argp -= 2;
	  pushed--;
	  break;
      case H_LIST_FF:
      { Word p;

	TRY(PL_unify_functor(argp, FUNCTOR_dot2));
	p = valTermRef(argp);
	deRef(p);
	p = argTermP(*p, 0);
	TRY(unifyVarGC(p, di->variables, *PC++) );
	p = valTermRef(argp);	/* must re-fetch for possible GC */
	deRef(p);
	p = argTermP(*p, 1);
	TRY(unifyVarGC(p, di->variables, *PC++) );
	break;
      }
      case I_EXITCATCH:
      case I_EXITRESET:
      case I_EXITFACT:
      case I_EXIT:			/* fact */
      case I_ENTER:			/* fix H_VOID, H_VOID, I_ENTER */
      case I_SSU_COMMIT:
      case I_SSU_CHOICE:
	{ if ( rlast )			/* ended inside last argument */
	  { pushed--;
	    argn++;
	  }
	  assert(argn <= di->arity);
	  assert(!pushed);

	  if ( argp )
	  { while(argn < di->arity)
	    { if ( di->bvar_access )
		clear_bit(di->bvar_access, argn);
	      TRY(unifyVarGC(valTermRef(argp), di->variables,
			     VAROFFSET(argn)));
	      NEXTARG;
	    }
	    PL_reset_term_refs(argp);
	  }

	  return true;
	}
      case T_TRIE_GEN2:
      case T_TRIE_GEN3:
	return false;
      default:
	  sysError("Illegal instruction in clause head: %d = %d",
		   PC[-1], decode(PC[-1]));
	  fail;
    }

    NEXTARG;

#undef NEXTARG
  }
}

#define makeVarRef(i)	consTagged(i, TAGEX_VARREF)
#define isVarRef(w)	(tagex(w) == TAGEX_VARREF ? (ssize_t)valTagged(w) : -1)

functor_t
clause_functor(unsigned int flags)
{ switch(flags & CLAUSE_SSU_FLAGS)
  { case 0:			return FUNCTOR_prove2;
    case SSU_COMMIT_CLAUSE:	return FUNCTOR_ssu_commit2;
    case SSU_CHOICE_CLAUSE:	return FUNCTOR_ssu_choice2;
    default:			assert(0); return 0;
  }
}


#define moved_unification(i, eq, a, di) LDFUNC(moved_unification, i, eq, a, di)
static bool
moved_unification(DECL_LD int i, term_t eq, term_t a, decompileInfo *di)
{ if ( PL_unify_functor(eq, FUNCTOR_equals2) )
  { _PL_get_arg(1, eq, a);
    if ( !PL_unify(a, di->variables+i) )
      return false;
    _PL_get_arg(2, eq, a);
    if ( !PL_unify(a, di->bvar_args+i) )
      return false;

    return true;
  }

  return false;
}

#define moved_unifications(body, di, hasbody) \
	LDFUNC(moved_unifications, body, di, hasbody)
static int
moved_unifications(DECL_LD term_t body, decompileInfo *di, int hasbody)
{ int i, last;
  term_t tmp;
  term_t eq, a;

  if ( !(tmp=PL_new_term_refs(2)) )
    return false;
  eq = tmp;
  a  = tmp+1;

  for(last=-1, i=0; i<di->arity; i++)
  { if ( true_bit(di->bvar_access, i) )
      last = i;
  }
  if ( last < 0 && !hasbody )		/* all were turned into head unification */
    return PL_unify_atom(body, ATOM_true);

  for(i=0; i<=last; i++)
  { if ( true_bit(di->bvar_access, i) )
    { if ( i == last && !hasbody )
      { if ( !moved_unification(i, body, a, di) )
	  return false;
	break;
      }

      if ( PL_unify_functor(body, FUNCTOR_comma2) )
      { _PL_get_arg(1, body, eq);
	if ( !moved_unification(i, eq, a, di) )
	  return false;
	_PL_get_arg(2, body, body);
      }
    }
  }

  PL_reset_term_refs(tmp);

  return true;
}


#define decompile_(clause, term, bindings, di) \
	LDFUNC(decompile_, clause, term, bindings, di)
static bool decompile_(DECL_LD Clause clause, term_t term, term_t bindings,
		       decompileInfo *di);

bool
decompile(Clause clause, term_t term, term_t bindings)
{ GET_LD
  decompileInfo dinfo;
  decompileInfo *di = &dinfo;
  bool rc;

  di->shared_base  = 0;
  di->shared_count = 0;
  di->touched      = NULL;
  di->clock        = 0;
  if ( ison(clause, CL_SHARED_SLOTS) &&
       clause->prolog_vars > clause->shared_base )
  { di->shared_base  = clause->shared_base;
    di->shared_count = clause->prolog_vars - clause->shared_base;
    if ( !(di->touched = tmp_malloc(di->shared_count*sizeof(*di->touched))) )
      return PL_no_memory();
    memset(di->touched, 0, di->shared_count*sizeof(*di->touched));
  }

  rc = decompile_(clause, term, bindings, di);
  if ( di->touched )
    tmp_free(di->touched);

  return rc;
}

static bool
decompile_(DECL_LD Clause clause, term_t term, term_t bindings,
	   decompileInfo *di)
{ term_t body;

  di->nvars	  = VAROFFSET(1) + clause->prolog_vars;
  di->arity       = clause->predicate->functor->arity;
  di->bindings    = bindings;
  di->bvar_access = NULL;
  if ( clause->prolog_vars )
  { if ( !(di->variables = PL_new_term_refs(clause->prolog_vars)) )
      return false;
  } else
    di->variables = 0;

  if ( ison(clause, CL_HEAD_TERMS) )
  { di->bvar_access = alloca(sizeof_bitvector(di->arity));
    init_bitvector(di->bvar_access, di->arity);
    if ( !mark_bvar_access(clause, di) )
      return false;
  }

  if ( ison(clause, UNIT_CLAUSE) )	/* fact */
  { if ( decompile_head(clause, term, di) )
    { if ( di->variables )
	PL_reset_term_refs(di->variables);
      succeed;
    }
					/* deal with a :- A */
    if ( PL_is_functor(term, FUNCTOR_prove2) )
    { term_t b = PL_new_term_ref();
      _PL_get_arg(2, term, b);

      if ( PL_unify_atom(b, ATOM_true) )
      { _PL_get_arg(1, term, b);
	return decompile_head(clause, b, di);
      }
    }

    fail;
  } else
  { term_t a = PL_new_term_ref();

    TRY(PL_unify_functor(term, clause_functor(clause->flags)));
    _PL_get_arg(1, term, a);
    TRY(decompile_head(clause, a, di));
    _PL_get_arg(2, term, a);
    body = a;
  }

  if ( fetchop(PC) == I_CONTEXT )
  { Module context = code2ptr(Module, PC[1]);
    term_t a = PL_new_term_ref();

    PC += 2;
    TRY(PL_unify_functor(body, FUNCTOR_colon2));
    _PL_get_arg(1, body, a);
    TRY(PL_unify_atom(a, context->name));
    _PL_get_arg(2, body, body);
  }

  if ( di->bvar_access )
  { if ( fetchop(PC) == I_EXIT )
      return moved_unifications(body, di, false);
    else if ( !moved_unifications(body, di, true) )
      return false;
  }

  if ( fetchop(PC) == I_EXIT )
    return PL_unify_atom(body, ATOM_true);

  return decompileBody(body, di, I_EXIT, (Code) NULL);
}


static int
decompileBody(DECL_LD term_t body, decompileInfo *di, code end, Code until)
{ for(;;)
  { fid_t fid;
    Code PCsave = di->pc;
    term_t vbody;
    int rc;

    if ( !(fid = PL_open_foreign_frame()) )
      return false;
    vbody = PL_new_term_ref();
    ARGP = valTermRef(vbody);
    rc = decompileBodyNoShift(di, end, (Code) NULL);
    if ( rc == true )
    { rc = PL_unify(body, vbody);
      PL_close_foreign_frame(fid);
      return rc;
    } else if ( rc == false )
    { PL_close_foreign_frame(fid);
      return false;
    } else
    { PL_discard_foreign_frame(fid);
      di->pc = PCsave;
      aTop = LD->query->aSave;		/* reset to base */
      if ( !makeMoreStackSpace(rc, ALLOW_GC|ALLOW_SHIFT) )
	return false;
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Body decompilation.  A previous version of this part of the code  worked
top-down,  refining the term given using unification.  This approach has
three advantages:

  - Decompilation will fail as soon as  unification  of  generated  code
    fails.
  - If the body is instantiated no copy will be created  on  the  global
    stack, thus saving memory.
  - Handling variables is somewhat simpler as no intermediate storage is
    needed.

Unfortunately it also has some serious disadvantages:

  - The call/depart code is written in reverse polish notation.   If  we
    work  top-down  we  will need the functor of the subclause before we
    can start working on the arguments.  This implies we  have  to  skip
    the  argument instructions first to find the call/depart instruction
    and then back-up to fill the arguments, introducing one  more  place
    where we need to know the WAM code semantics.
  - With the  introduction  of  nested  reverse  polish  constructs  for
    arithmic  it  gets  very  difficult  to do the decompilation without
    using a stack for  intermediate  data  storage,  building  the  term
    bottom-up.

In the current implementation the head is decompiled in the  unification
style  and the body is decompiled using a stack machine.  This takes the
best of both approaches: the head is not in reverse polish notation  and
is  not  unlikely  to be instantiated (retract/1), while it is very rare
that clause/retract are used with instantiated body.

The decompilation stack is located on top of the local  stack,  as  this
area is not in use during decompilation.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define BUILD_TERM(f) \
	{ int rc; \
	  if ( (rc=build_term((f), di, -1)) != true ) \
	    return rc; \
	}
#define BUILD_TERM_REV(f) \
	{ int rc; \
	  if ( (rc=build_term((f), di, 1)) != true ) \
	    return rc; \
	}
/* Control structures are decompiled using an explicit stack of
   continuation frames rather than recursion, such that decompiling deeply
   nested control structures does not exhaust the C stack.  A frame saves
   the state of the enclosing level and tells what to do after the
   decompilation of a nested body is completed.
*/

typedef enum
{ DC_OR_A,			/* (A ; B): after A */
  DC_OR_B,			/* (A ; B): after B */
  DC_NOT,			/* \+ A: after A */
  DC_DET,			/* $ A: after A */
  DC_ITE_COND,			/* (A -> B ; C): after A */
  DC_ITE_THEN,			/* (A -> B ; C): after B */
  DC_ITE_ELSE,			/* (A -> B ; C): after C */
  DC_IT_COND,			/* (A -> B): after A */
  DC_IT_THEN			/* (A -> B): after B */
} dc_kind;

typedef struct dc_frame
{ dc_kind	kind;
  code		end;		/* end and until of the enclosing level */
  Code		until;
  int		nested;		/* nested and pushed of the enclosing level */
  int		pushed;
  Code		adr1;		/* (A -> B ; C): start of C */
  code		cut;		/* cut instruction that ends the condition */
  functor_t	f;		/* functor of the (soft) if-then */
  uint64_t	clock;		/* di->clock when entering a disjunction */
} dc_frame;

/* renew_shared_vars() is called when entering the next alternative of a
   disjunction.  Slots from clause->shared_base that were accessed in
   the previous alternative hold branch-local variables of that
   alternative.  If they are used in this alternative they belong to a
   new variable.  See assign_shared_slots().  Resetting the term reference
   creates the new variable without allocating global stack.
*/

#define renew_shared_vars(di, since) LDFUNC(renew_shared_vars, di, since)
static void
renew_shared_vars(DECL_LD decompileInfo *di, uint64_t since)
{ for(size_t i=0; i<di->shared_count; i++)
  { if ( di->touched[i] > since )
      setVar(*valTermRef(di->variables+di->shared_base+i));
  }
}

#define DC_DESCEND(k, e, u) \
	{ frame.kind   = (k); \
	  frame.end    = end; \
	  frame.until  = until; \
	  frame.nested = nested; \
	  frame.pushed = pushed; \
	  if ( !pushSegStack(stack, frame, dc_frame) ) \
	    return PL_error(NULL, 0, NULL, ERR_NOMEM); \
	  end    = (e); \
	  until  = (u); \
	  nested = 0; \
	  pushed = 0; \
	  goto level_start; \
	}

#define decompileBodyIter(di, end, until, stack) \
	LDFUNC(decompileBodyIter, di, end, until, stack)

static int
decompileBodyIter(DECL_LD decompileInfo *di, code end, Code until,
		  segstack *stack)
{ int nested = 0;		/* nesting in FUNCTOR ... POP */
  int pushed = 0;		/* Subclauses pushed on the stack */
  bool unify_rterm = false;	/* Var = f(...) opened by an R-functor */
  dc_frame frame;
  code op;

level_start:
  while( PC != until )
  { op = decode(*PC++);

#if O_DEBUGGER
  again:
#endif
    if ( op == end )
    { exit:
      PC--;
      break;
    }

    if ( !nested && ARGP+2 > (Word)lMax ) /* ARGP builds temp refs on local stack */
      return LOCAL_OVERFLOW;
    DEBUG(3, Sdprintf("\t%s\n", codeTable[op].name));

    switch( op )
    {
#if O_DEBUGGER
	case D_BREAK:	    op = decode(replacedBreak(PC-1));
			    goto again;
#endif
	case A_ENTER:
	case I_NOP:
	case I_CHP:
			    continue;
	case H_ATOM:
	case B_ATOM:
			    *ARGP++ = XR(*PC++);
			    continue;
	case H_SMALLINT:
	case B_SMALLINT:
        case A_INTEGER:
			  { scode i = *PC++;
			    *ARGP++ = consInt(i);
			    continue;
			  }
	case H_PTRINT:
	case B_PTRINT:
			    *ARGP++ = consPtrInt((uint64_t)*PC++);
			    continue;
	case H_SMALLINTW:
	case B_SMALLINTW:
        case A_INTEGERW:
			  { word w;
			    PC = code_get_word(PC,&w);
			    *ARGP++ = consInt((sword)w);
			    continue;
			  }
	case H_NIL:
	case B_NIL:
			    *ARGP++ = ATOM_nil;
			    continue;
	case H_FLOAT:
	case B_FLOAT:
	case A_DOUBLE:
			  { Word p;

			    if ( !hasGlobalSpace(2+WORDS_PER_DOUBLE) )
			      return GLOBAL_OVERFLOW;

			    p = gTop;
			    gTop += 2+WORDS_PER_DOUBLE;

			    *ARGP++ = consIndirect(p, TAG_FLOAT);
			    *p++ = mkIndHdr(WORDS_PER_DOUBLE, TAG_FLOAT);
			    cpDoubleData(p, PC);
			    *p   = mkIndHdr(WORDS_PER_DOUBLE, TAG_FLOAT);
			    continue;
			  }
	case H_STRING:
	case H_MPZ:
        case H_MPQ:
	case B_STRING:
	case A_MPZ:
	case B_MPZ:
	case A_MPQ:
	case B_MPQ:
			  { size_t sz = gsizeIndirectFromCode(PC);

			    if ( !hasGlobalSpace(sz) )
			      return GLOBAL_OVERFLOW;

			    *ARGP++ = globalIndirectFromCode(&PC);
			    continue;
			  }
	case A_ROUNDTOWARDS_A:
			  { size_t i = *PC++;
			    *ARGP++ = float_rounding_name(i);
			    continue;
			  }
      { size_t index;

	case B_ARGVAR:
	case B_ARGFIRSTVAR:
	case H_FIRSTVAR:
	case B_FIRSTVAR:
	case B_UNIFY_VAR:
	case B_UNIFY_FIRSTVAR:
	case H_VAR:
	case A_VAR:
	case A_ROUNDTOWARDS_V:
	case B_VAR:	    index = *PC++;		goto var_common;
	case A_VAR0:
	case B_VAR0:	    index = VAROFFSET(0);	goto var_common;
	case A_VAR1:
	case B_VAR1:	    index = VAROFFSET(1);	goto var_common;
	case A_VAR2:
	case B_VAR2:	    index = VAROFFSET(2);	var_common:
			    if ( nested )
			    { int rc = unifyVar(ARGP++, di,
						index);
			      if ( rc != true )
				return rc;
			    } else
			    { *ARGP++ = makeVarRef(index);
			    }
			    continue;
      }
      case B_UNIFY_FF:
      case B_UNIFY_FV:
      case B_UNIFY_VV:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			    goto b_unify_exit;
      case B_UNIFY_VF:
			    ARGP[1] = makeVarRef((int)*PC++);
			    ARGP[0] = makeVarRef((int)*PC++);
			    ARGP += 2;
			    goto b_unify_exit;
      case B_UNIFY_FC:
      case B_UNIFY_VC:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = (word)*PC++;
			    goto b_unify_exit;
      case B_EQ_VC:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = (word)*PC++;
			    goto b_eq_vv_cont;
      case B_NEQ_VC:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = (word)*PC++;
			    goto b_neq_vv_cont;
      case B_EQ_VV:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			  b_eq_vv_cont:
			    BUILD_TERM(FUNCTOR_strict_equal2);
			    pushed++;
			    continue;
      case B_NEQ_VV:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			  b_neq_vv_cont:
			    BUILD_TERM(FUNCTOR_not_strict_equal2);
			    pushed++;
			    continue;
      case B_MEMBER:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			    BUILD_TERM(FUNCTOR_dmember4);
			    pushed++;
			    continue;
      case B_ARG_VF:
			    *ARGP++ = makeVarRef((int)*PC++);
			    goto arg_vf_cont;
      case B_ARG_CF:
			  { scode i = *PC++;
			    *ARGP++ = consInt(i);
			    arg_vf_cont:
			    *ARGP++ = makeVarRef((int)*PC++);
			    *ARGP++ = makeVarRef((int)*PC++);
			    BUILD_TERM(FUNCTOR_arg3);
			    pushed++;
			    continue;
			  }
      case H_VOID:
      case B_VOID:
			    setVar(*ARGP++);
			    continue;
      case H_VOID_N:
      { size_t count = *PC++;

	while(count-->0)
	  setVar(*ARGP++);

	continue;
      }
      case H_FUNCTOR:
      case B_FUNCTOR:
      { functor_t fdef;

	fdef = (functor_t)XR(*PC++);
      common_bfunctor:
	{ int rc;
	  word w;

	  if ( (rc=put_functor(&w, fdef)) != true )
	    return rc;
	  *ARGP++ = w;
	  pushArgumentStack(ARGP);
	  ARGP = argTermP(w, 0);
	}
	nested++;
	continue;
      case H_LIST:
      case B_LIST:
	fdef = FUNCTOR_dot2;
	goto common_bfunctor;
      }
      case H_LIST_FF:
      { size_t v1 = *PC++;
	size_t v2 = *PC++;
	int rc;
	word w;
	Word p;

	if ( (rc=put_functor(&w, FUNCTOR_dot2)) != true )
	  return rc;
	*ARGP++ = w;
	p = argTermP(w, 0);
	if ( (rc=unifyVar(p+0, di, v1)) != true ||
	     (rc=unifyVar(p+1, di, v2)) != true )
	  return rc;
	continue;
      }
      case H_RFUNCTOR:
      case B_RFUNCTOR:
      { functor_t fdef;

	fdef = (functor_t)XR(*PC++);
      common_brfunctor:
	{ word w;
	  int rc;

	  if ( (rc=put_functor(&w, fdef)) != true )
	    return rc;

	  *ARGP++ = w;
	  if ( !nested )		/* Var = f(...): B_UNIFY_EXIT pops */
	  { pushArgumentStack(ARGP);
	    nested++;
	    unify_rterm = true;
	  }
	  ARGP= argTermP(w, 0);
	}
	continue;
      case H_RLIST:
      case B_RLIST:
	fdef = FUNCTOR_dot2;
	goto common_brfunctor;
      }
      case H_POP:
      case B_POP:
			    ARGP = *--aTop;
			    nested--;
			    continue;
#ifdef O_COMPILE_IS
      case B_UNIFY_EXIT:
			  b_unify_exit:
			    if ( unify_rterm )
			    { ARGP = *--aTop;
			      nested--;
			      unify_rterm = false;
			    }
			    BUILD_TERM(FUNCTOR_equals2);
			    pushed++;
			    continue;
#endif
#if O_COMPILE_ARITH
      case A_ADD:
			    BUILD_TERM_REV(FUNCTOR_plus2);
			    continue;
      case A_MUL:
			    BUILD_TERM_REV(FUNCTOR_star2);
			    continue;
      case A_FUNC0:
      case A_FUNC1:
      case A_FUNC2:
			    BUILD_TERM_REV(functorArithFunction((int)*PC++));
			    continue;
      case A_FUNC:
			    BUILD_TERM_REV(functorArithFunction((int)*PC++));
			    PC++;
			    continue;
      case A_ADD_FC:
      { int rvar = (int)*PC++;
	int ivar = (int)*PC++;
	intptr_t add = (intptr_t)*PC++;

	*ARGP++ = makeVarRef(rvar);
	*ARGP++ = makeVarRef(ivar);
	*ARGP++ = consInt(add);
	BUILD_TERM(FUNCTOR_plus2); /* create B+<n> */
	BUILD_TERM(FUNCTOR_is2);
	pushed++;
	continue;
      }
#endif /* O_COMPILE_ARITH */
      { functor_t f;
#if O_COMPILE_ARITH
	case A_LT:	    f = FUNCTOR_smaller2;	goto f_common;
	case A_LE:	    f = FUNCTOR_smaller_equal2;	goto f_common;
	case A_GT:	    f = FUNCTOR_larger2;	goto f_common;
	case A_GE:	    f = FUNCTOR_larger_equal2;	goto f_common;
	case A_EQ:	    f = FUNCTOR_ar_equals2;	goto f_common;
	case A_NE:	    f = FUNCTOR_ar_not_equal2;	goto f_common;
	CASE_A_CMP_VV:
	CASE_A_CMP_VI:
			  { int cmp = (int)*PC++;

			    *ARGP++ = makeVarRef((int)*PC++);
			    if ( isACmpVV(op) )
			      *ARGP++ = makeVarRef((int)*PC++);
			    else
			      *ARGP++ = consInt((sword)(scode)*PC++);
			    f = cmpFunctor(cmp);
			    goto f_common;
			  }
	case A_FIRSTVAR_IS:
			  { size_t index;
			    index = *PC++;
			    ARGP[0] = ARGP[-1];
			    ARGP[-1] = makeVarRef(index);
			    ARGP++;
			  }
			    /*FALLTHROUGH*/
	case A_IS:	    f = FUNCTOR_is2;		goto f_common;
#endif /* O_COMPILE_ARITH */
#if O_CATCHTHROW
	case B_THROW:	    f = FUNCTOR_dthrow1;	goto f_common;
#endif
	case I_CALLN:   f = lookupFunctorDef(ATOM_call, (int)*PC++ + 1);
							f_common:
			    BUILD_TERM(f);
			    pushed++;
			    continue;
      }
      case I_FAIL:	    *ARGP++ = ATOM_fail;
			    pushed++;
			    continue;
      case I_TRUE:	    *ARGP++ = ATOM_true;
			    pushed++;
			    continue;
    { functor_t f;
      case I_VAR:	    f = FUNCTOR_var1;
    common_type_test:
			    *ARGP++ = makeVarRef((int)*PC++);
			    BUILD_TERM(f);
			    pushed++;
			    continue;
      case I_NONVAR:	    f = FUNCTOR_nonvar1;   goto common_type_test;
      case I_INTEGER:	    f = FUNCTOR_integer1;  goto common_type_test;
      case I_RATIONAL:	    f = FUNCTOR_rational1; goto common_type_test;
      case I_FLOAT:	    f = FUNCTOR_float1;    goto common_type_test;
      case I_NUMBER:	    f = FUNCTOR_number1;   goto common_type_test;
      case I_ATOMIC:	    f = FUNCTOR_atomic1;   goto common_type_test;
      case I_ATOM:	    f = FUNCTOR_atom1;     goto common_type_test;
      case I_STRING:	    f = FUNCTOR_string1;   goto common_type_test;
      case I_COMPOUND:	    f = FUNCTOR_compound1; goto common_type_test;
      case I_CALLABLE:	    f = FUNCTOR_callable1; goto common_type_test;
      case I_CALLCONT:	    f = FUNCTOR_dcall_continuation1;
						   goto common_type_test;
      case I_SHIFT:	    f = FUNCTOR_dshift1;
						   goto common_type_test;
      case I_SHIFTCP:	    f = FUNCTOR_dshift_for_copy1;
						   goto common_type_test;
    }
      case C_LCUTIFTHEN:
      case C_LSCUT:
      case C_LCUT:	    PC++;
			    /*FALLTHROUGH*/
      case I_CUT:	    *ARGP++ = ATOM_cut;
			    pushed++;
			    continue;
      case I_CUTCHP:	    *ARGP++ = ATOM_dcut;
			    pushed++;
			    continue;
      case I_CATCH:	    *ARGP++ = ATOM_dcatch;
			    pushed++;
			    continue;
      case I_RESET:	    *ARGP++ = ATOM_dreset;
			    pushed++;
			    continue;
      case I_TBL_RUN:	    *ARGP++ = ATOM_dtbl_run;
			    pushed++;
			    if ( *PC == encode(I_TBL_ANSWER) )
			      PC++;
			    continue;
      case I_TBL_COMPLETE:  *ARGP++ = ATOM_dtbl_complete;
			    pushed++;
			    continue;
      case I_YIELD:	    *ARGP++ = ATOM_dyield;
			    pushed++;
			    continue;
      case I_DET:	    *ARGP++ = ATOM_dollar;
			    pushed++;
			    continue;
      case I_CALLCLEANUP:   *ARGP++ = ATOM_dcall_cleanup;
			    pushed++;
			    if ( *PC == encode(I_EXITCLEANUP) )
			      PC++;
			    continue;
      case I_CONTEXT:	    PC++;
			    assert(0);	/* should never happen */
			    continue;
      case I_DEPART:
      case I_CALLLIGHT:
      case I_CALL:        { Procedure proc = code2ptr(Procedure, XR(*PC++));
			    functor_t f = proc->definition->functor->functor;

			    if ( f == FUNCTOR_dcurrent_prolog_flag2 )
			      f = FUNCTOR_current_prolog_flag2; /* flag_call_procedure() */
			    BUILD_TERM(f);
			    pushed++;
			    continue;
			  }
      case I_CALLCATCH:   { Procedure proc = code2ptr(Procedure, XR(*PC++));
			    PC++;		/* goal procedure */
			    BUILD_TERM(proc->definition->functor->functor);
			    pushed++;
			    continue;
			  }
#ifdef O_CALL_AT_MODULE
      case I_DEPARTATMV:
      case I_CALLATMV:	  { Module pm = code2ptr(Module, XR(*PC++));
			    size_t cm = XR(*PC++);
			    Procedure proc = code2ptr(Procedure, XR(*PC++));
			    BUILD_TERM(proc->definition->functor->functor);
			    if ( pm )
			    { ARGP++;
			      ARGP[-1] = ARGP[-2];	/* swap arguments */
			      ARGP[-2] = pm->name;
			      BUILD_TERM(FUNCTOR_colon2);
			    }
			    if ( nested )
			    { int rc = unifyVar(ARGP++, di,
						cm);
			      if ( rc != true )
				return rc;
			    } else
			    { *ARGP++ = makeVarRef(cm);
			    }
			    BUILD_TERM(FUNCTOR_at_sign2);
			    pushed++;
			    continue;
			  }
      case I_DEPARTATM:
      case I_CALLATM:     { Module pm = code2ptr(Module, XR(*PC++));
			    Module cm = code2ptr(Module, XR(*PC++));
			    Procedure proc = code2ptr(Procedure, XR(*PC++));
			    BUILD_TERM(proc->definition->functor->functor);
			    if ( pm )
			    { ARGP++;
			      ARGP[-1] = ARGP[-2];	/* swap arguments */
			      ARGP[-2] = pm->name;
			      BUILD_TERM(FUNCTOR_colon2);
			    }
			    *ARGP++ = cm->name;
			    BUILD_TERM(FUNCTOR_at_sign2);
			    pushed++;
			    continue;
			  }
#endif
      case I_DEPARTM:
      case I_CALLM:       { Module m = code2ptr(Module, XR(*PC++));
			      Procedure proc = code2ptr(Procedure, XR(*PC++));
			    BUILD_TERM(proc->definition->functor->functor);
			    ARGP++;
			    ARGP[-1] = ARGP[-2];	/* swap arguments */
			    ARGP[-2] = m->name;
			    BUILD_TERM(FUNCTOR_colon2);
			    pushed++;
			    continue;
			  }
      case I_CALL1:	    BUILD_TERM(FUNCTOR_call1);
			    pushed++;
			    continue;
#if O_COMPILE_OR
      case C_CUT:
      case C_FASTCUT:
      case C_VAR:
      case C_JMP:
			    PC++;
			    continue;
      case L_NOLCO:
			    PC += *PC;
			    PC++;
			    continue;
      case C_VAR_N:
			    PC += 2;
			    continue;
      case C_OR:				/* A ; B */
			  { int to_jump = (int) *PC++;

			    frame.clock = di->clock;
			    DC_DESCEND(DC_OR_A, (code)-1, PC+to_jump);
			  }
      case C_NOT:				/* \+ A */
			    PC += 2;		/* skip the two arguments */
			    DC_DESCEND(DC_NOT, C_CUT, NULL);
      case C_DET:				/* $ A */
			    PC += 2;		/* skip the two arguments */
			    DC_DESCEND(DC_DET, C_DETTRUE, NULL);
			  { int jmp;
      case C_SOFTIF:				/* A *-> B ; C */
			    frame.cut = C_SOFTCUT;
			    frame.f = FUNCTOR_softcut2;
			    goto ifcommon;
      case C_FASTCOND:
			    frame.cut = C_FASTCUT;
			    frame.f = FUNCTOR_ifthen2;
			    goto ifcommon;
      case C_IFTHENELSE:			/* A  -> B ; C */
			    frame.cut = C_CUT;
			    frame.f = FUNCTOR_ifthen2;
			ifcommon:
			    PC++;		/* skip the 'MARK' variable */
			    jmp  = (int) *PC++;
			    frame.adr1 = PC+jmp;
			    frame.clock = di->clock;
			    DC_DESCEND(DC_ITE_COND, frame.cut, NULL);
			  }
      case C_IFTHEN:					/* A -> B */
			    frame.cut = C_CUT;		/* C_CUT takes 1 arg */
			    frame.f = FUNCTOR_ifthen2;
			    goto c_ifthen;
      case C_SOFTIFTHEN:				/* A *->B */
			    frame.cut = C_SCUT;		/* C_SCUT takes 0 args */
			    frame.f = FUNCTOR_softcut2;
			  c_ifthen:
			    PC++;
			    DC_DESCEND(DC_IT_COND, frame.cut, NULL);
#endif /* O_COMPILE_OR */
      case I_EXITCATCH:
      case I_EXITRESET:
	goto exit;
      case I_EXIT:
			    break;
      default:
	  sysError("Decompiler: unknown instruction in clause body: %s",
		   codeTable[op].name);
	  /*NOTREACHED*/
    }
  }

  while( pushed-- > 1)
    BUILD_TERM(FUNCTOR_comma2);

  if ( !popSegStack(stack, &frame, dc_frame) )
    return true;
  end    = frame.end;
  until  = frame.until;
  nested = frame.nested;
  pushed = frame.pushed;

  switch( frame.kind )
  {
#if O_COMPILE_OR
    case DC_OR_A:
    { int to_jump;

      PC--;			/* get C_JMP argument */
      to_jump = (int) *PC++;
      renew_shared_vars(di, frame.clock);
      DC_DESCEND(DC_OR_B, (code)-1, PC+to_jump);
    }
    case DC_OR_B:
      BUILD_TERM(FUNCTOR_semicolon2);
      pushed++;
      goto level_start;
    case DC_NOT:
      PC += 3;			/* skip C_CUT <n> and C_FAIL */
      BUILD_TERM(FUNCTOR_not_provable1);
      pushed++;
      goto level_start;
    case DC_DET:
      do			/* Skip to after C_DETFALSE */
      { op = fetchop(PC);
	PC = stepPC(PC);
      } while(op != C_DETFALSE);
      BUILD_TERM(FUNCTOR_dollar1);
      pushed++;
      goto level_start;
    case DC_ITE_COND:
      PC += 2;			/* skip the cut */
      DC_DESCEND(DC_ITE_THEN, (code)-1, frame.adr1);
    case DC_ITE_THEN:
    { int to_jump;

      BUILD_TERM(frame.f);
      PC--;
      to_jump = (int) *PC++;
      renew_shared_vars(di, frame.clock);
      DC_DESCEND(DC_ITE_ELSE, (code)-1, PC+to_jump);
    }
    case DC_ITE_ELSE:
      BUILD_TERM(FUNCTOR_semicolon2);
      pushed++;
      goto level_start;
    case DC_IT_COND:
      PC += ( frame.cut == C_CUT ? 2 : 1 );   /* skip C_(S)CUT */
      DC_DESCEND(DC_IT_THEN, C_END, NULL);
    case DC_IT_THEN:
      PC++;
      BUILD_TERM(frame.f);
      pushed++;
      goto level_start;
#endif
    default:
      assert(0);
      return false;
  }
}

static int
decompileBodyNoShift(DECL_LD decompileInfo *di, code end, Code until)
{ segstack stack;
  double   sbuf[64];			/* initial in-line chunk */
  int      rc;

  initSegStack(&stack, sizeof(dc_frame), sizeof(sbuf), sbuf);
  rc = decompileBodyIter(di, end, until, &stack);
  clearSegStack(&stack);

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Decompile a range of the body to a  body term, using the local variables
from `fr`.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define decompile_body_range(goal, fr, clause, start, end) LDFUNC(decompile_body_range, goal, fr, clause, start, end)
static int
decompile_body_range(DECL_LD term_t goal, LocalFrame fr, Clause clause,
		     Code start, code end)
{ decompileInfo dinfo;
  decompileInfo *di = &dinfo;

  di->nvars	  = VAROFFSET(1) + clause->prolog_vars;
  di->arity       = clause->predicate->functor->arity;
  di->bindings    = 0;
  di->bvar_access = NULL;
  di->shared_base = 0;
  di->shared_count = 0;		/* we use the actual frame variables */
  di->touched     = NULL;
  di->clock       = 0;
  di->pc          = start;

  if ( clause->prolog_vars )
    di->variables = consTermRef(argFrameP(fr,0));
  else
    di->variables = 0;

  return decompileBody(goal, di, end, NULL);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
det_goal_error() deals with errors of  $/1. First, start_of_cdet() finds
the C_DET instruction that starts the  guarded   area.  We walk the code
from the start of the clause. If we   find  a C_DET, the location of the
C_DETFALSE is easily computed. If this  is   our  error  location we are
done. If not and our error location is a C_DETTRUE we walk the code from
the C_DETTRUE to the C_DETFALSE and we   are  happy if this section only
contains C_JMP and variable balancing instructions.  If not, we have the
wrong C_DET.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static Code
start_of_cdet(Clause cl, Code pc_error)
{ Code pc  = cl->codes;
  Code end = pc + cl->code_size;

  for(; pc < end; pc = stepPC(pc))
  { code c = fetchop(pc);

    if ( c == C_DET )
    { Code pcfalse = pc+pc[2]+3;

      assert(fetchop(pcfalse) == C_DETFALSE);
      if ( pc_error == pcfalse )
	return pc;

      if ( fetchop(pc_error) == C_DETTRUE )
      { Code pc2;

	for(pc2=pc_error; pc2<pcfalse; pc2=stepPC(pc2))
	{ c = fetchop(pc2);
	  if ( !(c == C_DETTRUE || c == C_JMP || c == C_VAR_N || c == C_VAR) )
	    goto continue_outer;
	}

	return pc;
      }
    }
  continue_outer:;
  }

  assert(0);
  return NULL;
}

bool
det_goal_error(DECL_LD LocalFrame fr, Code pc_error, atom_t found)
{ Clause cl   = fr->clause->value.clause;
  Code pc_det = start_of_cdet(cl, pc_error);
  fid_t fid;
  atom_t a = ATOM_error;

  PL_current_prolog_flag(ATOM_determinism_error, PL_ATOM, &a);
  if ( a == ATOM_silent )
    return true;

  DEBUG(MSG_DETERMINISM,
	{ size_t offset = pc_det - cl->codes;
	  Sdprintf("$/1 in %d-th clause of %s at PC=%zd: Goal %s\n",
		   clauseNo(cl, generationFrame(fr)),
		   predicateName(fr->predicate),
		   offset,
		   found == ATOM_nondet ? "succeeded with choice point"
					: "failed");
	});

  if ( found == ATOM_fail )
    clearUninitialisedVarsFrame(fr, pc_det);

  term_t fr_ref = consTermRef(fr);
  if ( (fid=PL_open_foreign_frame()) )
  { term_t goal = PL_new_term_ref();
    bool rc;

    fr = (LocalFrame)valTermRef(fr_ref);	/* the stacks may have moved */
    if ( (rc=decompile_body_range(goal, fr, cl, pc_det+3, C_DETTRUE)) )
    { if ( a == ATOM_warning )
      { rc = printMessage(ATOM_warning,
			  PL_FUNCTOR, FUNCTOR_error2,
			    PL_FUNCTOR, FUNCTOR_determinism_error4,
			      PL_TERM, goal,
			      PL_ATOM, ATOM_det,
			      PL_ATOM, found,
			      PL_ATOM, ATOM_goal,
			    PL_VARIABLE);
      } else
      { rc = PL_error(NULL, 0, NULL, ERR_DET_GOAL,
		      goal, ATOM_det, found);
      }
    }

    PL_close_foreign_frame(fid);

    return rc;
  }

  return false;
}


static int
put_functor(DECL_LD Word p, functor_t f)
{ size_t arity = arityFunctor(f);
  Word a, t;

  if ( gTop+1+arity > gMax )
    return GLOBAL_OVERFLOW;

  a = t = gTop;
  gTop += (1+arity);

  *a = f;
  while( arity-- > 0 )
    setVar(*++a);

  *p = consCompound(t);
  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Build the actual term.  The arguments are on  the  decompilation  stack.
We  construct a term of requested arity and name, copy `arity' arguments
from the stack into the term and finally  push  the  term  back  on  the
stack.

Returns one of true or *_OVERFLOW
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int
build_term(DECL_LD functor_t f, decompileInfo *di, int dir)
{ word term;
  size_t i, arity = arityFunctor(f);
  Word a;

  if ( arity == 0 )
  { *ARGP++ = nameFunctor(f);
    return true;
  }

  if ( gTop+1+arity > gMax )
    return GLOBAL_OVERFLOW;
  a = gTop;
  gTop += 1+arity;
  term = consCompound(a);
  *a = f;
  for(i=0; i<arity; i++)
    setVar(*++a);
  if ( dir == 1 )
  { a -= arity;
    a++;
  }
					/* now a point to last argument */

  ARGP--;
  for( ; arity-- > 0; a+=dir, ARGP-- )
  { ssize_t var;

    if ( (var = isVarRef(*ARGP)) >= 0 )
    { int rc;

      if ( (rc=unifyVar(a, di, var)) != true )
	return rc;
    } else
    { *a = *ARGP;
    }
  }
  ARGP++;

  *ARGP++ = term;
  return true;
}

#undef PC
#undef ARGP

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
unify_definition(+Module, ?Head, +Def, -TheHead, flags)
    Given some definition, unify its Prolog reference (i.e. its head with
    optional module specifier) with ?Head.  If TheHead is specified, the
    plain head (i.e. without module specifier) will be referenced from
    this term-reference.

    This function properly deals with module-inheritance, etc.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
unify_functor(DECL_LD term_t t, functor_t fd, int how)
{ if ( how&GP_NAMEARITY )
  { FunctorDef fdef = valueFunctor(fd);

    return PL_unify_term(t,
			 PL_FUNCTOR, FUNCTOR_divide2,
			   PL_ATOM, fdef->name,
			   PL_INT, fdef->arity);
  } else
  { return PL_unify_functor(t, fd);
  }
}


bool
PL_unify_predicate(term_t head, predicate_t pred, int how)
{ return unify_definition(MODULE_user, head, pred->definition, 0, how);
}


bool
unify_definition(Module ctx, term_t head, Definition def,
		 term_t thehead, int how)
{ GET_LD

  if ( PL_is_variable(head) )
  { if ( !(how&GP_QUALIFY) &&
	 (def->module == ctx ||
	  ((how&GP_HIDESYSTEM) && ison(def->module, M_SYSTEM))) )
    { if ( !unify_functor(head, def->functor->functor, how) )
	return false;
      if ( thehead )
	PL_put_term(thehead, head);
    } else
    { term_t tmp;

      if ( !(tmp=PL_new_term_ref()) ||
	   !PL_unify_functor(head, FUNCTOR_colon2) ||
	   !PL_get_arg(1, head, tmp) ||
	   !PL_unify_atom(tmp, def->module->name) ||
	   !PL_get_arg(2, head, tmp) ||
	   !unify_functor(tmp, def->functor->functor, how) )
	return false;
      if ( thehead )
	PL_put_term(thehead, tmp);
    }

    return true;
  } else
  { term_t h;

    if ( PL_is_functor(head, FUNCTOR_colon2) )
    { if ( !(h=PL_new_term_ref()) )
	return false;

      _PL_get_arg(1, head, h);
      if ( def->module )
      { if ( !PL_unify_atom(h, def->module->name) )
	{ atom_t a;
	  Module m;

	  if ( !PL_get_atom(h, &a) ||
	       !(m = isCurrentModule(a)) ||
	       !isSuperModule(def->module, m) )
	    return false;
	}
      } else
      { PL_unify_atom(h, ATOM_garbage_collected);
      }

      _PL_get_arg(2, head, h);
    } else
      h = head;

    if ( unify_functor(h, def->functor->functor, how) )
    { if ( thehead )
	PL_put_term(thehead, h);
      return true;
    }

    return false;
  }
}


#define unify_atom_compound(t1, t2) LDFUNC(unify_atom_compound, t1, t2)
static bool
unify_atom_compound(DECL_LD term_t t1, term_t t2)
{ if ( !PL_unify(t1, t2) )
  { Word p1 = valTermRef(t1);
    Word p2 = valTermRef(t2);

    deRef(p1);
    deRef(p2);
    if ( isAtom(*p1) && isTerm(*p2) )
    { FunctorDef fd = valueFunctor(functorTerm(*p2));

      if ( fd->name == *p1 && fd->arity == 0 )
	return true;
    } else if ( isAtom(*p2) && isTerm(*p1) )
    { FunctorDef fd = valueFunctor(functorTerm(*p1));

      if ( fd->name == *p2 && fd->arity == 0 )
	return true;
    }

    return false;
  }

  return true;
}


#define unify_head(h, d) LDFUNC(unify_head, h, d)
static bool
unify_head(DECL_LD term_t h, term_t d)
{ if ( !unify_atom_compound(h, d) )
  { term_t h1, d1;
    Module m = NULL;

    if ( !(h1 = PL_new_term_ref()) ||
	 !(d1 = PL_new_term_ref()) )
      return false;

    return ( PL_strip_module(h, &m, h1) &&
	     PL_strip_module(d, &m, d1) &&
	     unify_atom_compound(h1, d1)
	   );
  } else
    return true;
}


#define protected_predicate(def) LDFUNC(protected_predicate, def)
static bool
protected_predicate(DECL_LD Definition def)
{ if ( ison(def, P_FOREIGN) ||
       (   isoff(def, (P_DYNAMIC|P_CLAUSABLE)) &&
	   (   truePrologFlag(PLFLAG_PROTECT_STATIC_CODE) ||
	       truePrologFlag(PLFLAG_ISO)
	   )
       ) )
  { Procedure proc = getDefinitionProc(def);
    PL_error(NULL, 0, NULL, ERR_PERMISSION_PROC,
	     ATOM_access, ATOM_private_procedure, proc);
    return true;
  }

  return false;
}


/** clause(H, B).
    clause(H, B, Ref).
    '$clause'(H, B, Ref, Bindings).
*/

#define IS_CLAUSE 0x1
#define IS_RULE   0x2

/* Enumerate the clauses of a fact table without creating clauses.  As for
   clauses, rule/2,3 only uses the instantiated arguments of the head to
   select facts and does not bind the head.

   For static predicates, `facts` has all clauses and `chp` is not used.  If
   `segment` is true we are enumerating a CL_SEGMENT clause and `chp` is the
   next clause. */

typedef struct facts_choice
{ struct clause_choice chp;		/* must be first */
  Definition	def;
  FactTable	facts;			/* using the rows of a table */
  size_t	row;			/* next row */
  bool		segment;		/* `facts` is a clause of `def` */
} facts_choice;

#define clause_row(head, body, ref, flags, state, gen) \
	LDFUNC(clause_row, head, body, ref, flags, state, gen)
static bool
clause_row(DECL_LD term_t head, term_t body, term_t ref, int flags,
	   facts_choice *state, gen_t gen)
{ size_t arity = state->def->functor->arity;
  term_t plain = PL_new_term_ref();
  term_t av    = PL_new_term_refs(arity);
  term_t out   = 0;			/* rule/2,3 */
  Module m = NULL;
  size_t row = state->row;
  bool rc;

  rc = ( plain && av && PL_strip_module(head, &m, plain) );
  for(size_t i=0; i<arity && rc; i++)
    _PL_get_arg(i+1, plain, av+i);
  if ( rc )
  { if ( (flags&IS_CLAUSE) )
      rc = PL_unify_atom(body, ATOM_true);
    else
      rc = ( (out=PL_new_term_refs(arity)) &&
	     PL_cons_functor_v(plain, state->def->functor->functor, out) &&
	     PL_unify(body, plain) );
  }

  return rc && solveFacts(state->facts, av, out, ref, &row, &state->row, gen);
}

static foreign_t
clause_facts(term_t head, term_t body, term_t ref, int flags,
	     facts_choice *state, control_t PL__ctx)
{ PRED_LD
  bool rc = clause_row(head, body, ref, flags, state, GEN_MAX);

  if ( rc && state->row != NO_ROW )
  { if ( CTX_CNTRL == FRG_FIRST_CALL )
    { facts_choice *copy = allocForeignState(sizeof(*copy));

      *copy = *state;
      state = copy;
    }
    ForeignRedoPtr(state);
  }

  popPredicateAccess(state->def);
  if ( CTX_CNTRL != FRG_FIRST_CALL )
    freeForeignState(state, sizeof(*state));

  return rc;
}


/* If we need the variable names we must decompile the clause.  So, no tables
   may be created until we are done. */

#define doneClauses(def, names) LDFUNC(doneClauses, def, names)
static void
doneClauses(DECL_LD Definition def, bool names)
{ popPredicateAccess(def);
  if ( names )
    enableMergeFacts();
}


static foreign_t
clause(term_t head, term_t body, term_t ref, term_t bindings, int flags,
       size_t PL__ac, control_t PL__ctx)
{ PRED_LD
  Procedure proc;
  Definition def;
  facts_choice state_buf;
  facts_choice *state;
  ClauseChoice chp;
  ClauseRef cref;
  Word argv;
  Module module = NULL;
  term_t term = PL_new_term_ref();
  term_t h    = PL_new_term_ref();
  term_t b    = PL_new_term_ref();
  fid_t fid;
  int rc = false;

  if ( CTX_ARITY < 3 ) ref = 0;
  if ( CTX_ARITY < 4 ) bindings = 0;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
    { Clause clause;
      definition_ref *dref;

      if ( ref && !PL_is_variable(ref) )
      { int rc;

	if ( (rc=PL_get_clref(ref, &clause)) )
	{ term_t tmp;
	  int hflags = 0;

	  if ( rc < 0 &&			/* erased clause */
	       ( CTX_ARITY < 4 || foreignLocalClause(clause) ) )
	    return false;

	  if ( protected_predicate(clause->predicate) )
	    return false;
	  if ( decompile(clause, term, bindings) != true )
	    return false;
	  def = clause->predicate;
	  if ( ison(clause, GOAL_CLAUSE) )
	  { tmp = head;
	  } else
	  { tmp = PL_new_term_ref();
	    if ( !unify_definition(contextModule(LD->environment), head, def, tmp, 0) )
	      fail;
	  }
	  if ( !get_head_and_body_clause(term, h, b, NULL, &hflags) )
	    return false;
	  if ( (clause->flags & CLAUSE_TYPE_MASK) != hflags )
	    return false;
	  if ( !unify_head(tmp, h) )
	    return false;
	  if ( PL_unify(body, (flags&IS_CLAUSE) ? b : term) )
	    return true;
	}

	return false;
      }
      if ( !get_procedure(head, &proc, 0, GP_FIND|GP_REF) )
	return false;
      def = getProcDefinition(proc);
      if ( !isDefinedProcedure(proc) && ison(def, P_AUTOLOAD) )
	def = trapUndefined(def);

      if ( protected_predicate(def) )
      { releaseProcedureRef(proc);
	return false;
      }
      if ( !bindings && ison(def, P_QLF_PENDING) &&
	   pushPredicateAccessObj(def) )
      { facts_choice state = { .def = def, .row = FACTS_FIRST };

	if ( (state.facts=accessFacts(def)) )
	{ releaseProcedureRef(proc);
	  return clause_facts(head, body, ref, flags, &state, PL__ctx);
	}
	popPredicateAccess(def);
      }
      if ( bindings )
	disableMergeFacts(def);
      if ( !(bindings ? ensureClauses(def) : ensureLoaded(def)) ||
	   !(dref=pushPredicateAccessObj(def)) )
      { if ( bindings )
	  enableMergeFacts();
	releaseProcedureRef(proc);
	return false;
      }
      releaseProcedureRef(proc);	/* def is now accessed */

      if ( bindings && !ensureClauses(def) ) /* added since the above call */
      { doneClauses(def, true);
	return false;
      }

      state = NULL;
      setGenerationFrameVal(environment_frame, dref->generation);
      break;
    }
    case FRG_REDO:
      state = CTX_PTR;
      if ( state->facts && !state->segment )
	return clause_facts(head, body, ref, flags, state, PL__ctx);
      def = state->def;
      break;
    case FRG_CUTTED:
      state = CTX_PTR;
      doneClauses(state->def, bindings != 0);
      freeForeignState(state, sizeof(*state));
      return true;
    default:
      assert(0);
      fail;
  }

  if ( def->functor->arity > 0 )
  { Module mref;

    if ( !PL_strip_module_ref(head, &module, head, &mref, 0) )
    { doneClauses(def, bindings != 0);
      return false;
    }
    releaseModuleRef(mref);		/* only needed the plain head */
    argv = valTermRef(head);
    deRef(argv);
    argv = argTermP(*argv, 0);
  } else
    argv = NULL;

  if ( !state )
  { state = &state_buf;
    state->def     = def;
    state->facts   = NULL;
    state->segment = true;
    chp = &state->chp;
    cref = firstClause(argv, environment_frame, def, chp);
  } else
  { chp = &state->chp;
    if ( state->facts )
      cref = NULL;
    else
      cref = nextClause(chp, argv, environment_frame, def);
  }

  if ( !(fid = PL_open_foreign_frame()) )
    goto out;

  while( cref || state->facts )
  { Clause clause = cref ? cref->value.clause : NULL;

    if ( clause && ison(clause, CL_SEGMENT) )
    { state->facts = segmentTable(clause);
      state->row   = FACTS_FIRST;
    }

    if ( state->facts )
    { if ( clause_row(head, body, ref, flags, state,
		      generationFrame(environment_frame)) )
      { if ( state->row == NO_ROW )
	  state->facts = NULL;
	if ( !state->facts && !chp->cref )
	{ rc = true;
	  goto out;
	}
	goto nondet;
      }
      if ( exception_term )
	goto out;
      state->facts = NULL;		/* no more rows */
    } else if ( decompile(clause, term, bindings) )
    { int hflags = 0;
      int rc2;

      if ( (flags&IS_CLAUSE) )
      { if ( !get_head_and_body_clause(term, h, b, NULL, &hflags) )
	  break;
	rc2 = ( unify_head(head, h) &&
		PL_unify(b, body) );
      } else
      { rc2 = PL_unify(term, body);
      }

      if ( rc2 && ref )
	rc2 = PL_unify_clref(ref, clause);

      if ( rc2 )
      { if ( !chp->cref )
	{ rc = true;
	  goto out;
	}

      nondet:
	if ( state == &state_buf )
	{ state = allocForeignState(sizeof(*state));
	  *state = state_buf;
	}

	PL_close_foreign_frame(fid);
	ForeignRedoPtr(state);
      } else
      { PL_put_variable(h);		/* otherwise they point into */
	PL_put_variable(b);		/* term, which is removed */
      }
    } else if ( exception_term )
    { goto out;
    }

    PL_rewind_foreign_frame(fid);
    if ( argv )
    { argv = valTermRef(head);		/* argv may be corrupted in GC */
      deRef(argv);
      argv = argTermP(*argv, 0);
    }
    cref = nextClause(chp, argv, environment_frame, def);
  }

out:
  if ( fid )
    PL_close_foreign_frame(fid);
  if ( state != &state_buf )
    freeForeignState(state, sizeof(*state));
  doneClauses(def, bindings != 0);
  return rc;
}


static
PRED_IMPL("clause", va, clause, PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC)
{ return clause(A1, A2, A3, A4, IS_CLAUSE, PL__ac, PL__ctx);
}

static
PRED_IMPL("rule", va, rule, PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC)
{ return clause(A1, A2, A3, A4, IS_RULE, PL__ac, PL__ctx);
}


typedef struct
{ ClauseRef clause;			/* pointer to the clause */
  int       index;			/* nth-1 index */
  FactTable facts;			/* or: table for the clauses */
  Definition def;			/* predicate for `facts` */
  size_t    row;			/* row if `clause` is a segment */
} *Cref;

/* Advance to the next visible clause or the first if cr->clause is NULL.
   Sets cr->clause to NULL if there are no more clauses. */

#define next_nth_clause(cr, gen) LDFUNC(next_nth_clause, cr, gen)
static void
next_nth_clause(DECL_LD Cref cr, gen_t gen)
{ Definition def = cr->def;
  ClauseRef cref = cr->clause;

  acquire_def(def);
  if ( cref && cr->row != NO_ROW )
  { cr->row = nthVisibleFact(segmentTable(cref->value.clause),
			     cr->row+1, 0, gen);
    if ( cr->row != NO_ROW )
      goto out;
  }
  cr->row = NO_ROW;
  for(cref = cref ? cref->next : def->impl.clauses.first_clause;
      cref;
      cref = cref->next)
  { Clause clause = cref->value.clause;

    if ( visibleClauseCNT(clause, gen) )
    { if ( isoff(clause, CL_SEGMENT) )
	break;
      cr->row = nthVisibleFact(segmentTable(clause), 0, 0, gen);
      if ( cr->row != NO_ROW )
	break;
    }
  }
  cr->clause = cref;

out:
  release_def(def);
}


static
PRED_IMPL("nth_clause",  3, nth_clause, PL_FA_TRANSPARENT|PL_FA_NONDETERMINISTIC)
{ PRED_LD
  term_t p = A1;
  term_t n = A2;
  term_t ref = A3;

  Clause clause;
  ClauseRef cref;
  Procedure proc;
  Definition def;
  Cref cr;
  size_t row = 0;
  FactTable ft;
  bool rc;
#ifdef O_LOGICAL_UPDATE
  gen_t generation;
#endif

  if ( CTX_CNTRL == PL_PRUNED )
  { cr = CTX_PTR;

    if ( cr )
    { popPredicateAccess(cr->def);
      freeForeignState(cr, sizeof(*cr));
    }
    return true;
  }

  if ( !PL_is_variable(ref) )
  { if ( PL_get_clref(ref, &clause) == true )
    { size_t i;
      definition_ref *dref;
      Clause segment;

      if ( ison(clause, GOAL_CLAUSE) )
	return false;			/* I do not belong to a predicate */

      def = clause->predicate;
      if ( !(dref = pushPredicateAccessObj(def)) )
	return false;
      generation = dref->generation;
    retry:
      LOCKDEF(def);			/* sync with expandSegments() */
      ft = factClauseRow(clause, &row);
      UNLOCKDEF(def);
      segment = ft ? factTableSegment(ft) : NULL;
      if ( ft && !segment )		/* static */
      { popPredicateAccess(def);
	return ( PL_unify_int64(n, row+1) &&
		 unify_definition(contextModule(LD->environment), p, def,
				  0, 0) );
      }
      acquire_def(def);
      for( cref = def->impl.clauses.first_clause, i=1; cref; cref = cref->next)
      { if ( cref->value.clause == clause || cref->value.clause == segment )
	{ Module m = contextModule(LD->environment);
	  if ( cref->value.clause == segment )
	    i += visibleFacts(ft, row, generation);
	  int rc = ( PL_unify_int64(n, i) &&
		     unify_definition(m, p, def, 0, 0)
		   );

	  release_def(def);
	  popPredicateAccess(def);
	  return rc;
	}
	if ( visibleClauseCNT(cref->value.clause, generation) )
	  i += clauseFacts(cref->value.clause, generation);
      }
      release_def(def);
      if ( !ft && ison(clause, CL_ROW) && /* merged while searching */
	   isoff(clause, CL_ERASED) )
	goto retry;
      popPredicateAccess(def);
    }

    return false;
  }

  if ( CTX_CNTRL == PL_FIRST_CALL )
  { int64_t nth;
    definition_ref *dref;

    if ( !get_procedure(p, &proc, 0, GP_FIND) ||
	 ison(proc->definition, P_FOREIGN) )
      return false;

    def = getProcDefinition(proc);
    if ( ison(def, P_QLF_PENDING) && pushPredicateAccessObj(def) )
    { FactTable ft = accessFacts(def);

      if ( ft )
      { int64_t nth;
	bool rc;

	if ( PL_is_variable(n) )
	{ cr = allocForeignState(sizeof(*cr));
	  cr->clause = NULL;
	  cr->index  = 1;
	  cr->facts  = ft;
	  cr->def    = def;
	  goto next_fact;
	}
	rc = ( PL_get_int64(n, &nth) &&
	       nth >= 1 && (uint64_t)nth <= factTableRows(ft) &&
	       unifyFactRef(ft, (size_t)nth-1, ref) );
	popPredicateAccess(def);
	return rc;
      }
      popPredicateAccess(def);
    }
    if ( !ensureLoaded(def) ||
	 !(dref = pushPredicateAccessObj(def)) )
      return false;
    generation = dref->generation;

    if ( PL_get_int64(n, &nth) )	/* proc and n specified */
    { nth--;				/* 0-based */
      clause = NULL;
      row = NO_ROW;
      acquire_def(def);
      for(cref = def->impl.clauses.first_clause;
	  cref && nth >= 0;
	  cref = cref->next)
      { if ( visibleClauseCNT(cref->value.clause, generation) )
	{ int64_t count = clauseFacts(cref->value.clause, generation);

	  if ( nth < count )
	  { clause = cref->value.clause;
	    if ( ison(clause, CL_SEGMENT) )
	      row = nthVisibleFact(segmentTable(clause), 0, nth, generation);
	    break;
	  }
	  nth -= count;
	}
      }
      release_def(def);
      rc = ( clause &&
	     (row == NO_ROW ? PL_unify_clref(ref, clause)
			    : unifyFactRef(segmentTable(clause), row, ref)) );
      popPredicateAccess(def);
      return rc;
    }

    cr = allocForeignState(sizeof(*cr));
    cr->clause = NULL;
    cr->row    = NO_ROW;
    cr->index  = 1;
    cr->facts  = NULL;
    cr->def    = def;
    next_nth_clause(cr, generation);
    if ( !cr->clause )
    { popPredicateAccess(def);
      freeForeignState(cr, sizeof(*cr));
      return false;
    }
    setGenerationFrameVal(environment_frame, generation);
  } else
  { cr = CTX_PTR;
    if ( cr->facts )
    { bool rc;

    next_fact:
      rc = ( PL_unify_integer(n, cr->index) &&
	     unifyFactRef(cr->facts, cr->index-1, ref) );
      if ( rc && (size_t)cr->index < factTableRows(cr->facts) )
      { cr->index++;
	ForeignRedoPtr(cr);
      }
      popPredicateAccess(cr->def);
      freeForeignState(cr, sizeof(*cr));
      return rc;
    }
    def = cr->def;
    generation = generationFrame(environment_frame);
  }

  clause = cr->clause->value.clause;
  rc = ( PL_unify_integer(n, cr->index) &&
	 (cr->row == NO_ROW
		? PL_unify_clref(ref, clause)
		: unifyFactRef(segmentTable(clause), cr->row, ref)) );
  if ( rc )
  { next_nth_clause(cr, generation);
    if ( cr->clause )
    { cr->index++;
      ForeignRedoPtr(cr);
    }
  }

  freeForeignState(cr, sizeof(*cr));
  popPredicateAccess(def);

  return rc;
}


#if O_DEBUGGER				/* to the end of the file */

static bool
wouldBindToDefinition(Definition from, Definition to)
{ Module m = from->module;
  Definition def = from;
  Procedure proc;

  for(;;)
  { ListCell c;

    if ( def )
    { if ( def == to )			/* found it */
	succeed;

      if ( def->impl.any.defined ||	/* defined and not the same */
	   ison(def, PROC_DEFINED) ||
	   getUnknownModule(def->module) == UNKNOWN_FAIL )
	fail;
    }

    if ( (c = m->supers) )
    { GET_LD

      m = c->value;			/* TBD: multiple supers */
      proc = isCurrentProcedure(from->functor->functor, m);
      def = proc ? getProcDefinition(proc) : (Definition)NULL;
    } else
      break;
  }

  fail;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
'$xr_member'(+ClauseRef, ?Object)

Is true if Object is referenced by ClauseRef.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static
PRED_IMPL("$xr_member", 2, xr_member, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  Clause clause = NULL;
  Code PC;
  Code end;
  term_t term = A2;

  if ( CTX_CNTRL == FRG_CUTTED )
    succeed;

  if ( PL_get_clref(A1, &clause) != true )
    fail;

  PC  = clause->codes;
  end = &PC[clause->code_size];

  if ( PL_is_variable(term) )
  { int an;

    if ( CTX_CNTRL != FRG_FIRST_CALL)
    { size_t i = CTX_INT;

      PC += i >> 3;
      an = (int)i & 0x7;
    } else
    { an = 0;
    }

    for( ; PC < end; PC = stepPC(PC),an=0 )
    { code op = fetchop(PC);
      const char *ats = VM_ARGTYPES(&codeTable[op]);

      while(ats[an])
      { int rc;

	switch(ats[an++])
	{ case CA1_PROC:
	  case CA1_LPROC:
	  { size_t i;
	    Procedure proc = code2ptr(Procedure, PC[an]);
	    rc = unify_definition(MODULE_user, term, getProcDefinition(proc), 0, 0);
	  hit:
	    if ( !rc )
	      return false;		/* out of stack */
	    i = ((PC - clause->codes)<<3) + an;
	    ForeignRedoInt(i);
	  }
	  case CA1_FUNC:
	  { functor_t fd = (functor_t) PC[an];
	    rc = PL_unify_functor(term, fd);
	    goto hit;
	  }
	  case CA1_DATA:
	  { word xr = code2word(PC[an]);
	    rc = PL_unify_atomic(term, xr);
	    goto hit;
	  }
	  case CA1_MODULE:
	  { Module xr = code2ptr(Module, PC[an]);
	    rc = PL_unify_atom(term, xr->name);
	    goto hit;
	  }
	}
      }
    }

    fail;
  } else				/* instantiated */
  { Procedure proc;
    functor_t fd;
    int an = 0;

    if ( PL_is_atomic(term) )
    { for( ; PC < end; PC = stepPC(PC),an=0 )
      { code op = fetchop(PC);
	const char *ats = VM_ARGTYPES(&codeTable[op]);

	while(ats[an])
	{ switch(ats[an++])
	  { case CA1_DATA:
	      if ( PL_unify_atomic(term, code2word(PC[an])) )
		succeed;
	      break;
	    case CA1_MODULE:
	    { Module xr = code2ptr(Module, PC[an]);

	      if ( xr && PL_unify_atom(term, xr->name) )
		succeed;
	    }
	  }
	}
      }
    }

    PC = clause->codes;
    if ( PL_get_functor(term, &fd) && fd != FUNCTOR_colon2 )
    { for( ; PC < end; PC = stepPC(PC),an=0 )
      { code op = fetchop(PC);
	const char *ats = VM_ARGTYPES(&codeTable[op]);

	while(ats[an])
	{ switch(ats[an++])
	  { case CA1_FUNC:
	    { functor_t fa = (functor_t) PC[an];

	      if ( fa == fd )
		succeed;
	    }
	  }
	}
      }
    }

    PC = clause->codes;
    if ( get_procedure(term, &proc, 0, GP_FINDHERE|GP_TYPE_QUIET) )
    { Definition pd = getProcDefinition(proc);

      for( ; PC < end; PC = stepPC(PC),an=0 )
      { code op = fetchop(PC);
	const char *ats = VM_ARGTYPES(&codeTable[op]);

	while(ats[an])
	{ switch(ats[an++])
	  { case CA1_PROC:
	    case CA1_LPROC:
	    { Procedure pa = code2ptr(Procedure, PC[an]);
	      Definition def = getProcDefinition(pa);

	      if ( pd == def )
		succeed;
	      if ( pd->functor == def->functor &&
		   wouldBindToDefinition(def, pd) )
		succeed;
	    }
	  }
	}
      }
    }
  }

  fail;
}

		 /*******************************
		 *	   SIMPLE VM LIST	*
		 *******************************/

void
vm_list(Code start, Code end)
{ Code PC;

  for(PC=start; !end || PC < end; PC=stepPC(PC))
  { code op = fetchop(PC);
    const code_info *ci = &codeTable[op];

    Sdprintf("%-3zd %s\n", (size_t)(PC-start), ci->name);
    if ( !end )
    { switch(op)
      { case I_EXIT:
	case I_EXITFACT:
	case I_EXITCATCH:
	case I_EXITRESET:
	case I_EXITQUERY:
	case I_FEXITDET:
	case I_FEXITNDET:
	case I_FCALLDETVA:
	case I_FREDO:
	case S_TRUSTME:
	case S_LIST:
	case S_LIST_FF:
	case S_FACTS:
	case S_FACTS_REDO:
	  return;
      }
    }
  }
}


		 /*******************************
		 *	 CLAUSE <-> PROLOG	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Translate between a clause  and  a   Prolog  description  of the virtual
machine code. Returns pointer to the next   instruction or NULL if there
is an error or unification failed.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define unify_vmi(t, bp) LDFUNC(unify_vmi, t, bp)

static Code
unify_vmi(DECL_LD term_t t, Code bp)
{ code op = decode(*bp);
  const code_info *ci;

  if ( op == D_BREAK )
  { term_t t2 = PL_new_term_ref();

    if ( !PL_unify_functor(t, FUNCTOR_break1) ||
	 !PL_get_arg(1, t, t2) )
      return NULL;
    t = t2;

    op = decode(replacedBreak(bp));
  }

  if ( op == S_HSEL_SWITCH || isHselKeyOp(op) ||
       op == S_HSEL_CMP_VI || op == S_HSEL_CMP_VV )
    return unify_hsel_vmi(t, op, bp);

  ci = &codeTable[op];
  bp++;					/* skip the instruction */

  if ( ci->arguments == 0 )
  { if ( !PL_unify_atom_chars(t, ci->name) )
      return NULL;
  } else
  { const char *ats = VM_ARGTYPES(&codeTable[op]);
    term_t av = PL_new_term_refs((int)strlen(ats));
    int an;

    for(an=0; ats[an]; an++)
    { int rc;

      switch(ats[an])
      { case CA1_VAR:
	case CA1_FVAR:
	case CA1_CHP:
	{ int vn =  VARNUM(*bp++);

	  rc = PL_put_integer(av+an, vn);
	  break;
	}
	case CA1_INTEGER:
	case CA1_JUMP:
	{ scode i = (scode)*bp++;

	  rc = PL_put_int64(av+an, i);
	  break;
	}
	case CA1_FLOAT:
	{ union
	  { double d;
	    word   w[WORDS_PER_DOUBLE];
	  } v;
	  Word f = v.w;

	  cpDoubleData(f, bp);
	  rc = PL_put_float(av+an, v.d);
	  break;
	}
	case CA1_WORD:
	{ word w;
	  bp = code_get_word(bp, &w);
	  rc = PL_put_int64(av+an, (sword)w);
	  break;
	}
	case CA1_DATA:
	{ rc = PL_unify_atomic(av+an, code2word(*bp++));
	  break;
	}
	case CA1_FUNC:
	{ functor_t f = (functor_t) *bp++;
	  rc = unify_functor(av+an, f, GP_NAMEARITY);
	  break;
	}
	case CA1_MODULE:
	{ Module m = code2ptr(Module, *bp++);
	  if ( m )			/* I_DEPARTAM can have NULL module */
	    PL_put_atom(av+an, m->name);
	  rc = true;
	  break;
	}
	case CA1_LPROC:
	{ Procedure proc = code2ptr(Procedure, *bp++);
	  rc = unify_functor(av+an, proc->definition->functor->functor,
			     GP_NAMEARITY);
	  break;
	}
	case CA1_PROC:
	{ Procedure proc = code2ptr(Procedure, *bp++);

	  rc = unify_definition(MODULE_user, av+an, proc->definition, 0,
				GP_QUALIFY|GP_NAMEARITY);
	  break;
	}
	case CA1_CLAUSEREF:
	{ ClauseRef cref = code2ptr(ClauseRef, *bp++);

	  rc = PL_unify_clref(av+an, cref->value.clause);
	  break;
	}
	case CA1_FOREIGN:
	{ void *func = code2ptr(void*, *bp++);

#if defined(HAVE_DLADDR) && !defined(O_STATIC_EXTENSIONS)
	  Dl_info info;

	  if ( dladdr(func, &info) )
	  { if ( info.dli_sname )
	      rc = PL_unify_term(av+an, PL_FUNCTOR, FUNCTOR_colon2,
				 PL_CHARS, info.dli_fname,
				 PL_CHARS, info.dli_sname);
	    else
	      rc = PL_unify_term(av+an, PL_FUNCTOR, FUNCTOR_plus2,
				 PL_CHARS, info.dli_fname,
				 PL_INTPTR, (char*)func-(char*)info.dli_fbase);
	    break;
	  }
#endif
	  rc = PL_put_pointer(av+an, func);
	  break;
	}
	case CA1_AFUNC:
	{ int findex = (int)*bp++;
	  functor_t f = functorArithFunction(findex);
	  rc = unify_functor(av+an, f, GP_NAMEARITY);
	  break;
	}
	case CA1_MPZ:
	case CA1_MPQ:
	case CA1_STRING:
	{ word c = globalIndirectFromCode(&bp);
	  rc = PL_unify_atomic(av+an, c);
	  break;
	}
	default:
	  Sdprintf("Cannot list %d-th arg of %s (type=%d)\n",
		   an+1, ci->name, ats[an]);
	  return NULL;
      }
      if ( !rc )
	return NULL;			/* resource error */
    }

    atom_t name = PL_new_atom(ci->name);
    functor_t f = PL_new_functor_sz(name, an);

    PL_unregister_atom(name);
    if ( !PL_unify_functor(t, f) )
      return NULL;
    for(int i=0; i<an; i++)
    { if ( !PL_unify_arg(i+1, t, av+i) )
	return NULL;
    }
  }

  return bp;
}

static const code_info *lookup_vmi(atom_t name);

/** '$vmi_property'(+VMI, ?Property)
 *
 *  True when Property holds for the VMI instruction. Defined properties
 *  are:
 *
 *    - break(-Boolean)
 *      True if this is a _breakable_ instruction
 *    - argv(-List)
 *      List is a list of arguments processed by the VMI
 */

const char *ca1_name[] = {
  NULL,
  "proc",				/* 1 */
  "lproc",
  "func",
  "data",
  "integer",
  "int64",
  "float",
  "string",
  "mpz",
  "mpq",
  "module",
  "var",
  "fvar",
  "chp",
  "foreign",
  "clauseref",
  "jump",
  "afunc",
  "trie_node"
};
static atom_t ca1_info[CA1_END];

static void
fill_ca1_info(void)
{ static_assertion(sizeof(ca1_name)/sizeof(ca1_name[0]) == CA1_END);
  if ( !ca1_info[CA1_END-1] )
  { for(int i=1; i < CA1_END; i++)
      ca1_info[i] = PL_new_atom(ca1_name[i]);
  }
}

static
PRED_IMPL("$vmi_property", 2, vmi_property, 0)
{ GET_LD
  atom_t vname;

  if ( PL_get_atom_ex(A1, &vname) )
  { const code_info *ci = lookup_vmi(vname);

    if ( ci )
    { atom_t prop;
      size_t arity;

      if ( PL_get_name_arity(A2, &prop, &arity) && arity == 1 )
      { term_t arg = PL_new_term_ref();

	_PL_get_arg(1, A2, arg);
	if ( prop == ATOM_break )
	{ return PL_unify_bool_ex(arg, (ci->flags&VIF_BREAK));
	} else if ( prop == ATOM_argv )
	{ const char *ats = VM_ARGTYPES(ci);
	  term_t tail = PL_copy_term_ref(arg);
	  term_t head = PL_new_term_ref();
	  int an;

	  fill_ca1_info();
	  for(an=0; ats[an]; an++)
	  { if ( !PL_unify_list(tail, head, tail) ||
		 !PL_unify_atom(head, ca1_info[(unsigned)ats[an]]) )
	      return false;
	  }
	  return PL_unify_nil(tail);
	} else
	  return PL_domain_error("vmi_property", A2);
      }

      return PL_type_error("vmi_property", A2);
    }

    return PL_existence_error("vmi", A1);
  }

  return false;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
$fetch_vm(+ClauseOrProc, +PC, -NextPC, -Instruction) is det.

Intruction is the VM instruction at PC and  NextPC is the PC of the next
instruction.  ClauseOrProc is a clause reference, a predicate (meaning
its supervisor) or a closure blob of a wrapper (meaning the supervisor
of the wrapped predicate, see pl-wrap.c).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static
PRED_IMPL("$fetch_vm", 4, fetch_vm, PL_FA_TRANSPARENT)
{ PRED_LD
  Clause clause = NULL;
  Procedure proc = NULL;
  size_t len;
  intptr_t pcoffset;
  Code base, PC, next;

  term_t from = A1;
  term_t offset = A2;
  term_t noffset = A3;
  term_t instruction = A4;

  void *blob;
  PL_blob_t *btype;

  if ( PL_is_dbref(from) )
  { if ( PL_get_clref(from, &clause) != true )
      fail;
    base = clause->codes;
    len  = (size_t)clause->code_size;
  } else if ( PL_get_blob(from, &blob, NULL, &btype) &&
	      btype == &_PL_closure_blob )
  { closure *c = blob;

    base = c->def.impl.wrapped.supervisor;
    if ( !base )
      return false;
    len = supervisorCodeLength(base);
  } else
  { Module module = NULL;
    functor_t fd;

    if ( !get_functor(from, &fd, &module, 0, GF_PROCEDURE) ||
	 !(proc = resolveProcedure(fd, module)) )
      fail;
    base = proc->definition->codes;
    if ( !base )
      return false;
    len = supervisorCodeLength(base);
  }

  if ( !PL_get_intptr_ex(offset, &pcoffset) )
    return false;
  if ( pcoffset < 0 || pcoffset > (intptr_t)len )
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_program_counter, offset);
  if ( pcoffset == (intptr_t)len )
    return false;

  PC = base + pcoffset;

  if ( (next=unify_vmi(instruction, PC)) )
    return PL_unify_int64(noffset, next-base);

  return false;
}



/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
'$vm_assert'(+PIorClause, :VM, -Ref) is det.

Create a clause from VM and assert it  to the predicate PI. If the first
argument is a clause  reference,  _replace_   the  given  clause. Ref is
unified with a reference to the new clause.

TBD The current implementation is very incomplete. Using direct jumps is
very unattractive and we should abstract away from some details, such as
the different integer sizes (inline,  int,   int64,  mpz). Also variable
balancing (C_VAR) is missing.  Possibly  we   should  add  these using a
wrapper library in Prolog.

@bug Replacement is not (yet) atomic.
 - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static const code_info *
lookup_vmi(atom_t name)
{ GET_LD
  static TableWP ctable = NULL;	/* TBD: Must be cleared in PL_cleanup() */

  if ( !ctable )
  { PL_LOCK(L_MISC);
    if ( !ctable )
    { int i;

      ctable = newHTableWP(32);
      for(i=0; i<I_HIGHEST; i++)
	addNewHTableWP(ctable,
		       PL_new_atom(codeTable[i].name),
		       (code_info*)&codeTable[i]);
    }
    PL_UNLOCK(L_MISC);
  }

  return lookupHTableWP(ctable, name);
}



static bool
vm_compile_instruction(term_t t, CompileInfo ci)
{ GET_LD
  atom_t name;
  size_t arity;

  if ( PL_get_name_arity(t, &name, &arity) )
  { const code_info *cinfo;

    if ( (cinfo = lookup_vmi(name)) )
    { Output_0(ci, cinfo->code);
      if ( cinfo->code == I_EXITFACT )
	set(ci->clause, UNIT_CLAUSE);

      if ( arity == 0 )
      { assert(cinfo->arguments == 0);
      } else
      { const char *ats = VM_ARGTYPES(cinfo);
	int an;
	term_t a = PL_new_term_ref();

	assert(cinfo->arguments == VM_DYNARGC ||
	       strlen(ats) == (size_t)cinfo->arguments);

	for(an=0; ats[an]; an++)
	{ _PL_get_arg(an+1, t, a);

	  switch(ats[an])
	  { case CA1_VAR:
	    case CA1_FVAR:
	    case CA1_CHP:
	    { size_t vn, i;

	      if ( !PL_get_size_ex(a, &vn) )
		fail;
	      i = VAROFFSET(vn);
	      Output_a(ci, i);
	      vn++;			/* var 1 requires 2 vars */
	      if ( (ats[an] == CA1_VAR || ats[an] == CA1_FVAR) &&
		   ci->clause->prolog_vars < vn )
		ci->clause->prolog_vars = (unsigned int)vn;
	      if ( ci->clause->variables < vn )
		ci->clause->variables = (unsigned int)vn;
	      break;
	    }
	    case CA1_INTEGER:
	    case CA1_JUMP:
	    { intptr_t val;

	      if ( !PL_get_intptr_ex(a, &val) )
		fail;
	      Output_a(ci, val);
	      break;
	    }
	    case CA1_FLOAT:
	    { double d;
	      Word p = (Word)&d;

	      if ( !PL_get_float_ex(a, &d) )
		fail;
	      Output_an(ci, p, WORDS_PER_DOUBLE);
	      break;
	    }
	    case CA1_WORD:
	    { int64_t val;

	      if ( !PL_get_int64_ex(a, &val) )
		fail;
	      sword w = val;
	      Output_an(ci, (Code)&w, CODES_PER_WORD);
	      break;
	    }
	    case CA1_MPZ:
	    case CA1_MPQ:
	    case CA1_STRING:
	    { Word ap = valTermRef(a);
	      Word p;
	      size_t n;

	      deRef(ap);
	      switch(ats[an])
	      {
#ifdef O_GMP
		case CA1_MPZ:
		  if ( !isMPZNum(*ap) )
		    return PL_error(NULL, 0, "must be an mpz", ERR_TYPE, ATOM_integer, a);
		  break;
		case CA1_MPQ:
		  if ( !isMPQNum(*ap) )
		    return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_rational, a);
		  break;
#endif
		case CA1_STRING:
		  if ( !isString(*ap) )
		    return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_string, a);
		  break;
	      }
	      p = addressIndirect(*ap);
	      n = wsizeofInd(*p);
	      Output_an(ci, p, n+1);
	      break;
	    }
	    case CA1_DATA:
	    { word val = _PL_get_atomic(a);

	      if ( !isConst(val) )
		return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_atomic, a);

	      Output_a(ci, word2code(val));
	      break;
	    }
	    case CA1_FUNC:
	    { functor_t f;

	      if ( !get_functor(a, &f, NULL, 0, GP_NOT_QUALIFIED|GF_NAMEARITY) )
		fail;

	      Output_a(ci, f);
	      break;
	    }
	    case CA1_MODULE:
	    { atom_t name;

	      if ( !PL_get_atom_ex(a, &name) )
		fail;

	      Output_a(ci, (intptr_t)lookupModule(name));
	      break;
	    }
	    case CA1_AFUNC:
	    { functor_t f;
	      int findex;

	      if ( !get_functor(a, &f, NULL, 0, GP_NOT_QUALIFIED|GF_NAMEARITY) )
		fail;
	      findex = indexArithFunction(f);
	      Output_a(ci, (code)findex);
	      break;
	    }
	    case CA1_PROC:
	    case CA1_LPROC:
	    { Procedure proc;

	      if ( get_procedure(a, &proc, 0, GP_CREATE|GP_NAMEARITY) )
	      { Output_a(ci, ptr2code(proc));
		break;
	      }
	      fail;
	    }
	    default:
	      assert(0);
	  }
	} /* for(an=0; ats[an]; an++) */
      } /* if ( arity == 0 ) */
    } else
    { return PL_error(NULL, 0, NULL, ERR_EXISTENCE, ATOM_vmi, t);
    }
  } else
  { return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_vmi, t);
  }

  return true;
}


static bool
vm_compile(term_t t, CompileInfo ci)
{ GET_LD
  term_t head = PL_new_term_ref();

  while(PL_get_list(t, head, t))
  { if ( !vm_compile_instruction(head, ci) )
      fail;
  }

  if ( !PL_get_nil(t) )
    return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_list, t);

  succeed;
}


static foreign_t
vmAssert(term_t PL__t0, size_t PL__ac, control_t PL__ctx)
{ GET_LD
  Clause orig = NULL;
  ClauseRef where = CL_END;
  Definition def;
  compileInfo ci;
  struct clause clause = {0};
  Clause cl;
  ClauseRef cref;
  Module m = NULL;
  size_t size, clsize;

  if ( PL_is_dbref(A1) )
  { ClauseRef cr;

    if ( PL_get_clref(A1, &orig) != true )
      return false;			/* not a clause or erased */
    def = orig->predicate;
    if ( !ensureClauses(def) )
      return false;
    acquire_def(def);
    for(cr = def->impl.clauses.first_clause; cr; cr = cr->next)
    { if ( cr->value.clause == orig )
      { where = cr;
	break;
      }
    }
    release_def(def);
  } else
  { Procedure proc;

    if ( !get_procedure(A1, &proc, 0, GP_DEFINE|GP_NAMEARITY) )
      return false;
    def = getProcDefinition(proc);
  }
  if ( !PL_strip_module(A2, &m, A2) )	/* body module */
    return false;

  ci.islocal      = false;
  ci.subclausearg = false;
  ci.arity        = def->functor->arity;
  ci.argvars      = 0;

  clause.predicate   = def;
  clause.variables   = (clsize_t)ci.arity;
  clause.prolog_vars = (clsize_t)ci.arity;
  ci.clause	     = &clause;
  ci.module	     = m;
  initBuffer(&ci.codes);
  initMerge(&ci);

  if ( !vm_compile(A2, &ci) )
  { discardBuffer(&ci.codes);
    fail;
  }

  m = def->module;
  clause.code_size = entriesBuffer(&ci.codes, code);
  size   = sizeofClause(clause.code_size);
  clsize = size + SIZEOF_CREF_CLAUSE;
  if ( m->code_limit && clsize + m->code_size > m->code_limit )
  { int rc = PL_error(NULL, 0, NULL, ERR_RESOURCE, ATOM_program_space);
    discardBuffer(&ci.codes);
    return rc;
  }
  cl = PL_malloc_atomic(size);
  ATOMIC_ADD(&m->code_size, clsize);
  memcpy(cl, &clause, sizeofClause(0));
  memcpy(cl->codes, baseBuffer(&ci.codes, code), sizeOfBuffer(&ci.codes));
  discardBuffer(&ci.codes);
  register_clause_symbols(cl, ison(def, P_LOCALISED));
  if ( orig )
  { cl->line_no   = orig->line_no;
    cl->source_no = orig->source_no;
    cl->owner_no  = orig->owner_no;
  }
  countNewClause(cl);

					/* TBD: make atomic */
  if ( !(cref=assertDefinition(def, cl, where)) )
    return false;
  if ( where != CL_END )
    retractClauseDefinition(def, where->value.clause, true);

  return PL_unify_clref(A3, cref->value.clause);
}

static
PRED_IMPL("$vm_assert", 3, vm_assert, PL_FA_TRANSPARENT)
{ foreign_t rc;

  disableMergeFacts(NULL);		/* we need the real clauses */
  rc = vmAssert(PL__t0, PL__ac, PL__ctx);
  enableMergeFacts();

  return rc;
}


		 /*******************************
		 *     SOURCE LEVEL DEBUGGER	*
		 *******************************/

static Code
find_code1(Code PC, code fop, code ctx)
{ for(;; PC = stepPC(PC))
  { code op = fetchop(PC);

    if ( fop == op && ctx == PC[1] )
      return PC;
    assert(op != I_EXIT);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Find C_END, where we need to jump over control structures.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static Code
find_if_then_end(Code PC, Code base)
{ for(;;)
  { code op = fetchop(PC);
    Code nextpc = stepPC(PC);

    if ( op == C_END )
      return PC;

    assert(op != I_EXIT);

    switch(op)				/* jump over control structures */
    { case C_OR:
      { Code jmploc;

	jmploc = nextpc + PC[1];
	PC = jmploc + jmploc[-1];
	DEBUG(MSG_SRCLOC, Sdprintf("find_if_then_end: C_OR --> %d\n", PC-base));
	break;
      }
      case C_NOT:
	PC = nextpc + PC[2];
	break;
      case C_SOFTIF:
      case C_IFTHENELSE:
      case C_FASTCOND:
      { Code elseloc = nextpc + PC[2];

	PC = elseloc + elseloc[-1];
	break;
      }
      case C_IFTHEN:
      { Code cutloc = find_code1(nextpc, C_CUT, PC[1]);
	PC = find_if_then_end(cutloc+2, base) + 1; /* returns location of C_END */
	break;
      }
      default:
	PC = nextpc;
	break;
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
'$clause_term_position'(+ClauseRef, +PCoffset, -TermPos)

Find the location of the subterm of the   call for which PCoffset is the
continuation PC, i.e. the PC that follows the call. The term-position is
a list of argument-numbers one has to   use from the clause-term to find
the subterm that sets up the goal.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define add_node(tail, n) LDFUNC(add_node, tail, n)
static bool
add_node(DECL_LD term_t tail, int n)
{ term_t h = PL_new_term_ref();
  int rval;

  rval = PL_unify_list(tail, h, tail) && PL_unify_integer(h, n);
  PL_reset_term_refs(h);

  DEBUG(MSG_SRCLOC, Sdprintf("Added %d\n", n));

  return rval;
}


#define add_1_if_not_at_end(PC, end, tail) LDFUNC(add_1_if_not_at_end, PC, end, tail)
static void
add_1_if_not_at_end(DECL_LD Code PC, Code end, term_t tail)
{ while(PC < end && (fetchop(PC) == C_VAR || fetchop(PC) == C_VAR_N) )
    PC = stepPC(PC);

  if ( PC != end )
  { DEBUG(MSG_SRCLOC, Sdprintf("not-at-end: adding 1\n"));
    add_node(tail, 1);
  }
}


static bool
not_breakable(atom_t op, Clause clause, size_t offset)
{ GET_LD
  term_t av;

  if ( (av=PL_new_term_refs(2)) &&
       PL_put_clref(av+1, clause) &&
       PL_unify_term(av,
		     PL_FUNCTOR, FUNCTOR_break2,
		       PL_TERM, av+1,
		       PL_INT, offset) )
    return PL_error(NULL, 0, NULL, ERR_PERMISSION,
		    op, ATOM_break, av+0);

  return false;
}


static
PRED_IMPL("$clause_term_position", 3, clause_term_position, 0)
{ PRED_LD
  Clause clause = NULL;
  int pcoffset;
  Code PC, loc, end;
  term_t tail = PL_copy_term_ref(A3);

  if ( !PL_get_clref(A1, &clause) ||
       !PL_get_integer_ex(A2, &pcoffset) )
    fail;
  if ( pcoffset < 0 || pcoffset > (int)clause->code_size )
    return PL_error(NULL, 0, "not in clause executable code",
		    ERR_DOMAIN, ATOM_program_counter, A2);

  PC = clause->codes;
  loc = &PC[pcoffset];
  end = &PC[clause->code_size - 1];		/* forget the final I_EXIT */
  assert(fetchop(end) == I_EXIT ||
	 fetchop(end) == I_EXITFACT ||
	 fetchop(end) == I_EXITCATCH ||
	 fetchop(end) == I_EXITRESET);

  if ( pcoffset == (int)clause->code_size )
    return PL_unify_atom(A3, ATOM_exit);

  if ( ison(clause, GOAL_CLAUSE) )
    add_node(tail, 2);			/* $call :- <Body> */

  while( PC < loc )
  { code op = fetchop(PC);
    Code nextpc = stepPC(PC);

    DEBUG(MSG_SRCLOC,
	  Sdprintf("\t%s at %d\n", codeTable[op].name, PC-clause->codes));

    switch(op)
    { case I_ENTER:
      case I_SSU_CHOICE:
      case I_SSU_COMMIT:
	if ( loc == nextpc )
	{ add_node(tail, 1);

	  return PL_unify_nil(tail);
	}
	add_node(tail, 2);
	PC = nextpc;
	continue;
      case I_EXIT:
      case I_EXITFACT:
      case I_EXITCATCH:
      case I_EXITRESET:
      case I_EXITCLEANUP:
	if ( loc == nextpc )
	{ return PL_unify_nil(tail);
	}
	continue;
    { Code endloc;
      case C_OR:			/* C_OR <jmp1> <A> C_JMP <jmp2> <B> */
      { Code jmploc;

	jmploc = nextpc + PC[1];
	endloc = jmploc + jmploc[-1];
	PC = nextpc;

	DEBUG(MSG_SRCLOC,
	      Sdprintf("jmp = %d, end = %d\n",
		       jmploc - clause->codes, endloc - clause->codes));

	if ( loc <= endloc )		/* loc is in the disjunction */
	{ add_1_if_not_at_end(endloc, end, tail);

	  if ( loc <= jmploc )		/* loc is in first branch */
	  { add_node(tail, 1);
	    end = jmploc-2;
	    continue;
	  }
					/* loc is in second branch */
	  add_node(tail, 2);
	  PC = jmploc;
	  end = endloc;
	  continue;
	}

      after_construct:
	add_node(tail, 2);	/* loc is after disjunction */
	PC = endloc;
	continue;
      }
      case C_NOT:	/* C_NOT <var> <jmp> <A> C_CUT <var>, C_FAIL, */
      { Code endnot;	/* [C_JUMP <N>, C_VAR*] */
	endloc = nextpc+PC[2];
	PC = nextpc;

	endnot = endloc-3;
	if ( endnot[0] != encode(C_CUT) )
	{ endnot -= 2;
	  assert(endnot[0] == encode(C_CUT));
	}

	DEBUG(MSG_SRCLOC,
	      Sdprintf("not: PC=%d, endnot=%d, endloc=%d\n",
		       PC - clause->codes,
		       endnot - clause->codes,
		       endloc - clause->codes));

	if ( loc <= endnot )		/* in the \+ argument */
	{ add_1_if_not_at_end(endloc, end, tail);

	  add_node(tail, 1);
	  end = endnot;			/* C_CUT <var>, C_FAIL */
	  DEBUG(MSG_SRCLOC,
		Sdprintf("Inside not: PC=%d, end = %d\n",
			 PC - clause->codes, end - clause->codes));
	  continue;
	} else if ( loc <= endloc )
	{ return PL_error(NULL, 0, "not a possible continuation",
			  ERR_DOMAIN, ATOM_program_counter, A2);
	}

	goto after_construct;
      }
      case C_SOFTIF:
      case C_IFTHENELSE:	/* C_IFTHENELSE <var> <jmp1> */
      case C_FASTCOND:		/* <IF> C_CUT <THEN> C_JMP <jmp2> <ELSE> */
      { Code elseloc = nextpc + PC[2];
	code cut = (op == C_IFTHENELSE ? C_CUT :
		    op == C_FASTCOND   ? C_FASTCUT :
					 C_SOFTCUT);

	endloc = elseloc + elseloc[-1];

	DEBUG(MSG_SRCLOC,
	      Sdprintf("else = %d, end = %d\n",
		       elseloc - clause->codes, endloc - clause->codes));

	if ( loc <= endloc )
	{ add_1_if_not_at_end(endloc, end, tail);

	  if ( loc <= elseloc )		/* a->b */
	  { Code cutloc = find_code1(nextpc, cut, PC[1]);

	    DEBUG(MSG_SRCLOC, Sdprintf("cut at %d\n", cutloc - clause->codes));
	    add_node(tail, 1);

	    if ( loc <= cutloc )	/* a */
	    { add_node(tail, 1);
	      end = cutloc;
	      PC = nextpc;
	    } else			/* b */
	    { add_node(tail, 2);
	      PC = cutloc + 2;
	      end = elseloc-2;
	    }
	    DEBUG(MSG_SRCLOC, Sdprintf("end = %d\n", end - clause->codes));
	    continue;
	  }
					/* c */
	  add_node(tail, 2);
	  PC = elseloc;
	  end = endloc;
	  continue;
	}

	goto after_construct;
      }
      case C_IFTHEN:		/* A -> B */
				/* C_IFTHEN <var> <A> C_CUT <var> <B> C_END */
      { Code cutloc = find_code1(nextpc, C_CUT, PC[1]);

	DEBUG(MSG_SRCLOC,
	      Sdprintf("C_IFTHEN: cut at %d\n", cutloc - clause->codes));
	endloc = find_if_then_end(cutloc+2, clause->codes)+1;
	PC = nextpc;

	DEBUG(MSG_SRCLOC,
	      Sdprintf("C_MARK: cut = %d, end = %d\n",
		       cutloc - clause->codes, endloc - clause->codes));

	if ( loc <= endloc )
	{ add_1_if_not_at_end(endloc, end, tail);

	  if ( loc <= cutloc )		/* a */
	  { add_node(tail, 1);

	    PC = nextpc;
	    end = cutloc;
	  } else			/* b */
	  { add_node(tail, 2);
	    PC = cutloc+2;
	    end = endloc-1;		/* point at the C_END */
	  }

	  continue;
	}

	goto after_construct;
      }
      }					/* closes the special constructs */
      case I_CONTEXT:			/* used to compile m:head :- body */
	PC = nextpc;
	add_node(tail, 2);
	continue;
      case B_UNIFY_FIRSTVAR:		/* child frame ptr after B_UNIFY_EXIT */
      case B_UNIFY_VAR:			/* see also '$break_pc'/3 */
	do
	{ PC     = nextpc;
	  op     = fetchop(PC);
	  nextpc = stepPC(PC);
	} while(op != B_UNIFY_EXIT);
	if ( loc == nextpc )
	{ add_1_if_not_at_end(nextpc, end, tail);

	  return PL_unify_nil(tail);
	}
	add_node(tail, 2);
	PC = nextpc;
	continue;
      case I_LCALL:			/* last call from lco().  This is */
      case I_TCALL:			/* followed by the I_DEPART version */
	if ( loc == nextpc )
	  return PL_unify_nil(tail);
	PC = nextpc;
	continue;
      default:
	if ( loc == nextpc )
	{ add_1_if_not_at_end(nextpc, end, tail);

	  return PL_unify_nil(tail);
	}
	if ( codeTable[op].flags & VIF_BREAK )
	  add_node(tail, 2);
	PC = nextpc;
	continue;
    }
  }

  fail;					/* assert(0) */
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
'$break_pc'(+ClauseRef, -StartPC, -EndPC) is nondet.

Generate (on backtracing), all  possible   break-points  of  the clause.
Works in combination with pl_clause_term_position()   to  find the place
for placing a break-point.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static
PRED_IMPL("$break_pc", 3, break_pc, PL_FA_NONDETERMINISTIC)
{ PRED_LD
  Clause clause = NULL;
  size_t offset;
  Code PC, end;

  switch( CTX_CNTRL )
  { case FRG_CUTTED:
      succeed;
    case FRG_FIRST_CALL:
      offset = 0;
      break;
    case FRG_REDO:
    default:
      offset = CTX_INT;
  }

  if ( PL_get_clref(A1, &clause) != true )
    fail;
  PC = clause->codes + offset;
  end = clause->codes + clause->code_size;

  while( PC < end )
  { code op = fetchop(PC);
    Code nextpc = stepPC(PC);

    if ( (codeTable[op].flags & VIF_BREAK) )
    { switch(op)
      { case B_UNIFY_FIRSTVAR:
	case B_UNIFY_VAR:
	  do
	  { op     = fetchop(nextpc);
	    nextpc = stepPC(nextpc);
	  } while(op != B_UNIFY_EXIT);
      }
      if ( PL_unify_integer(A2, PC     - clause->codes) &&
	   PL_unify_integer(A3, nextpc - clause->codes) )
	ForeignRedoInt(nextpc - clause->codes);
    }

    PC = nextpc;
  }

  fail;
}

		 /*******************************
		 *         BREAK-POINTS		*
		 *******************************/

#define breakTable (GD->comp.breakpoints)

typedef struct
{ Clause	clause;			/* Associated clause */
  size_t	offset;			/* Offset of the instruction */
  code		saved_instruction;	/* The instruction saved */
} break_point, *BreakPoint;


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Breaking on the compiled unification instruction is realised by breaking
both  the  start  (B_UNIFY_VAR   or    B_UNIFY_FIRSTVAR)   and  the  end
(B_UNIFY_EXIT). Note that the end instruction is always present and that
inlined unification cannot be nested.

Concurrency issues are avoided because both  setBreak and clearBreak are
called with L_BREAK locked.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static size_t				/* must hold L_BREAK */
matching_unify_break(Clause clause, size_t offset, code op)
{ switch(op)
  { case B_UNIFY_VAR:
    case B_UNIFY_FIRSTVAR:
    { Code PC;

      for(PC=clause->codes + offset;
	  PC<clause->codes + clause->code_size;
	  PC = stepPC_unlocked(PC) )
      { if ( fetchop_unlocked(PC) == B_UNIFY_EXIT )
	  return PC-clause->codes;
      }
      assert(0);
    }
    default:
      return 0;				/* a matching unify can never be at 0 */
  }
}


static void
free_break_symbol(table_key_t name, table_value_t value)
{ BreakPoint bp = val2ptr(value);
  Code PC = val2ptr(name);

  *PC = bp->saved_instruction;

  freeHeap(bp, sizeof(*bp));
}

void
cleanupBreakPoints(void)
{ if ( breakTable )
  { destroyHTablePP(breakTable);
    breakTable = NULL;
  }
}

typedef enum
{ BRK_NOTSET = 0,
  BRK_SET    = 1,
  BRK_EXISTS = 2
} rc_brk_t;

/* An instruction before a breakpoint may be fused with it (see
   fuseClauseCodes()), skipping its opcode.  Restore the plain
   instructions of the chains that contain the breakpoint.
*/

static void
unfuse(Code pc)
{ GET_LD
  code op = *pc;

  if ( decode(op) == D_BREAK )
  { BreakPoint bp = lookupHTablePP(breakTable, pc);
    code sop = bp->saved_instruction;

    bp->saved_instruction = encode(decode(sop));
  } else if ( op != encode(decode(op)) )
  { *pc = encode(decode(op));
  }
}

static int
chainLength(Code pc)
{ GET_LD
  code op = *pc;

  if ( decode(op) == D_BREAK )
    op = ((BreakPoint)lookupHTablePP(breakTable, pc))->saved_instruction;

  return fusedChainLength(op);
}

static void				/* must hold L_BREAK */
unfuseBefore(Clause clause, Code PC)
{ Code prev[FUSED_MAX_CHAIN];		/* ring of the previous instructions */
  int n = 0;
  Code pc = clause->codes;

  while( pc < PC )
  { prev[n++%FUSED_MAX_CHAIN] = pc;
    pc = stepPC_unlocked(pc);
  }

  if ( pc == PC )
  { for(int i=1; i<FUSED_MAX_CHAIN && i <= n; i++)
    { Code p = prev[(n-i)%FUSED_MAX_CHAIN];

      if ( chainLength(p) > i )
	unfuse(p);
    }
  }
}


static rc_brk_t				/* must hold L_BREAK */
setBreak(Clause clause, size_t offset)	/* offset is already verified */
{ GET_LD
  int second_bp = false;
  Code PC;
  code op, dop;

set_second:
  PC = clause->codes + offset;
  op = *PC;
  dop = decode(op);

  if ( !breakTable )
  { breakTable = newHTablePP(16);
    breakTable->free_symbol = free_break_symbol;
  }

  if ( dop == D_BREAK )
    return BRK_EXISTS;

  if ( (codeTable[dop].flags & VIF_BREAK) || second_bp )
  { BreakPoint bp = allocHeapOrHalt(sizeof(break_point));

    unfuseBefore(clause, PC);
    bp->clause = clause;
    bp->offset = offset;
    bp->saved_instruction = op;

    addNewHTablePP(breakTable, PC, bp);
    *PC = encode(D_BREAK);
    set(clause, HAS_BREAKPOINTS);

    if ( (offset=matching_unify_break(clause, offset, dop)) )
    { second_bp=true;
      goto set_second;
    }

    return BRK_SET;
  } else
  { return not_breakable(ATOM_set, clause, offset);
  }
}


static bool				/* must hold L_BREAK */
clearBreak(Clause clause, size_t offset)
{ GET_LD
  Code PC, PC0;
  BreakPoint bp;
  int second_bp = false;

clear_second:
  PC = PC0 = clause->codes + offset;
  if ( !breakTable || !(bp = lookupHTablePP(breakTable, PC)) )
  { term_t brk, cl;

    if ( second_bp )
      return true;
    if ( (brk=PL_new_term_ref()) &&
	 (cl=PL_new_term_ref()) &&
	 PL_unify_clref(cl, clause) &&
	 PL_unify_term(brk,
		       PL_FUNCTOR, FUNCTOR_break2,
			 PL_TERM, cl,
			 PL_INT, offset) )
      return PL_error(NULL, 0, NULL, ERR_EXISTENCE, ATOM_break, brk);
    else
      return false;			/* resource error */
  }

  *PC = bp->saved_instruction;
  deleteHTablePP(breakTable, PC0);
  freeHeap(bp, sizeof(*bp));

  if ( (offset=matching_unify_break(clause, offset, decode(*PC))) )
  { second_bp = true;
    goto clear_second;
  }

  return true;
}


/* returns -1 if there is an exception or # events sent */

int
clearBreakPointsClause(Clause clause)
{ if ( breakTable && ison(clause, HAS_BREAKPOINTS) )
  { bool rc = true;

    delayEvents();
    PL_LOCK(L_BREAK);
    FOR_TABLE(breakTable, name, value)
    { BreakPoint bp = val2ptr(value);
      if ( bp->clause == clause )
      { size_t offset = bp->offset;
	clearBreak(clause, bp->offset);
	rc = callEventHook(PLEV_RETRACTNOBREAK, clause, offset) && rc;
      }
    }
    PL_UNLOCK(L_BREAK);
    clear(clause, HAS_BREAKPOINTS);
    return sendDelayedEvents(rc);	/* returns -1 on error */
  }

  return 0;
}


/* dupClause() returns a copy of `clause` without its breakpoints: the
   copy has the instructions that the breakpoints replaced.  We hold
   L_BREAK to stop breakpoints from being set or cleared while we copy.
*/

Clause
dupClause(Clause clause)
{ size_t size = sizeofClause(clause->code_size);
  Clause copy = PL_malloc_atomic(size);

  PL_LOCK(L_BREAK);
  memcpy(copy, clause, size);
  if ( breakTable && ison(clause, HAS_BREAKPOINTS) )
  { FOR_TABLE(breakTable, name, value)
    { BreakPoint bp = val2ptr(value);
      if ( bp->clause == clause )
	copy->codes[bp->offset] = bp->saved_instruction;
    }
    copy->flags &= ~HAS_BREAKPOINTS;
  }
  PL_UNLOCK(L_BREAK);

  return copy;
}


code
replacedBreakUnlocked(Code PC)
{ GET_LD
  BreakPoint bp;
  code c;

  c = decode(*PC);
  if ( c == D_BREAK )
  { if ( (bp = lookupHTablePP(breakTable, PC)) )
    { c = bp->saved_instruction;
    } else
    { sysError("No saved instruction for break at %p", PC);
      c = (code)-1;
    }
  }

  return c;
}


code
replacedBreak(Code PC)
{ code c;

  PL_LOCK(L_BREAK);
  c = replacedBreakUnlocked(PC);
  PL_UNLOCK(L_BREAK);

  return c;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
'$break_at'(+ClauseRef, +PC, +Bool) is det.

Set/clear a breakpoint at PC on ClauseRef.   Setting a break replaces an
instruction with D_BREAK.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static foreign_t
breakAt(term_t PL__t0, size_t PL__ac, control_t PL__ctx)
{ PRED_LD
  Clause clause = NULL;
  size_t offset;
  bool doit;
  bool rc;

  if ( (PL_get_clref(A1, &clause) != true) ||
       !PL_get_stdbool_ex(A3, &doit) ||
       !PL_get_size_ex(A2, &offset) ||
       !ensureClauses(clause->predicate) )	/* see unifyFactRef() */
    fail;
  if ( offset >= (size_t)clause->code_size )
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_program_counter, A2);

  pl_event_type et = PLEV_BREAK;
  PL_LOCK(L_BREAK);
  if ( doit )
  { switch(setBreak(clause, offset))
    { case BRK_NOTSET: rc = false; break;
      case BRK_SET:    rc = true;  break;
      case BRK_EXISTS: rc = true; et = PLEV_BREAK_EXISTS; break;
    }
  } else
  { rc = clearBreak(clause, offset);
    et = PLEV_NOBREAK;
  }
  PL_UNLOCK(L_BREAK);

  if ( rc )
  { startCritical();			/* Call event handler sig_atomic */
    rc = callEventHook(et, clause, offset);
    rc = endCritical() && rc;
  }

  return rc;
}

static
PRED_IMPL("$break_at", 3, break_at, 0)
{ foreign_t rc;

  disableMergeFacts(NULL);		/* we need the real clauses */
  rc = breakAt(PL__t0, PL__ac, PL__ctx);
  enableMergeFacts();

  return rc;
}


static
PRED_IMPL("$current_break", 2, current_break, PL_FA_NONDETERMINISTIC)
{ GET_LD
  TableEnum e = NULL;			/* make gcc happy */
  table_value_t tv;

  if ( !breakTable )
    fail;

  switch( CTX_CNTRL )
  { case FRG_FIRST_CALL:
      e = newTableEnumPP(breakTable);
      break;
    case FRG_REDO:
      e = CTX_PTR;
      break;
    case FRG_CUTTED:
      e = CTX_PTR;
      freeTableEnum(e);
      succeed;
    case FRG_RESUME:
      assert(0);
  }

  while( advanceTableEnum(e, NULL, &tv) )
  { BreakPoint bp = val2ptr(tv);
    fid_t cid;

    if ( !(cid=PL_open_foreign_frame()) )
    { freeTableEnum(e);
      return false;
    }

    if ( PL_unify_clref(A1, bp->clause) &&
	 PL_unify_integer(A2, bp->offset) )
    { ForeignRedoPtr(e);
    }

    PL_discard_foreign_frame(cid);
  }

  freeTableEnum(e);
  fail;
}

#endif /*O_DEBUGGER*/


		 /*******************************
		 *	      FLI		*
		 *******************************/

bool
PL_assert(term_t term, module_t module, int flags)
{ GET_LD
  ClauseRef where = CL_END;

  if ( (flags&PL_ASSERTA) )
    where = CL_START;
  flags &= (PL_CREATE_THREAD_LOCAL|PL_CREATE_INCREMENTAL);

  return assert_term(term, module, where, 0, NULL, flags, 0) != NULL;
}


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

#define META PL_FA_TRANSPARENT
#define NDET PL_FA_NONDETERMINISTIC

BeginPredDefs(comp)
  PRED_DEF("$record_clause", 3, record_clause, 0)
  PRED_DEF("$record_clause", 4, record_clause, 0)
  PRED_DEF("$start_aux", 2, start_aux, 0)
  PRED_DEF("$end_aux", 2, end_aux, 0)
  PRED_DEF("assert",  1, assertz1, META)
  PRED_DEF("assertz", 1, assertz1, META|PL_FA_ISO)
  PRED_DEF("asserta", 1, asserta1, META|PL_FA_ISO)
  PRED_DEF("assert",  2, assertz2, META)
  PRED_DEF("assertz", 2, assertz2, META)
  PRED_DEF("asserta", 2, asserta2, META)
  PRED_DEF("redefine_system_predicate", 1, redefine_system_predicate, META)
  PRED_DEF("compile_predicates",  1, compile_predicates, META)
  PRED_DEF("$predefine_foreign",  1, predefine_foreign, PL_FA_TRANSPARENT)
  PRED_SHARE("clause",  2, clause, META|NDET|PL_FA_CREF|PL_FA_ISO)
  PRED_SHARE("clause",  3, clause, META|NDET|PL_FA_CREF)
  PRED_SHARE("$clause", 4, clause, META|NDET|PL_FA_CREF)
  PRED_SHARE("$rule",   2, rule,   META|NDET|PL_FA_CREF)
  PRED_SHARE("$rule",   3, rule,   META|NDET|PL_FA_CREF)
  PRED_DEF("nth_clause",  3, nth_clause, META|NDET)
#ifdef O_DEBUGGER
  PRED_DEF("$vmi_property",	    2, vmi_property,	     0)
  PRED_DEF("$fetch_vm",		    4, fetch_vm,	     META)
  PRED_DEF("$vm_assert",	    3, vm_assert,	     META)
  PRED_DEF("$break_pc",		    3, break_pc,	     NDET)
  PRED_DEF("$clause_term_position", 3, clause_term_position, 0)
  PRED_DEF("$break_at",		    3, break_at,	     0)
  PRED_DEF("$current_break",	    2, current_break,	     NDET)
  PRED_DEF("$xr_member",	    2, xr_member,	     NDET)
#endif /*O_DEBUGGER*/
EndPredDefs
