/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1985-2024, University of Amsterdam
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

#ifdef SECURE_GC
#define O_DEBUG 1
#endif
#include "pl-gc.h"
#include "pl-comp.h"
#include "os/pl-cstack.h"
#include "pl-inline.h"
#include "pl-prof.h"
#include "pl-fli.h"
#include "pl-pro.h"
#include "pl-util.h"
#include "pl-attvar.h"
#include "pl-proc.h"
#include "pl-facts.h"
#include "pl-transaction.h"
#include "pl-funct.h"
#include "pl-setup.h"
#include "pl-bag.h"
#include "pl-wam.h"
#include "pl-write.h"

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This module is based on

    Karen Appleby, Mats Carlsson, Seif Haridi and Dan Sahlin
    ``Garbage Collection for Prolog Based on WAM''
    Communications of the ACM, June 1988, vol. 31, No. 6, pages 719-741.

Garbage collection is invoked if the WAM  interpreter  is  at  the  call
port.   This  implies  the current environment has its arguments filled.
For the moment we assume the other  reachable  environments  are  filled
completely.   There  is  room  for some optimisations here.  But we will
exploit these later.

The sole fact that the garbage collector can  only  be  invoked  if  the
machinery  is  in a well known phase of the execution is irritating, but
sofar I see no solutions around this, nor have had any indications  from
other  Prolog implementors or the literature that this was feasible.  As
a consequence however, we should start the garbage collector well before
the system runs out of memory.

In theory, we could have the compiler calculating the maximum amount  of
global   stack   data  created  before  the  next  `save  point'.   This
unfortunately is not possible for the trail stack, which  also  benifits
from  a  garbage  collection pass.  Furthermore, there is the problem of
foreign code creating global stack data (=../2, name/2, read/1, etc.).


		  CONSEQUENCES FOR THE VIRTUAL MACHINE

The virtual machine interpreter now should   ensure the stack frames are
in a predictable state. For the moment,   this  implies that all frames,
except for the current one (which only  has its arguments filled) should
be initialised fully. I'm not yet sure   whether we can't do better, but
this is simple and safe and  allows   us  to debug the garbage collector
first before starting on the optimisations.


		CONSEQUENCES FOR THE DATA REPRESENTATION

The garbage collector needs two bits on each cell of `Prolog  data'.   I
decided  to  use the low order two bits for this.  The advantage of this
that pointers to word aligned data are not affected (at least on 32 bits
machines.  Unfortunately, you will have to use 4 bytes alignment  on  16
bits  machines  now  as  well).   This demand only costs us two bits for
integers, which are now shifted two bits to the left when stored on  the
stack.   The  normal  Prolog machinery expects the lower two bits of any
Prolog data object to be zero.  The  garbage  collection  part  must  be
carefull to strip of these two bits before operating on the data.

Finally, for the compacting phase we should be able to scan  the  global
stack  both  upwards  and downwards while identifying the objects in it.
This implies reals are  now  packed  into  two  words  and  strings  are
surrounded by a word at the start and end, indicating their length.

			      DEBUGGING

Debugging a garbage collector is a difficult job.  Bugs --like  bugs  in
memory  allocation--  usually  cause  crashes  long  after  the  garbage
collection has finished.   To  simplify  debugging  a  large  number  of
actions  are  counted  during garbage collection.  At regular points the
consistency between these counts  is  verified.   This  causes  a  small
performance degradation, but for the moment is worth this I think.

If the CHK_SECURE prolog_debug flag  is set  some  additional  expensive
consistency checks that need considerable amounts of memory and cpu time
are added. Garbage collection gets about 3-4 times as slow.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Marking, testing marks and extracting values from GC masked words.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

		/********************************
		*           GLOBALS             *
		*********************************/

#define	total_marked	   (LD->gc._total_marked)
#define	trailcells_deleted (LD->gc._trailcells_deleted)
#define	relocation_chains  (LD->gc._relocation_chains)
#define	relocation_cells   (LD->gc._relocation_cells)
#define	relocated_cells	   (LD->gc._relocated_cells)
#define	needs_relocation   (LD->gc._needs_relocation)
#define	local_marked	   (LD->gc._local_marked)
#define	marks_swept	   (LD->gc._marks_swept)
#define	marks_unswept	   (LD->gc._marks_unswept)
#define	alien_relocations  (LD->gc._alien_relocations)
#define local_frames	   (LD->gc._local_frames)
#define choice_count	   (LD->gc._choice_count)
#define start_map	   (LD->gc._start_map)
#if O_DEBUG
#define trailtops_marked   (LD->gc._trailtops_marked)
#define mark_base	   (LD->gc._mark_base)
#define mark_top	   (LD->gc._mark_top)
#define check_table	   (LD->gc._check_table)
#define local_table	   (LD->gc._local_table)
#define relocated_check	   (LD->gc._relocated_check)
#endif

#undef LD
#define LD LOCAL_LD


		 /*******************************
		 *	     TYPES		*
		 *******************************/

typedef struct vm_state
{ LocalFrame	frame;			/* Current frame */
  Choice	choice;			/* Last choicepoint */
  Code		pc;			/* Current PC */
  Code		pc_start_vmi;		/* PC at start of current VMI */
  Word		argp;			/* Argument pointer */
  Word		argp0;			/* Arg-pointer for nested term */
  int		adepth;			/* FUNCTOR/POP nesting depth */
  LocalFrame	lSave;			/* Saved local top */
  LocalFrame	lNext;			/* Next environment for new_args */
  int		save_argp;		/* Need to safe ARGP? */
  int		in_body;		/* Current frame is executing a body */
  int		new_args;		/* #new arguments */
  int		uwrite_count;		/* #UWRITE marked ARGP cells */
  bool		global_argp;		/* Writing a term on the global stack */
} vm_state;


		 /*******************************
		 *            MACROS            *
		 *******************************/

#define GC_MASK		(MARK_MASK|FIRST_MASK)
#define VALUE_MASK	(~GC_MASK)

#if O_DEBUG
#define check_relocation(p) do_check_relocation(p, __FILE__, __LINE__)
#define relocated_cell(p) do_relocated_cell(p)
#define recordMark(p) LDFUNC(recordMark, p)
static inline void
recordMark(DECL_LD Word p)
{ if ( DEBUGGING(CHK_SECURE) )
  { if ( (char*)p < (char*)lBase )
    { assert(onStack(global, p));
      *LD->gc._mark_top++ = p;		/* = mark_top */
    }
  }
}
#else
#define recordMark(p)
#define needsRelocation(p) { needs_relocation++; }
#define relocated_cell(p)  { relocated_cells++; }
#define check_relocation(p)
#define markLocal(p) (local_marked++)
#define processLocal(p) (local_marked--)
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Whereas in the rest of the system reference pointers always point at the
global stack, GC needs to reverse pointers   and  thus be able to create
reference pointers to the local stack as it used to be.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define ldomark(p)	set_marked(p) /* mark local stack variable */
#define domark(p) LDFUNC(domark, p)
static inline void
domark(DECL_LD Word p)
{ if ( is_marked(p) )
    sysError("marked twice: %p (*= 0x%lx), gTop = %p", p, *(p), gTop);
  DEBUG(3, char b[64]; Sdprintf("\tdomarked(%p = %s)\n", p, print_val(*p, b)));
  set_marked(p);
  total_marked++;
  recordMark(p);
}

#define get_value(p)	(*(p) & VALUE_MASK)
#define set_value(p, w)	do { *(p) &= GC_MASK; *(p) |= w; } while(0)

#define inShiftedArea(area, shift, ptr) \
	((char *)ptr >= (char *)LD->stacks.area.base + shift && \
	 (char *)ptr <  (char *)LD->stacks.area.max + shift )
#define topPointerOnStack(name, addr) \
	((char *)(addr) >= (char *)LD->stacks.name.base && \
	 (char *)(addr) <  (char *)LD->stacks.name.max)

#define onGlobal(p)	onGlobalArea(p)
#define onLocal(p)	onStackArea(local, p)
#define onTrail(p)	topPointerOnStack(trail, p)

/* The trail tag of a trail entry between tag_trail() and untag_trail(),
   when it is a cell.  Outside, use isTrailVal() on the raw address.
*/
#define ttag(x)		(tag(x)&TAG_TRAILMASK)


		 /*******************************
		 *     FUNCTION PROTOTYPES	*
		 *******************************/

#if USE_LD_MACROS
#define	mark_variable(Word)				LDFUNC(mark_variable, Word)
#define	mark_local_variable(p)				LDFUNC(mark_local_variable, p)
#define	sweep_global_mark(m)				LDFUNC(sweep_global_mark, m)
#define	update_relocation_chain(Word, Word2)		LDFUNC(update_relocation_chain, Word, Word2)
#define	into_relocation_chain(Word, stg)		LDFUNC(into_relocation_chain, Word, stg)
#define	alien_into_relocation_chain(addr, orgst, stg)	LDFUNC(alien_into_relocation_chain, addr, orgst, stg)
#define	sweep_mark(mark)				LDFUNC(sweep_mark, mark)
#define	is_downward_ref(Word)				LDFUNC(is_downward_ref, Word)
#define	is_upward_ref(Word)				LDFUNC(is_upward_ref, Word)
#define	tight(s)					LDFUNC(tight, s)
#define	do_check_relocation(Word, file, line)		LDFUNC(do_check_relocation, Word, file, line)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

forwards void		mark_variable(Word);
static void		mark_local_variable(Word p);
forwards void		sweep_foreign(void);
static void		sweep_global_mark(gc_wordptr *m);
forwards void		update_relocation_chain(Word, Word);
forwards void		into_relocation_chain(Word, int stg);
forwards void		alien_into_relocation_chain(Word addr,
						    int orgst, int stg);
forwards void		compact_trail(void);
forwards void		sweep_mark(mark *);
forwards void		sweep_trail(void);
forwards bool		is_downward_ref(Word);
forwards bool		is_upward_ref(Word);
forwards void		compact_global(void);
static void		get_vmi_state(QueryFrame qf, vm_state *state);
static size_t		tight(Stack s);

#if O_DEBUG
forwards int		cmp_address(const void *, const void *);
forwards void		do_check_relocation(Word, char *file, int line);
forwards void		needsRelocation(Word ptr);
forwards void		check_mark(mark *m);
static int		check_marked(const char *s);
#endif

#undef LDFUNC_DECLARATIONS

		/********************************
		*           DEBUGGING           *
		*********************************/

#if defined(O_DEBUG) || defined(O_MAINTENANCE)

char *
print_addr(Word adr, char *buf)
{ GET_LD
  char *name;
  Word base;
  static char tmp[256];

  if ( !buf )
    buf = tmp;

  if ( onGlobal(adr) )
  { name = "global";
    base = gBase;
  } else if ( onLocal(adr) )
  { name = "local";
    base = (Word) lBase;
  } else if ( onTrail(adr) )
  { name = "trail";
    base = (Word) tBase;
  } else
  { Ssprintf(buf, "%p", adr);
    return buf;
  }

  Ssprintf(buf, "%p=%s(%zu)", adr, name, (size_t)(adr-base));
  return buf;
}


char *
print_val(word val, char *buf)
{ GET_LD
  static const char *tag_name[] = { "var", "attvar", "float", "int", "string",
				    "atom", "term", "ref" };
  static char tmp[256];
  char *o;

  if ( !buf )
    buf = tmp;
  o = buf;

  if ( val & (MARK_MASK|FIRST_MASK) )
  { *o++ = '[';
    if ( val & MARK_MASK )
      *o++ = 'M';
    if ( val & FIRST_MASK )
      *o++ = 'F';
    *o++ = ']';
    val &= ~(word)(MARK_MASK|FIRST_MASK);
  }

  if ( isVar(val) )
  { strcpy(o, "VAR");
  } else if ( isTaggedInt(val) )
  { Ssprintf(o, "int(%ld)", valInt(val));
  } else if ( isAtom(val) )
  { const char *s = stringAtom(val);
    if ( strlen(s) > 10 )
    { strncpy(o, s, 10);
      strcpy(o+10, "...");
    } else
    { strcpy(o, s);
    }
  } else if ( isFunctor(val) )
  { FunctorDef fd = valueFunctor(val);

    Ssprintf(o, "functor %s/%zd", stringAtom(fd->name), fd->arity);
  } else
  { Word ptr = valPtr(val);
    char *stack = NULL;
    size_t offset;

    if ( onStackArea(local, ptr) )
    { stack = "local";
      offset = ptr - (Word)lBase;
    } else if ( onStackArea(global, ptr) )
    { stack = "global";
      offset = ptr - gBase;
    } else if ( onStackArea(trail, ptr) )
    { stack = "trail";
      offset = ptr - (Word)tBase;
    }

    if ( stack )
      Ssprintf(o, "%s at %s(%zd)", tag_name[tag(val)], stack, offset);
    else
      Ssprintf(o, "%s at %p (no stack)", tag_name[tag(val)], ptr);
  }

  return buf;
}

#endif /*O_DEBUG*/

#if O_DEBUG

#define RELOC_NEEDS   ((table_value_t)1)
#define RELOC_CHAINED ((table_value_t)2)
#define RELOC_UPDATED ((table_value_t)3)

#define LOCAL_MARKED   ((table_value_t)1)
#define LOCAL_UNMARKED ((table_value_t)2)

static void
needsRelocation(Word addr)
{ GET_LD

  needs_relocation++;

  DEBUG(CHK_SECURE, updateHTablePW(check_table, addr, RELOC_NEEDS));
}


static void
do_check_relocation(DECL_LD Word addr, char *file, int line)
{ if ( DEBUGGING(CHK_SECURE) )
  { table_value_t chk;

    if ( !(chk = lookupHTablePW(check_table, addr)) )
    { char buf1[256];
      char buf2[256];
      sysError("%s:%d: Address %s (%s) was not supposed to be relocated",
	       file, line, print_addr(addr, buf1), print_val(*addr, buf2));
      return;
    }

    if ( chk != RELOC_NEEDS )
    { sysError("%s:%d: Relocated twice: 0x%lx", file, line, addr);
      return;
    }

    updateHTablePW(check_table, addr, RELOC_CHAINED);
  }
}


#define do_relocated_cell(addr) LDFUNC(do_relocated_cell, addr)
static void
do_relocated_cell(DECL_LD Word addr)
{ if ( DEBUGGING(CHK_SECURE) )
  { if ( relocated_check )		/* we cannot do this during the */
    { table_value_t chk;		/* final up-phase because the addresses */
					/* have already changed */
      if ( !(chk = lookupHTablePW(check_table, addr)) )
      { char buf1[64];

	sysError("Address %s was not supposed to be updated",
		 print_addr(addr, buf1));
	return;
      }

      if ( chk == RELOC_UPDATED )
      { char buf1[64];

	sysError("%s: updated twice", print_addr(addr, buf1));
	return;
      }

      updateHTablePW(check_table, addr, RELOC_UPDATED);
    }
  }

  relocated_cells++;
}


static void
printNotRelocated()
{ GET_LD
  TableEnum e = newTableEnumPW(check_table);
  table_key_t tk;
  table_value_t chk;

  Sdprintf("Not relocated cells:\n");

  while( advanceTableEnum(e, &tk, &chk) )
  { void *addr = val2ptr(tk);

    if ( chk == RELOC_CHAINED )
    { char buf1[64];

      Sdprintf("\t%s\n", print_addr(addr, buf1));
    }
  }

  freeTableEnum(e);
}


static void
markLocal(Word addr)
{ GET_LD

  local_marked++;

  DEBUG(CHK_SECURE,
	{ table_value_t marked;

	  if ( (marked = lookupHTablePW(local_table, addr)) )
	  { assert(marked == LOCAL_UNMARKED);
	  }
	  updateHTablePW(local_table, addr, LOCAL_MARKED);
	});
}


static void
processLocal(Word addr)
{ GET_LD

  local_marked--;

  DEBUG(CHK_SECURE,
	{ table_value_t marked;

	  if ( (marked = lookupHTablePW(local_table, addr)) )
	  { assert(marked == LOCAL_MARKED);
	    updateHTablePW(local_table, addr, LOCAL_UNMARKED);
	  } else
	  { assert(0);
	  }
	});
}

#endif /* O_DEBUG */

		 /*******************************
		 *	      STATS		*
		 *******************************/

#define STAT_NEXT_INDEX(i) ((i)+1 == GC_STAT_WINDOW_SIZE ? 0 : (i)+1)
#define STAT_PREV_INDEX(i) ((i) > 0 ? (i)-1 : (GC_STAT_WINDOW_SIZE-1))

static double
gc_percentage(gc_stat *stat)
{ return stat->gc_time == 0.0 ?
		0.0 :
		stat->gc_time/(stat->gc_time+stat->prolog_time);
}

static void
gc_stat_aggregate(gc_stats *stats)
{ gc_stat *this = &stats->aggr[stats->aggr_index];
  int i;

  memset(this, 0, sizeof(*this));
  for(i=0; i<GC_STAT_WINDOW_SIZE; i++)
  { this->global_before += stats->last[i].global_before;
    this->global_after  += stats->last[i].global_after;
    this->trail_before  += stats->last[i].trail_before;
    this->trail_after   += stats->last[i].trail_after;
    this->local         += stats->last[i].local;
    this->gc_time       += stats->last[i].gc_time;
    this->prolog_time   += stats->last[i].prolog_time;
    this->reason	+= stats->last[i].reason;
  }

  this->global_before /= GC_STAT_WINDOW_SIZE;
  this->global_after  /= GC_STAT_WINDOW_SIZE;
  this->trail_before  /= GC_STAT_WINDOW_SIZE;
  this->trail_after   /= GC_STAT_WINDOW_SIZE;
  this->local         /= GC_STAT_WINDOW_SIZE;
  this->gc_time       /= GC_STAT_WINDOW_SIZE;
  this->prolog_time   /= GC_STAT_WINDOW_SIZE;

  stats->aggr_index = STAT_NEXT_INDEX(stats->aggr_index);
}

#define gc_stat_start(stats, reason) LDFUNC(gc_stat_start, stats, reason)
static void
gc_stat_start(DECL_LD gc_stats *stats, gc_reason_t reason)
{ gc_stat *this = &stats->last[stats->last_index];
  double cpu = ThreadCPUTime(CPU_USER);

  if ( stats->last_index == 0 && this->global_before )
    gc_stat_aggregate(stats);

  if ( !reason )
    reason = stats->request;
  stats->request = 0;

  this->reason        = reason;
  this->global_before = usedStack(global);
  this->trail_before  = usedStack(trail);
  this->local	      = usedStack(local);
  this->prolog_time   = cpu - stats->thread_cpu;
  stats->thread_cpu   = cpu;
}

#define gc_stat_end(stats, minor) LDFUNC(gc_stat_end, stats, minor)
static gc_stat *
gc_stat_end(DECL_LD gc_stats *stats, bool minor)
{ gc_stat *this = &stats->last[stats->last_index];
  double cpu = ThreadCPUTime(CPU_USER);

  this->global_after  = usedStack(global);
  this->trail_after   = usedStack(trail);
  this->gc_time       = cpu - stats->thread_cpu;
  stats->thread_cpu   = cpu;
  stats->last_index   = STAT_NEXT_INDEX(stats->last_index);

  LD->stacks.global.gced_size = this->global_after;
  LD->stacks.trail.gced_size  = this->trail_after;

  stats->totals.global_gained += this->global_before - this->global_after;
  stats->totals.trail_gained  += this->trail_before  - this->trail_after;
  stats->totals.time	      += this->gc_time;
  stats->totals.collections++;
  if ( minor )
    stats->totals.minor_collections++;

  if ( gc_percentage(this) > 0.2 )
    PL_raise(SIG_TUNE_GC);

  return this;
}

gc_stat *
last_gc_stats(gc_stats *stats)
{ return &stats->last[STAT_PREV_INDEX(stats->last_index)];
}

/** '$gc_statistics'(-Stats)
 *
 * Stats = gc_stats(Recent, Aggregated, LastPrec, Last3, Last9)
 */

static double
gc_avg(gc_stats *stats)
{ int i;
  double d = 0.0;

  for(i=0; i<GC_STAT_WINDOW_SIZE; i++)
  { d += gc_percentage(&stats->aggr[i]);
  }

  d /= (double)GC_STAT_WINDOW_SIZE;
  return d;
}

#define unify_gc_reason(t, stat) LDFUNC(unify_gc_reason, t, stat)
static bool
unify_gc_reason(DECL_LD term_t t, gc_stat *stat)
{ int go = (stat->reason>> 0)&0xff;
  int gr = (stat->reason>> 8)&0xff;
  int to = (stat->reason>>16)&0xff;
  int tr = (stat->reason>>24)&0xff;
  int ex = (stat->reason>>32)&0xff;
  int ur = (stat->reason>>36)&0xff;

  return PL_unify_term(t, PL_FUNCTOR, FUNCTOR_gc6,
			    PL_INT, go,
			    PL_INT, gr,
			    PL_INT, to,
			    PL_INT, tr,
			    PL_INT, ex,
			    PL_INT, ur);
}


#define unify_gc_stats(t, stats, index) LDFUNC(unify_gc_stats, t, stats, index)
static bool
unify_gc_stats(DECL_LD term_t t, gc_stat *stats, int index)
{ term_t tail = PL_copy_term_ref(t);
  term_t head = PL_new_term_ref();
  term_t rt   = PL_new_term_ref();
  int i;

  for(i=0; i<GC_STAT_WINDOW_SIZE; i++)
  { gc_stat *this;

    index = STAT_PREV_INDEX(index);
    this = &stats[index];

    if ( this->global_before )
    { if ( !PL_unify_list(tail, head, tail) ||
	   !PL_put_variable(rt) ||
	   !unify_gc_reason(rt, this) ||
	   !PL_unify_term(head,
			  PL_FUNCTOR, FUNCTOR_gc_stats8,
			    PL_TERM,   rt,
			    PL_INTPTR, this->global_before,
			    PL_INTPTR, this->global_after,
			    PL_INTPTR, this->trail_before,
			    PL_INTPTR, this->trail_after,
			    PL_INTPTR, this->local,
			    PL_FLOAT,  this->gc_time,
			    PL_FLOAT,  gc_percentage(this)) )
	return false;
    }
  }

  return PL_unify_nil(tail);
}


static
PRED_IMPL("$gc_statistics", 5, gc_statistics, 0)
{ PRED_LD
  gc_stats *stats = &LD->gc.stats;
  gc_stat  *last  = last_gc_stats(stats);
  gc_stat  *aggr  = &stats->aggr[STAT_PREV_INDEX(stats->aggr_index)];

  return ( unify_gc_stats(A1, stats->last, stats->last_index) &&
	   unify_gc_stats(A2, stats->aggr, stats->aggr_index) &&
	   PL_unify_float(A3, gc_percentage(last)) &&
	   PL_unify_float(A4, gc_percentage(aggr)) &&
	   PL_unify_float(A5, gc_avg(stats))
	 );
}


		/********************************
		*          UTILITIES            *
		*********************************/

QueryFrame
queryOfFrame(LocalFrame fr)
{ QueryFrame qf;

  assert(!fr->parent);

  qf = (QueryFrame)((char*)fr - offsetof(struct queryFrame, top_frame));
  assert(qf->magic == QID_MAGIC);

  return qf;
}


/* isGlobalRef(w) is true if w points into the part of the global stack
   that is being collected.  During a minor GC, this excludes the old
   generation below LD->gc.young_base.
*/

#define isGlobalRef(w) LDFUNC(isGlobalRef, w)
static inline bool
isGlobalRef(DECL_LD word w)
{ return isGlobalPtr(w) && valPtr(w) >= LD->gc.young_base;
}

#define isOldCell(p) LDFUNC(isOldCell, p)
static inline bool
isOldCell(DECL_LD Word p)
{ return p < LD->gc.young_base && onGlobalArea(p);
}


static inline size_t
offset_word(word m)
{ size_t offset;

  if ( unlikely(isIndirectHdr(m)) )
  {
#if SIZEOF_VOIDP < SIZEOF_WORD && O_DEBUG
    assert(wsizeofInd(m) + 1 < SIZE_MAX);
#endif
    offset = (size_t)wsizeofInd(m) + 1;
  } else
    offset = 0;

  return offset;
}


static inline size_t
offset_cell(Word p)
{ return offset_word(*p);
}


#define makePtr(ptr, tag) LDFUNC(makePtr, ptr, tag)
static inline word
makePtr(DECL_LD Word ptr, int tag)
{ int stg;

  if ( onGlobalArea(ptr) )
    stg = STG_GLOBAL;
  else if ( onStackArea(local, ptr) )
    stg = STG_LOCAL;
  else
  { assert(onTrailArea(ptr));
    stg = STG_TRAIL;
  }

  return consPtr(ptr, tag|stg);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Clear the mask (FR_MARKED or FR_MARKED_PRED) flags left after traversing
all reachable frames.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#if USE_LD_MACROS
#define unmark_environments(fr, mask) LDFUNC(unmark_environments, fr, mask)
#define unmark_choicepoints(ch, mask) LDFUNC(unmark_choicepoints, ch, mask)
#endif

static QueryFrame
unmark_environments(DECL_LD LocalFrame fr, uintptr_t mask)
{ if ( fr == NULL )
    return NULL;

  for(;;)
  { if ( isoff(fr, mask) )
      return NULL;
    clear(fr, mask);
    LD->gc._local_frames--;

    if ( fr->parent )
      fr = fr->parent;
    else				/* Prolog --> C --> Prolog calls */
      return queryOfFrame(fr);
  }
}


static void
unmark_choicepoints(DECL_LD Choice ch, uintptr_t mask)
{ for( ; ch; ch = ch->parent )
  { LD->gc._choice_count--;
    unmark_environments(ch->frame, mask);
  }
}


void
unmark_stacks(DECL_LD LocalFrame fr, Choice ch,
	      uintptr_t mask)
{ QueryFrame qf;

  while(fr)
  { qf = unmark_environments(fr, mask);
    assert(qf->magic == QID_MAGIC);
    unmark_choicepoints(ch, mask);
    if ( qf->parent )
    { QueryFrame pqf = qf->parent;

      if ( !(fr = pqf->registers.fr) )
	fr = qf->saved_environment;
      ch = qf->saved_bfr;
    } else
      break;
  }
}


		/********************************
		*            MARKING            *
		*********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
void mark_variable(start)
     Word start;

After the marking phase has been completed, the following statements are
supposed to hold:

    - All non-garbage cells on the local- and global stack are
      marked.
    - `total_marked' equals the size of the global stack AFTER
      compacting (e.i. the amount of non-garbage) in words.
    - `needs_relocation' holds the total number of references from the
      argument- and local variable fields of the local stack and the
      internal global stack references that need be relocated. This
      number is only used for consistency checking with the relocation
      statistic obtained during the compacting phase.

The marking algorithm forms a two-state machine. While going deeper into
the reference tree, the pointers are reversed  and the FIRST_MASK is set
to indicate the choice points created by   complex terms with arity > 1.
Also the actual mark bit is set on the   cells. If a leaf is reached the
process reverses, restoring the  old  pointers.   If  a  `first' mark is
reached we are either finished, or have reached a choice point, in which
case  the  alternative  is  the  cell   above  (structures  are  handled
last-argument-first).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define FORWARD		goto forward
#define BACKWARD	goto backward

static void
mark_variable(DECL_LD Word start)
{ Word current;				/* current cell examined */
  word val;				/* old value of current cell */
  Word next;				/* cell to be examined */
  Word yb = LD->gc.young_base;		/* Do not enter below */

  DEBUG(MSG_GC_MARK_VAR,
	char b[64];
	Sdprintf("marking %p (=%s)\n", start, print_val(*start, b)));

  if ( start < yb )			/* old generation */
    return;
  if ( is_marked(start) )
    sysError("Attempt to mark twice");

  if ( onStackArea(local, start) )
  { markLocal(start);
    total_marked--;			/* do not count local stack cell */
  }
  current = start;
  set_first(current);
  val = get_value(current);
  FORWARD;

forward:				/* Go into the tree */
  if ( is_marked(current) )		/* have been here */
    BACKWARD;
  domark(current);

  switch(tag(val))
  { case TAG_REFERENCE:
    { next = unRef(val);		/* address pointing to */
      DEBUG(CHK_SECURE, assert(onStack(global, next)));
      if ( next < yb )
	BACKWARD;
      needsRelocation(current);
      if ( is_first(next) )		/* ref to choice point. we will */
	BACKWARD;			/* get there some day anyway */
      val  = get_value(next);		/* invariant */
      set_value(next, makeRefLG(current));/* create backwards pointer */
      DEBUG(MSG_GC_MARK_VAR_WALK,
	    Sdprintf("Marking REF from %p to %p\n", current, next));
      current = next;			/* invariant */
      FORWARD;
    }
#ifdef O_ATTVAR
    case TAG_ATTVAR:
    { DEBUG(CHK_SECURE, assert(isGlobalPtr(val)));
      next = valPtr(val);
      DEBUG(CHK_SECURE, assert(onStack(global, next)));
      if ( next < yb )
	BACKWARD;
      needsRelocation(current);
      if ( is_marked(next) )
	BACKWARD;			/* term has already been marked */
      val  = get_value(next);		/* invariant */
					/* backwards pointer */
      set_value(next, makePtr(current, TAG_ATTVAR));
      DEBUG(MSG_GC_MARK_VAR_WALK,
	    Sdprintf("Marking ATTVAR from %p to %p\n", current, next));
      current = next;			/* invariant */
      FORWARD;
    }
#endif
    case TAG_COMPOUND:
    { size_t args;

      DEBUG(CHK_SECURE, assert(isGlobalPtr(val)));
      next = valPtr(val);
      DEBUG(CHK_SECURE, assert(onStack(global, next)));
      if ( next < yb )
	BACKWARD;
      needsRelocation(current);
      if ( is_marked(next) )
	BACKWARD;			/* term has already been marked */
      args = arityFunctor(((Functor)next)->definition);
      DEBUG(MSG_GC_MARK_VAR_WALK,
	    Sdprintf("Marking TERM %s/%d at %p\n",
		     stringAtom(nameFunctor(((Functor)next)->definition)),
		     args, next));
      domark(next);
      if ( args == 0 )
	BACKWARD;
      for( next += 2; args > 1; args--, next++ )
      { DEBUG(CHK_SECURE, assert(!is_first(next)));
	set_first(next);
      }
      next--;				/* last cell of term */
      val = get_value(next);		/* invariant */
					/* backwards pointer (NO ref!) */
      set_value(next, makePtr(current, TAG_COMPOUND));
      current = next;
      FORWARD;
    }
    case TAG_INTEGER:
      if ( isInlineInt(val) )
	BACKWARD;
    case TAG_STRING:
    case TAG_FLOAT:			/* indirects */
    { next = valPtr(val);

      DEBUG(CHK_SECURE, assert(isGlobalPtr(val)));
      DEBUG(CHK_SECURE, assert(onStack(global, next)));
      if ( next < yb )
	BACKWARD;
      needsRelocation(current);
      if ( is_marked(next) )		/* can be referenced from multiple */
	BACKWARD;			/* places */
      domark(next);
      DEBUG(MSG_GC_MARK_VAR_WALK,
	    Sdprintf("Marked indirect data type, size = %ld\n",
		     offset_cell(next) + 1));
      total_marked += offset_cell(next);
    }
  }
  BACKWARD;

backward:				/* reversing backwards */
  while( !is_first(current) )
  { word w = get_value(current);
    int t = (int)tag(w);

    assert(onStack(global, current));

    next = valPtr(w);
    set_value(current, val);
    switch(t)
    { case TAG_REFERENCE:
	val = makeRefLG(current);
	break;
      case TAG_COMPOUND:
	val = makePtr(current-1, t);
	break;
      case TAG_ATTVAR:
	val = makePtr(current, t);
	break;
      default:
	assert(0);
    }
    current= next;
  }

  clear_first(current);
  if ( current == start )
    return;

  DEBUG(CHK_SECURE, assert(onStack(global, current)));
  { word tmp;

    tmp = get_value(current);
    set_value(current, val);		/* restore old value */
    current--;
    val = get_value(current);		/* invariant */
    set_value(current, tmp);
    FORWARD;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
References from foreign code.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
mark_term_refs()
{ GET_LD
  FliFrame fr = fli_context;
#if O_DEBUG
  long gmarked = 0;
  long lmarked = 0;
#endif

  DEBUG(MSG_GC_MARK_TERMREF, Sdprintf("Marking term references ...\n"));

  for( ; fr; fr = fr->parent )
  { Word sp = refFliP(fr, 0);
    size_t n = fr->size;

    DEBUG(MSG_GC_MARK_TERMREF,
	  Sdprintf("Marking foreign frame %ld (size=%d)\n",
		   (Word)fr-(Word)lBase, n));

    FLI_ASSERT_VALID(fr);
    for( ; n-- > 0; sp++ )
    { if ( !is_marked(sp) )
      { if ( isGlobalRef(*sp) )
	{ DEBUG(MSG_GC_MARK_TERMREF, gmarked++);
	  mark_variable(sp);
	} else
	{ DEBUG(MSG_GC_MARK_TERMREF, lmarked++);
	  mark_local_variable(sp);
	}
      }
    }

    DEBUG(CHK_SECURE, check_marked("After marking foreign frame"));
  }

  DEBUG(MSG_GC_MARK_TERMREF,
	Sdprintf("Marked %ld global and %ld local term references\n",
		 gmarked, lmarked));
}


#define save_grefs(_) LDFUNC(save_grefs, _)
static void
save_grefs(DECL_LD)
{
#ifdef O_ATTVAR
  if ( LD->attvar.attvars )
  { *valTermRef(LD->attvar.gc_attvars) = makeRefG(LD->attvar.attvars);
  }
#endif
}

#define restore_grefs(_) LDFUNC(restore_grefs, _)
static void
restore_grefs(DECL_LD)
{
#ifdef O_ATTVAR
  if ( LD->attvar.attvars )
  { LD->attvar.attvars = unRef(*valTermRef(LD->attvar.gc_attvars));
    setVar(*valTermRef(LD->attvar.gc_attvars));
  }
#endif
}


#ifdef O_GVAR

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Dealing  with  nb_setval/2  and nb_getval/2  non-backtrackable  global
variables  as defined  in pl-gvar.c.   We  cannot mark  and sweep  the
hash-table itself  as the  reversed pointers cannot  address arbitrary
addresses  returned  by  allocHeapOrHalt().   Therefore  we  turn  all
references to  the global stack  into term-references and rely  on the
available mark-and-sweep for foreign references.

If none  of the global  variable refers to  the global stack  we could
`unfreeze' the global  stack, except we may have  used nb_setarg/3. We
could enhance  on this by introducing  a `melt-bar' set to  the lowest
location which  we assigned using nb_setarg/3.   If backtracking takes
us  before that  point we  safely know  there are  no terms  left with
nb_setarg/3  assignments.  As  the  merged  backtrackable global  vars
implementation also  causes freezing  of the  stacks, it  is uncertain
whether there is much to gain with this approach.

We save the `frozen_bar` in a gc_wordptr that os allocated on top of
the local stack.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static fid_t
gvars_to_term_refs(gc_wordptr **saved_bar_at)
{ GET_LD
  fid_t fid = PL_open_foreign_frame();

  if ( LD->gvar.nb_vars && LD->gvar.grefs > 0 )
  { TableEnum e = newTableEnum(LD->gvar.nb_vars);
    int found = 0;
    table_value_t v;

    while( advanceTableEnum(e, NULL, &v) )
    { word w = (word)v;

      if ( isGlobalPtr(w) )
      { found++;
	if ( isGlobalRef(w) )		/* minor GC: only the young ones */
	{ term_t t = PL_new_term_ref_noshift();

	  assert(t);
	  *valTermRef(t) = w;
	}
      }
    }

    freeTableEnum(e);
    assert(LD->gvar.grefs == found);

    DEBUG(MSG_GC_MARK_GVAR,
	  Sdprintf("Found %d global vars on global stack. "
		   "stored in frame %p\n", found, fli_context));
    (void)found;
  }

  if ( LD->frozen_bar )
  { gc_wordptr *sb;

    assert((gc_wordptr*)lTop + 1 <= (gc_wordptr*)lMax);
    sb = (gc_wordptr*)lTop;
    lTop = (LocalFrame)(sb+1);
    (*sb).as_ptr = LD->frozen_bar;
    *saved_bar_at = sb;
  } else
  { *saved_bar_at = NULL;
  }

  return fid;
}


static void
term_refs_to_gvars(fid_t fid, gc_wordptr *saved_bar_at)
{ GET_LD

  if ( saved_bar_at )
  { assert((void *)(saved_bar_at+1) == (void*)lTop);
    lTop = (LocalFrame) saved_bar_at;
  }

  if ( LD->gvar.grefs > 0 )
  { FliFrame fr = (FliFrame) valTermRef(fid);
    Word fp = (Word)(fr+1);
    TableEnum e = newTableEnum(LD->gvar.nb_vars);
    table_key_t name;
    table_value_t tv;
    int found = 0;

    while( advanceTableEnum(e, &name, &tv) )
    { word p = (word)tv;
      if ( isGlobalRef(p) )
      { p = *fp++;
	updateHTable(e->table, name, (table_value_t)p);
	found++;
      }
    }
    assert(found == fr->size);
    (void)found;

    freeTableEnum(e);
  }

  PL_close_foreign_frame(fid);
}

/* restore_frozen_bar() restores LD->frozen_bar from the relocated copy
   that gvars_to_term_refs() saved.  This must be done before closing
   any foreign frame: DiscardMark() raises LD->mark_bar to
   LD->frozen_bar, and the old value may be above the compacted gTop.
*/

static void
restore_frozen_bar(gc_wordptr *saved_bar_at)
{ GET_LD

  if ( saved_bar_at )
  { LD->frozen_bar = valPtr((*saved_bar_at).as_word);
    assert(onStack(global, LD->frozen_bar) || LD->frozen_bar == gTop);
  }
}

#else /*O_GVAR*/

#define gvars_to_term_refs() 0
#define term_refs_to_gvars(f) (void)0
#define restore_frozen_bar(sb) (void)0

#endif /*O_GVAR*/

#define UWRITE 0x1
#define LARGP  0x2

static fid_t
argument_stack_to_term_refs(vm_state *state)
{ state->global_argp = false;
  if ( state->save_argp )
  { GET_LD
    fid_t fid = PL_open_foreign_frame();
    Word *ap;

    pushArgumentStack(LD->query->registers.argp);
    assert(LARGP != TAG_ATTVAR && LARGP != TAG_REFERENCE);

    state->uwrite_count = 0;
    for(ap=aBase; ap<aTop; ap++)
    { Word adr = *ap;

      if ( onGlobal(adr) )
      { term_t t = PL_new_term_ref_noshift();

	state->global_argp = true;

	if ( (uintptr_t)adr & UWRITE )
	{ adr = (Word)((uintptr_t)adr & ~UWRITE);
	  *valTermRef(t) = consAttVar(adr);
	  state->uwrite_count++;
	} else
	{ *valTermRef(t) = makeRefG(adr);
	}
	DEBUG(CHK_SECURE, checkData(adr));
      } else
      { assert(adr >= (Word)lBase);
	*ap = (Word)((uintptr_t)adr | LARGP);
      }
    }

    return fid;
  }

  return 0;
}


static void
term_refs_to_argument_stack(vm_state *state, fid_t fid)
{ if ( fid )
  { GET_LD
    FliFrame fr = (FliFrame) valTermRef(fid);
    Word fp = (Word)(fr+1);
    Word *ap;
    int uwc = 0;

    for(ap=aBase; ap<aTop; ap++)
    { Word adr = *ap;

      if ( (uintptr_t)adr & LARGP )
      { *ap = (Word)((uintptr_t)adr & ~LARGP);
      } else
      { word w = *fp++;
	uintptr_t mask = (tag(w) == TAG_ATTVAR ? UWRITE : 0);

	if ( mask )
	  uwc++;
	*ap = (Word)((uintptr_t)valPtr(w)|mask);
      }
    }
    assert(fp == (Word)(fr+1) + fr->size);
    assert(uwc == state->uwrite_count);
    (void)uwc;

    DEBUG(CHK_SECURE,
	  { if ( onStackArea(local, LD->query->registers.argp) )
	      assert(LD->query->registers.argp == aTop[-1]);
	  });

    LD->query->registers.argp = *--aTop;
    PL_close_foreign_frame(fid);
  }
}


#ifdef O_CALL_RESIDUE
#define count_need_protection_attvars(_) LDFUNC(count_need_protection_attvars, _)
static size_t
count_need_protection_attvars(DECL_LD)
{ Word p, next;
  size_t attvars = 0;

  for(p=LD->attvar.attvars; p; p = next)
  { Word avp = p+1;

    next = isRef(*p) ? unRef(*p) : NULL;
    if ( isAttVar(*avp) )
      attvars++;
  }

  return attvars;
}

#define link_attvars(_) LDFUNC(link_attvars, _)
static fid_t
link_attvars(DECL_LD)
{ if ( LD->attvar.call_residue_vars_count &&
       LD->attvar.attvars )
  { fid_t fid = PL_open_foreign_frame();
    Word p, next;

    for(p=LD->attvar.attvars; p; p = next)
    { Word avp = p+1;

      next = isRef(*p) ? unRef(*p) : NULL;
      if ( isAttVar(*avp) )
      { term_t t = PL_new_term_ref_noshift();

	assert(t);
	*valTermRef(t) = makeRefG(avp);
      }
    }

    return fid;
  } else
    return 0;
}

#define restore_attvars(attvars) LDFUNC(restore_attvars, attvars)
static void
restore_attvars(DECL_LD fid_t attvars)
{ if ( attvars )
    PL_close_foreign_frame(attvars);
}


#endif /*O_CALL_RESIDUE*/


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
clearUninitialisedVarsFrame(LocalFrame fr, Code PC);

Assuming the clause associated will resume   execution  at PC, determine
the variables that are not yet initialised and set them to be variables.
This  avoids  the  garbage  collector    considering  the  uninitialised
variables.

[Q] wouldn't it be better to track  the variables that *are* initialised
and consider the others to be not?  Might   take more time, but might be
more reliable and simpler.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* A clause compiled with CL_ARGS_REUSED stores variables in argument
   slots.  Until such a variable is initialised, its slot holds the
   argument.  We must not reset it.
*/

static inline void
clearVarSlot(LocalFrame fr, code var)
{ Word p = varFrameP(fr, var);

  if ( p >= argFrameP(fr, fr->predicate->functor->arity) )
    setVar(*p);
}

/* clearSaveSlotsFrame() resets the slots a clause reserves for saving
   the arguments it reuses (see saveArgsFrame()) if fr did not save
   them.  No instruction initialises these slots.
*/

static void
clearSaveSlotsFrame(LocalFrame fr)
{ if ( isoff(fr, FR_ARGS_SAVED) && fr->clause &&
       isoff(fr->predicate, P_FOREIGN) )
  { size_t saved = POPCOUNT64(reusedArgsClause(fr->clause->value.clause));
    Word sp = argFrameP(fr, fr->predicate->functor->arity);

    for( ; saved-- > 0; sp++ )
      setVar(*sp);
  }
}

void
clearUninitialisedVarsFrame(LocalFrame fr, Code PC)
{ if ( PC != NULL )
  { code c;

    clearSaveSlotsFrame(fr);

    for( ; ; PC = stepPC(PC))
    { c = fetchop(PC);

    again:
      switch( c )
      { case I_EXIT:			/* terminate code list */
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
	case I_FACTS:
	case I_FACTS_REDO:
	  return;

	case C_JMP:			/* jumps */
	case L_NOLCO:
	  PC += (int)PC[1]+2;
	  c = fetchop(PC);
	  goto again;

	case H_FIRSTVAR:		/* Firstvar assignments */
	case B_FIRSTVAR:
	case B_ARGFIRSTVAR:
	case A_FIRSTVAR_IS:
	case B_UNIFY_FIRSTVAR:
	case C_VAR:
	  clearVarSlot(fr, PC[1]);
	  break;
       case C_VAR_N:
       { size_t var = PC[1];
	 size_t count = PC[2];

	 while(count--)
	 { clearVarSlot(fr, var);
	   var++;
	 }
	 break;
       }
       case H_LIST_FF:
       case B_UNIFY_FF:
	  clearVarSlot(fr, PC[1]);
	  clearVarSlot(fr, PC[2]);
	  break;
       case B_UNIFY_FV:
       case B_UNIFY_VF:
       case B_UNIFY_FC:
       case A_ADD_FC:
	 clearVarSlot(fr, PC[1]);
	 break;
       case B_ARG_CF:
       case B_ARG_VF:
	 clearVarSlot(fr, PC[3]);
	 break;
       case B_MEMBER:
	 clearVarSlot(fr, PC[3]);
	 clearVarSlot(fr, PC[4]);
	 break;
      }
    }
  }
}


static inline size_t
slotsInFrame(LocalFrame fr, Code PC)
{ Definition def = fr->predicate;

  if ( !PC || ison(def, P_FOREIGN) || !fr->clause )
    return argSlotsFrame(fr);

  return fr->clause->value.clause->prolog_vars;
}


void
clearLocalVariablesFrame(LocalFrame fr)
{ if ( fr->clause && isoff(fr->predicate, P_FOREIGN) )
  { Definition def = fr->predicate;
    size_t i     = argSlotsFrame(fr);
    size_t slots = fr->clause->value.clause->prolog_vars;
    (void)def;
    Word sp = argFrameP(fr, i);

    for( ; i<slots; i++, sp++)
      setVar(*sp);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
If multiple TrailAssignment() calls happen on  the same address within a
choicepoint we only need to keep the  first. Therefore we scan the trail
for this choicepoint from the mark to the  top and mark (using the FIRST
mark) the (global stack) addresses trailed. If we find one marked we can
delete the trail entry. To  avoid  a   second  scan  we store the marked
addresses on the argument stack.

Note that this additional scan of a section   of the trail stack is only
required if there are  at  least   two  trailed  assignments  within the
trail-ranged described by the choicepoint.

As far as I can  see  the  only   first-marks  in  use  at this time are
references to the trail-stack and we use   the first marks on the global
stack.

Older versions used the argument stack. We   now use the segmented cycle
stack to avoid allocation issues on the argument stack.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#if O_DESTRUCTIVE_ASSIGNMENT
#define push_marked(p) LDFUNC(push_marked, p)
static inline void
push_marked(DECL_LD Word p)
{ if ( !pushSegStack(&LD->cycle.vstack, p, Word) )
    outOfCore();
}


#define popall_marked(_) LDFUNC(popall_marked, _)
static void
popall_marked(DECL_LD)
{ Word p;

  while( popSegStack(&LD->cycle.vstack, &p, Word) )
  { clear_first(p);
  }
}


#define mergeTrailedAssignments(top, mark, assignments) \
	LDFUNC(mergeTrailedAssignments, top, mark, assignments)

static void
mergeTrailedAssignments(DECL_LD TrailEntry top, TrailEntry mark,
			int assignments)
{ TrailEntry te;
  LD->cycle.vstack.unit_size = sizeof(Word);

  DEBUG(MSG_GC_ASSIGNMENTS,
	Sdprintf("Scanning %d trailed assignments in %zd..%zd\n",
		 assignments, mark-tBase, top-tBase));

  for(te=mark; te <= top; te++)
  { Word p = valPtr(te->as_word);

    if ( ttag(te[1].as_word) == TAG_TRAILVAL )
    { assignments--;
      if ( p == gBase )			/* undo/1 list: see (***) */
	continue;
      if ( is_first(p) )
      {	DEBUG(MSG_GC_ASSIGNMENTS_MERGE,
	      { char vname[32];
		Sdprintf("Delete duplicate trailed assignment at %s\n",
			 var_name_ptr(p, vname));
	      });
	te->as_word = 0;
	te[1].as_word = 0;
	trailcells_deleted += 2;
      } else
      { set_first(p);
	push_marked(p);
      }
    } else if ( p && is_first(p) )
    { te->as_word = 0;
      trailcells_deleted++;
    }
  }

  popall_marked();
  assert(assignments == 0);
}
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Mark the choicepoints. This function walks   along the environments that
can be reached from  the  choice-points.   In  addition,  it deletes all
trail-references  that  will   be   overruled    by   the   choice-point
stack-reference anyway.

When using setarg/3 (O_DESTRUCTIVE_ASSIGNMENT),  destructive assignments
are stored on the trail-stack as  two   entries.  The first entry is the
normal trail-pointer, while the  second   is  flagged  with TAG_TRAILVAL
(0x1). When undoing, the tail is scanned backwards and if a tagged value
is encountered, this value is restored  at   the  location  of the first
trail-cell.

If the trail cell  has  become  garbage,   we  can  destroy  both cells,
otherwise we must mark the value.

Early reset of trailed  assignments  is   another  issue.  If  a trailed
location has not yet been  marked  it   can  only  be accessed by frames
*after* the undo to this choicepoint took   place.  Hence, we can do the
undo now and remove  the  cell   from  the  trailcell, saving trailstack
space. For a trailed assignment this means   we should restore the value
with the trailed value. Note however that  the trailed value has already
been marked. We however can remove  this   mark  as it will be re-marked
should it be accessible and otherwise it really is garbage.

(*) When running under  call_residue_vars/2,   attributed  variables are
protected against GC so we  can  report   them.  There  is  also a false
possitive scenario though. If the attvar is  subject to _early reset_ it
becomes an unbound attvar again  and  is   reported.  If  we  are inside
call_residue_vars/2 we reset the location  to ATOM_garbage_collected and
keep the trail entry. See test `call_residue_vars:early_reset`:

(**) This case deals  with  a   registered  attributed  variable  (under
call_residue_vars/2) that is marked. If we  remove this trail entry, the
attvar is not reset to a normal var.   Normally  that is not an issue as
the global stack is truncated to before   the mark (gKeep), but this may
not be the case if a later stack  freeze   is  in  effect at the time of
backtracking.

(***) The first cell of the global stack holds the undo/1 goal list.
Undoing each trailed assignment to it schedules the goal at its head (see
__do_undo() in pl-wam.c), so mergeTrailedAssignments() must keep every
assignment to this cell, not only the oldest.
- - -- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define early_reset_vars(m, top, te) \
	LDFUNC(early_reset_vars, m, top, te)

static TrailEntry
early_reset_vars(DECL_LD mark *m, Word top, TrailEntry te)
{ TrailEntry tm = m->trailtop.as_ptr;
  TrailEntry te0 = te;
  int assignments = 0;
  Word gKeep = (LD->frozen_bar > m->globaltop.as_ptr ? LD->frozen_bar
						     : m->globaltop.as_ptr);

  for( ; te >= tm; te-- )		/* early reset of vars */
  {
#if O_DESTRUCTIVE_ASSIGNMENT
    if ( ttag(te->as_word) == TAG_TRAILVAL )
    { Word tard = valPtr(te[-1].as_word);
      Word gp = valPtr(te->as_word);

      if ( tard >= top || (tard >= gKeep && tard < gMax) )
      { te->as_word = 0;
	te--;
	te->as_word = 0;
	trailcells_deleted += 2;
      } else if ( is_marked(tard) || isOldCell(tard) )
      {
      keep:
	assert(onGlobal(gp));
	assert(!is_first(gp));
	if ( !is_marked(gp) && !isOldCell(gp) )
	{ DEBUG(MSG_GC_ASSIGNMENTS_MARK,
		char b1[64]; char b2[64]; char b3[64];
		Sdprintf("Marking assignment at %s (%s --> %s)\n",
			 print_addr(tard, b1),
			 print_val(*gp, b2),
			 print_val(*tard, b3)));

	  mark_variable(gp);
	  assert(is_marked(gp));
	}

	assignments++;
	te--;
      } else
      { DEBUG(MSG_GC_RESET,
	      char b1[64]; char b2[64]; char b3[64];
	      Sdprintf("Early reset of assignment at %s (%s --> %s)\n",
		       print_addr(tard, b1),
		       print_val(*tard, b2),
		       print_val(*gp, b3)));

	if ( unlikely(isAttVar(*gp) &&
		      LD->attvar.call_residue_vars_count &&
		      LD->attvar.attvars) )
	{ *tard = ATOM_garbage_collected;	/* see (*) */
	  domark(tard);
	  goto keep;
	} else
	{ assert(onGlobal(gp));
	  *tard = *gp;
	  clear_marked(tard);

	  te->as_word = 0;
	  te--;
	  te->as_word = 0;
	  trailcells_deleted += 2;
	}
      }
    } else
#endif
    { Word tard = valPtr(te->as_word);

      if ( tard >= top )		/* above local stack */
      { DEBUG(CHK_SECURE, assert(ttag(te[1].as_word) != TAG_TRAILVAL));
	te->as_word = 0;
	trailcells_deleted++;
      } else if ( tard > gKeep && tard < gMax )
      { if ( LD->attvar.attvars &&	/* see (**) */
	     (is_marked(tard) || isOldCell(tard)) && isRef(*tard) &&
	     te-1 >= tm && ttag(te[-1].as_word) != TAG_TRAILVAL )
	{ Word tard2 = valPtr(te[-1].as_word);

	  if ( (is_marked(tard2) || isOldCell(tard2)) && isAttVar(*tard2) )
	  { te--;
	    DEBUG(MSG_GC_RESET,
		  Sdprintf("Keep trail for attvar _%lld\n",
			   (int64_t)(tard2-gBase)*2));
	    continue;
	  }
	}
	te->as_word = 0;
	trailcells_deleted++;
      } else if ( !is_marked(tard) && !isOldCell(tard) )
      { DEBUG(MSG_GC_RESET,
	      char b1[64]; char b2[64];
	      Sdprintf("Early reset at %s (%s)\n",
		       var_name_ptr(tard, b1), print_val(*tard, b2)));
	setVar(*tard);
	te->as_word = 0;
	trailcells_deleted++;
      }
    }
  }

#if O_DESTRUCTIVE_ASSIGNMENT
  if ( assignments >= 1 )
    mergeTrailedAssignments(te0, tm, assignments);
#endif

  return te;
}


#define mark_foreign_frame(fr, te) LDFUNC(mark_foreign_frame, fr, te)
static TrailEntry
mark_foreign_frame(DECL_LD FliFrame fr, TrailEntry te)
{ FLI_ASSERT_VALID(fr);

  if ( isRealMark(fr->mark) )
  { te = early_reset_vars(&fr->mark, (Word)fr, te);

    DEBUG(MSG_GC_MARK_FOREIGN, Sdprintf("Marking foreign frame %p\n", fr));
    fr->mark.trailtop.as_word = ptr2word(fr->mark.trailtop.as_ptr);
    needsRelocation(&fr->mark.trailtop.as_word);
    check_relocation(&fr->mark.trailtop.as_word);
    DEBUG(CHK_SECURE, assert(isRealMark(fr->mark)));
    alien_into_relocation_chain(&fr->mark.trailtop.as_word,
				STG_TRAIL, STG_LOCAL);

  }

  return te;
}


#define MARK_ALT_CLAUSES 1		/* also walk and mark alternate clauses */

		 /*******************************
		 *	     MARK STACKS	*
		 *******************************/

typedef struct mark_state
{ vm_state     *vm_state;		/* Virtual machine locations */
  FliFrame	flictx;			/* foreign context for early reset */
  TrailEntry	reset_entry;		/* Walk trail stack for early reset */
} mark_state;


typedef struct walk_state
{ LocalFrame frame;			/* processing node */
  int flags;				/* general flags */
  Code c0;				/* start of code list */
  Word envtop;				/* just above environment */
  size_t unmarked;			/* left when marking alt clauses */
  bit_vector *active;			/* When marking active */
  bit_vector *clear;			/* When marking active */
#ifdef MARK_ALT_CLAUSES
  Word ARGP;				/* head unify instructions */
  int  adepth;				/* ARGP nesting */
#endif
} walk_state;

#define GCM_CLEAR	0x1		/* Clear uninitialised data */
#define GCM_ALTCLAUSE	0x2		/* Marking alternative clauses */
#define GCM_ACTIVE	0x4		/* Mark active environment */
#define GCM_CHOICE	0x8		/* Mark active choicepoints */

#define NO_ADEPTH 1234567

#if USE_LD_MACROS
#define	early_reset_choicepoint(state, ch)	LDFUNC(early_reset_choicepoint, state, ch)
#define	mark_alt_clauses(fr, cref)		LDFUNC(mark_alt_clauses, fr, cref)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static void	early_reset_choicepoint(mark_state *state, Choice ch);
static void	mark_alt_clauses(LocalFrame fr, ClauseRef cref);

#undef LDFUNC_DECLARATIONS


		 /*******************************
		 *	     STATISTICS		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
NOTE: Compile with  -DGC_COUNTING  to   get  gc_statistics/1  as defined
below. This predicate is NOT THREAD-SAFE!!!
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef GC_COUNTING
typedef struct life_count
{ int64_t	marked_envs;		/* environments marked */
  int64_t	marked_cont;		/* continuations followed */
  int64_t	c_scanned;		/* Scanned clauses */
  int64_t	vm_scanned;		/* #VM codes scanned */
} life_count;

static life_count counts;
#define COUNT(f) counts.f++

static
PRED_IMPL("gc_counts", 1, gc_counts, 0)
{ bool rc = PL_unify_term(A1,
			  PL_FUNCTOR_CHARS, "gc", 4,
			    PL_INT64, counts.marked_envs,
			    PL_INT64, counts.marked_cont,
			    PL_INT64, counts.c_scanned,
			    PL_INT64, counts.vm_scanned);

  memset(&counts, 0, sizeof(counts));

  return rc;
}

#else
#define COUNT(f) ((void)0)
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
mark_local_variable()

As  long as  we  are a  reference  link along  the  local stack,  keep
marking.  Note that reference pointers inside the local stack are used
by protect_var(), as part of call-back based break statements.  Should
we get rid of this feature?
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
mark_local_variable(DECL_LD Word p)
{ while ( unlikely(isLocalRef(*p)) )
  { Word p2;

    p2 = unRef(*p);
    ldomark(p);
    if ( is_marked(p2) )
      return;
    p = p2;
  }

  if ( isGlobalRef(*p) )
    mark_variable(p);
  else
    ldomark(p);
}


#define mark_arguments(fr) LDFUNC(mark_arguments, fr)
static void
mark_arguments(DECL_LD LocalFrame fr)
{ Word sp = argFrameP(fr, 0);
  size_t slots = argSlotsFrame(fr);

  for( ; slots-- > 0; sp++ )
  { if ( !is_marked(sp) )
      mark_local_variable(sp);
  }
}


#define mark_new_arguments(state) LDFUNC(mark_new_arguments, state)
static void
mark_new_arguments(DECL_LD vm_state *state)
{ if ( state->lNext )
  { Word sp = argFrameP(state->lNext, 0);
    int slots = state->new_args;

    DEBUG(MSG_GC_MARK_VAR,
	  Sdprintf("mark_new_arguments(): %d args from %p\n", slots, sp));

    for( ; slots-- > 0; sp++ )
    { DEBUG(CHK_SECURE, assert(*sp != FLI_MAGIC));
      if ( !is_marked(sp) )
	mark_local_variable(sp);
    }
  }
}


#define mark_trie_gen(fr) LDFUNC(mark_trie_gen, fr)
static void
mark_trie_gen(DECL_LD LocalFrame fr)
{ Word   sp = argFrameP(fr, 0);
  Clause cl = fr->clause->value.clause;
  size_t mv = cl->prolog_vars;

  for(; mv-- > 0; sp++)
  { if ( !is_marked(sp) )
      mark_local_variable(sp);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
walk_and_mark(walk_state *state, Code PC, code end, Code until)
    Walk along the byte code starting at PC and continuing until either
    it finds instruction `end' or the `until' address in code.  Returns
    the next instruction to process,

See decompileBody for details on handling the branch instructions.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define mark_frame_var(state, v) LDFUNC(mark_frame_var, state, v)
static inline void
mark_frame_var(DECL_LD walk_state *state, code v)
{ if ( state->active )
  { int i = VARNUM(v);

    DEBUG(MSG_CONTINUE, Sdprintf("Access %d (%scleared)\n",
				 i, true_bit(state->clear, i) ? "" : "not "));
    if ( !true_bit(state->clear, i) )
      set_bit(state->active, i);
  } else
  { Word sp = varFrameP(state->frame, v);

    if ( sp < state->envtop && !is_marked(sp) )
    { mark_local_variable(sp);
      state->unmarked--;
    }
  }
}


static inline void
clear_frame_var(walk_state *state, code var, Code PC)
{ if ( state->clear )
  { int i = VARNUM(var);

    DEBUG(MSG_CONTINUE, Sdprintf("Clear %d\n", i));
    set_bit(state->clear, i);
  } else if ( (state->flags & GCM_CLEAR) )
  { LocalFrame fr = state->frame;

    if ( varFrameP(fr, var) < argFrameP(fr, fr->predicate->functor->arity) )
      return;				/* see clearVarSlot() */
    DEBUG(MSG_GC_CLEAR,
	  Sdprintf("Clear var %d at %d\n",
		   var-VAROFFSET(0), (PC-state->c0)-1));
#ifdef O_DEBUG
    if ( DEBUGGING(CHK_SECURE) )
    { Word vp = varFrameP(fr, var);

      if ( !isVar(*vp & ~MARK_MASK) )
      { Sdprintf("ERROR: [%ld] %s: Wrong clear of var %d, PC=%d\n",
		 levelFrame(fr), predicateName(fr->predicate),
		 var-VAROFFSET(0),
		 (PC-state->c0)-1);
      }
    } else
    { setVar(varFrame(fr, var));
    }
#else
    setVar(varFrame(fr, var));
#endif
  }
}


static inline void
clear_choice_mark(walk_state *state, code slot)
{ if ( (state->flags & GCM_CHOICE) )
  { int i = VARNUM(slot);
    DEBUG(MSG_CONTINUE, Sdprintf("Clear choice %d\n", i));
    set_bit(state->clear, i);
  }
}


static inline void
mark_choice_mark(walk_state *state, code slot)
{ if ( (state->flags & GCM_CHOICE) )
  { int i = VARNUM(slot);

    DEBUG(MSG_CONTINUE,
	  Sdprintf("Found choice %d (%s)\n", i,
		   true_bit(state->clear, i) ? "cleared" : "active"));
    if ( !true_bit(state->clear, i) )
      set_bit(state->active, i);
  }
}


#define mark_argp(state) LDFUNC(mark_argp, state)
static inline void
mark_argp(DECL_LD walk_state *state)
{
#ifdef MARK_ALT_CLAUSES
  if ( !(state->flags & GCM_ACTIVE) && state->adepth == 0 )
  { if ( state->ARGP < state->envtop && !is_marked(state->ARGP) )
    { mark_local_variable(state->ARGP);
      state->unmarked--;
    }
    state->ARGP++;
  }
#endif
}


#define walk_and_mark(state, PC, end) LDFUNC(walk_and_mark, state, PC, end)
static Code
walk_and_mark(DECL_LD walk_state *state, Code PC, code end)
{ code op;

  COUNT(marked_cont);

  for( ; ; PC += (codeTable[op].arguments))
  { op = decode(*PC++);

  again:
    DEBUG(MSG_GC_WALK,
	  Sdprintf("\t%s at %d\n", codeTable[op].name, PC-state->c0-1));
    COUNT(vm_scanned);
    if ( op == end )
    { PC--;
      return PC;
    }

    switch( op )
    {
#if O_DEBUGGER
      case D_BREAK:
	op = decode(replacedBreak(PC-1));
	goto again;
#endif
					/* dynamically sized objects */
      case H_STRING:			/* only skip the size of the */
      case H_MPZ:
      case H_MPQ:
	mark_argp(state);
	/*FALLTHROUGH*/
      case B_STRING:			/* string + header */
      case A_MPZ:
      case B_MPZ:
      case A_MPQ:
      case B_MPQ:
      { word m;
	Word data;
	PC = code_get_indirect(PC, &m, &data);
	DEBUG(0, assert(codeTable[op].arguments == VM_DYNARGC));
	PC -= VM_DYNARGC;		/* compensate for for-step */
	break;
      }

      case I_EXITQUERY:
      case I_EXITFACT:
      case I_FCALLDETVA:
      case I_FEXITDET:
      case I_FEXITNDET:
      case S_TRUSTME:			/* Consider supervisor handling! */
      case S_LIST:
      case S_LIST_FF:
      case S_FACTS:
	return PC-1;
      case I_FREDO:
      case S_FACTS_REDO:
      case I_FACTS:
      case I_FACTS_REDO:
	mark_arguments(state->frame);
	return PC-1;

      case C_JMP:			/* unconditional jump */
	if ( (state->flags & GCM_ALTCLAUSE) )
	  break;
      case L_NOLCO:
	PC += (int)PC[0]+1;
	op = decode(*PC++);
	goto again;
					/* Control-structures */
      case C_OR:
	if ( (state->flags & GCM_ALTCLAUSE) )
	  break;
      { Code alt = PC+PC[0]+1;
	DEBUG(MSG_GC_WALK, Sdprintf("C_OR at %d\n", PC-state->c0-1));
	PC++;				/* skip <n> */
	walk_and_mark(state, PC, C_JMP);
	PC = alt;
	op = decode(*PC++);
	goto again;
      }
      case C_NOT:
      case C_DET:
	if ( (state->flags & GCM_ALTCLAUSE) )
	  break;
      { Code alt = PC+PC[1]+2;
	code ec = op == C_NOT ? C_CUT : C_DETTRUE;
	DEBUG(MSG_GC_WALK, Sdprintf("C_NOT/C_DET at %d\n", PC-state->c0-1));
	clear_choice_mark(state, PC[0]);
	PC += 2;			/* skip the two arguments */
	walk_and_mark(state, PC, ec);
	DEBUG(MSG_GC_WALK, Sdprintf("C_NOT/C_DET-ALT at %d\n", alt-state->c0));
	PC = alt;
	op = decode(*PC++);
	goto again;
      }
      case C_SOFTIF:
      case C_IFTHENELSE:
      case C_FASTCOND:
	if ( (state->flags & GCM_ALTCLAUSE) )
	  break;
      { Code alt = PC+PC[1]+2;
	clear_choice_mark(state, PC[0]);
	DEBUG(MSG_GC_WALK, Sdprintf("C_IFTHENELSE at %d\n", PC-state->c0-1));
	PC += 2;			/* skip the 'MARK' variable and jmp */
	walk_and_mark(state, PC, C_JMP);
	PC = alt;
	op = decode(*PC++);
	goto again;
      }
      case C_IFTHEN:
      case C_SOFTIFTHEN:
	if ( (state->flags & GCM_ALTCLAUSE) )
	  break;
      { clear_choice_mark(state, PC[0]);
	PC = walk_and_mark(state, PC+1, C_END);
	PC++;				/* skip C_END */
	op = decode(*PC++);
	goto again;
      }
      case C_CUT:
      case C_LSCUT:
      case C_LCUT:
      case C_SOFTCUT:
      case C_LCUTIFTHEN:
      case C_FASTCUT:
      case C_DETTRUE:
	mark_choice_mark(state, PC[0]);
	break;
					/* variable access */

      case B_UNIFY_VAR:			/* Var = Term */
	mark_frame_var(state, PC[0]);
	state->adepth = NO_ADEPTH;
	break;
      case B_UNIFY_FIRSTVAR:
	state->adepth = NO_ADEPTH;	/* never need to mark over ARGP */
	/*FALLTHROUGH*/
      case B_FIRSTVAR:
      case B_ARGFIRSTVAR:
      case A_FIRSTVAR_IS:
      case B_UNIFY_FC:
      case C_VAR:
	clear_frame_var(state, PC[0], PC);
	break;
      case C_VAR_N:
      { size_t var = PC[0];
	size_t count = PC[1];

	while(count--)
	  clear_frame_var(state, var++, PC);
	break;
      }
      case H_LIST_FF:
	mark_argp(state);
	/*FALLTHROUGH*/
      case B_UNIFY_FF:
	clear_frame_var(state, PC[0], PC);
	clear_frame_var(state, PC[1], PC);
	break;
      case A_ADD_FC:
      case B_UNIFY_FV:
      case B_UNIFY_VF:
	clear_frame_var(state, PC[0], PC);
	mark_frame_var(state, PC[1]);
	break;
      CASE_A_CMP_VV:			/* <cmp> Var1 Var2 */
	mark_frame_var(state, PC[2]);
	/*FALLTHROUGH*/
      CASE_A_CMP_VI:			/* <cmp> Var Int */
	mark_frame_var(state, PC[1]);
	break;
      case B_UNIFY_VV:
      case B_EQ_VV:
      case B_NEQ_VV:
	mark_frame_var(state, PC[0]);
	mark_frame_var(state, PC[1]);
	break;
      case B_ARG_VF:
	mark_frame_var(state, PC[0]);
	/*FALLTHROUGH*/
      case B_ARG_CF:
	mark_frame_var(state, PC[1]);
	clear_frame_var(state, PC[2], PC);
	break;
      case B_MEMBER:
	mark_frame_var(state, PC[0]);
	mark_frame_var(state, PC[1]);
	clear_frame_var(state, PC[2], PC);
	clear_frame_var(state, PC[3], PC);
	break;
      case I_VAR:
      case I_NONVAR:
      case I_INTEGER:
      case I_RATIONAL:
      case I_FLOAT:
      case I_NUMBER:
      case I_ATOMIC:
      case I_ATOM:
      case I_STRING:
      case I_COMPOUND:
      case I_CALLABLE:
      case I_CALLCONT:
      case I_SHIFT:
      case I_SHIFTCP:
      case A_ROUNDTOWARDS_V:
	mark_frame_var(state, PC[0]);
	break;

      { size_t index;			/* mark variable access */

	case B_UNIFY_VC:
	case B_EQ_VC:
	case B_NEQ_VC:
	case B_ARGVAR:
	case A_VAR:
	case B_VAR:	    index = *PC;		goto var_common;
	case A_VAR0:
	case B_VAR0:	    index = VAROFFSET(0);	goto var_common;
	case A_VAR1:
	case B_VAR1:	    index = VAROFFSET(1);	goto var_common;
	case A_VAR2:
	case B_VAR2:	    index = VAROFFSET(2);	var_common:
	  mark_frame_var(state, index);
	  break;
      }
	case I_CALLCLEANUP:
	{ size_t arity = state->frame->predicate->functor->arity;
	  size_t arg_goal = arity == 2 ? 1 : 2;
	  mark_frame_var(state, VAROFFSET(arg_goal-1)); /* main goal */
	  break;
	}
	case I_EXITCLEANUP:
	{ size_t arity = state->frame->predicate->functor->arity;
	  if ( arity == 5 )	/* '$tbl_leader'/5: C cleanup uses all args */
	  { for(size_t i=0; i<arity; i++)
	      mark_frame_var(state, VAROFFSET(i));
	    break;
	  }
	  if ( arity == 4 ) /* setup_call_catcher_cleanup/4 */
	    mark_frame_var(state, VAROFFSET(arity-2)); /* The ball */
	  mark_frame_var(state, VAROFFSET(arity-1)); /* cleanup goal */
	  break;
	}
	case I_TBL_RUN:		/* '$tbl_run'/9 uses all its arguments */
	case I_TBL_ANSWER:
	case I_TBL_COMPLETE:
	  for(size_t i=0; i<9; i++)
	    mark_frame_var(state, VAROFFSET(i));
	  break;
	case I_EXITRESET:	/* '$tbl_reset'/6: worklist, skeleton, delays */
	  if ( state->frame->predicate->functor->arity == 6 )
	  { for(size_t i=3; i<6; i++)
	      mark_frame_var(state, VAROFFSET(i));
	  }
	  /*FALLTHROUGH*/
	case I_EXITCATCH:
	  mark_frame_var(state, VAROFFSET(1)); /* The ball */
	  mark_frame_var(state, VAROFFSET(2)); /* recovery goal */
	  break;
	case I_CUTCHP:
	  mark_frame_var(state, VAROFFSET(1)); /* choice-point */
	  break;
#ifdef O_CALL_AT_MODULE
	case I_CALLATMV:
	case I_DEPARTATMV:
	  mark_frame_var(state, PC[1]);
	  break;
#endif
#ifdef MARK_ALT_CLAUSES
	case H_FIRSTVAR:
	  if ( (state->flags & GCM_CLEAR) )
	  { clear_frame_var(state, PC[0], PC);
	    break;
	  }
	  mark_argp(state);
	  break;
	case H_VAR:
	  mark_frame_var(state, PC[0]);
	  /*FALLTHROUGH*/
	case H_ATOM:
	case H_SMALLINT:
	case H_SMALLINTW:
	case H_PTRINT:
	case H_NIL:
	case H_FLOAT:
	  mark_argp(state);
	  break;
	case H_FUNCTOR:
	case H_LIST:
	  mark_argp(state);
	  /*FALLTHROUGH*/
	case B_FUNCTOR:
	case B_LIST:
	  state->adepth++;
	  break;
	case H_RFUNCTOR:		/* last head argument: no H_POP */
	case H_RLIST:
	  if ( state->adepth == 0 )
	  { mark_argp(state);
	    state->adepth = NO_ADEPTH;
	  }
	  break;
	case H_VOID:
	  if ( state->adepth == 0 )
	    state->ARGP++;
	  break;
	case H_VOID_N:
	  if ( state->adepth == 0 )
	    state->ARGP += PC[0];
	  break;
	case H_POP:
	case B_POP:
	  state->adepth--;
	  break;
	case B_UNIFY_EXIT:
	  assert(state->adepth == 0 || state->adepth == NO_ADEPTH);
	  break;
	case I_ENTER:
	case I_SSU_COMMIT:
	case I_SSU_CHOICE:
	  assert(state->adepth == 0 || state->adepth == NO_ADEPTH);
	  state->adepth = 0;
	  break;
#endif /*MARK_ALT_CLAUSES*/
    }
  }

  return PC;
}


void
mark_active_environment(bit_vector *active, LocalFrame fr, Code PC)
{ GET_LD
  walk_state state;
  size_t bv_bytes = sizeof_bitvector(active->size);
  char tmp[128];
  char *buf;
  bit_vector *clear;

  if ( bv_bytes <= sizeof(tmp) )
    buf = tmp;
  else
    buf = PL_malloc(bv_bytes);

  clear = (bit_vector*)buf;
  init_bitvector(clear, active->size);

  state.frame  = fr;
  state.flags  = GCM_ACTIVE|GCM_CLEAR|GCM_CHOICE;
  state.adepth = 0;
  state.ARGP   = argFrameP(fr, 0);
  state.active = active;
  state.clear  = clear;
  state.envtop = NULL;
  state.c0     = fr->clause->value.clause->codes;

  DEBUG(MSG_GC_WALK,
	Sdprintf("Mark active for %s\n", predicateName(fr->predicate)));

  walk_and_mark(&state, PC, I_EXIT);
  if ( buf != tmp )
    PL_free(buf);
}


#ifdef O_DEBUG
/* checkGCWalk() verifies that walk_and_mark() handles every VM
 * instruction with a variable argument.  A variable that is not marked
 * is reset by GC while the clause still needs it.  For each such
 * instruction we walk `<op> <args> I_EXIT` and check that each CA1_VAR
 * argument is marked and each CA1_FVAR argument is marked or cleared.
 * Instructions with a jump are skipped: walk_and_mark() follows the
 * jump.  gc_walk_ignored() lists instructions that are deliberately not
 * handled.  Called at startup in debug builds.
 */

static bool
gc_walk_ignored(vmi op)
{ switch(op)
  { case S_MQUAL:		/* supervisor code is not walked */
    case S_LMQUAL:
    case L_VAR:			/* LCO: the original B_* code follows */
    case L_VOID:
    case L_ATOM:
    case L_NIL:
    case L_SMALLINT:
    case L_SMALLINTW:
      return true;
    default:
      return false;
  }
}

void
checkGCWalk(void)
{ GET_LD
  int bad = 0;
  char missing[256] = "";

  for(int op = 0; op < I_HIGHEST; op++)
  { const code_info *ci = &codeTable[op];
    const char *at = VM_ARGTYPES(ci);
    int argc = ci->arguments;
    bool has_var = false;
    bool has_jump = false;

    if ( argc == VM_DYNARGC || gc_walk_ignored(op) )
      continue;
    if ( decode(encode(op)) != op )	/* fused: walked as its first */
      continue;
    for(int i=0; i<argc; i++)
    { if ( at[i] == CA1_VAR || at[i] == CA1_FVAR )
	has_var = true;
      else if ( at[i] == CA1_JUMP )
	has_jump = true;
    }
    if ( !has_var || has_jump )
      continue;

    code codes[VM_ARGC+2];
    char abuf[64], cbuf[64];
    bit_vector *active = (bit_vector*)abuf;
    bit_vector *clear  = (bit_vector*)cbuf;
    walk_state state = {0};

    assert(sizeof_bitvector(VM_ARGC) <= sizeof(abuf));
    init_bitvector(active, VM_ARGC);
    init_bitvector(clear,  VM_ARGC);
    codes[0] = encode(op);
    for(int i=0; i<argc; i++)
      codes[i+1] = (at[i] == CA1_VAR || at[i] == CA1_FVAR) ? VAROFFSET(i)
							    : 1; /* C_VAR_N count */
    codes[argc+1] = encode(I_EXIT);

    state.flags  = GCM_ACTIVE|GCM_CLEAR|GCM_CHOICE;
    state.active = active;
    state.clear  = clear;
    state.c0     = codes;
    walk_and_mark(&state, codes, I_EXIT);

    for(int i=0; i<argc; i++)
    { if ( (at[i] == CA1_VAR  && !true_bit(active, i)) ||
	   (at[i] == CA1_FVAR && !true_bit(active, i) && !true_bit(clear, i)) )
      { size_t len = strlen(missing);

	snprintf(missing+len, sizeof(missing)-len, " %s/%d", ci->name, i+1);
	bad++;
      }
    }
  }

  if ( bad )
    sysError("walk_and_mark() does not handle %d variable "
	     "arguments (VMI/argument):%s", bad, missing);
}
#endif /*O_DEBUG*/


#ifdef MARK_ALT_CLAUSES
static void
mark_alt_clauses(DECL_LD LocalFrame fr, ClauseRef cref)
{ Word sp = argFrameP(fr, 0);
  size_t argc = fr->predicate->functor->arity;
  size_t i;
  walk_state state;
  state.unmarked = 0;

  if ( ison(fr, FR_ARGS_SAVED) )	/* the arguments will be restored */
  { mark_arguments(fr);
    return;
  }

  for(i=0; i<argc; i++ )
  { if ( !is_marked(&sp[i]) )
      state.unmarked++;
  }

  if ( !state.unmarked )
    return;

  state.frame	     = fr;
  state.flags        = GCM_ALTCLAUSE;
  state.adepth       = 0;
  state.ARGP	     = argFrameP(fr, 0);
  state.active	     = NULL;
  state.clear	     = NULL;
  state.envtop	     = state.ARGP + argc;

  DEBUG(MSG_GC_WALK,
	Sdprintf("Scanning clauses for %s\n", predicateName(fr->predicate)));
  for(; cref && state.unmarked > 0; cref=cref->next)
  { if ( visibleClause(cref->value.clause, generationFrame(fr)) )
    { COUNT(c_scanned);
      state.c0 = cref->value.clause->codes;
      DEBUG(MSG_GC_WALK, Sdprintf("Scanning clause %p\n", cref->value.clause));
      walk_and_mark(&state, state.c0, I_EXIT);
    }

    state.adepth     = 0;
    state.ARGP	     = argFrameP(fr, 0);
  }
}

#else /*MARK_ALT_CLAUSES*/

static void
mark_alt_clauses(DECL_LD LocalFrame fr, ClauseRef cref)
{ mark_arguments(fr);
}

#endif /*MARK_ALT_CLAUSES*/

static void
early_reset_choicepoint(DECL_LD mark_state *state, Choice ch)
{ LocalFrame fr = ch->frame;
  Word top;

  while((char*)state->flictx > (char*)ch)
  { FliFrame fli = state->flictx;

    state->reset_entry = mark_foreign_frame(fli, state->reset_entry);
    state->flictx = fli->parent;
  }

  if ( ch->type == CHP_CLAUSE || ch->type == CHP_CLAUSE_ARGS )
  { top = argFrameP(fr, argSlotsFrame(fr));
  } else
  { assert(ch->type == CHP_TOP || (void *)ch > (void *)fr);
    top = (Word)ch;
  }

  state->reset_entry = early_reset_vars(&ch->mark, top, state->reset_entry);
  needsRelocation(&ch->mark.trailtop.as_word);
  alien_into_relocation_chain(&ch->mark.trailtop.as_word,
			      STG_TRAIL, STG_LOCAL);
  DEBUG(CHK_SECURE, trailtops_marked--);
}


#define mark_environments(state, fr, PC) LDFUNC(mark_environments, state, fr, PC)
static QueryFrame mark_environments(DECL_LD mark_state *state,
				    LocalFrame fr, Code PC);

#define mark_choicepoints(state, ch) LDFUNC(mark_choicepoints, state, ch)
static void
mark_choicepoints(DECL_LD mark_state *state, Choice ch)
{ for(; ch; ch=ch->parent)
  { early_reset_choicepoint(state, ch);

    switch(ch->type)
    { case CHP_JUMP:
	mark_environments(state, ch->frame, ch->value.pc);
	break;
      case CHP_CLAUSE:
      case CHP_CLAUSE_ARGS:
      { LocalFrame fr = ch->frame;

	mark_alt_clauses(fr, ch->value.clause.cref);
	if ( isoff(fr, FR_MARKED) )
	{ set(fr, FR_MARKED);
	  COUNT(marked_envs);
	  mark_environments(state, fr->parent, fr->programPointer);
	}
	break;
      }
      case CHP_DEBUG:
      case CHP_CATCH:
	mark_environments(state, ch->frame, NULL);
	break;
      case CHP_TOP:
	break;
    }
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) We need to mark  the  top   frame  to  deal  with foreign predicates
calling  Prolog  back  that  can  leak    term-handles   of  the  parent
environment. This came from Roberto Bagnara   and was simplified to this
program, which must write foo(0).

test :- c_bind(X), writeln(X).
bind(X) :- X = foo(0), garbage_collect.

static foreign_t
bind(term_t arg)
{ predicate_t pred = PL_predicate("bind", 1, "user");

  return PL_call_predicate(NULL, PL_Q_NORMAL, pred, arg);
}

install_t
install()
{ PL_register_foreign("c_bind", 1, bind, 0);
}

(**)  If  we  are  in  head-unification  mode,  (saved)ARGP  are  nicely
relocated. However, we must also ensure that the term in which it points
is not GC-ed. This applies  for   head-arguments  as well as B_UNIFY_VAR
instructions. See get_vmi_state().

(***) When debugging, we must  avoid   GC-ing  local variables of frames
that  are  watched  by  the  debugger.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static QueryFrame
mark_environments(DECL_LD mark_state *mstate, LocalFrame fr, Code PC)
{ QueryFrame qf = NULL;

  while ( fr )
  { walk_state state;

    if ( isoff(fr, FR_MARKED) )
    { set(fr, FR_MARKED);
      state.flags = GCM_CLEAR;

      COUNT(marked_envs);
    } else
    { state.flags = 0;
    }

    assert(wasFrame(fr));

    if ( ison(fr->predicate, P_FOREIGN) || PC == NULL || !fr->clause )
    { DEBUG(MSG_GC_MARK_ARGS,
	    Sdprintf("Marking arguments for [%d] %s\n",
		     levelFrame(fr), predicateName(fr->predicate)));
      mark_arguments(fr);
    } else if ( fr->clause->value.clause->codes[0] == encode(T_TRIE_GEN2) ||
		fr->clause->value.clause->codes[0] == encode(T_TRIE_GEN3) )
    { mark_trie_gen(fr);
    } else
    { Word argp0;
      state.frame    = fr;
      state.unmarked = slotsInFrame(fr, PC);
      state.envtop   = argFrameP(fr, state.unmarked);
      state.active   = NULL;
      state.clear    = NULL;
      state.c0       = fr->clause->value.clause->codes;

      if ( fr == mstate->vm_state->frame &&
	   PC == mstate->vm_state->pc_start_vmi )
      { argp0        = mstate->vm_state->argp0;
	state.ARGP   = mstate->vm_state->argp;
	state.adepth = mstate->vm_state->adepth;
	mark_new_arguments(mstate->vm_state);
      } else
      { argp0 = NULL;
      }

      DEBUG(MSG_GC_WALK,
	    Sdprintf("Walking code for [%d] %s from PC=%d\n",
		     levelFrame(fr), predicateName(fr->predicate),
		     PC-state.c0));

      walk_and_mark(&state, PC, I_EXIT);

      if ( argp0 && !is_marked(argp0) )		/* see (**) */
      { assert(onStackArea(local, argp0));
	mark_local_variable(argp0);
      }

      if ( ison(fr, FR_ARGS_SAVED) )	/* see saveArgsFrame() */
      { size_t saved = savedArgsFrame(fr);
	Word sp = argFrameP(fr, fr->predicate->functor->arity);

	for(size_t i=0; i<saved; i++, sp++)
	{ if ( !is_marked(sp) )
	    mark_local_variable(sp);
	}
      } else
      { clearSaveSlotsFrame(fr);
      }

      if ( ison(fr, FR_WATCHED) )
      { size_t slots;
	Word sp;

	slots  = slotsInFrame(fr, PC);
	sp = argFrameP(fr, 0);
	for( ; slots-- > 0; sp++ )
	{ if ( !is_marked(sp) )
	    mark_local_variable(sp);
	}
      }
    }

    if ( !(state.flags&GCM_CLEAR) )	/* from choicepoint */
      return NULL;

    if ( fr->parent )
    { PC = fr->programPointer;
      fr = fr->parent;
    } else
    { qf = queryOfFrame(fr);

      if ( qf->saved_environment )
	mark_arguments(qf->saved_environment); /* (*) */

      break;
    }
  }

  return qf;
}



#define mark_query_stacks(state, fr, ch, PC) LDFUNC(mark_query_stacks, state, fr, ch, PC)
static QueryFrame
mark_query_stacks(DECL_LD mark_state *state, LocalFrame fr, Choice ch, Code PC)
{ QueryFrame qf;

  qf = mark_environments(state, fr, PC);
  mark_choicepoints(state, ch);

  return qf;
}


static void
mark_stacks(vm_state *vmstate)
{ GET_LD
  QueryFrame qf=NULL;
  mark_state state;
  vm_state sub_state;
  LocalFrame fr = vmstate->frame;
  Choice ch     = vmstate->choice;
  Code PC       = vmstate->pc_start_vmi;

  memset(&state, 0, sizeof(state));
  state.vm_state     = vmstate;
  state.reset_entry  = tTop - 1;
  state.flictx       = fli_context;
  trailcells_deleted = 0;

  while(fr)
  { DEBUG(MSG_GC_MARK_QUERY, Sdprintf("Marking query %p\n", qf));
    qf = mark_query_stacks(&state, fr, ch, PC);

    if ( qf->parent )			/* same code in checkStacks() */
    { QueryFrame pqf = qf->parent;

      if ( (fr = pqf->registers.fr) )
      { get_vmi_state(pqf, &sub_state);
	sub_state.choice = qf->saved_bfr;

	state.vm_state = &sub_state;
	PC = sub_state.pc_start_vmi;
      } else
      { fr = qf->saved_environment;
	PC = NULL;
      }
      ch = qf->saved_bfr;
    } else
      break;
  }

  for( ; state.flictx; state.flictx = state.flictx->parent)
    state.reset_entry = mark_foreign_frame(state.flictx,
					   state.reset_entry);

  DEBUG(MSG_GC_STATS,
	Sdprintf("Trail stack garbage: %ld cells\n", trailcells_deleted));
}


#if O_DEBUG
static int
cmp_address(const void *vp1, const void *vp2)
{ Word p1 = *((Word *)vp1);
  Word p2 = *((Word *)vp2);

  return p1 > p2 ? 1 : p1 == p2 ? 0 : -1;
}
#endif


static void
mark_phase(vm_state *state)
{ GET_LD
  total_marked = 0;

  DEBUG(CHK_SECURE, check_marked("Before mark_term_refs()"));
  mark_term_refs();
  mark_stacks(state);

  DEBUG(CHK_SECURE,
	{ if ( !scan_global(true) )
	    sysError("Global stack corrupted after GC mark-phase");
	  qsort(mark_base, mark_top - mark_base, sizeof(Word), cmp_address);
	});

  DEBUG(MSG_GC_STATS,
	{ intptr_t size = gTop - gBase;
	  Sdprintf("%ld referenced cell; %ld garbage (gTop = %p)\n",
		   total_marked, size - total_marked, gTop);
	});
}


		/********************************
		*          COMPACTING           *
		*********************************/


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Relocation chain management

A relocation chain is a linked chain of cells, whose elements all should
point to `dest' after it is unwound.  SWI-Prolog knows about a number of
different pointers.  This routine is supposed  to  restore  the  correct
pointer.  The following types are identified:

    source	types
    local	address values (gTop references)
		term, reference and indirect pointers
    trail	address values (reset addresses)
    global	term, reference and indirect pointers

To do this, a pointer of the same  type  is  stored  in  the  relocation
chain.

    update_relocation_chain(current, dest)
	This function checks whether current is the head of a relocation
	chain.  As we know `dest' is the place  `current'  is  going  to
	move  to,  we  can reverse the chain and have all pointers in it
	pointing to `dest'.

	We must clear the `first' bit on the field.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
update_relocation_chain(DECL_LD Word current, Word dest)
{ Word head = current;
  word val = get_value(current);

  DEBUG(MSG_GC_RELOC,
	char b1[64]; char b2[64];
	Sdprintf("unwinding relocation chain at %s to %s\n",
		 print_addr(current, b1), print_addr(dest, b2)));

  do
  { int tag;

    clear_first(current);
    current = valPtr(val);
    tag = (int)indKind(val);
    val = get_value(current);
    DEBUG(MSG_GC_RELOC,
	  { FliFrame f;
	    char b1[64];

	    f = addPointer(current, - offsetof(struct fliFrame, mark.trailtop));
	    if ( onStack(local, f) && f->magic == FLI_MAGIC )
	      Sdprintf("Updating trail-mark of foreign frame at %s\n",
		       print_addr((Word)f, b1));
	  });
    set_value(current, makePtr(dest, tag));
    relocated_cell(current);
  } while( is_first(current) );

  set_value(head, val);
  relocation_chains--;
}


static void
into_relocation_chain(DECL_LD Word current, int stg)
{ Word head;
  word val = get_value(current);

  head = valPtr(val);			/* FIRST/MASK already gone */
  set_value(current, get_value(head));
  set_value(head, consPtr(current, stg|indKind(val)));

  DEBUG(MSG_GC_RELOC,
	char b1[64]; char b2[64];
	Sdprintf("Into relocation chain: %s (head = %s)\n",
		 print_addr(current, b1), print_addr(head, b2)));

  if ( is_first(head) )
    set_first(current);
  else
  { set_first(head);
    relocation_chains++;
  }

  relocation_cells++;
}


static void
alien_into_relocation_chain(DECL_LD Word addr, int orgst, int stg)
{ *addr = consPtr(word2ptr(Word, *addr), orgst);
  into_relocation_chain(addr, stg);

  alien_relocations++;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Trail stack compacting.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
compact_trail(void)
{ GET_LD
  TrailEntry dest, current;

	/* compact the trail stack */
  for( dest = current = tBase; current < tTop; )
  { if ( is_first(&current->as_word) )
      update_relocation_chain(&current->as_word, &dest->as_word);
#if O_DEBUG
    else if ( DEBUGGING(CHK_SECURE) )
    { table_value_t chk;
      if ( (chk = lookupHTablePW(check_table, current)) &&
	   chk == RELOC_NEEDS )
	sysError("%p was supposed to be relocated (*= %p)",
		 current, current->address);
    }
#endif

    if ( current->as_word )
      *dest++ = *current++;
    else
      current++;
  }
  if ( is_first(&current->as_word) )
    update_relocation_chain(&current->as_word, &dest->as_word);

  tTop = dest;

  if ( relocated_cells != relocation_cells )
    sysError("After trail: relocation cells = %ld; relocated_cells = %ld\n",
	     relocation_cells, relocated_cells);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
{tag,untag}_trail() are used to turn  the   native  pointers used on the
trail-stack into tagged ones as  used  on   the  other  stacks,  to make
pointer reversal in the relocation chains uniform.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define tag_trail(_) LDFUNC(tag_trail, _)
static void
tag_trail(DECL_LD)
{ TrailEntry te;

  for( te = tTop; --te >= tBase; )
  { Word p = te->address;
    int stg;

    if ( isTrailVal(p) )
    { Word p2 = trailValP(p);

      DEBUG(CHK_SECURE, assert(onStack(global, p2)));
      te->as_word = consPtr(p2, STG_GLOBAL|TAG_TRAILVAL);
      DEBUG(MSG_GC_ASSIGNMENTS,
	    Sdprintf("Trailed assignment at %zd\n", te-tBase-1));
    } else
    { if ( onLocal(te->address) )
      { stg = STG_LOCAL;
      } else
      { DEBUG(CHK_SECURE, assert(onGlobalArea(te->address)));
	stg = STG_GLOBAL;
      }

      te->as_word = consPtr(te->address, stg);
    }
  }
}


#define untag_trail(_) LDFUNC(untag_trail, _)
static void
untag_trail(DECL_LD)
{ TrailEntry te;

  for(te = tBase; te < tTop; te++)
  { if ( te->as_word )
    { word mask = ttag(te->as_word);

      te->address = word2ptr(Word, (uintptr_t)valPtr(te->as_word)|mask);
#ifdef O_ATTVAR
      if ( isTrailVal(te->as_word) )
      { word w = trailVal(te->as_word);

	if ( isAttVar(w) )
	{ Word avp = te[-1].address;

	  DEBUG(CHK_SECURE, assert(on_attvar_chain(avp)));
	  if ( !isAttVar(*avp) &&	/* see clean_attvar_chain() */
	       avp >= LD->gc.young_base )
	    *(avp) |= MARK_MASK;
	}
      }
#endif
    }
  }
}

#ifdef O_ATTVAR

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Remove dead cells from the attvar  administration.   This  is a chain of
variable references located just below each attvar. An attvar is dead if
the value is no longer a TAG_ATTVAR   reference  and there is no trailed
assignment for it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define is_dead_attvar(p) LDFUNC(is_dead_attvar, p)
static bool
is_dead_attvar(DECL_LD Word p)
{ word w = *p;

  if ( (w & MARK_MASK) )
  { *p = (w & ~MARK_MASK);
    return false;
  }
  if ( isAttVar(w) )
    return false;

  return true;
}


#define clean_attvar_chain(_) LDFUNC(clean_attvar_chain, _)
static void
clean_attvar_chain(DECL_LD)
{ Word p, last = NULL, next;
#ifdef O_DEBUG
  size_t cleaned = 0;
#endif

  /* The chain is ordered newest first.  A minor GC only cleans the
     young part; untag_trail() only marks young attvars.
  */
  for(p = LD->attvar.attvars; p && p >= LD->gc.young_base; p = next)
  { Word avp  = p+1;

    next = isRef(*p) ? unRef(*p) : NULL;

    if ( is_dead_attvar(avp) )
    { if ( last )
	*last = *p;
      else
	LD->attvar.attvars = next;
#ifdef O_DEBUG
      cleaned++;
#endif
    } else
      last = p;
  }

  DEBUG(MSG_ATTVAR_LINK,
	if ( cleaned )
	  Sdprintf("Cleaned %ld attvars\n", cleaned));
}

#endif /*ATTVAR*/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Make a hole. This is used by functions   doing a scan on the global data
after marking. By creating a large cell   (disguised  as a string) other
functions doing a scan can skip large portions.

bottom points to the bottom of the  garbage   and  top to the top *cell*
that is garbage.  I.e., the total size of the cell is (top+1)-bottom.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define MAX_STRLEN wsizeofInd(~(word)0)

static Word
make_gc_hole(Word bottom, Word top)
{ if ( top - bottom > 4 )
  { size_t wsize = top - bottom - 1;
    Word bt = bottom;
    word hdr;

#if SIZEOF_VOIDP == SIZEOF_WORD
    /* Gap might be too big for a single string, so create more of them */
    /* On 32-bit systems with 8 byte words a single string suffices always */
    while(wsize > MAX_STRLEN)
    { Word t1  = bt+MAX_STRLEN+1;

      hdr = mkIndHdr(MAX_STRLEN, TAG_STRING);
      *t1 = *bt = hdr;
      DEBUG(MSG_GC_HOLE,
	    Sdprintf("Created Garbage hole %p..%p\n", bt, t1+1));
      bt = t1+1;
      wsize = top - bt - 1;
    }
#endif

    hdr = mkIndHdr(wsize, TAG_STRING); /* limited by size of string? */
    *top = *bt = hdr;
    DEBUG(0, assert(bt+offset_cell(bt) == top));

    DEBUG(MSG_GC_HOLE,
	  Sdprintf("Created Garbage hole %p..%p, size %zd\n",
		   bt, top+1, wsize));
  }

  return bottom;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Sweep a mark. *m is a top-of-global   pointer,  i.e. it points the first
free place in the global stack. Simply   updating is not good enough, as
this part may be garbage. Hence, we  have   to  scan  until we find real
data.

Note that initPrologStacks writes a dummy   marked cell below the global
stack, so this routine needs not to check   for the bottom of the global
stack. This almost doubles the performance of this critical routine.

(*) This function does a check for  the first non-garbage cell, which is
a linear scan. If the are many   marks (choice-points and foreign marks)
and a lot  of  garbage,  this   becomes  very  costly.  Therefore, after
skipping a region the region  is  filled   with  variables  that cary as
offset the location of the  target   non-garbage  location.  If scanning
finds one of these cells, we simply fetch the value and go to `done'.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define consVar(w) consTagged(w, TAGEX_VAR)
#define valVar(w)  valTagged(w)

static void
sweep_global_mark(DECL_LD gc_wordptr *m)
{ Word gm = m->as_ptr;

  DEBUG(CHK_SECURE, assert(onStack(local, m)));
  IS_WORD_ALIGNED(gm);

  if ( gm < LD->gc.young_base )		/* old generation does not move */
  { m->as_word = consPtr(gm, STG_GLOBAL);
    return;
  }
  if ( is_marked_or_first(gm-1) )
    goto done;				/* quit common easy case */

  for(;;)
  { Word prev = gm-1;

    while( !isMarkedOrIndHdr(*prev) )
    { if ( tag(*prev) == TAG_VAR && *prev != 0 )
      { gm = gBase + valVar(*prev);
	goto done;			/* (*) */
      }
      prev--;
    }
    gm = prev+1;

    if ( is_marked_or_first(prev) )
    {
    found:
      { size_t off = gm-gBase;
	word w = consVar(off);
	Word p;

	for(p = gm+1; p<m->as_ptr; p++)
	  *p = w;			/* (*) */
      }

    done:
      m->as_word = ptr2word(gm);
      DEBUG(MSG_GC_RELOC, Sdprintf("gTop mark from choice point: "));
      needsRelocation(&m->as_word);
      check_relocation(&m->as_word);
      alien_into_relocation_chain(&m->as_word, STG_GLOBAL, STG_LOCAL);

      return;
    } else				/* a large cell */
    { size_t offset;

      DEBUG(CHK_SECURE, assert(isIndirectHdr(*prev)));
      offset = (size_t)(wsizeofInd(*prev)+1);	/* = offset for a large cell */
      prev -= offset;
      if ( is_marked_or_first(prev) )
	goto found;
    }
    gm = prev;
  }
}


static inline void
sweep_mark(DECL_LD mark *m)
{ marks_swept++;
  sweep_global_mark(&m->globaltop);

  if ( m->saved_bar.as_ptr > gTop )
    m->saved_bar.as_ptr = gTop;
  sweep_global_mark(&m->saved_bar);
}


static void
sweep_foreign(void)
{ GET_LD
  FliFrame fr = fli_context;

  for( ; fr; fr = fr->parent )
  { Word sp = refFliP(fr, 0);
    size_t n = fr->size;

    FLI_ASSERT_VALID(fr);

    if ( isRealMark(fr->mark) )
      sweep_mark(&fr->mark);
    for( ; n-- > 0; sp++ )
    { if ( is_marked(sp) )
      {	clear_marked(sp);
	if ( isGlobalRef(get_value(sp)) )
	{ processLocal(sp);
	  check_relocation(sp);
	  into_relocation_chain(sp, STG_LOCAL);
	}
      }
    }
  }
}


#define unsweep_mark(m) LDFUNC(unsweep_mark, m)
static void
unsweep_mark(DECL_LD mark *m)
{ m->trailtop.as_ptr  = (TrailEntry)valPtr(m->trailtop.as_word);
  m->globaltop.as_ptr = valPtr(m->globaltop.as_word);
  m->saved_bar.as_ptr = valPtr(m->saved_bar.as_word);

  DEBUG(CHK_SECURE, check_mark(m));

  marks_unswept++;
}


#define unsweep_foreign(_) LDFUNC(unsweep_foreign, _)
static void
unsweep_foreign(DECL_LD)
{ FliFrame fr = fli_context;

  for( ; fr; fr = fr->parent )
  { if ( isRealMark(fr->mark) )
      unsweep_mark(&fr->mark);
  }
}


#define unsweep_choicepoints(ch) LDFUNC(unsweep_choicepoints, ch)
static void
unsweep_choicepoints(DECL_LD Choice ch)
{ for( ; ch ; ch = ch->parent)
    unsweep_mark(&ch->mark);
}


static QueryFrame
unsweep_environments(LocalFrame fr)
{ while(fr->parent)
    fr = fr->parent;

  return queryOfFrame(fr);
}


#define unsweep_stacks(state) LDFUNC(unsweep_stacks, state)
static void
unsweep_stacks(DECL_LD vm_state *state)
{ QueryFrame query;
  LocalFrame fr = state->frame;
  Choice ch = state->choice;

  for( ; fr; fr = query->saved_environment, ch = query->saved_bfr )
  { query = unsweep_environments(fr);
    unsweep_choicepoints(ch);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Sweeping the local and trail stack to insert necessary pointers  in  the
relocation chains.

Note that the trail is "tagged" (see tag_trail) if we get here.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
sweep_trail(void)
{ GET_LD
  TrailEntry te = tTop - 1;

  for( ; te >= tBase; te-- )
  { if ( te->as_word )
    {
#ifdef O_DESTRUCTIVE_ASSIGNMENT
      if ( ttag(te->as_word) == TAG_TRAILVAL )
      { if ( valPtr(te->as_word) >= LD->gc.young_base )
	{ needsRelocation(&te->as_word);
	  check_relocation(&te->as_word);
	  into_relocation_chain(&te->as_word, STG_TRAIL);
	}
      } else
#endif
      if ( isGlobalRef(te->as_word) )
      { needsRelocation(&te->as_word);
	check_relocation(&te->as_word);
	into_relocation_chain(&te->as_word, STG_TRAIL);
      }
    }
  }
}



#define sweep_frame(fr, slots) LDFUNC(sweep_frame, fr, slots)
static void
sweep_frame(DECL_LD LocalFrame fr, size_t slots)
{ Word sp;

  sp = argFrameP(fr, 0);
  for( ; slots > 0; slots--, sp++ )
  { if ( is_marked(sp) )
    { clear_marked(sp);
      if ( isGlobalRef(get_value(sp)) )
      { processLocal(sp);
	check_relocation(sp);
	into_relocation_chain(sp, STG_LOCAL);
      }
    } else
    { word w = *sp;

      if ( isGlobalRef(w) ||
	   (isAtom(w) && is_volatile_atom(word2atom(w))) )
      { DEBUG(MSG_GC_SWEEP, char b[64];
	      Sdprintf("[%ld] %s: GC VAR(%d) (=%s)\n",
		       levelFrame(fr), predicateName(fr->predicate),
		       sp-argFrameP(fr, 0),
		       print_val(w, b)));
	*sp = ATOM_garbage_collected;
      }
    }
  }
}


static QueryFrame
sweep_environments(LocalFrame fr, Code PC)
{ GET_LD

  if ( !fr )
    return NULL;

  for( ; ; )
  { size_t slots;

    if ( isoff(fr, FR_MARKED) )
      return NULL;
    clear(fr, FR_MARKED);

    slots = slotsInFrame(fr, PC);

    DEBUG(MSG_GC_SWEEP,
	  Sdprintf("Sweep %d arguments for [%d] %s\n",
		   slots, levelFrame(fr), predicateName(fr->predicate)));

    sweep_frame(fr, slots);

    if ( fr->parent )
    { PC = fr->programPointer;
      fr = fr->parent;
    } else
    { QueryFrame qf = queryOfFrame(fr);

      return qf;
    }
  }
}


#define sweep_choicepoints(ch) LDFUNC(sweep_choicepoints, ch)
static void
sweep_choicepoints(DECL_LD Choice ch)
{ for( ; ch ; ch = ch->parent)
  { sweep_environments(ch->frame,
		       ch->type == CHP_JUMP ? ch->value.pc : NULL);
    sweep_mark(&ch->mark);
  }
}


#define sweep_new_arguments(state) LDFUNC(sweep_new_arguments, state)
static void
sweep_new_arguments(DECL_LD vm_state *state)
{ if ( state->lNext )
  { Word sp = argFrameP(state->lNext, 0);
    int slots = state->new_args;

    for( ; slots-- > 0; sp++ )
    { assert(is_marked(sp));
      clear_marked(sp);
      if ( isGlobalRef(get_value(sp)) )
      { processLocal(sp);
	check_relocation(sp);
	into_relocation_chain(sp, STG_LOCAL);
      }
    }
  }
}


static void
sweep_stacks(vm_state *state)
{ GET_LD
  LocalFrame fr = state->frame;
  Choice ch = state->choice;
  Code PC = state->pc_start_vmi;

  sweep_new_arguments(state);

  while( fr )
  { QueryFrame qf = sweep_environments(fr, PC);
    vm_state sub_state;

    assert(qf->magic == QID_MAGIC);

    sweep_choicepoints(ch);
    if ( qf->parent )
    { QueryFrame pqf = qf->parent;

      if ( (fr = pqf->registers.fr) )
      { get_vmi_state(pqf, &sub_state);
	PC = sub_state.pc_start_vmi;
	sweep_new_arguments(&sub_state);
      } else
      { fr = qf->saved_environment;
	PC = NULL;
      }
      ch = qf->saved_bfr;
    } else
      break;
  }

  if ( local_marked != 0 )
  {
#ifdef O_DEBUG
    if ( DEBUGGING(CHK_SECURE) )
    { TableEnum e = newTableEnumPW(local_table);
      table_key_t tk;

      Sdprintf("FATAL: unprocessed local variables:\n");

      while( advanceTableEnum(e, &tk, NULL) )
      { Word addr = key2ptr(tk);
	char buf1[64];
	char buf2[64];

	Sdprintf("\t%s (*= %s)\n", print_addr(addr, buf1), print_val(*addr, buf2));
      }

      freeTableEnum(e);
    }
#endif
    sysError("local_marked = %ld", local_marked);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
All preparations have been made now, and the actual  compacting  of  the
global  stack  may  start.   The  marking phase has calculated the total
number of words (cells) in the global stack that are non-garbage.

In the first phase, we will  walk  along  the  global  stack  from  it's
current  top towards the bottom.  During this phase, `current' refers to
the current element we are processing, while `dest' refers to the  place
this  element  will  be  after  the compacting phase is completed.  This
invariant is central and should be maintained carefully while processing
alien objects as strings and reals, which happen to have a  non-standard
size.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
is_downward_ref(DECL_LD Word p)
{ word val = get_value(p);

  switch(tag(val))
  { case TAG_INTEGER:
      if ( isInlineInt(val) )
	fail;
    case TAG_STRING:
    case TAG_FLOAT:
      if ( !isGlobalPtr(val) )
      { assert(isIndirectHdr(val));
	fail;
      }
    case TAG_ATTVAR:
    case TAG_REFERENCE:
    case TAG_COMPOUND:
    { Word d = valPtr(val);

      DEBUG(CHK_SECURE, assert(d >= gBase));

      return d < p && d >= LD->gc.young_base;
    }
  }

  fail;
}


static bool
is_upward_ref(DECL_LD Word p)
{ word val = get_value(p);

  switch(tag(val))
  { case TAG_INTEGER:
      if ( isInlineInt(val) )
	fail;
    case TAG_STRING:
    case TAG_FLOAT:
      if ( !isGlobalPtr(val) )
      { assert(isIndirectHdr(val));
	fail;
      }
    case TAG_ATTVAR:
    case TAG_REFERENCE:
    case TAG_COMPOUND:
    { Word d = valPtr(val);

      DEBUG(CHK_SECURE, assert(d < gTop));

      return d > p;
    }
  }

  fail;
}


#if O_DEBUG

static int
check_marked(const char *s)
{ GET_LD
  size_t m = 0;
  Word current;

  for( current = LD->gc.young_base; current < gTop;
       current += (offset_cell(current)+1) )
  { if ( is_marked(current) )
    { m += (offset_cell(current)+1);
    }
  }

  if ( m == total_marked )
    return true;
  else
    Sdprintf("**** ERROR: size: %zd != %zd (%s) ****\n",
	     m, total_marked, s);

  return false;
}

#endif /* O_DEBUG */


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
current points to the bottom of the  first garbage cell. Skip downwards,
returning a pointer to the bottom of the   garbage  or the bottom of the
global stack. If the found garbage  hole   is  big enough, create a cell
that represents a large garbage string,  so   the  up-phase  can skip it
quickly.

Note that below the bottom of the stack   there  is a dummy marked cell.
See also sweep_global_mark().

It looks tempting to use the  down-references   in  GC-ed  areas left by
sweep_global_mark(), but this does not work   because these cells can be
inserted into new relocation chains while  sweeping the remainder of the
data-areas :-( I tried, but this caused  a crash in Back52. After adding
a check in into_relocation_chain() I discovered   that the above was the
reason for the failure.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define downskip_combine_garbage(current, dest) LDFUNC(downskip_combine_garbage, current, dest)
static Word
downskip_combine_garbage(DECL_LD Word current, Word dest)
{ Word top_gc = current + offset_cell(current);

  for(current-- ; ; current-- )
  { if ( isMarkedOrIndHdr(*current) )
    { if ( is_marked(current) )
      { DEBUG(MSG_GC_HOLE, Sdprintf("Normal-non-GC cell at %p\n", current));
	return make_gc_hole(current+1, top_gc);
      } else if ( is_first(current) )
      { update_relocation_chain(current, dest);
      } else					/* large cell */
      { size_t offset;

	DEBUG(CHK_SECURE, assert(isIndirectHdr(*current)));
	offset = wsizeofInd(*current)+1;	/* = offset for a large cell */
	current -= offset;			/* start large cell */
	if ( is_marked(current) )
	{ DEBUG(MSG_GC_HOLE,
		Sdprintf("Large-non-GC cell at %p, size %d\n",
			 current, offset+1));
	  return make_gc_hole(current+offset+1, top_gc);
	} else if ( is_first(current) )
	{ update_relocation_chain(current, dest);
	}
      }
    }
  }

  return make_gc_hole(gBase, top_gc);
}


static void
compact_global(void)
{ GET_LD
  Word dest, current;
  Word base = LD->gc.young_base, top;
#if O_DEBUG
  Word *v = mark_top;
#endif

  DEBUG(MSG_GC_PROGRESS, Sdprintf("Scanning global stack downwards\n"));

  dest = base + total_marked;			/* first FREE cell */
  for( current = gTop; current >= base; current-- )
  { if ( is_marked(current) )
    { marked_large_cell:
      DEBUG(CHK_SECURE,
	    { if ( current != *--v )
		sysError("Marked cell at %p (*= %p); gTop = %p; should be %p",
			 current, *current, gTop, *v);
	    });
      dest--;
      DEBUG(MSG_GC_RELOC,
	    Sdprintf("Marked cell at %p (dest = %p)\n", current, dest));
      if ( is_first(current) )
	update_relocation_chain(current, dest);
      if ( is_downward_ref(current) )
      { check_relocation(current);
	into_relocation_chain(current, STG_GLOBAL);
      }
    } else if ( is_first(current) )
    { first_large_cell:
      update_relocation_chain(current, dest);	/* gTop refs from marks */
    } else if ( isIndirectHdr(*current) ) /* large cell */
    { size_t offset = offset_cell(current);

      assert(offset > 0);
      current -= offset;		/* start large cell */
      if ( is_marked(current) )
      { dest -= offset;
	goto marked_large_cell;
      } else if ( is_first(current) )
      { goto first_large_cell;
      }	else
      { DEBUG(MSG_GC_HOLE, Sdprintf("Downskip from indirect\n"));
	current = downskip_combine_garbage(current, dest);
      }
    } else
    { DEBUG(MSG_GC_HOLE, Sdprintf("Downskip from normal cell\n"));
      current = downskip_combine_garbage(current, dest);
    }
  }

  DEBUG(CHK_SECURE,
	{ if ( v != mark_base )
	  { for( v--; v >= mark_base; v-- )
	    { Sdprintf("Expected marked cell at %p, (*= 0x%lx)\n", *v, **v);
	    }
	    sysError("v = %p; mark_base = %p", v, mark_base);
	  }
	});

  if ( dest != base )
    sysError("Mismatch in down phase: dest = %p, base = %p\n",
	     dest, base);
  if ( relocation_cells != relocated_cells )
  { DEBUG(CHK_SECURE, printNotRelocated());
    sysError("After down phase: relocation_cells = %ld; relocated_cells = %ld",
	     relocation_cells, relocated_cells);
  }

  DEBUG(CHK_SECURE, check_marked("Before up"));
  DEBUG(CHK_SECURE, relocated_check=false);	/* see do_relocated_cell() */
  DEBUG(MSG_GC_PROGRESS, Sdprintf("Scanning global stack upwards\n"));

  dest = base;
  top = gTop;
  for(current = base; current < top; )
  { if ( is_marked(current) )
    { intptr_t l, n;

      if ( is_first(current) )
	update_relocation_chain(current, dest);

      if ( (l = offset_cell(current)) == 0 )	/* normal cells */
      { *dest = *current;
	if ( is_upward_ref(current) )
	{ check_relocation(current);
	  into_relocation_chain(dest, STG_GLOBAL);
	}
	clear_marked(dest);
	dest++;
	current++;
      } else					/* indirect values */
      { Word cdest, ccurrent;

	l++;

	for( cdest=dest, ccurrent=current, n=0; n < l; n++ )
	  *cdest++ = *ccurrent++;

	clear_marked(dest);
	dest += l;
	current += l;
      }

    } else
    { DEBUG(MSG_GC_HOLE,
	    if ( offset_cell(current) > 2 )
	      Sdprintf("Skipping garbage cell %p..%p, size %d\n",
		       current, current + offset_cell(current),
		       offset_cell(current)-1));
      current += offset_cell(current) + 1;
    }
  }

  if ( dest != base + total_marked )
    sysError("Mismatch in up phase: dest = %p, base+total_marked = %p\n",
	     dest, base + total_marked );

  DEBUG(CHK_SECURE,
	{ Word p = dest;		/* clear top of stack */
	  while(p < gTop)
	    *p++ = 0xbfbfbfbfL;
	});

  gTop = dest;
}


static void
collect_phase(vm_state *state, gc_wordptr *saved_bar_at)
{ GET_LD

  DEBUG(CHK_SECURE, check_marked("Start collect"));

  Word yb = LD->gc.young_base;		/* sentinel to stop scanning down */
  word sentinel = 0;
  if ( yb > gBase )
  { sentinel = yb[-1];
    yb[-1] |= MARK_MASK;
  }

  DEBUG(MSG_GC_PROGRESS, Sdprintf("Sweeping foreign references\n"));
  sweep_foreign();
  DEBUG(MSG_GC_PROGRESS, Sdprintf("Sweeping trail stack\n"));
  sweep_trail();
  DEBUG(MSG_GC_PROGRESS, Sdprintf("Sweeping local stack\n"));
  sweep_stacks(state);
  if ( saved_bar_at )
  { DEBUG(2, Sdprintf("Sweeping frozen bar\n"));
    sweep_global_mark(saved_bar_at);
  }
  DEBUG(MSG_GC_PROGRESS, Sdprintf("Compacting global stack\n"));
  compact_global();
  if ( yb > gBase )
    yb[-1] = sentinel;

  unsweep_foreign();
  unsweep_stacks(state);

  assert(marks_swept==marks_unswept);
  if ( relocation_chains != 0 )
    sysError("relocation chains = %ld", relocation_chains);
  if ( relocated_cells != relocation_cells ||
       relocated_cells != needs_relocation )
    sysError("relocation cells = %ld; relocated_cells = %ld, "
	     "needs_relocation = %ld\n\t",
	     relocation_cells, relocated_cells, needs_relocation);
}

		 /*******************************
		 *	      VM-STATE		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
When using SAVE_REGISTERS(qid) in pl-vmi.c, the   PC  is either pointing
inside or pointing to the next instruction.   Here, we find the start of
the instruction for SHIFT/GC. We assume that   if  this is a first-write
instruction,  the  writing  has  not  yet  been    done.   If  it  is  a
read-instruction,  we  often  have  to  be  able  to  redo  the  read to
compensate  for  the  possible  shift  inside   the  code  protected  by
SAVE_REGISTERS().

The situation is more complicated. We need to know the depth in which we
are in *_functor...i_pop sequences. We always need to mark all arguments
of the first frame (well, this can be more subtle, but I really doubt we
want to try).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */


static void
setStartOfVMI(vm_state *state)
{ LocalFrame fr = state->frame;

  if ( fr->clause && isoff(fr->predicate, P_FOREIGN) && state->pc )
  { Clause clause = fr->clause->value.clause;
    Code PC, ep, next;

    if ( fr->predicate == PROCEDURE_dcall1->definition )
      state->in_body = true;		/* There is no head code */

    PC = clause->codes;
    ep = PC + clause->code_size;

    for( ; PC < ep; PC = next )
    { code op;

      next = stepPC(PC);

      if ( next >= state->pc )
      {
#ifdef O_DEBUG
	size_t where  = PC - clause->codes;
	size_t where0 = state->pc - clause->codes;

	{ GET_LD
	  if ( truePrologFlag(PLFLAG_TRACE_GC) )
	  { Sdprintf("At PC=%ld(%ld) of "
		     "%d-th clause of %s (ARGP=%d; adepth=%d)\n",
		     where, where0,
		     clauseNo(clause, 0),
		     predicateName(fr->predicate),
		     (state->argp - argFrameP(fr, 0)),
		     state->adepth);
	  }
	}
#endif

	state->pc_start_vmi = PC;
	return;
      }

      op = fetchop(PC);
      switch(op)
      { case H_STRING:
	case H_MPZ:
	case H_MPQ:
	case H_LIST_FF:
	case H_FIRSTVAR:
	case H_VAR:
	case H_ATOM:
	case H_SMALLINT:
	case H_SMALLINTW:
	case H_PTRINT:
	case H_NIL:
	case H_FLOAT:
	case H_VOID:
	  if ( state->adepth == 0 )
	    state->argp++;
	  break;
	case H_VOID_N:
	  if ( state->adepth == 0 )
	    state->argp += PC[1];
	  break;

	case B_UNIFY_VAR:
	case B_UNIFY_FIRSTVAR:
	  state->argp = varFrameP(state->frame, PC[1]);
	  assert(state->adepth == 0);
	  break;
	case H_FUNCTOR:
	case H_LIST:
	  if ( state->adepth == 0 )
	    state->argp0 = state->argp++;
	  /*FALLTHROUGH*/
	case B_FUNCTOR:
	case B_LIST:
	  state->adepth++;
	  break;
	case H_RFUNCTOR:		/* last head argument: no H_POP */
	case H_RLIST:
	  if ( state->adepth == 0 )
	  { state->argp0 = state->argp++;
	    state->adepth = NO_ADEPTH;	/* no H_POP follows */
	  }
	  break;
	case H_POP:
	case B_POP:
	  if ( --state->adepth == 0 )
	    state->argp0 = NULL;
	  break;
	case B_UNIFY_EXIT:
	  assert(state->adepth == 0 || state->adepth == NO_ADEPTH);
	  state->adepth = 0;
	  state->argp0 = NULL;
	  break;
	case I_ENTER:
	case I_SSU_COMMIT:
	case I_SSU_CHOICE:
	  state->in_body = true;
	  assert(state->adepth == 0 || state->adepth == NO_ADEPTH);
	  state->adepth = 0;
	  state->argp0 = NULL;
      }
    }
  }

  state->pc_start_vmi = NULL;
}


#if O_DEBUG || defined(O_MAINTENANCE)
static Code
startOfVMI(QueryFrame qf)
{ vm_state state;

  state.frame  = qf->registers.fr;
  state.adepth = 0;
  state.argp   = argFrameP(state.frame, 0);
  state.argp0  = NULL;
  state.pc     = qf->registers.pc;

  setStartOfVMI(&state);

  return state.pc_start_vmi;
}
#endif


static void
get_vmi_state(QueryFrame qf, vm_state *state)
{ GET_LD

  state->choice	     = LD->choicepoints;
  state->lSave	     = lTop;
  state->in_body     = false;
  state->adepth	     = 0;
  state->new_args    = 0;
  state->lNext       = NULL;

  if ( qf && qf->registers.fr )
  { LocalFrame qlTop;

    state->frame     = qf->registers.fr;

    if ( qf->next_environment )
      qlTop = qf->next_environment;
    else
      qlTop = lTop;

    if ( qlTop <= state->frame )
    { size_t arity = state->frame->predicate->functor->arity;
      qlTop = (LocalFrame)argFrameP(state->frame, arity);
      assert(!state->frame->clause);
    }

    state->argp		= argFrameP(state->frame, 0);
    state->argp0	= NULL;
    state->pc           = qf->registers.pc;
    state->save_argp    = (state->frame->clause != NULL);
    setStartOfVMI(state);

    if ( state->in_body )
    { Word ap = qf->registers.argp;
      Word *at = aTop;
      Word *ab = qf->aSave;

      for(;;)
      { if ( ap > (Word)lBase )
	{ assert(ap >= argFrameP(state->frame, 0));

	  if ( ap > argFrameP(qlTop, 0) )
	  { state->new_args = (int)(ap - argFrameP(qlTop, 0));
	    state->lNext = qlTop;
	    if ( (LocalFrame)ap > lTop )
	      lTop = (LocalFrame)ap;
	  }
	  break;
	}
	if ( at > ab )
	{ uintptr_t uwrite = 0x1;	/* TBD: Share with def in pl-wam.c */
	  ap = *--at;
	  ap = (Word)((intptr_t)ap&~uwrite); /* see H_POP */
	} else
	  break;
      }
    }
  } else
  { state->frame        = environment_frame;
    state->pc           = NULL;
    state->pc_start_vmi = NULL;
    state->save_argp	= false;
    if ( state->frame)
      state->argp       = argFrameP(state->frame, 0);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Note that we need to restore lTop if   we  are called from the body mode
because lTop is pointing to the new stack frame.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
restore_vmi_state(vm_state *state)
{ GET_LD

  lTop = state->lSave;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Used in D_BREAK to safely set lTop,  so the debugger won't overwrite the
stack-frame.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
setLTopInBody(void)
{ GET_LD
  vm_state state;

  get_vmi_state(LD->query, &state);
}


		/********************************
		*	    GC's MAIN           *
		*********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
If s == NULL, consider all stacks

(*) Do not  consider  GC  if  there   are  no  inferences.  This  avoids
repetetive GC calls while building large   structures  from foreign code
that calls PL_handle_signals() from time to   time  to enable interrupts
and call GC.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
considerGarbageCollect(Stack s)
{ GET_LD

  if ( truePrologFlag(PLFLAG_GC) )
  { if ( PL_pending(SIG_GC) )
      return true;

    if ( s == NULL || s == &GD->combined_stack )
    { return (considerGarbageCollect((Stack)&LD->stacks.global) ||
	      considerGarbageCollect((Stack)&LD->stacks.trail));
    } else
    { if ( s->gc )
      { size_t used  = usedStackP(s);	/* amount in actual use */
	size_t limit = sizeStackP(&GD->combined_stack) - usedStack(local);
	size_t space = limit > used ? limit - used : 0;
	size_t low   = usedStack(local) + s->small;

	if ( s == (Stack)&LD->stacks.global )
	  low += usedStack(trail);
	else
	  low += usedStack(global)/8;

	if ( LD->gc.inferences == LD->statistics.inferences &&
	     !LD->exception.processing )
	{ s->gced_size = used;		/* (*) */
	  return false;
	}

#ifdef O_DEBUG
	if ( DEBUGGING(MSG_GC_STRESS) && used > s->gced_size + 4096 )
	{ DEBUG(MSG_GC_SCHEDULE,
		Sdprintf("GC: stress request on %s\n", s->name));
	} else
#endif
	if ( used > s->factor*s->gced_size + low )
	{ DEBUG(MSG_GC_SCHEDULE,
		Sdprintf("GC: request on %s "
			 "(used=%zd, factor=%d, gced_size=%zd, low=%zd)\n",
			 s->name, used, s->factor, s->gced_size, s->small));
	} else if ( space < limit/8 &&
		    used > s->gced_size + limit/32 )
	{ DEBUG(MSG_GC_SCHEDULE,
		Sdprintf("GC: request for %s on low space "
			 "(used=%zd, limit=%zd, gced_size=%zd)\n",
			 s->name, used, limit, s->gced_size));
	} else
	  return false;

	LD->gc.stats.request = (s == (Stack)&LD->stacks.global ?
				GC_GLOBAL_REQUEST : GC_TRAIL_REQUEST);

	return PL_raise(SIG_GC);
      }
    }
  }

  return false;
}

void
call_tune_gc_hook(void)
{ GET_LD
  Procedure proc = PROCEDURE_tune_gc3;

  if ( isDefinedProcedure(proc) )
  { fid_t fid;

    if ( (fid = PL_open_foreign_frame()) )
    { term_t av = PL_new_term_refs(3);
      gc_stats *stats = &LD->gc.stats;
      gc_stat *last   = last_gc_stats(stats);
      gc_stat *aggr   = &stats->aggr[STAT_PREV_INDEX(stats->aggr_index)];

      if ( PL_unify_float(av+0, last->gc_time) &&
	   PL_unify_float(av+1, gc_percentage(last)) &&
	   PL_unify_float(av+2, gc_percentage(aggr)) )
	PL_call_predicate(NULL, PL_Q_NODEBUG|PL_Q_PASS_EXCEPTION, proc, av);

      PL_close_foreign_frame(fid);
    }
  }
}


		 /*******************************
		 *         TRACE_GC FLAG        *
		 *******************************/

/* With the flag trace_gc, stack GC and stack shifts report what they
 * did.  They cannot do so immediately: printing a message calls
 * Prolog, which is not allowed while the stacks are being collected or
 * shifted, and writing to user_error may call Prolog if this is a
 * Prolog defined stream.  Therefore they queue an event and raise
 * SIG_TRACE_GC, which calls print_gc_trace() at a safe point.
 */

#define queue_gc_trace(ev) LDFUNC(queue_gc_trace, ev)
static void
queue_gc_trace(DECL_LD const gc_trace_event *ev)
{ gc_trace_queue *q = &LD->gc.trace;

  if ( q->count < GC_TRACE_QUEUE_SIZE )
    q->events[q->count++] = *ev;
  else
    q->dropped++;

  PL_raise(SIG_TRACE_GC);
}

bool
print_gc_trace(void)
{ GET_LD
  gc_trace_queue *q = &LD->gc.trace;
  bool rc = true;

  while ( rc && q->count > 0 )
  { gc_trace_event ev = q->events[0];

    q->count--;
    memmove(&q->events[0], &q->events[1], q->count*sizeof(q->events[0]));

    switch(ev.type)
    { case GC_TRACE_GC:
      case GC_TRACE_MINOR_GC:
	rc = printMessage(ATOM_informational,
		     PL_FUNCTOR_CHARS, "gc", 1,
		       PL_FUNCTOR_CHARS,
			 ev.type == GC_TRACE_GC ? "done" : "minor", 7,
			 PL_INT64, (int64_t)ev.v[0],	/* global gained */
			 PL_INT64, (int64_t)ev.v[1],	/* trail gained */
			 PL_DOUBLE, ev.time,
			 PL_INT64, (int64_t)ev.v[2],	/* global used */
			 PL_INT64, (int64_t)ev.v[3],	/* trail used */
			 PL_INT64, (int64_t)ev.v[4],	/* global free */
			 PL_INT64, (int64_t)ev.v[5]);	/* trail free */
	break;
      case GC_TRACE_SHIFT:
	rc = printMessage(ATOM_informational,
		     PL_FUNCTOR_CHARS, "shift", 1,
		       PL_FUNCTOR_CHARS, "done", 4,
			 PL_INT64, (int64_t)ev.v[0],	/* local size */
			 PL_INT64, (int64_t)ev.v[1],	/* global size */
			 PL_INT64, (int64_t)ev.v[2],	/* trail size */
			 PL_DOUBLE, ev.time);
	break;
    }
  }

  if ( !rc )				/* exception: discard the rest; */
					/* the caller propagates it */
  { q->count = 0;
    q->dropped = 0;
  } else if ( q->dropped )
  { int64_t dropped = q->dropped;

    q->dropped = 0;
    rc = printMessage(ATOM_informational,
		      PL_FUNCTOR_CHARS, "gc", 1,
			PL_FUNCTOR_CHARS, "dropped", 1,
			  PL_INT64, dropped);
  }

  return rc;
}


#if O_DEBUG || defined(O_MAINTENANCE)
#define INTBITS (sizeof(int)*8)
#define REGISTER_STARTS 0x2

#if O_DEBUG
static void
alloc_start_map()
{ GET_LD
  size_t gsize = gTop+1-gBase;
  size_t ints = (gsize+INTBITS-1)/INTBITS;

  start_map = malloc(ints*sizeof(int));
  memset(start_map, 0, ints*sizeof(int));
}
#endif

#define set_start(m) LDFUNC(set_start, m)
static void
set_start(DECL_LD Word m)
{ size_t i = m-gBase;
  int bit = i % INTBITS;
  size_t at  = i / INTBITS;

  start_map[at] |= 1<<(bit-1);
}


#define is_start(m) LDFUNC(is_start, m)
static bool
is_start(DECL_LD Word m)
{ size_t i = m-gBase;
  int bit = i % INTBITS;
  size_t at  = i / INTBITS;

  return (start_map[at] & 1<<(bit-1)) != 0;
}


bool
scan_global(int flags)
{ GET_LD
  Word current, next;
  int errors = 0;
  intptr_t cells = 0;
  int marked = (flags & true);
  int regstart = start_map && (flags & REGISTER_STARTS) != 0;

  for( current = gBase; current < gTop; current = next )
  { size_t offset;

    if ( regstart )
      set_start(current);
    cells++;

    if ( tagex(*current) == TAGEX_VARINFO )
      Sdprintf("read/1 varref at %p\n", current);
    /* TAG_VAR+value is used by sweep_global_mark() */
    if ( tag(*current) == TAG_VAR && !marked && *current != 0 )
    { Sdprintf("Unexpected varref to %zd at %zd\n",
	       valVar(*current), current-gBase);
      trap_gdb();
    }

    if ( (!marked && is_marked(current)) || is_first(current) )
    { char pbuf[256];
      char vbuf[256];

      Sdprintf("!Illegal cell in global stack (up) at %s (*= %s)\n",
	       print_addr(current, pbuf), print_val(*current, vbuf));
      trap_gdb();

      if ( ++errors > 10 )
      { Sdprintf("...\n");
	break;
      }
    }

    offset = offset_cell(current);
    next = current+offset+1;
    if ( offset > 0 )
    { if ( offset_cell(next-1) != offset )
      { errors++;
	Sdprintf("ERROR: Illegal indirect cell on global stack at %p-%p\n"
		 "       tag=%d, offset=%zd\n",
		 current, next, (int)(tag(*current)), offset);
	trap_gdb();
      }
    } else if ( !marked )
    { if ( isRef(*current) )
      { if ( !onStack(global, unRef(*current)) )
	{ char b1[64], b2[64];

	  Sdprintf("ERROR: ref at %s not on global (*=%s)\n",
		   print_addr(current, b1), print_val(*current, b2));
	  trap_gdb();
	}
      } else if ( isIndirect(*current) )
      { if ( !onStack(global, valIndirectP(*current)) )
	{ char b1[64], b2[64];

	  Sdprintf("ERROR: indirect at %s not on global (*=%s)\n",
		   print_addr(current, b1), print_val(*current, b2));
	  trap_gdb();
	}
      }
    }
  }
  if ( regstart )
    set_start(gTop);

  for( current = gTop - 1; current >= gBase; current-- )
  { cells--;
    current -= offset_cell(current);
    if ( (!marked && is_marked(current)) || is_first(current) )
    { Sdprintf("!Illegal cell in global stack (down) at %p (*= 0x%" PRIxPTR ")\n",
	       current, *current);
      if ( ++errors > 10 )
      { Sdprintf("...\n");
	break;
      }
    }
  }

  if ( !errors && cells != 0 )
    sysError("Different count of cells upwards and downwards: %ld\n", cells);

  return errors == 0;
}


static void
check_mark(mark *m)
{ GET_LD

  assert(onTrailArea(m->trailtop.as_ptr));
  assert(onGlobalArea(m->globaltop.as_ptr));
  assert(onGlobalArea(m->saved_bar.as_ptr));
  assert(m->saved_bar.as_ptr <= m->globaltop.as_ptr);
  if ( start_map )
  { assert(is_start(m->globaltop.as_ptr));
    assert(is_start(m->saved_bar.as_ptr));
  }
}


static QueryFrame
check_environments(LocalFrame fr, Code PC, Word key)
{ GET_LD

  if ( fr == NULL )
    return NULL;

  assert(wasFrame(fr));

  for(;;)
  { int slots, n;
    Word sp;

    if ( ison(fr, FR_MARKED) )
      return NULL;			/* from choicepoints only */
    set(fr, FR_MARKED);
    local_frames++;
    clearUninitialisedVarsFrame(fr, PC);

    assert(onStack(local, fr));

    DEBUG(MSG_GC_CHECK,
	  Sdprintf("Check [%ld] %s (PC=%d):",
		   levelFrame(fr),
		   predicateName(fr->predicate),
		   (isoff(fr->predicate, P_FOREIGN) && PC)
		   ? (PC-fr->clause->value.clause->codes)
		   : 0));

    slots = slotsInFrame(fr, PC);
    sp = argFrameP(fr, 0);
    for( n=0; n < slots; n++ )
    { *key += checkData(&sp[n]);
    }
    DEBUG(MSG_GC_CHECK, Sdprintf(" 0x%lx\n", key));

    PC = fr->programPointer;
    if ( fr->parent )
      fr = fr->parent;
    else
    { QueryFrame qf = queryOfFrame(fr);
      DEBUG(MSG_GC_CHECK,
	    Sdprintf("*** Query %s\n", predicateName(qf->frame.predicate)));
      return qf;
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Unfortunately the key returned by check_choicepoints() is not constant
due to `early reset' optimisation.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static word
check_choicepoints(Choice ch)
{ GET_LD
  word key = 0L;

  for( ; ch; ch = ch->parent )
  { if ( !ch->parent )
      assert(ch->type == CHP_TOP);
    choice_count++;
    check_mark(&ch->mark);
    check_environments(ch->frame,
		       ch->type == CHP_JUMP ? ch->value.pc : NULL,
		       &key);
  }

  return key;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) argument_stack_to_term_refs() uses TAG_ATTVAR
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

word
check_foreign(void)
{ GET_LD
  FliFrame ff;
  word key = 0L;

  for(ff = fli_context; ff; ff = ff->parent )
  { Word sp = refFliP(ff, 0);
    int n = ff->size;

    FLI_ASSERT_VALID(ff);
    if ( ff->parent )
    { assert(ff->parent < ff);
      assert(onStack(local, ff->parent));
    }

    for(n=0 ; n < ff->size; n++ )
      key += checkDataEx(&sp[n], CHK_DATA_NOATTVAR_CHAIN); /* see (*) */

    if ( isRealMark(ff->mark) )
      check_mark(&ff->mark);
  }

  return key;
}


#ifdef O_DESTRUCTIVE_ASSIGNMENT
static word
check_trail(void)
{ GET_LD
  TrailEntry te = tTop - 1;
  word key = 0;

  for( ; te >= tBase; te-- )
  { Word gp;

    if ( isTrailVal(te->address) )
    { gp = trailValP(te->address);

      assert(onGlobal(gp));
      key += checkDataEx(gp, CHK_DATA_NOATTVAR_CHAIN);
      assert(te > tBase);
      te--;
      assert(!isTrailVal(te->address));
#ifdef O_DEBUG
    } else if ( DEBUGGING(CHK_SECURE) )
    { if ( onGlobalArea(te->address) )
      { if ( !onStack(global, te->address) )
	{ char b1[64], b2[64], b3[64];

	  Sdprintf("Trail entry at %s not on global stack: %s (*=%s)\n",
		   print_addr((Word)te, b1),
		   print_addr(te->address, b2),
		   print_val(*te->address, b3));
	}
      }
#endif
    }
  }

  return key;
}
#endif /*O_DESTRUCTIVE_ASSIGNMENT*/


static word
check_new_arguments(vm_state *state)
{ word key = 0L;

  if ( state->lNext )
  { Word sp = argFrameP(state->lNext, 0);
    int slots = state->new_args;

    for( ; slots-- > 0; sp++ )
      key += checkData(sp);
  }

  return key;
}

#define HAVE_CHECK_STACKS 1

word
checkStacks(void *state_ptr)
{ GET_LD
  LocalFrame fr;
  Choice ch;
  QueryFrame qf;
  Code PC;
  word key = 0L;
  vm_state state_buf;
  vm_state *state;

  if ( state_ptr )
  { state = state_ptr;
  } else
  { state = &state_buf;
    get_vmi_state(LD->query, state);
  }

  assert(scan_global(false));
  if ( LD->attvar.attvars )
    checkData(LD->attvar.attvars);

  local_frames = 0;
  choice_count = 0;

  key += check_new_arguments(state);
  fr = state->frame;
  ch = state->choice;
  PC = state->pc_start_vmi;
  while(fr)
  { qf = check_environments(fr, PC, &key);
    assert(qf->magic == QID_MAGIC);

    DEBUG(MSG_GC_CHECK, Sdprintf("%ld\n", key));
    check_choicepoints(ch);		/* Do not update key; see above */
    if ( qf->parent )			/* same code in mark_stacks() */
    { QueryFrame pqf = qf->parent;

      assert(pqf->magic == QID_MAGIC);
      if ( (fr = pqf->registers.fr) )
      { PC = startOfVMI(pqf);
      } else
      { fr = qf->saved_environment;
	PC = NULL;
      }
      ch = qf->saved_bfr;
    } else
      break;
  }

  DEBUG(CHK_SECURE, trailtops_marked = choice_count);

  unmark_stacks(state->frame, state->choice, FR_MARKED);

  assert(local_frames == 0);
  assert(choice_count == 0);

  key += check_foreign();
  DEBUG(MSG_GC_CHECK, Sdprintf("Foreign: %ld\n", key));
#ifdef O_DESTRUCTIVE_ASSIGNMENT
  /*key +=*/ check_trail();
#endif

  if ( state == &state_buf )
    restore_vmi_state(state);

  DEBUG(MSG_GC_CHECK, Sdprintf("Final: %ld\n", key));
  return key;
}


static
PRED_IMPL("$check_stacks", 1, check_stacks, 0)
{ char *s = NULL;

  if ( PL_get_atom_chars(A1, &s) )
    Sdprintf("[thread %d] Checking stacks [%s] ...",
	     PL_thread_self(), s);

  checkStacks(NULL);
  if ( s )
     Sdprintf(" (done)\n");

  succeed;
}

#endif /* O_DEBUG */

bool
PL_check_stacks(void)
{
#ifdef HAVE_CHECK_STACKS
  (void)checkStacks(NULL);
  return true;
#else
  return false;
#endif
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
About synchronisation with atom-gc (AGC). GC can run fully concurrent in
different threads as it only  affects   the  runtime stacks. AGC however
must sweep the other threads. It can only do so if these are in a fairly
sane   state,   which   isn't   the   case    during   GC.   The   mutex
LD->thread.scan_lock is used to avoid GC during AGC.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define enterGC(_) LDFUNC(enterGC, _)
static void
enterGC(DECL_LD)
{
#ifdef O_PLMT
  if ( !LD->gc.active )
    simpleMutexLock(&LD->thread.scan_lock);
  LD->gc.active++;
#endif
}

#define leaveGC(_) LDFUNC(leaveGC, _)
static void
leaveGC(DECL_LD)
{
#ifdef O_PLMT
  if ( --LD->gc.active == 0 )
    simpleMutexUnlock(&LD->thread.scan_lock);
#endif
}

		 /*******************************
		 *    GENERATIONAL COLLECTION	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Generational (segmented) GC, enabled by the flag gc_generational.  See
doc/gc-generational.md.  After each GC LD->gen_bar is set to gTop.  The
old generation is below this bar.  Old cells that may point into the
young generation are found on the trail (bindings below LD->mark_bar)
and in the remembered set.  The latter holds all other stores into old
cells: untrailed bindings (Trail(),  varBindConst(),  GTrail(),
TrailAssignment()), nb_setarg/3 and friends and gen_assign().  Note
that the barrier must not change what is trailed, as that would change
what is undone on backtracking.

A minor GC only marks and compacts the young generation. The old cells
that point into the young generation are copied into term references
before marking and their relocated values are written back after the
GC.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define GEN_REMEMBERED_MAX (1<<20)

static int // cmp_t, but that does not satisfy qsort()
cmp_word_ptr(const void *p1, const void *p2)
{ Word w1 = *(Word*)p1;
  Word w2 = *(Word*)p2;

  return SCALAR_TO_CMP(w1, w2);
}

/* Sort the remembered set and delete duplicates.  Repeated stores into
   the same few old cells, e.g., using nb_setarg/3, add an entry for
   each store.
*/

#define gen_compact_remembered(_) LDFUNC(gen_compact_remembered, _)
static void
gen_compact_remembered(DECL_LD)
{ size_t n = LD->gc.remembered.count;

  if ( n > 1 )
  { Word *a = LD->gc.remembered.addrs;
    size_t o = 1;

    qsort(a, n, sizeof(Word), cmp_word_ptr);
    for(size_t i=1; i<n; i++)
    { if ( a[i] != a[o-1] )
	a[o++] = a[i];
    }
    LD->gc.remembered.count = o;
  }
}

void
gen_remember(DECL_LD Word p)
{ size_t c = LD->gc.remembered.count;

  if ( c > 0 && LD->gc.remembered.addrs[c-1] == p )
    return;
  if ( c == LD->gc.remembered.size )
  { size_t size = c;

    if ( c > 0 )
    { gen_compact_remembered();
      c = LD->gc.remembered.count;
    }
    if ( size == 0 || c > size/2 )	/* compaction did not pay off */
    { size_t nsize = size ? size*2 : 256;
      Word *n;

      if ( nsize > GEN_REMEMBERED_MAX ||
	   !(n = realloc(LD->gc.remembered.addrs, nsize*sizeof(Word))) )
      { if ( c == size )
	{ LD->gc.remembered.overflow = true;
	  return;
	}
      } else
      { LD->gc.remembered.addrs = n;
	LD->gc.remembered.size = nsize;
      }
    }
  }
  LD->gc.remembered.addrs[c] = p;
  LD->gc.remembered.count = c+1;
}

#define gen_forget(_) LDFUNC(gen_forget, _)
static void
gen_forget(DECL_LD)
{ LD->gc.remembered.count = 0;
  LD->gc.remembered.overflow = false;
}

/* Decide on a minor GC. Called before gcEnsureSpace() */

#define gen_minor_gc(reason) LDFUNC(gen_minor_gc, reason)
static bool
gen_minor_gc(DECL_LD gc_reason_t reason)
{ size_t old;

  if ( LD->gc.force_major )
  { LD->gc.force_major = false;
    return false;
  }
  if ( !truePrologFlag(PLFLAG_GC_GENERATIONAL) || reason == GC_USER || LD->gc.remembered.overflow ||
       LD->trim_stack_requested )
    return false;
  if ( LD->gen_bar <= gBase || LD->gen_bar > gTop )
    return false;
  old = LD->gen_bar - gBase;
  if ( old > 2*LD->gc.major_live + 1024*1024/sizeof(word) )
    return false;
  if ( LD->gc.minor_count >= 50 )
    return false;

  return true;
}

#define gen_points_young(p) LDFUNC(gen_points_young, p)
static inline bool
gen_points_young(DECL_LD Word p)
{ word w = *p;

  return ( isGlobalPtr(w) &&
	   valPtr(w) >= LD->gc.young_base &&
	   valPtr(w) < gTop );
}

/* Scan the trail and remembered set for old cells pointing into the
   young generation.  If `collect` is true, add the addresses to
   LD->gc.gen_roots.  Returns the count.
*/

#define gen_scan_roots(collect) LDFUNC(gen_scan_roots, collect)
static size_t
gen_scan_roots(DECL_LD bool collect)
{ size_t count = 0;
  Word yb = LD->gc.young_base;

  if ( yb == gBase )
    return 0;

  for(TrailEntry te = tBase; te < tTop; te++)
  { Word p = te->address;

    if ( !isTrailVal(p) && p >= gBase && p < yb &&
	 gen_points_young(p) )
    { if ( collect )
	LD->gc.gen_roots.addrs[count] = p;
      count++;
    }
  }
  for(size_t i=0; i<LD->gc.remembered.count; i++)
  { Word p = LD->gc.remembered.addrs[i];

    if ( p >= gBase && p < yb && gen_points_young(p) )
    { if ( collect )
	LD->gc.gen_roots.addrs[count] = p;
      count++;
    }
  }

  return count;
}

#ifdef O_DEBUG
/* Verify that all old cells that point into the young generation are
   in LD->gc.gen_roots.  Must be called after collecting the roots and
   before marking.
*/

#define gen_verify(_) LDFUNC(gen_verify, _)
static void
gen_verify(DECL_LD)
{ size_t n = LD->gc.gen_roots.count;
  Word *sorted = malloc((n+1)*sizeof(Word));
  Word yb = LD->gc.young_base;
  size_t missing = 0;

  memcpy(sorted, LD->gc.gen_roots.addrs, n*sizeof(Word));
  qsort(sorted, n, sizeof(Word), cmp_word_ptr);

  for(Word p = gBase; p < yb; p += offset_cell(p)+1)
  { if ( isIndirectHdr(*p) )
      continue;
    if ( gen_points_young(p) &&
	 !bsearch(&p, sorted, n, sizeof(Word), cmp_word_ptr) )
    { if ( missing++ < 10 )
      { Sdprintf("GEN: missing root in GC %lld: global+%zd "
		 "(= 0x%llx -> global+%zd)\n",
		 (long long)LD->gc.stats.totals.collections+1,
		 (size_t)(p-gBase), (unsigned long long)*p,
		 (size_t)(valPtr(*p)-gBase));
	for(Word q = p-8; q <= p+2; q++)
	{ if ( q < gBase )
	    continue;
	  if ( isFunctor(*q) )
	    Sdprintf("  global+%zd: %s/%zd\n", (size_t)(q-gBase),
		     stringAtom(nameFunctor(*q)), arityFunctor(*q));
	  else
	    Sdprintf("  global+%zd: 0x%llx\n", (size_t)(q-gBase),
		     (unsigned long long)*q);
	}
	Word t = valPtr(*p);
	if ( isFunctor(*t) )
	  Sdprintf("  target: %s/%zd\n",
		   stringAtom(nameFunctor(*t)), arityFunctor(*t));
      }
    }
  }
  free(sorted);

  if ( missing )
    sysError("GEN: %zd missing old-to-young pointers", missing);
}

/* gen_verify_enabled() is true when the debug topic MSG_GC_GEN_VERIFY
   is active: prolog_debug('MSG_GC_GEN_VERIFY').  Debug builds only.
*/

#define gen_verify_enabled() DEBUGGING(MSG_GC_GEN_VERIFY)

/* Verify there are no GC mark bits left on the global stack */

#define gen_check_no_marks(where) LDFUNC(gen_check_no_marks, where)
static void
gen_check_no_marks(DECL_LD const char *where)
{ size_t bad = 0;

  for(Word p = gBase; p < gTop; p += offset_cell(p)+1)
  { if ( (*p & (MARK_MASK|FIRST_MASK)) )
    { if ( bad++ < 10 )
	Sdprintf("GEN: %s of GC %lld: mark bits at global+%zd (0x%llx)\n",
		 where, (long long)LD->gc.stats.totals.collections+1,
		 (size_t)(p-gBase), (unsigned long long)*p);
    }
  }
  if ( bad )
    sysError("GEN: %zd cells with mark bits", bad);
}


#else
#define gen_verify_enabled()	false
#define gen_verify()		(void)0
#define gen_check_no_marks(where) (void)0
#endif /*O_DEBUG*/

/* Copy the values of the old cells that point into the young
   generation into term references, so the normal machinery marks and
   relocates them.
*/

#define gen_roots_to_term_refs(_) LDFUNC(gen_roots_to_term_refs, _)
static fid_t
gen_roots_to_term_refs(DECL_LD)
{ size_t n;

  if ( gen_verify_enabled() )
    gen_check_no_marks("start");
  if ( LD->gc.young_base == gBase )
    return 0;

  n = gen_scan_roots(false);
  if ( n > LD->gc.gen_roots.size )
  { size_t nsize = n+n/2+16;
    Word *a = realloc(LD->gc.gen_roots.addrs, nsize*sizeof(Word));

    if ( !a )
      outOfCore();
    LD->gc.gen_roots.addrs = a;
    LD->gc.gen_roots.size = nsize;
  }
  LD->gc.gen_roots.count = gen_scan_roots(true);
  assert(LD->gc.gen_roots.count == n);

  if ( gen_verify_enabled() )
    gen_verify();

  fid_t fid = PL_open_foreign_frame();
  for(size_t i=0; i<n; i++)
  { term_t t = PL_new_term_ref_noshift();

    assert(t);
    *valTermRef(t) = *LD->gc.gen_roots.addrs[i];
  }

  return fid;
}

/* If survivors are not promoted, backtracking may restore a young saved
   value of a trailed assignment into an old cell.  Such cells must be
   in the remembered set.  Called after untag_trail().
*/

#define gen_remember_trailed_assignments(_) \
	LDFUNC(gen_remember_trailed_assignments, _)
static void
gen_remember_trailed_assignments(DECL_LD)
{ for(TrailEntry te = tBase+1; te < tTop; te++)
  { if ( isTrailVal(te->address) )
    { Word gp = trailValP(te->address);
      Word p  = te[-1].address;

      if ( p >= gBase && p < LD->gc.young_base && gen_points_young(gp) )
	gen_remember(p);
    }
  }
}

/* Write the relocated values back into the old cells.  If the young
   generation is not promoted (keep is true), the GC may have deleted
   the trail entries for some of these cells.  Hence, we must add them
   to the remembered set.  The roots include all old cells from the
   remembered set that point into the young generation, so we rebuild
   the remembered set from the roots rather than appending to it.  The
   remaining old cells do not point into the young generation.  Only
   backtracking can change that without passing the write barrier, and
   gen_remember_trailed_assignments() deals with that.  Appending made
   the remembered set double with each minor GC (GitHub issue #1669).
*/

#define gen_term_refs_to_roots(fid, keep) \
	LDFUNC(gen_term_refs_to_roots, fid, keep)
static void
gen_term_refs_to_roots(DECL_LD fid_t fid, bool keep)
{ if ( fid )
  { FliFrame fr = (FliFrame) valTermRef(fid);
    Word fp = (Word)(fr+1);
    size_t n = LD->gc.gen_roots.count;

    assert(fr->size == n);
    if ( keep )
      gen_forget();
    for(size_t i=0; i<n; i++)
    { Word p = LD->gc.gen_roots.addrs[i];

      *p = *fp++;
      if ( keep && gen_points_young(p) )
	gen_remember(p);
    }
    if ( keep )
      gen_compact_remembered();

    PL_close_foreign_frame(fid);
  }
  LD->gc.gen_roots.count = 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Returns: < 0: (local) overflow; true: ok; false: shifted;

If gcEnsureSpace() returns overflow or out-of-stack, it has restored the
given vm-state.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define gcEnsureSpace(state) LDFUNC(gcEnsureSpace, state)
static boolex_t
gcEnsureSpace(DECL_LD vm_state *state)
{ boolex_t rc = true;
  size_t lneeded;

  /* PL_open_foreign_frame() demands this above the frame itself */
  lneeded = MINFOREIGNSIZE*sizeof(word);
  /* gvars_to_term_refs() always opens a frame */
  lneeded += sizeof(struct fliFrame) + LD->gvar.grefs*sizeof(word);
  if ( LD->frozen_bar )
    lneeded += sizeof(gc_wordptr);
  if ( LD->gc.young_base > gBase )
    lneeded += sizeof(struct fliFrame) + gen_scan_roots(false)*sizeof(word);
  if ( state->save_argp )
    lneeded += sizeof(struct fliFrame) + (aTop+1-aBase)*sizeof(word);
  if ( LD->attvar.call_residue_vars_count && LD->attvar.attvars )
  { size_t protect = count_need_protection_attvars();
    lneeded += sizeof(struct fliFrame) + protect*sizeof(word);
  }

  if ( (char*)lTop + lneeded > (char*)lMax )
  { if ( (char*)lTop + lneeded > (char*)lMax + LD->stacks.local.spare )
    { boolex_t rc2;

      restore_vmi_state(state);
      if ( (rc2=growLocalSpace(lneeded, ALLOW_SHIFT)) != true )
	return rc2;
      rc = false;
    } else
    { enableSpareStack((Stack)&LD->stacks.local, true);
    }
  }

  return rc;
}


#if O_DEBUG
/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Validate the chain of foreign frames and that term references that hold
a local reference point into the local stack.  On failure we print the
damaged memory and abort.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define onLocalUsed(p) \
	((void*)(p) >= (void*)lBase && (void*)(p) < (void*)lTop && \
	 (uintptr_t)(p)%sizeof(word) == 0)

#define bad_fli_frame(where, msg, fr, child, at) \
	LDFUNC(bad_fli_frame, where, msg, fr, child, at)
static void
bad_fli_frame(DECL_LD const char *where, const char *msg,
	      FliFrame fr, FliFrame child, Word at)
{ int n = 0;

  Sdprintf("\nFLI frame check (%s): %s\n", where, msg);
  Sdprintf("  frame=%p, child=%p, at=%p\n", fr, child, at);
  Sdprintf("  lBase=%p, lTop=%p, lMax=%p, gBase=%p, gTop=%p\n",
	   lBase, lTop, lMax, gBase, gTop);
  Sdprintf("  fli_context=%p, environment_frame=%p\n",
	   fli_context, environment_frame);

  for(FliFrame f=fli_context; onLocalUsed(f) && n < 20; f=f->parent, n++)
  { Sdprintf("  [%d] %p: size=%zd, parent=%p\n", n, f, f->size, f->parent);
    if ( f == fr || f->parent >= f )
      break;
  }

  if ( onLocalUsed(at) )		/* dump around the damage */
  { Word s = at-(Word)lBase > 16 ? at-16 : (Word)lBase;
    Word e = (Word)lTop-at > 32 ? at+32 : (Word)lTop;

    for( ; s<e; s++ )
      Sdprintf("  %s %p: 0x%016llx\n", s == at ? "->" : "  ",
	       s, (unsigned long long)*s);
  }

  sysError("Damaged foreign frame (%s): %s", where, msg);
}

#define check_fli_frames(where) LDFUNC(check_fli_frames, where)
static void
check_fli_frames(DECL_LD const char *where)
{ FliFrame child = NULL;

  for(FliFrame fr = fli_context; fr; child = fr, fr = fr->parent)
  { Word end = child ? (Word)child : (Word)lTop;

    if ( unlikely(!onLocalUsed(fr) || (Word)(fr+1) > end) )
    { bad_fli_frame(where, child ? "bad parent" : "bad fli_context",
		    fr, child, (Word)child);
      return;
    }
    if ( unlikely(fr->size > (size_t)(end-(Word)(fr+1))) )
    { bad_fli_frame(where, "bad size", fr, child, (Word)fr);
      return;
    }

    Word sp = refFliP(fr, 0);
    for(size_t n = fr->size; n-- > 0; sp++)
    { if ( unlikely(isLocalRef(*sp)) && !onLocalUsed(unRef(*sp)) )
      { bad_fli_frame(where, "bad local reference", fr, child, sp);
	return;
      }
    }
  }
}
#endif /*O_DEBUG*/


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
garbageCollect() returns one of true (ok),   false (blocked or exception
in printMessage()) or *_OVERFLOW if the   local  stack cannot accomodate
the term-references for saving ARGP and   global variables or the stacks
remain too tight after running GC and  the stacks cannot be extended due
to the stack_limit.

(*) We call trimStacks()  to  reactivate   the  `spare  stacks'  and, if
LD->trim_stack_requested is true, to shrink the  stacks (this happens at
the end of  handling  a  stack  overflow   exception).  This  is  a  bit
complicated:

  - We must call trimStacks() after unblockGC(), otherwise the stacks
    cannot be shifted.
  - We must include ARGP in lTop when in `body' mode.  To do this, we
    save the value computed by get_vmi_state(). We cannot use
    get_vmi_state()/restore_vmi_state() because these do not anticipate
    a stack shift.
  - We must do unblockSignals() afterwards to avoid signal handling to
    mess with the computed stack values.

Thanks to Keri Harris for figuring out why   we must include ARGP in our
lTop.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

boolex_t
garbageCollect(gc_reason_t reason)
{ GET_LD
  vm_state state;
  LocalFrame safeLTop;			/* include ARGP in body mode */
  term_t preShiftLTop;			/* safe over trimStacks() (shift) */
  int verbose = truePrologFlag(PLFLAG_TRACE_GC) && !LD->in_print_message;
  int no_mark_bar;
  boolex_t rc;
  fid_t gvars, astack, attvars, genroots;
  bool minor;
  size_t old_size;			/* size of the old generation */
  gc_wordptr *saved_bar_at;		/* LD->frozen_bar placed on top of local stack */
#ifdef O_PROFILE
  struct call_node *prof_node = NULL;
#endif
  gc_stat *stats;

  if ( gc_status.blocked || !truePrologFlag(PLFLAG_GC) )
    return false;

  gc_stat_start(&LD->gc.stats, reason);

  assert(LD->fast_condition == NULL);
  save_backtrace("GC");

  get_vmi_state(LD->query, &state);
  safeLTop = lTop;
  DEBUG(CHK_SECURE, check_fli_frames("GC entry"));
  minor = gen_minor_gc(reason);
  if ( minor )
    gen_compact_remembered();
  LD->gc.young_base = minor ? LD->gen_bar : gBase;
  if ( (rc=gcEnsureSpace(&state)) < 0 )
  { LD->gc.young_base = NULL;
    return rc;
  } else if ( rc == false )		/* shifted; reload */
  { get_vmi_state(LD->query, &state);
  }
  LD->gc.young_base = minor ? LD->gen_bar : gBase;
  old_size = LD->gc.young_base - gBase;
  if ( !minor )				/* a major GC moves everything */
    LD->gen_bar = gBase;		/* gen_bar is invalid during GC */

  enterGC();
#ifndef UNBLOCKED_GC
  blockSignals(&LD->gc.saved_sigmask);
#endif
  blockGC(0);			/* avoid recursion due to */
  PL_clearsig(SIG_GC);

  gc_status.active = true;

  if ( (no_mark_bar=(LD->mark_bar == NO_MARK_BAR)) )
    LD->mark_bar = gTop;		/* otherwise we cannot relocate */

#ifdef O_PROFILE
  if ( LD->profile.active )
    prof_node = profCall(GD->procedures.dgarbage_collect1->definition);
#endif

#if O_DEBUG
  if ( DEBUGGING(CHK_SECURE) )
  { alloc_start_map();
    if ( !scan_global(false|REGISTER_STARTS) )
      sysError("Stack not ok at gc entry");
    checkStacks(&state);
    free(start_map);
    start_map = NULL;

    if ( check_table == NULL )
    { check_table = newHTablePW(256);
      local_table = newHTablePW(256);
    } else
    { clearHTablePW(check_table);
      clearHTablePW(local_table);
    }

    mark_base = mark_top = malloc(usedStack(global));
    relocated_check = true;
  }
#endif

  needs_relocation  = 0;
  relocation_chains = 0;
  relocation_cells  = 0;
  relocated_cells   = 0;
  local_marked	    = 0;
  marks_swept	    = 0;
  marks_unswept	    = 0;
  LD->gc.marked_attvars = false;

  setVar(*gTop);	/* always one space; see initPrologStacks() */
  tTop->address = 0;	/* gMax-- and tMax-- */

  attvars = link_attvars();
  astack = argument_stack_to_term_refs(&state);
  gvars = gvars_to_term_refs(&saved_bar_at);
  genroots = gen_roots_to_term_refs();
  save_grefs();
  DEBUG(CHK_SECURE, check_fli_frames("before mark"));
  DEBUG(CHK_SECURE, check_foreign());
  tag_trail();
  mark_phase(&state);

  DEBUG(MSG_GC_PROGRESS, Sdprintf("Compacting trail\n"));
  compact_trail();
  collect_phase(&state, saved_bar_at);
  restore_frozen_bar(saved_bar_at);
  restore_grefs();
  untag_trail();
  clean_attvar_chain();

  gen_term_refs_to_roots(genroots, state.global_argp);
  if ( minor && state.global_argp )
    gen_remember_trailed_assignments();
  if ( gen_verify_enabled() )
    gen_check_no_marks(minor ? "end(minor)" : "end(major)");
  term_refs_to_gvars(gvars, saved_bar_at);
  term_refs_to_argument_stack(&state, astack);
  restore_attvars(attvars);

					/* LD->mark_bar is not relocated */
  if ( LD->mark_bar > gTop )		/* see gen_bar.  Keep it safe */
    LD->mark_bar = gTop;
  if ( minor )
  { LD->gc.minor_count++;
  } else
  { LD->gc.minor_count = 0;
    LD->gc.major_live = gTop-gBase;
  }
  if ( !truePrologFlag(PLFLAG_GC_GENERATIONAL) )
  { LD->gen_bar = gBase;		/* no old generation: no barrier */
    gen_forget();
  } else if ( !state.global_argp )	/* promote all survivors */
  { LD->gen_bar = gTop;
    gen_forget();
  } else if ( !minor )
  { LD->gen_bar = gBase;
    gen_forget();
  }
  LD->gc.young_base = NULL;
  assert(LD->mark_bar <= gTop);

  DEBUG(CHK_SECURE,
	{ assert(trailtops_marked == 0);
	  if ( !scan_global(false) )
	    sysError("Stack not ok after gc; gTop = %p", gTop);
	  free(mark_base);
	});

  DEBUG(CHK_SECURE,
	{ memset(gTop, 0xFB, (char*)gMax-(char*)gTop);
	  memset(tTop, 0xFB, (char*)tMax-(char*)tTop);
	  checkStacks(&state);
	});

  restore_vmi_state(&state);
  assert(!LD->query ||
	 !LD->query->registers.fr ||
	 state.frame == LD->query->registers.fr);
  if ( no_mark_bar )
    LD->mark_bar = NO_MARK_BAR;
  gc_status.active = false;
  unblockGC(0);
  LD->gc.inferences = LD->statistics.inferences;

  preShiftLTop = consTermRef(lTop);		/* see (*) above */
  lTop = safeLTop;
  trimStacks(LD->trim_stack_requested);
  lTop = (LocalFrame)valTermRef(preShiftLTop);

#ifndef UNBLOCKED_GC
  unblockSignals(&LD->gc.saved_sigmask);
#endif
  leaveGC();

  stats = gc_stat_end(&LD->gc.stats, minor);

#ifdef O_PROFILE
  if ( prof_node && LD->profile.active ) /* after gc_stat_end(): the */
    profExit(prof_node);		/* profiler adds the gained memory */
#endif

  if ( verbose )
  { gc_trace_event ev =
      { .type = minor ? GC_TRACE_MINOR_GC : GC_TRACE_GC,
	.v    = { stats->global_before - stats->global_after,
		  stats->trail_before  - stats->trail_after,
		  stats->global_after, stats->trail_after,
		  roomStack(global), roomStack(trail)
		},
	.time = stats->gc_time
      };

    queue_gc_trace(&ev);
  }

  if ( minor &&				/* minor GC did not free enough */
       old_size > LD->gc.major_live + LD->gc.major_live/4 &&
       ( tight((Stack)&LD->stacks.global) ||
	 tight((Stack)&LD->stacks.trail) ) )
  { LD->gc.force_major = true;		/* avoid growing the stacks */
    return garbageCollect(reason);
  }

  return shiftTightStacks();
}

foreign_t
pl_garbage_collect(term_t d)
{
#if O_DEBUG
  GET_LD
  int ol = GD->debug_level;
  int nl;

  if ( d )
  { if ( !PL_get_integer_ex(d, &nl) )
      fail;
    GD->debug_level = nl;
  }
#endif
  garbageCollect(GC_USER);
#if O_DEBUG
  GD->debug_level = ol;
#endif
  succeed;
}


void
blockGC(DECL_LD int flags)
{ if ( !(flags & ALLOW_GC) )
    gc_status.blocked++;
  if ( !(flags & ALLOW_SHIFT) )
    LD->shift_status.blocked++;
}


void
unblockGC(DECL_LD int flags)
{ if ( !(flags & ALLOW_GC) )
    gc_status.blocked--;
  if ( !(flags & ALLOW_SHIFT) )
    LD->shift_status.blocked--;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
makeMoreStackSpace(ssize_t overflow, int flags)

Used in loops where the  low-level   implementation  does  not allow for
stack-shifts.  Returns true or false and raises an exception.

(*) growStacks() may return  true  without   having  created  more stack
space. This can  occur  when  if   a  'tight-stacks'  situation  when we
generally have roomStackP(s)  >  1   and  thus  nextStackSize()  returns
sizeStackP(s). i.e. we can't increase the stacks  but the 1 byte request
is seen as satisfiable.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
makeMoreStackSpace(boolex_t overflow, int flags)
{ GET_LD
  Stack s = NULL;
  unsigned int gc_reason = 0;

  switch(overflow)
  { case LOCAL_OVERFLOW:  s = (Stack)&LD->stacks.local;
			  break;
    case GLOBAL_OVERFLOW: s = (Stack)&LD->stacks.global;
			  gc_reason = GC_GLOBAL_OVERFLOW;
			  break;
    case TRAIL_OVERFLOW:  s = (Stack)&LD->stacks.trail;
			  gc_reason = GC_TRAIL_OVERFLOW;
			  break;
    case MEMORY_OVERFLOW: return raiseStackOverflow(overflow);
    default:		  assert(0);
			  return false;
  }

  if ( LD->exception.processing && s && enableSpareStack(s, true) )
    return true;

  if ( LD->gc.inferences != LD->statistics.inferences &&
       (flags & ALLOW_GC) &&
       gc_reason &&
       garbageCollect(gc_reason) )
    return true;

  if ( (flags & (ALLOW_SHIFT|ALLOW_GC)) )
  { size_t l=0, g=0, t=0;
    size_t oldsize;
    boolex_t rc;

    switch(overflow)
    { case LOCAL_OVERFLOW:  l = 1; break;
      case GLOBAL_OVERFLOW: g = 1; break;
      case TRAIL_OVERFLOW:  t = 1; break;
      default:
	return raiseStackOverflow(overflow);
    }

    oldsize = sizeStackP(s);

    if ( (rc = growStacks(l, g, t)) == true )
    { size_t newsize = sizeStackP(s);

      if ( newsize > oldsize )		/* See (*) */
	return rc;
    } else if ( rc < 0 )
      return raiseStackOverflow(rc);
  }

  return raiseStackOverflow(overflow);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
int f_ensureStackSpace(DECL_LD size_t gcell, size_t tcells int flags)

Makes sure we have the requested amount of space on the global stack
and trail stack. If the space is not available

  1. If allowed, try GC
  2. If GC or SHIFT is allowed, try shifting the stacks
  3. Use the spare stack and raise a GC request.

Returns true, false or *_OVERFLOW

Normally called through the inline function ensureStackSpace_ex() and
the macros ensureTrailSpace() and ensureGlobalSpace()
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

boolex_t
f_ensureStackSpace(DECL_LD size_t gcells, size_t tcells, int flags)
{ if ( hasGlobalSpace_(gcells) && hasTrailSpace(tcells) )
    return true;

  if ( LD->gc.active || LD->exception.processing )
  { enableSpareStack((Stack)&LD->stacks.global, true);
    enableSpareStack((Stack)&LD->stacks.trail,  true);

    if ( hasGlobalSpace_(gcells) && hasTrailSpace(tcells) )
      return true;
  }

  if ( flags )
  { size_t gmin;
    size_t tmin;
    boolex_t rc;

    if ( (flags & ALLOW_GC) && considerGarbageCollect(NULL) )
    { if ( (rc=garbageCollect(GC_GLOBAL_OVERFLOW)) != true )
	return rc;

      if ( hasGlobalSpace_(gcells) && hasTrailSpace(tcells) )
	return true;
    }

    /* Consider a stack-shift.  ALLOW_GC implies ALLOW_SHIFT */

    if ( !hasGlobalSpace_(gcells) || tight((Stack)&LD->stacks.global) )
      gmin = gcells*sizeof(word);
    else
      gmin = 0;

    if ( !hasTrailSpace(tcells) || tight((Stack)&LD->stacks.trail) )
      tmin = tcells*sizeof(TrailEntry*);
    else
      tmin = 0;

    if ( (rc=growStacks(0, gmin, tmin)) != true )
      return rc;
    if ( hasGlobalSpace_(gcells) && hasTrailSpace(tcells) )
      return true;
  }

  if ( !hasGlobalSpace_(gcells) )
    return GLOBAL_OVERFLOW;
  else
    return TRAIL_OVERFLOW;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
growLocalSpace() ensures sufficient local  stack   space.  User code
typically calls the inlined ensureLocalSpace().

NOTE: This is often called from ENSURE_LOCAL_SPACE(), while already lTop
> lMax. The stack-shifter must be able to deal with this.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

boolex_t
growLocalSpace(DECL_LD size_t bytes, int flags)
{ if ( addPointer(lTop, bytes) <= (void*)lMax )
    return true;

  if ( LD->exception.processing || LD->gc.status.active == true )
  { enableSpareStack((Stack)&LD->stacks.local, true);
    if ( addPointer(lTop, bytes) <= (void*)lMax )
      return true;
  }

  if ( !flags )
    goto nospace;

  growStacks(bytes, 0, 0);
  if ( addPointer(lTop, bytes) <= (void*)lMax )
    return true;

nospace:
  return LOCAL_OVERFLOW;
}


		 /*******************************
		 *	   STACK-SHIFTER	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Update the Prolog runtime stacks presuming they have shifted by the
the specified offset.

Memory management description.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define update_pointer(p, offset) \
	do { if ( *p ) *p = addPointer(*p,offset); } while(0)

static inline void
update_wpointer(Word p, intptr_t offset)
{ Word ptr = valPtr(*p);
  word ts  = tagex(*p);

  ptr = addPointer(ptr, offset);
  *p = consPtr(ptr, ts);
}

static void
update_gpointer(Word p, intptr_t gs)
{ word w = *p;

  if ( isGlobalPtr(w) && !isFunctor(w) )
    update_wpointer(p, gs);
}

static void
update_lgpointer(Word p, intptr_t ls, intptr_t gs)
{ word w = *p;

  if ( isGlobalPtr(w) && !isFunctor(w) )
    update_wpointer(p, gs);
  else if ( isLocalPtr(w) )
    update_wpointer(p, ls);
}

		 /*******************************
		 *	   LOCAL STACK		*
		 *******************************/

static void
update_mark(mark *m, intptr_t gs, intptr_t ts)
{ if ( ts )
    update_pointer(&m->trailtop.as_ptr, ts);
  if ( gs )
  { update_pointer(&m->globaltop.as_ptr, gs);
    update_pointer(&m->saved_bar.as_ptr, gs);
  }
}


/* Update pointer if it contains a pointer in the local stack.  Used for
   updating PC, as this might point to a locally compiled clause by
   I_CALL1.
*/

#define update_local_pointer(p, ls) LDFUNC(update_local_pointer, p, ls)

static inline void
update_local_pointer(DECL_LD Code *p, intptr_t ls)
{ if ( onStackArea(local, *p) )
  { DEBUG(MSG_SHIFT_POINTER, Sdprintf(" (local ptr %p)", *p));
    update_pointer(p, ls);
  }
}


#define update_lg_pointer(p, ls, gs) LDFUNC(update_lg_pointer, p, ls, gs)
static inline void
update_lg_pointer(DECL_LD Word *p, intptr_t ls, intptr_t gs)
{ if ( onStackArea(local, *p) )
  { update_pointer(p, ls);
  } else if ( onGlobalArea(*p) )
  { update_pointer(p, gs);
  }
}


#define update_environments(fr, ls, gs) LDFUNC(update_environments, fr, ls, gs)

static void
update_arguments(LocalFrame fr, intptr_t gs)
{ Word sp = argFrameP(fr, 0);
  size_t slots = argSlotsFrame(fr);

  for( ; slots-- > 0; sp++ )
    update_gpointer(sp, gs);
}

static void
update_trie_gen(LocalFrame fr, intptr_t gs)
{ Word   sp = argFrameP(fr, 0);
  Clause cl = fr->clause->value.clause;
  size_t mv = cl->prolog_vars;

  for(; mv-- > 0; sp++)
    update_gpointer(sp, gs);
}


static QueryFrame
update_environments(DECL_LD LocalFrame fr, intptr_t ls, intptr_t gs)
{ if ( fr == NULL )
    return NULL;

  for(;;)
  { assert(inShiftedArea(local, ls, fr));

    if ( ison(fr, FR_MARKED) )
      return NULL;			/* from choicepoints only */
    set(fr, FR_MARKED);
    local_frames++;

    DEBUG(MSG_SHIFT_FRAME,
	  Sdprintf("Shifting frame %p [%ld] %s ... ",
		   fr, levelFrame(fr), predicateName(fr->predicate)));

    if ( ls )				/* update frame pointers */
    { update_pointer(&fr->parent, ls);

      update_local_pointer(&fr->programPointer, ls);
					/* I_CALL1 compiled clause */
      if ( fr->clause )
      { if ( fr->predicate == PROCEDURE_dcall1->definition )
	{ assert(onStackArea(local, fr->clause));
	  update_pointer(&fr->clause, ls);
	  update_pointer(&fr->clause->value.clause, ls);
	} else
	{ if ( onStackArea(local, fr->clause) ) /* reset/shift. See call_continuation/1 */
	    update_pointer(&fr->clause, ls);
	}
      }

      DEBUG(MSG_SHIFT_FRAME, Sdprintf("ok\n"));
    }
    if ( gs )
    { if ( ison(fr->predicate, P_FOREIGN) || !fr->clause )
      { update_arguments(fr, gs);
      } else if ( fr->clause->value.clause->codes[0] == encode(T_TRIE_GEN2) ||
		fr->clause->value.clause->codes[0] == encode(T_TRIE_GEN3) )
      { update_trie_gen(fr, gs);
      } else
      { Word sp = argFrameP(fr, 0);

	for(size_t i = fr->clause->value.clause->prolog_vars; i-- > 0; sp++)
	  update_gpointer(sp, gs);
      }
    }

    if ( fr->parent )
      fr = fr->parent;
    else				/* Prolog --> C --> Prolog calls */
    { QueryFrame query = queryOfFrame(fr);

      if ( ls )
      { update_pointer(&query->parent, ls);
	update_pointer(&query->saved_bfr, ls);
	update_pointer(&query->saved_ltop, ls);
	update_pointer(&query->saved_environment, ls);
	update_pointer(&query->next_environment, ls);
	update_pointer(&query->registers.fr, ls);
	update_local_pointer(&query->registers.pc, ls);
      }
      if ( ls || gs )
      { update_lg_pointer(&query->registers.argp, ls, gs);
      }

      return query;
    }
  }
}


static void
update_choicepoints(Choice ch, intptr_t ls, intptr_t gs, intptr_t ts)
{ GET_LD

  for( ; ch; ch = ch->parent )
  { if ( ls )
    { update_pointer(&ch->frame, ls);
      update_pointer(&ch->parent, ls);
      if ( ch->type == CHP_JUMP )
	update_local_pointer(&ch->value.pc, ls);
    }
    update_mark(&ch->mark, gs, ts);

    DEBUG(MSG_SHIFT_FRAME, Sdprintf("Updated %s for %s ... ",
		      chp_chars(ch),
		      predicateName(ch->frame->predicate)));

    update_environments(ch->frame, ls, gs);
    choice_count++;
    DEBUG(MSG_SHIFT_FRAME, Sdprintf("ok\n"));
  }
}


static void
update_new_arguments(vm_state *state, intptr_t gs)
{ if ( state->lNext )
  { Word sp = argFrameP(state->lNext, 0);
    int slots = state->new_args;

    for( ; slots-- > 0; sp++ )
      update_gpointer(sp, gs);
  }
}


		 /*******************************
		 *	  ARGUMENT STACK	*
		 *******************************/

static void
update_argument(intptr_t ls, intptr_t gs)
{ GET_LD
  Word *p = aBase;
  Word *t = aTop;

  for( ; p < t; p++ )
  { Word ptr = *p;

    DEBUG(CHK_SECURE, assert(onGlobal(ptr) || onLocal(ptr)));

    if ( ptr > (Word)lBase )
      *p = addPointer(ptr, ls);
    else
      *p = addPointer(ptr, gs);
  }
}


		 /*******************************
		 *	  TRAIL STACK	*
		 *******************************/

static void
update_trail(TrailEntry tb, intptr_t ls, intptr_t gs)
{ GET_LD
  TrailEntry p = tb;			/* new base */
  TrailEntry t = tb+(tTop-tBase);	/* new top */

  for( ; p < t; p++ )
  { if ( onGlobal(trailValP(p->address)) )
    { update_pointer(&p->address, gs);
    } else
    { assert(onLocal(p->address));
      update_pointer(&p->address, ls);
    }
  }
}


		 /*******************************
		 *         GLOBAL STACK         *
		 *******************************/

static void
update_global(Word tb, intptr_t gs)
{ GET_LD
  Word current = tb;			/* new base */
  Word top = current+(gTop-gBase);	/* new top */

  for( ; current < top; current += (offset_cell(current)+1) )
    update_gpointer(current, gs);
}

		 /*******************************
		 *	  FOREIGN FRAMES	*
		 *******************************/

static void
update_foreign(intptr_t ts, intptr_t ls, intptr_t gs)
{ GET_LD
  FliFrame fr = addPointer(fli_context, ls);

  for( ; fr; fr = fr->parent )
  { Word sp = refFliP(fr, 0);
    size_t n = fr->size;

    if ( isRealMark(fr->mark) )
      update_mark(&fr->mark, gs, ts);
    update_pointer(&fr->parent, ls);

    for(; n-- > 0; sp++ )
      update_lgpointer(sp, ls, gs);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Update global variables. As our pointers   areoffsets  to the stacks, we
don't actually need to update the variables   themselves.  We do need to
update the frozen bar however.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
update_gvars(intptr_t gs)
{ GET_LD

  if ( LD->frozen_bar )
  { update_pointer(&LD->frozen_bar, gs);
  }
  if ( LD->attvar.attvars )
  { update_pointer(&LD->attvar.attvars, gs);
  }

  if ( LD->gvar.nb_vars && LD->gvar.grefs > 0 )
  { FOR_TABLE(LD->gvar.nb_vars, n, v)
    { word w = (word)v;

      update_gpointer(&w, gs);
      if ( w != (word)v )
	updateHTable(LD->gvar.nb_vars, n, w);
    }
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Entry-point.   Update the  stacks to  reflect  their current  positions.
This function should be called *after*  the  stacks have been relocated.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define updateStackHeader(name, offset) \
  { LD->stacks.name.base    = addPointer(LD->stacks.name.base,    offset); \
    LD->stacks.name.top     = addPointer(LD->stacks.name.top,     offset); \
    LD->stacks.name.max     = addPointer(LD->stacks.name.max,     offset); \
  }


/* Outer queries can have arguments pushed for a call that has not
 * started, as D_BREAK has while calling the break hook.  get_vmi_state()
 * finds them, as mark_stacks() does for GC.  They are collected before
 * the stacks move, as byte offsets from lBase.
 */

typedef struct
{ size_t	offset;			/* Byte offset of first from lBase */
  int		slots;			/* Number of arguments */
} pending_args;

static void
get_outer_pending_args(Buffer b)
{ GET_LD

  for(QueryFrame qf = LD->query ? LD->query->parent : NULL;
      qf;
      qf = qf->parent)
  { if ( qf->registers.fr )
    { vm_state s;

      get_vmi_state(qf, &s);
      if ( s.lNext && s.new_args > 0 )
      { pending_args pa = { (char*)argFrameP(s.lNext, 0) - (char*)lBase,
			    s.new_args };
	addBuffer(b, pa, pending_args);
      }
    }
  }
}

static void
update_outer_pending_args(Buffer b, void *lb, intptr_t gs)
{ pending_args *pa  = baseBuffer(b, pending_args);
  pending_args *end = topBuffer(b, pending_args);

  for( ; pa < end; pa++ )
  { Word sp = addPointer(lb, pa->offset);

    for(int slots = pa->slots; slots-- > 0; sp++)
      update_gpointer(sp, gs);
  }
}

static void
update_stacks(vm_state *state, Buffer outer_args,
	      void *lb, void *gb, void *tb)
{ GET_LD
  intptr_t ls, gs, ts;

  ls = (intptr_t) lb - (intptr_t) lBase;
  gs = (intptr_t) gb - (intptr_t) gBase;
  ts = (intptr_t) tb - (intptr_t) tBase;

  DEBUG(MSG_SHIFT_PROGRESS,
	Sdprintf("update_stacks(): ls+gs+ts = %ld %ld %ld\n", ls, gs, ts));

  if ( ls || gs || ts )
  { LocalFrame fr;
    Choice ch;
    QueryFrame qf;

    local_frames = 0;
    choice_count = 0;

    if ( ls )
    {					/* sometimes on local stack */
      update_local_pointer(&state->pc, ls);
      update_local_pointer(&state->pc_start_vmi, ls);
					/* always on local stack */
      update_pointer(&state->frame, ls);
      update_pointer(&state->choice, ls);
      update_pointer(&state->lSave, ls);
      update_pointer(&state->lNext, ls);
      update_pointer(&LD->query, ls);
      update_local_pointer(&LD->fast_condition, ls);
    }

    for( fr = state->frame,
	 ch = state->choice
       ; fr
       ;
       )
    { qf = update_environments(fr, ls, gs);
      assert(qf->magic == QID_MAGIC);

      update_choicepoints(ch, ls, gs, ts);

      if ( qf->parent )
      { QueryFrame pqf = qf->parent;

	if ( (fr = pqf->registers.fr) )
	{ fr = addPointer(fr, ls);	/* parent is not yet shifted */
	} else
	{ fr = qf->saved_environment;
	}
	ch = qf->saved_bfr;
      } else
	break;
    }

    DEBUG(MSG_SHIFT_PROGRESS,
	  Sdprintf("%d frames, %d choice-points ...\n",
		   local_frames, choice_count));

    unmark_stacks(state->frame, state->choice, FR_MARKED);

    assert(local_frames == 0);
    assert(choice_count == 0);

    if ( gs || ls )
    { update_new_arguments(state, gs);
      if ( gs )
	update_outer_pending_args(outer_args, lb, gs);
      update_argument(ls, gs);
      update_trail(tb, ls, gs);
      update_global(gb, gs);
    }
    update_foreign(ts, ls, gs);
    if ( gs )
      update_gvars(gs);

    updateStackHeader(local,  ls);
    updateStackHeader(global, gs);
    updateStackHeader(trail,  ts);
  }

  if ( ls )
  { update_pointer(&LD->environment,         ls);
    update_pointer(&LD->foreign_environment, ls);
    update_pointer(&LD->choicepoints,        ls);
  }
  if ( gs && LD->mark_bar != NO_MARK_BAR )
  { update_pointer(&LD->mark_bar, gs);
  }
  if ( gs )
  { update_pointer(&LD->gen_bar, gs);
    for(size_t i=0; i<LD->gc.remembered.count; i++)
      update_pointer(&LD->gc.remembered.addrs[i], gs);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
nextStackSize() computes the size to use for s, given it should at least
have minfree space after the stack  expansion.   We  want stacks to grow
along a fixed set of sizes to maximize reuse of abandoned stacks.

Note that we allocate local and  global   stacks  in one chunk, so their
combined size should come from a fixed maximum.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#undef K
#undef MB
#undef GB
#define  K * 1024
#define MB * (1024L * 1024L)
#define GB * (1024L * 1024L * 1024L)

size_t
nextStackSizeAbove(size_t n)
{ size_t size;

#ifdef O_DEBUG
  if ( DEBUGGING(CHK_SECURE) )
  { static int got_incr = false;
    static size_t increment = 0;

    if ( !got_incr )
    { char *incr = getenv("SWIPL_STACK_INCREMENT"); /* 1: random */

      if ( incr )
	increment = atol(incr);
      got_incr = true;
    }

    if ( increment )
    { size_t sz;

      if ( increment == 1 )
      {
#ifdef __WINDOWS__
	sz = n+rand()%10000;
#else
	GET_LD
	sz = n+rand_r(&LD->gc.incr_seed)%10000;
#endif
      } else
      { sz = n+increment;
      }

      return sz & ~(size_t)(sizeof(word)-1); /* align on words */
    }
  }
#endif

  size = (size_t)2 << MSB(n);
  if ( size < SMALLSTACK )
    size = SMALLSTACK;

  return size;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Return next size for the stack that ensures minfree bytes of free space.
We add another s->min_free to give some freedom.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

size_t
nextStackSize(Stack s, size_t minfree)
{ size_t size;

  if ( minfree == GROW_TRIM )
  { size = nextStackSizeAbove(usedStackP(s) + s->min_free + s->def_spare);
    if ( size > (size_t)sizeStackP(s) )
      size = sizeStackP(s);
  } else
  { size_t needed = sizeStackP(s) + minfree + s->min_free + s->def_spare;

    if ( s->top > s->max )
      needed += (char*)s->top - (char*)s->max;

    size = nextStackSizeAbove(needed);
  }

  return size;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Stack shifter entry point. The arguments l, g and t request expansion of
the local, global and trail-stacks. Non-0 versions   ask the stack to be
modified. Positive values enlarge the stack to the next size that has at
least the specified value free space (i.e. min-free).

GROW_TRIM cause the stack to  shrink  to   the  value  nearest above the
current usage and the minimum free stack.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int
new_stack_size(Stack s, size_t request, size_t *newsize)
{ if ( request )
  { size_t new;

    if ( !(new = nextStackSize(s, request)) )
      return s->overflow_id;
    *newsize = new;

    return true;
  } else
  { *newsize = sizeStackP(s);

    return false;
  }
}


#define needStack(s) LDFUNC(needStack, s)
static size_t
needStack(DECL_LD Stack s)
{ return usedStackP(s) + s->min_free + s->def_spare;
}

static void
PrintStackParms(Stack s, void *newbase, size_t newsize)
{ void *newmax = addPointer(newbase, newsize);
  size_t osize = (size_t)diffPointers(s->max, s->base);
  size_t oused = (size_t)diffPointers(s->top, s->base);
  double ofill = (oused*100.0)/(double)osize;

  Sdprintf("%-6s: %p...%p [%zd] (%f%%) --> ",
	   s->name, s->base, s->max, osize, ofill);
  if ( s->base == newbase &&
       (void*)s->max == newmax )
  { Sdprintf("(no change)\n");
  } else
  { double perc = (newsize*100.0)/(double)osize;
    Sdprintf("%p...%p [%zd] (%f%%)\n", newbase, newmax, newsize, perc);
  }
}


#define grow_stacks(l, g, t) LDFUNC(grow_stacks, l, g, t)

static boolex_t
grow_stacks(DECL_LD size_t l, size_t g, size_t t)
{ sigset_t mask;
  size_t lsize=0, gsize=0, tsize=0;
  vm_state state;
  Stack fatal = NULL;	/* stack we couldn't expand due to lack of memory */
  boolex_t rc;
#if O_DEBUG
  word key=0;
  int emergency = false;
#endif

  if ( !(l || g || t) )
    return true;			/* not a real request */

  if ( LD->shift_status.blocked )
    return false;

  if ( (rc=new_stack_size((Stack)&LD->stacks.trail,  t, &tsize))<0 ||
       (rc=new_stack_size((Stack)&LD->stacks.global, g, &gsize))<0 ||
       (rc=new_stack_size((Stack)&LD->stacks.local,  l, &lsize))<0 )
  { return rc;
  } else
  { if ( tsize + gsize + lsize > LD->stacks.limit )
    { size_t ulocal  = needStack((Stack)&LD->stacks.local)  + l;
      size_t uglobal = needStack((Stack)&LD->stacks.global) + g;
      size_t utrail  = needStack((Stack)&LD->stacks.trail)  + t;
      size_t need    = ulocal + utrail + uglobal;
      size_t limit   = LD->stacks.limit;
      size_t minav   = limit/4;
      size_t space;

      DEBUG(MSG_STACK_OVERFLOW,
	    Sdprintf("Reached stack-limit; want (l+g+t) %zd+%zd+%zd=%zd; limit = %zd\n",
		     tsize, gsize, lsize, tsize + gsize + lsize, LD->stacks.limit));

      if ( LD->in_print_message || LD->exception.processing )
      { DEBUG(MSG_STACK_OVERFLOW,
	      { Sdprintf("In error condition; raising limit with 1Mb\n");
		emergency = true;
	      });
	if ( limit < need + 1024*1024 )
	  limit = need + 1024*1024;
	minav = 0;
      } else
      { utrail += uglobal/GLOBAL_TRAIL_RATIO;
	need    = ulocal + utrail + uglobal;
      }

      if ( limit > need && (space=limit-need) > minav )
      { double f = (double)limit/(double)need;

	gsize = (size_t)((double)uglobal * f);
	tsize = (size_t)((double)utrail  * f);
	lsize = (size_t)((double)ulocal  * f);

	gsize = ROUND(gsize, 4096);
	tsize = ROUND(tsize, 4096);
	lsize = ROUND(lsize, 4096);

	DEBUG(MSG_STACK_OVERFLOW,
	      Sdprintf("   Distributing available space.\n"
		       "       Need (l+g+t) = %zd+%zd+%zd=%zd (space=%zd)\n"
		       "       Resizing to (l+g+t) = %zd+%zd+%zd=%zd\n",
		       ulocal, uglobal, utrail, need, space,
		       lsize, gsize, tsize, lsize+gsize+tsize));
      } else
      { DEBUG(MSG_STACK_OVERFLOW, Sdprintf("Got stack overflow;\n"));
	return STACK_OVERFLOW;
      }
    }
  }

  l = (sizeStack(local)  != lsize);
  g = (sizeStack(global) != gsize);
  t = (sizeStack(trail)  != tsize);

  if ( !(l || g || t) )
    return true;

  LD->shift_status.inferences = LD->statistics.inferences;
  enterGC();			/* atom-gc synchronisation */
  blockSignals(&mask);
  blockGC(0);			/* avoid recursion due to */
  PL_clearsig(SIG_GC);

  get_vmi_state(LD->query, &state);
  tmp_buffer outer_args;
  initBuffer(&outer_args);
  get_outer_pending_args((Buffer)&outer_args);

  { TrailEntry tb = tBase;
    Word gb = gBase;
    LocalFrame lb = lBase;
    double time, time0 = ThreadCPUTime(CPU_USER);
    bool verbose = false;

    DEBUG(MSG_SHIFT, verbose = true);

    if ( verbose ) WITH_DEBUG_FOR(MSG_SHIFT)
    { const char *prefix;
      int tid = PL_thread_self();

      if ( Serror->position && Serror->position->linepos > 0 )
	prefix = "\n% ";
      else
	prefix = "% ";

      if ( tid != 1 )
	Sdprintf("%s[%d] SHIFT: l:g:t = %zd:%zd:%zd ...",
		 prefix, tid, l, g, t);
      else
	Sdprintf("%sSHIFT: l:g:t = %zd:%zd:%zd ...",
		 prefix, l, g, t);
    }

    DEBUG(CHK_SECURE,
	  { gBase++;
	    if ( !scan_global(false) )
	      sysError("Stack not ok at shift entry");
	    key = checkStacks(&state);
	    gBase--;
	  });

    if ( t )
    { void *nw;

      tsize = stack_nrealloc(tb, tsize);
      if ( (nw = stack_realloc(tb, tsize)) )
      { LD->shift_status.trail_shifts++;
	tb = nw;
      } else
      { fatal = (Stack)&LD->stacks.trail;
	tsize = sizeStack(trail);
      }
    }

    if ( g || l )
    { size_t ogsize, olsize;
      void *nw;

      assert(*gb == MARK_MASK);		/* see initPrologStacks() */
      ogsize = sizeStack(global);
      olsize = sizeStack(local);
      assert(lb == addPointer(gb, ogsize));

      gsize = stack_nrealloc(gb, lsize + gsize)-lsize;
      g = (ogsize != gsize);

      if ( gsize < ogsize )		/* TBD: Only copy life-part */
	memmove(addPointer(gb, gsize), lb, olsize);

      if ( (nw = stack_realloc(gb, lsize + gsize)) )
      { if ( g )
	  LD->shift_status.global_shifts++;
	if ( l )
	  LD->shift_status.local_shifts++;

	gb = nw;
	lb = addPointer(gb, gsize);
	if ( gsize > ogsize )
	{ size_t copy = olsize;

	  if ( lsize < olsize )
	    copy = lsize;
	  memmove(lb, addPointer(gb, ogsize), copy);
	}
      } else				/* realloc failed; restore */
      { if ( g )
	  fatal = (Stack)&LD->stacks.global;
	else
	  fatal = (Stack)&LD->stacks.local;

	if ( gsize < ogsize )
	  memmove(lb, addPointer(gb, gsize), olsize);

	gsize = sizeStack(global);
	lsize = sizeStack(local);
	DEBUG(MSG_STACK_OVERFLOW, Sdprintf("realloc() failed\n"));
      }
    }

    if ( verbose ) WITH_DEBUG_FOR(MSG_SHIFT)
    { Sputchar('\n');
      PrintStackParms((Stack)&LD->stacks.global, gb, gsize);
      PrintStackParms((Stack)&LD->stacks.local, lb, lsize);
      PrintStackParms((Stack)&LD->stacks.trail, tb, tsize);
    }

    gBase++; gb++;
    update_stacks(&state, (Buffer)&outer_args, lb, gb, tb);
    gBase--; gb--;

    LD->stacks.local.max  = addPointer(LD->stacks.local.base,  lsize);
    LD->stacks.global.max = addPointer(LD->stacks.global.base, gsize);
    LD->stacks.trail.max  = addPointer(LD->stacks.trail.base,  tsize);

    time = ThreadCPUTime(CPU_USER) - time0;
    LD->shift_status.time += time;
    DEBUG(CHK_SECURE,
	  { gBase++;
	    if ( checkStacks(&state) != key )
	    { Sdprintf("Stack checksum failure\n");
	      trap_gdb();
	    }
	    gBase--;
	  });
    if ( verbose ) WITH_DEBUG_FOR(MSG_SHIFT)
    { Sdprintf("l+g+t = %zd+%zd+%zd (%.3f sec)\n",
	       lsize, gsize, tsize, time);
    }
    if ( truePrologFlag(PLFLAG_TRACE_GC) && !LD->in_print_message )
    { gc_trace_event ev =
	{ .type = GC_TRACE_SHIFT,
	  .v    = { lsize, gsize, tsize },
	  .time = time
	};

      queue_gc_trace(&ev);
    }
    DEBUG(MSG_STACK_OVERFLOW,
	  { if ( emergency )
	    { Sdprintf("l+g+t = %zd+%zd+%zd; free = %zd+%zd+%zd (%.3f sec)\n",
		       lsize, gsize, tsize,
		       roomStack(local), roomStack(global), roomStack(trail),
		       time);
	    }
	  });
  }

  DEBUG(CHK_SECURE,
	{ gBase++;
	  checkStacks(&state);
	  gBase--;
	});
  restore_vmi_state(&state);
  discardBuffer(&outer_args);
  unblockGC(0);
  unblockSignals(&mask);
  leaveGC();

  if ( fatal )
    return fatal->overflow_id;

  return true;
}


static void
include_spare_stack(void *ptr, size_t *request)
{ Stack s = ptr;

  if ( *request )
  { if ( *request != GROW_TRIM )
      *request += s->def_spare - s->spare;
    else if ( roomStackP(s) < s->def_spare )
      *request = s->def_spare;
  }

  if ( s->spare )
  { s->max = addPointer(s->max, s->spare);
    s->spare = 0;
  }
}


static void
reenable_spare_stack(void *ptr, int rc)
{ Stack s = ptr;

  if ( roomStackP(s) >=	s->def_spare || (rc != true) )
    trim_stack(s);
  else
    Sdprintf("Could not reenable %s-stack\n", s->name);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Write illegal values in the unused parts of the stacks.  Used after GC
and shifts to guarantee we will not use this part of the stacks.  Note
that we may be writing above lTop, so we must compensate.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
clear_unused_stack(void)
{ DEBUG(CHK_SECURE,
	{ GET_LD
	  LocalFrame lTopSaved = lTop;

	  for(TrailEntry tt = tTop; tt < tMax; tt++)
	    tt->address = (Word)0xbfbfbfbf;
	  for(Word p = gTop; p < gMax; p++)
	    *p = 0xbfbfbfbf;

	  setLTopInBody();
	  for(Word p = (Word)lTop; p<(Word)lMax; p++)
	    *p = 0xbfbfbfbf;
	  lTop = lTopSaved;
	});
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Note that the trail can have  references   to  unused  stack. We set the
references to point to a  dummy  variable,   so  no  harm  will be done.
Setting  it  to  NULL  would  require  a    test  in  Undo(),  which  is
time-critical. trim_stacks normally isn't. This precaution is explicitly
required for the trimStacks() that result from a stack-overflow.

If this is a trailed assignment we must also remove the old value. Undo()
would assign it to the dummy variable, which then refers to a term that may
no longer exist.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

boolex_t
growStacks(size_t l, size_t g, size_t t)
{ GET_LD
  boolex_t rc;
  LocalFrame olb = lBase;
  LocalFrame olm = lMax;
  Word ogb = gBase;
  Word ogm = gMax;

  save_backtrace("SHIFT");

  include_spare_stack(&LD->stacks.local,  &l);
  include_spare_stack(&LD->stacks.global, &g);
  include_spare_stack(&LD->stacks.trail,  &t);

  gBase--; gMax++; tMax++;
  rc = grow_stacks(l, g, t);
  gBase++; gMax--; tMax--;

  reenable_spare_stack(&LD->stacks.trail,  rc);
  reenable_spare_stack(&LD->stacks.global, rc);
  reenable_spare_stack(&LD->stacks.local,  rc);

  if ( olb != lBase || olm != lMax || ogb != gBase || ogm != gMax )
  { TrailEntry te;

    for(te = tTop; --te >= tBase; )
    { Word p = te->address;

      if ( isTrailVal(p) )
	continue;

      if ( !onStack(local, p) && !onStack(global, p) )
      { Word dummy = valTermRef(LD->trim.dummy);

	te->address = dummy;
	if ( te+1 < tTop && isTrailVal(te[1].address) )
	  te[1].address = dummy;
      }
    }
  }

  clear_unused_stack();

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) Some programs have a lot of global and hardly any trail requirement.
This means we gets lots of GCs for trail, which works fine, but they are
expensive due to the size of the global stack. As long as we do not have
generational GC, we make the trail free space proportional to the global
stack usage. This too isn't ideal; it is possible that simply nothing is
trailed and therefore it can be low.   Ideally, I think that the margins
should depend on the percentage of the   time spent in GC's triggered by
the stack. One of the problems we are   faced with is that not all OS'es
allow us to get per-thread CPU statistics.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static size_t
tight(DECL_LD Stack s)
{ size_t min_room  = sizeStackP(s)/3;
  size_t spare_gap = s->def_spare - s->spare;

  if ( s == (Stack)&LD->stacks.trail )	/* See (*) */
  { min_room += sizeStack(global)/GLOBAL_TRAIL_RATIO;
    DEBUG(MSG_GC_SCHEDULE, Sdprintf("Trail min_room = %ld\n", min_room));
  }

  if ( min_room < s->min_free )
    min_room = s->min_free;

  if ( (size_t)roomStackP(s) < min_room + spare_gap )
    return GROW_TIGHT;

  return 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Return true on success or *_OVERFLOW when out of space.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

boolex_t
shiftTightStacks(void)
{ GET_LD
  size_t l = tight((Stack)&LD->stacks.local);
  size_t g = tight((Stack)&LD->stacks.global);
  size_t t = tight((Stack)&LD->stacks.trail);

  if ( (l|g|t) )
    return growStacks(l, g, t);
  else
    clear_unused_stack();

  return true;
}


#ifdef O_ATOMGC

		 /*******************************
		 *	      ATOM-GC		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The  routine  markAtomsOnStacks(PL_local_data_t  *ld)  marks  all  atoms
reachable from  the global stack, local stack and term-references  using
markAtom().  It  is  designed  to  allow  for asynchronous calling, even
from different threads (hence the argument).

Asynchronous calling is in general not  possible,   but  here we make an
exception. markAtom() is supposed  to  test   for  and  silently  ignore
non-atoms. Basically, this implies we can   mark a few atoms incorrectly
from the interrupted frame, but in   the context of multi-threading this
is a small price to pay.

Otherwise  this  routine  is  fairly  trivial.   It  is  modelled  after
checkStacks(), a simple routine for  checking stack-consistency that has
to walk along all reachable data as well.

Note that we only have to check up to the gTop when this is entered as
all atoms pushed to  the stack when this is running  are marked by the
thread itself using  pushVolatileAtom().  We can bottom-up  and we can
safely  skip  indirects (avoiding  false  hits  on  atoms on  the  bit
patterns of strings,  big integers, floats, ...).  We  must however be
aware that near the  end of the stack things are dirty  and need to be
careful not to crash.   As above, as long as we do  not crash, we only
can mark some atoms too many.

If `safe` is true, the thread  owning   `ld`  calls us at a safe point.
The stack is consistent, so we can trust the indirect headers.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
markAtomsOnGlobalStack(PL_local_data_t *ld, atom_mark_func mark, bool safe)
{ Word gbase = ld->stacks.global.base;
  Word gtop  = ld->stacks.global.top;
  Word current;
  word w;
  bool functors = (mark == markAtom);	/* global AGC: also mark functors */

#ifdef O_DEBUG_ATOMGC
  DEBUG(MSG_AGC,
	if ( atomLogFd )
	  Sfprintf(atomLogFd, "Mark global %p..%p\n", gbase, gtop));
#endif

  for(current = gbase; current < gtop; current++ )
  { w = *current;

    if ( isAtom(w) )
    { (*mark)(word2atom(w));
    } else if ( isFunctor(w) )
    { if ( functors )
	markFunctor(w);
    } else if ( unlikely(isIndirectHdr(w)) )
    { word sz = wsizeofInd(w) + 1; /* = _careful_ offset_word() */
      if ( safe )
      { current += sz;
	DEBUG(CHK_SECURE, assert(current < gtop && *current == w));
      } else if ( gtop - current > sz )
      { current += sz;
      } else
      { break;
      }
    }
  }
}

/* A call builds its frame just above lTop, the header and then the
   arguments, before lTop is moved past it.  So we also scan that much
   above lTop.  This is in words: LOCAL_MARGIN is in bytes.
*/

#define AGC_LOCAL_MARGIN \
	((sizeof(struct localFrame) + MAXARITY*sizeof(word))/sizeof(word))

static void
markAtomsOnLocalStack(PL_local_data_t *ld, atom_mark_func mark)
{ Word lbase = (Word)ld->stacks.local.base;
  Word ltop  = (Word)ld->stacks.local.top;
  Word lmax  = (Word)ld->stacks.local.max;
  Word lend  = (size_t)(lmax-ltop) > AGC_LOCAL_MARGIN ? ltop+AGC_LOCAL_MARGIN
						      : lmax;
  Word current;

  for(current = lbase; current < lend; current++ )
  { word w = *current;

    if ( isAtom(w) )
      (*mark)(word2atom(w));
    else if ( isFunctor(w) && mark == markAtom )
      markFunctor(w);			/* clauses compiled on the stack */
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
markAtomsOnStacks()  is  called   asynchronously    (Unix)   or  between
SuspendThread()/ResumeThread() from another thread in  Windows. Its task
is to mark all atoms that  are   references  from  the Prolog stacks. It
should not make any assumptions  on   the  initialised  variables in the
stack-frames, but it is allowed to mark atoms from uninitialised data as
this causes some atoms not to  be   GC-ed  this  time (maybe better next
time).

`ctx` is NULL or an atom_mark_ctx. The latter is used by the local sweep
of thread-local blobs (see collectLocalAtoms()), which calls this for its
own `ld` at a safe point.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
markAtomsOnStacks(PL_local_data_t *ld, void *ctx)
{ const atom_mark_ctx *mc = ctx;
  atom_mark_func mark = mc ? mc->mark : markAtom;
  bool safe = mc ? mc->safe : false;

  assert(!ld->gc.status.active);

  if ( !ld->magic )
    return;				/* avoid AGC on finished threads */

  DEBUG(MSG_AGC, save_backtrace("AGC"));
#ifdef O_MAINTENANCE
  save_backtrace("AGC");
#endif
#ifdef O_DEBUG_ATOMGC
  DEBUG(MSG_AGC,
	if ( atomLogFd )
	  Sfprintf(atomLogFd, "Mark atoms.unregistering\n"));
#endif
  (*mark)(ld->atoms.unregistering);	/* see PL_unregister_atom() */
  if ( mark == markAtom && ld->atoms.volatile_functor )
    markFunctor(LOAD_SEQ_CST(ld->atoms.volatile_functor));
  markAtomsOnLocalStack(ld, mark);
  markAtomsOnGlobalStack(ld, mark, safe);
  markAtomsFindall(ld, mark);
#ifdef O_PLMT
  markAtomsThreadMessageQueue(ld, mark);
#endif
}

#endif /*O_ATOMGC*/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Find the latest generation at which a predicate is being used.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef O_CLAUSEGC

static inline bool
is_pointer_like(void *ptr)
{
#if SIZEOF_VOIDP == 4
  intptr_t mask = 0x3;
#elif SIZEOF_VOIDP == 8
  intptr_t mask = 0x7;
#else
#error "Unknown pointer size"
#endif
  return ptr && ((intptr_t)ptr&mask) == 0;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(*) A new frame is created at lTop and   gets its generation before lTop
is moved over it (see  depart_or_retry_continue()).   If  we  miss this
frame, a clause that is erased after the  frame got its generation may
be reclaimed before the frame selects  its   clauses.  So, we also scan
for a frame at lTop.  Stale frames above  lTop can only make us keep
clauses longer.  There is always LOCAL_MARGIN space above lTop.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
markPredicatesInEnvironments(PL_local_data_t *ld, void *ctx)
{ GET_LD
  Word lbase, lend, current;

  if ( !ld->magic )
    return;				/* thread is exiting; see */
					/* freePrologThread() */
  tmp_buffer starts;
  initBuffer(&starts);
  transaction_access_gens(ld, (Buffer)&starts, ctx);
  if ( !isEmptyBuffer(&starts) )
  { gen_t *top = topBuffer(&starts, gen_t);

    FOR_TABLE(GD->procedures.dirty, n, v)
    { Definition def = key2ptr(n);
      DirtyDefInfo ddi = val2ptr(v);

      for(gen_t *g = baseBuffer(&starts, gen_t); g < top; g++)
	ddi_add_access_gen(ddi, transaction_view(def, *g));
    }
  }
  discardBuffer(&starts);

  lbase = (Word)ld->stacks.local.base;
  lend  = (Word)ld->stacks.local.top;		/* see (*) */
  if ( (Word)ld->stacks.local.max - lend > 2*ARGOFFSET/(int)sizeof(word) )
    lend++;
  for(current = lbase; current < lend; current++ )
  { LocalFrame fr = (LocalFrame)current;

    if ( isFrame(fr) )
    { DirtyDefInfo ddi;
      Definition def = fr->predicate;

      if ( is_pointer_like(def) &&
	   (ddi=lookupHTablePP(GD->procedures.dirty, scannedDefinition(def))) )
      { if ( ison(fr, FR_GEN) )
	  ddi_add_access_gen(ddi, generationFrameVal(fr));
	else
	  ddi_keep_all(ddi);		/* see generationFrame() */
      }
    }
  }

  ld->clauses.erased_skipped = 0;
  markAccessedPredicates(ld);
}

#endif /*O_CLAUSEGC*/


		 /*******************************
		 *	    PREDICATES		*
		 *******************************/

BeginPredDefs(gc)
  PRED_DEF("$gc_statistics", 5, gc_statistics, 0)
#if O_DEBUG || defined(O_MAINTENANCE)
  PRED_DEF("$check_stacks", 1, check_stacks, 0)
#endif
#ifdef GC_COUNTING
  PRED_DEF("gc_counts", 1, gc_counts, 0)
#endif
EndPredDefs
