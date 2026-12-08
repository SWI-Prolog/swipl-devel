/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2011-2026, University of Amsterdam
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
#include "pl-incl.h"
#include "pl-prims.h"
#include "pl-copyterm.h"
#include "pl-attvar.h"
#include "pl-pro.h"
#include "pl-gc.h"
#include "pl-funct.h"
#define AC_TERM_WALK_LRD 1
#include "pl-termwalk.c"

#undef LD
#define LD LOCAL_LD

		 /*******************************
		 *	    COPY TERM		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Copy-term uses the GC marks to mark the state of variables and terms:

	  MARK_MASK   FIRST_MASK
	      0		  0		Virgin
	      1		  0		Visited
	      1		  1		Visited twice (share in copy)
	      0		  1		Ground (share with origin)
					Copy (copy_term/4)

Places where we put marks:

	- variables		(virgin/visited/shared/copy)
	- value of attvar	(virgin/visited/shared/copy)
	- definition of term	(virgin/visited/shared/ground)

There   are   two   marking     algorithms:   mark_for_duplicate()   for
duplicate_term/2 that does not try to share with the original and a more
extensive mark_for_copy() that classifies terms as ground. The latter is
a bottom-up process and thus requires pushing the processed nodes on the
stack for re-visit. The algorithm is carefully   designed  to use only a
single cell on a segmented cell for each node processed. This means that
the required stack size is at most 1/2th   of the size of the term being
copied.

mark_for_duplicate() could quite easily return  the required stack-size,
avoiding stack-resizing during the actual copy.  This is much harder for
mark_for_copy() and I doubt that this   makes  much difference in actual
applications.

For copy_term/4 we first mark all variables  of the first argument using
set_copy(). In mark_for_copy() we process these  variables and leave the
virgin variables virgin. In  the  final   copy  we  simply  share virgin
variables.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define VAR_MARK	consTagged(1, TAGEX_VAR)
#define BOTH_MASK	(MARK_MASK|FIRST_MASK)

#define visited(w)	((w) & BOTH_MASK)
#define visited_once(w) (((w) & BOTH_MASK) == MARK_MASK)
#define virgin(w)	(!visited(w))
#define shared(w)	(((w) & BOTH_MASK) == BOTH_MASK)
#define is_ground(w)	(((w) & BOTH_MASK) == FIRST_MASK)
#define must_copy(w)	(((w) & BOTH_MASK) == FIRST_MASK)
#define set_visited(w)	(w |= MARK_MASK)
#define set_shared(w)	(w |= BOTH_MASK)
#define set_ground(w)	(w &= ~MARK_MASK, w |= FIRST_MASK)
#define set_copy(w)	(w &= ~MARK_MASK, w |= FIRST_MASK)
#define clear_marks(w)	(w &= ~BOTH_MASK)

#define COPY_SHARE	0x01			/* Share ground terms */
#define COPY_ATTRS	0x02			/* do copy attributes */
#define COPY_ABSTRACT	0x04			/* Abstract compounds */
#define COPY_MARKED	0x08			/* Only copy marked variables */
#define COPYING_ATTVAR  0x10			/* See mark_for_copy() */

typedef struct cp_options
{ size_t abstract;
  size_t nshare;
  term_t share;
  unsigned int flags;
} cp_options;

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
mark_vars() is a helper for copy_term/4.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define mark_vars(t, set) LDFUNC(mark_vars, t, set)

static boolex_t
mark_vars(DECL_LD term_t t, int set)
{ boolex_t rc = true;
  term_agenda agenda;
  Word p = valTermRef(t);

  initTermAgenda(&agenda, 1, p);
  while((p=nextTermAgenda(&agenda)))
  { switch(tag(*p))
    { case TAG_ATTVAR:
      case TAG_VAR:
	if ( set )
	  set_copy(*p);
        else
	  clear_marks(*p);
        break;
      case TAG_COMPOUND:
      {	if ( !visited(*p) )
	{ Functor t = valueTerm(*p);
	  size_t arity = arityFunctor(t->definition);

	  set_visited(*p);
	  if ( !pushWorkAgenda(&agenda, arity, t->arguments) )
	  { rc = MEMORY_OVERFLOW;
	    goto end_loop;
	  }
	}
      }
    }
  }
end_loop:
  clearTermAgenda(&agenda);

  p = valTermRef(t);
  initTermAgenda(&agenda, 1, p);
  while((p=nextTermAgenda(&agenda)))
  { switch(tag(*p))
    { case TAG_ATTVAR:
      case TAG_VAR:
	if ( rc != true )
	  clear_marks(*p);
        break;
      case TAG_COMPOUND:
      { if ( visited(*p) )
	{ clear_marks(*p);

	  Functor t = valueTerm(*p);
	  size_t arity = arityFunctor(t->definition);
	  if ( !pushWorkAgenda(&agenda, arity, t->arguments) )
	    fatalError("No memory for cleaning\n");
	}
      }
    }
  }

  return rc;
}


#define share_for_duplicate(t, options) \
	LDFUNC(share_for_duplicate, t, options)

static bool
share_for_duplicate(DECL_LD const Functor t, const cp_options *options)
{ for(size_t i=0; i<options->nshare; i++)
  { Word p = valTermRef(options->share+i);
    if ( t == valueTerm(*p) )
      return true;
  }

  return false;
}

#define mark_for_duplicate(p, options) \
	LDFUNC(mark_for_duplicate, p, options)

static boolex_t
mark_for_duplicate(DECL_LD Word p, const cp_options *options)
{ term_agenda agenda;

  initTermAgenda(&agenda, 1, p);
  while((p=nextTermAgenda(&agenda)))
  {
  again:
    switch(tag(*p))
    { case TAG_ATTVAR:
      { if ( ison(options, COPY_ATTRS) )
	{ p = valPAttVar(*p);
	  goto again;
	}
	/*FALLTHROUGH*/
      }
      case TAG_VAR:
      { if ( virgin(*p) )
	  set_visited(*p);
        else if ( visited_once(*p) )
	  set_shared(*p);
        break;
      }
      case TAG_COMPOUND:
      { Functor t = valueTerm(*p);
	size_t arity = arityFunctor(t->definition);

	if ( virgin(t->definition) )
	{ if ( options->nshare &&
	       share_for_duplicate(t, options) )
	  { set_ground(t->definition);
	    continue;
	  }
	  set_visited(t->definition);
	} else
	{ if ( visited_once(t->definition) )
	    set_shared(t->definition);
	  break;
	}

	if ( !pushWorkAgenda(&agenda, arity, t->arguments) )
	{ clearTermAgenda(&agenda);
	  return MEMORY_OVERFLOW;		/* out of memory */
	}
	continue;
      }
    }
  }
  clearTermAgenda(&agenda);

  return true;
}


/* unshare_attvar() ensures that even ground attvar structures are not
   shared as ground.  We assume that the att/3 structure is not shared
   with anything else.  The shared/unshared distinction is lost during
   the ground marking.
*/

#define unshare_attvar(p) \
	LDFUNC(unshare_attvar, p)

static void
unshare_attvar(DECL_LD Word p)
{ for(;;)
  { deRef(p);

    if ( isTerm(*p) )
    { Functor t = valueTerm(*p);
      word fd = (t->definition & ~BOTH_MASK);

      if ( fd == FUNCTOR_att3 )
      {	t->definition = fd | MARK_MASK;
	p = &t->arguments[2];
	continue;
      }
    }
    break;			/* end or invalid attribute list */
  }
}


#define can_share(p, options) \
	LDFUNC(can_share, p, options)

static bool
can_share(DECL_LD Word p, const cp_options *options)
{
again:
  switch(tag(*p))
  { case TAG_VAR:
    case TAG_ATTVAR:
      if ( ison(options, COPY_MARKED) &&
	   virgin(*p) &&
	   isoff(options, COPYING_ATTVAR) )
	return true;
      return false;
    case TAG_REFERENCE:
      p = unRef(*p);
      goto again;
    case TAG_COMPOUND:
    { Functor t = valueTerm(*p);
      return is_ground(t->definition);
    }
    default:
      return true;
  }
}


#define update_ground(p, options) \
	LDFUNC(update_ground, p, options)

static void
update_ground(DECL_LD Word p, const cp_options *options)
{ Functor t = valueTerm(*p);
  size_t arity = arityFunctor(t->definition);
  Word a = &t->arguments[arity];
  bool ground = true;

  while(--a >= t->arguments)
  { if ( !can_share(a, options) )
    { ground = false;
      break;
    }
  }

  DEBUG(MSG_COPYTERM, Sdprintf("  --> ground=%d\n", ground));

  if ( ground )
    set_ground(t->definition);
}


#define MC_MASK      0x3
#define MC_WALK_REF  0x1
#define MC_WALK_COPY 0x2

#define MC_TAG(p,t)  ((Word)((uintptr_t)(p)|t))
#define MC_UNTAG(p)  ((Word)((uintptr_t)(p) & ~(uintptr_t)MC_MASK))
#define MC_TAGVAL(p) ((int)((uintptr_t)(p) & (uintptr_t)MC_MASK))

static int
pushForMark(segstack *stack, Word p, int wr)
{ Word w = MC_TAG(p, wr);

  return pushSegStack(stack, w, Word);
}

static void
popForMark(segstack *stack, Word *pp, int *wr)
{ Word w = 0;

  popSegStack(stack, &w, Word);
  *wr = MC_TAGVAL(w);
  *pp = MC_UNTAG(w);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
We must copy an attvar if

  - COPY_ATTRS holds and we are not in copy_term/4
  - We are in copy_term/4 and
    - We are inside copying an attvar
    - The variable is marked for copying
    -
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
must_copy_attvar(word w, int flags, int mode)
{ if ( flags & (COPY_ATTRS|COPY_MARKED) )
  { if ( flags & COPY_MARKED )
    { if ( mode & MC_WALK_COPY )
	return true;
      if ( must_copy(w) )
	return !!(flags & COPY_ATTRS);
      else
	return false;
    } else
    { return true;
    }
  } else
  { return false;
  }
}


#define mark_for_copy(p, options) \
	LDFUNC(mark_for_copy, p, options)

static boolex_t
mark_for_copy(DECL_LD Word p, const cp_options *options)
{ Word start = p;
  int mode = 0;
  Word buf[1024];
  segstack stack;

  initSegStack(&stack, sizeof(Word), sizeof(buf), buf);

#define COPY_ALWAYS (isoff(options,COPY_MARKED) || (mode&MC_WALK_COPY))

  for(;;)
  { switch(tag(*p))
    { case TAG_ATTVAR:
      { if ( must_copy_attvar(*p, options->flags, mode) )
	{ if ( !pushForMark(&stack, p, mode) )
	  { clearSegStack(&stack);
	    return MEMORY_OVERFLOW;
	  }
	  mode |= (MC_WALK_REF|MC_WALK_COPY);
	  p = valPAttVar(*p & ~BOTH_MASK);
	  continue;
	}
	/*FALLTHROUGH*/
      }
      case TAG_VAR:
      { if ( virgin(*p) && COPY_ALWAYS )
	  set_visited(*p);
        else if ( visited_once(*p) )
	  set_shared(*p);
	else if ( must_copy(*p) )
	{ clear_marks(*p);
	  set_visited(*p);
	}
        break;
      }
      case TAG_REFERENCE:
      { if ( !pushForMark(&stack, p, mode) )
	{ clearSegStack(&stack);
	  return false;
	}
	mode |= MC_WALK_REF;
	deRef(p);
	continue;
      }
      case TAG_COMPOUND:
      { Functor t = valueTerm(*p);
	size_t arity = arityFunctor(t->definition);

	if ( virgin(t->definition) )
	{ DEBUG(MSG_COPYTERM,
		Sdprintf("Visit %s at %s\n",
			 functorName(word2functor(t->definition)),
			 print_addr(&t->definition, NULL)));
	  set_visited(t->definition);
	} else
	{ if ( visited_once(t->definition) )
	    set_shared(t->definition);
	  break;
	}

	if ( arity >= 1 )
	{ if ( !pushForMark(&stack, p, mode) )
	  { clearSegStack(&stack);
	    return false;
	  }
	  mode &= ~MC_WALK_REF;
	  p = &t->arguments[arity-1];		/* last argument */
	  continue;
	}
      }
    }

    if ( p == start )
    { clearSegStack(&stack);
      return true;
    }

    while ( mode&MC_WALK_REF )
    { popForMark(&stack, &p, &mode);
      if ( isAttVar(*p) )
      { Word ap = valPAttVar(*p & ~BOTH_MASK);

	unshare_attvar(ap);
      }
      if ( p == start )
      { clearSegStack(&stack);
	return true;
      }
    }

    p--;
    if ( isFunctor(*p) )	/* functor (compound) */
    { cp_options opts = *options;

      DEBUG(MSG_COPYTERM,
	    Sdprintf("Functor %s; mode=0x%x\n",
		     functorName(word2functor(*p & ~BOTH_MASK)), mode));

      if ( mode&MC_WALK_COPY )
	opts.flags |= COPYING_ATTVAR;
      popForMark(&stack, &p, &mode);
      update_ground(p, &opts);
    }
  }

#undef COPY_ALWAYS
}


		 /*******************************
		 *	      UNMARKING		*
		 *******************************/

#define cp_unmark(p, flags) LDFUNC(cp_unmark, p, flags)
static void
cp_unmark(DECL_LD Word p, int flags)
{ term_agenda agenda;

  initTermAgenda(&agenda, 1, p);
  while((p=nextTermAgenda(&agenda)))
  { again:

    switch(tag(*p))
    { case TAG_ATTVAR:
      { if ( flags & COPY_MARKED )
	  *p &= ~BOTH_MASK;
	if ( flags & COPY_ATTRS )
	{ p = valPAttVar(*p);
	  goto again;
	}
      }
      case TAG_VAR:
      { *p &= ~BOTH_MASK;
        continue;
      }
      case TAG_COMPOUND:
      { Functor f = valueTerm(*p);

	if ( visited(f->definition) )
	{ f->definition &= ~BOTH_MASK;

	  DEBUG(MSG_COPYTERM,
		Sdprintf("Unmarking %s at %s\n",
			 functorName(word2functor(f->definition)),
			 print_addr(&f->definition, NULL)));

	  if ( !pushWorkAgenda(&agenda,
			       arityFunctor(f->definition), f->arguments) )
	    fatalError("Failed to revert copy markers");
	  continue;
	}
      }
    }
  }

  clearTermAgenda(&agenda);
}


#define initCyclicCopy(_) LDFUNC(initCyclicCopy, _)
static void
initCyclicCopy(DECL_LD)
{ LD->cycle.lstack.unit_size = sizeof(Word);
}

#define TrailCyclic(p) LDFUNC(TrailCyclic, p)
static int
TrailCyclic(DECL_LD Word p)
{ return pushSegStack(&LD->cycle.lstack, p, Word);
}

#define exitCyclicCopy(flags) LDFUNC(exitCyclicCopy, flags)
static inline void
exitCyclicCopy(DECL_LD int flags)
{ Word p;

  while(popSegStack(&LD->cycle.lstack, &p, Word))
  { if ( isRef(*p) )
    { Word p2 = unRef(*p);

      if ( *p2 == VAR_MARK )		/* sharing variables */
      { setVar(*p2);
	setVar(*p);
      } else				/* cyclic terms */
      { restoreHiddenFunctor(p, *p2 | MARK_MASK);
      }
    } else
    { Word old = NULL;			/* Silence compiler */

      popSegStack(&LD->cycle.lstack, &old, Word);

      if ( !(flags&COPY_ATTRS) )
      { Word p2 = valPAttVar(*p & ~BOTH_MASK);

	assert(*p2 == VAR_MARK);
	setVar(*p2);
      }

      *p = consAttVar(old);
    }
  }
}


#define copy_term(from, to, options) \
	LDFUNC(copy_term, from, to, options)

static boolex_t
copy_term(DECL_LD Word from, Word to, const cp_options *options)
{ term_agendaLRD agenda;
  int rc = true;
  size_t aleft = (size_t)-1;

  initTermAgendaLRD(&agenda, 1, from, to);
  while( nextTermAgendaLRD(&agenda, &from, &to) )
  { if ( agenda.work.depth == 1 )
      aleft = options->abstract;

  again:
    switch(tag(*from))
    { case TAG_REFERENCE:
      { Word p2 = unRef(*from);

	if ( *p2 == VAR_MARK )		/* reference to a copied variable */
	{ *to = makeRefG(p2);
	} else
	{ from = p2;			/* normal reference */
	  goto again;
	}

	continue;
      }
      case TAG_VAR:
      { if ( shared(*from) )
	{ *to = VAR_MARK;
	  *from = makeRefG(to);
	  TrailCyclic(from);
	} else if ( ison(options, COPY_ABSTRACT) )
	{ *to = makeRefG(from);
	} else if ( virgin(*from) )	/* copy_term/4 */
	{ *to = makeRefG(from);
	} else
	{ setVar(*to);
	}

	continue;
      }
      case TAG_ATTVAR:
	if ( ison(options, COPY_ATTRS) )
	{ Word p = valPAttVar(*from & ~BOTH_MASK);

	  if ( isAttVar(*p) )		/* already copied */
	  { *to = makeRefG(p);
	  } else if ( isoff(options,COPY_MARKED) || must_copy(*from) )
	  { Word attr;

	    if ( !(attr = alloc_attvar()) )
	    { rc = GLOBAL_OVERFLOW;
	      goto out;
	    }
	    TrailCyclic(p);
	    TrailCyclic(from);
	    *from = consAttVar(attr);
	    *to = makeRefG(attr);

	    from = p;
	    to = &attr[1];
	    goto again;
	  } else
	  { *to = makeRefG(from);	/* copy_term/4 */
	  }
	} else
	{ if ( shared(*from) )
	  { Word p = valPAttVar(*from & ~BOTH_MASK);

	    if ( *p == VAR_MARK )
	    { *to = makeRefG(p);
	    } else
	    { *to = VAR_MARK;
	      *from = consAttVar(to)|BOTH_MASK;
	      TrailCyclic(p);
	      TrailCyclic(from);
	    }
	  } else if ( ison(options, COPY_MARKED) )
	  { *to = makeRefG(from);
	  } else
	  { setVar(*to);
	  }
	}
	continue;
      case TAG_COMPOUND:
      { Functor ff = valueTerm(*from);

	if ( aleft == 0 )
	{ setVar(*to);
	  continue;
	} else
	{ if ( aleft != (size_t)-1 )
	    aleft--;
	}

	if ( isRef(ff->definition) )
	{ *to = consCompound(unRef(ff->definition));
	  continue;
	}

	if ( is_ground(ff->definition) )
	{ *to = *from;
	  continue;
	}

	if ( shared(ff->definition) )
	{ size_t arity = arityFunctor(ff->definition);
	  Functor ft;

	  if ( !(ft = (Functor)allocGlobalNoShift(arity+1)) )
	  { rc = GLOBAL_OVERFLOW;
	    goto out;
	  }
	  ft->definition = ff->definition & ~BOTH_MASK;
	  pushVolatileFunctor(ft->definition);
	  ff->definition = makeRefG((Word)ft);
	  TrailCyclic(&ff->definition);
	  *to = consCompound(ft);

	  if ( pushWorkAgendaLRD(&agenda, arity, ff->arguments, ft->arguments) )
	    continue;
	  rc = MEMORY_OVERFLOW;
	  goto out;
	} else				/* unshared term */
	{ size_t arity = arityFunctor(ff->definition);
	  Functor ft;

	  if ( !(ft = (Functor)allocGlobalNoShift(arity+1)) )
	  { rc = GLOBAL_OVERFLOW;
	    goto out;
	  }
	  ft->definition = ff->definition & ~BOTH_MASK;
	  pushVolatileFunctor(ft->definition);
	  *to = consCompound(ft);

	  if ( pushWorkAgendaLRD(&agenda, arity, ff->arguments, ft->arguments) )
	    continue;
	  rc = MEMORY_OVERFLOW;
	  goto out;
	}
      }
      case TAG_ATOM:
	pushVolatileAtom(word2atom(*from));
        /*FALLTHROUGH*/
      default:
	*to = *from;
        continue;
    }
  }

out:
  clearTermAgendaLRD(&agenda);
  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Both from and to  point  to  locations   on  the  global  stack. From is
deferenced and to is a variable.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define do_copy_term(from, to, options) \
	LDFUNC(do_copy_term, from, to, options)

static boolex_t
do_copy_term(DECL_LD Word from, Word to, const cp_options *options)
{ boolex_t rc;

again:
  switch(tag(*from))
  { case TAG_VAR:
      return true;
    case TAG_REFERENCE:
      from = unRef(*from);
      goto again;
    case TAG_ATTVAR:
    case TAG_COMPOUND:
      break;
    case TAG_ATOM:
      pushVolatileAtom(word2atom(*from));
      /*FALLTHROUGH*/
    default:
      *to = *from;
      return true;
  }

  if ( ison(options, COPY_SHARE) )
  { DEBUG(CHK_SECURE, { mark_for_copy(from, options);
			cp_unmark(from, options->flags);
			checkData(from);
		      });
    if ( (rc=mark_for_copy(from, options)) != true )
    { cp_unmark(from, options->flags);
      return rc;
    }
  } else if ( isoff(options, COPY_ABSTRACT) )
  { if ( (rc=mark_for_duplicate(from, options)) != true )
    { cp_unmark(from, options->flags);
      return rc;
    }
  }
  startHideFunctors();			/* see exitCyclicCopy() */
  initCyclicCopy();
  rc = copy_term(from, to, options);
  exitCyclicCopy(options->flags);
  endHideFunctors();
  cp_unmark(from, options->flags);
  DEBUG(0,
	if ( rc == true )	     // May lead to "Reference to higher address"
	{ checkData(from);
	  checkData(to);
	});

  return rc;
}


#define copy_term_refs(from, to, vars, options) \
	LDFUNC(copy_term_refs, from, to, vars, options)

static bool
copy_term_refs(DECL_LD term_t from, term_t to, term_t vars,
	       const cp_options *options)
{ for(;;)
  { fid_t fid;
    boolex_t rc;
    Word dest, src;

    if ( !(fid = PL_open_foreign_frame()) )
      return false;			/* no space */

    if ( !(dest = allocGlobal(1)) )	/* make a variable on the global */
    { PL_close_foreign_frame(fid);
      return false;			/* stack */
    }
    setVar(*dest);
    *valTermRef(to) = makeRefG(dest);
    src = valTermRef(from);

    if ( vars )
    { if ( mark_vars(vars, true) != true )
	return PL_no_memory();
    }
    rc = do_copy_term(src, dest, options);

    if ( rc < 0 )			/* no space for copy */
    { PL_discard_foreign_frame(fid);
      PL_put_variable(to);		/* gc consistency */
      if ( vars )
      { if ( mark_vars(vars, false) != true )
	  return PL_no_memory();
      }
      if ( !makeMoreStackSpace(rc, ALLOW_SHIFT|ALLOW_GC) )
	return false;
      DEBUG(CHK_SECURE, checkStacks(NULL));
    } else
    { PL_close_foreign_frame(fid);
      DEBUG(CHK_SECURE,
	    { checkData(valTermRef(from));
	      checkData(valTermRef(to));
	      checkStacks(NULL);
	    });
      return true;		/* if do_copy_term() == false --> not-ground */
    }
  }
}


bool
duplicate_term(DECL_LD term_t in, term_t copy, size_t nshare, term_t share)
{ const cp_options opts = { .abstract = (size_t)-1,
			    .nshare = nshare,
			    .share = share,
			    .flags = COPY_ATTRS
			  };

  return copy_term_refs(in, copy, 0, &opts);
}


bool
size_abstract_term(DECL_LD term_t in, term_t copy, size_t abstract)
{ const cp_options opts = { .abstract = abstract,
			    .flags = COPY_ATTRS|COPY_ABSTRACT
			  };

  return copy_term_refs(in, copy, 0, &opts);
}


		 /*******************************
		 *	  FAST HEAP TERMS	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This Prolog binding is for testing purposes only.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static
PRED_IMPL("$fast_record", 2, fast_record, 0)
{ PRED_LD
  fastheap_term *t = term_to_fastheap(A1);
  return PL_unify_pointer(A2, t);
}

static
PRED_IMPL("$fast_recorded", 2, fast_recorded, 0)
{ PRED_LD
  void *ptr;

  if ( !PL_get_pointer_ex(A1, &ptr) )
    return false;

  term_t tmp = PL_new_term_ref();
  return put_fastheap(ptr, tmp) && PL_unify(A2, tmp);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The code below copies a  term  to   the  heap  (program space) just like
PL_record(). The representation is particularly   suited  for copying it
back to the stack really quickly: the memory can simply be copied to the
global stack, after which a quick series of relocations is performed.

This  representations  is   particularly    suited   for   re-activating
continuations as needed for tabling.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The record has two parts:

  - data[0..term_len) is the term copied by duplicate_term(). These are
    all tagged cells: duplicate_term() does not copy indirects, so the
    area holds no raw data.  A cell is relocated iff it points into the
    global stack (RELOC_BM), i.e., compounds, references, attvar cells
    and indirects.  Pointers are stored relative to data.
    An attvar is preceded by the marker TAG_ATTVAR (a plain tag), which
    becomes the link in the attvar chain.
  - data[term_len..data_len) holds the indirects, copied verbatim.

Relocating by tag rather than by a list of relocation points makes
restoring a single branch-free pass over the cells, and avoids reading
back the result of memcpy(), which cannot be store-forwarded.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define FH_ATOMS	0x1			/* Term contains atoms */
#define FH_ATTVARS	0x2			/* Term contains attvars */

#define RELOC_BM ( EXBIT(TAGEX_ATTVAR) | \
		   EXBIT(TAGEX_INDIRECT_FLOAT) | \
		   EXBIT(TAGEX_INDIRECT_INT) | \
		   EXBIT(TAGEX_INDIRECT_MPQ) | \
		   EXBIT(TAGEX_INDIRECT_STRING) | \
		   EXBIT(TAGEX_COMPOUND) | \
		   EXBIT(TAGEX_REF) )

#define needs_relocation(w) ((RELOC_BM>>tagex(w))&1)

#define RM(i) (((RELOC_BM>>(i))&1) ? ~(word)0 : (word)0)
#define RM8(i) RM(i), RM(i+1), RM(i+2), RM(i+3), \
	       RM(i+4), RM(i+5), RM(i+6), RM(i+7)
static_assert(TAGEX_COUNT == 64, "reloc_mask[] assumes 64 tagex() values");
static const word reloc_mask[TAGEX_COUNT] =
{ RM8(0),  RM8(8),  RM8(16), RM8(24),
  RM8(32), RM8(40), RM8(48), RM8(56)
};
#undef RM8
#undef RM

fastheap_term *
term_to_fastheap(DECL_LD term_t t)
{ return term_to_fastheap_ex(t, false);
}

/* If `local` is true, the result is only used by this thread and local
 * atoms stay local (see registerAtomLocally()).
 */

fastheap_term *
term_to_fastheap_ex(DECL_LD term_t t, bool local)
{ term_t copy = PL_new_term_ref();
  Word gcopy, gtop, p, o;
  fastheap_term *fht;
  size_t offset;
  size_t indirect_cells = 0;
  unsigned int flags = 0;
  Word indirects;

  if ( !duplicate_term(t, copy, 0, 0) )
    return NULL;
  gcopy = valTermRef(copy);
  gtop  = gTop;
  deRef(gcopy);					/* term at gcopy .. gTop */

  for(p=gcopy; p<gtop; p++)
  { if ( isIndirect(*p) )
    { Word ip = addressIndirect(*p);
      indirect_cells += wsizeofInd(*ip)+2;
    }
  }

  if ( !(fht = malloc(sizeof(fastheap_term) +
		      ((char*)gtop-(char *)gcopy) +
		      indirect_cells * sizeof(word))) )
  { PL_resource_error("memory");
    return NULL;
  }

  fht->term_len    = gtop-gcopy;
  fht->data_len    = fht->term_len + indirect_cells;
  fht->data        = addPointer(fht, sizeof(fastheap_term));
  indirects        = fht->data + fht->term_len;

  offset = (size_t)gcopy;
  for(p=gcopy, o=fht->data; p<gtop; p++)
  { word w = *p;

    if ( p+1<gtop && isAttVar(p[1]) )
    { assert(isVar(w) || isRef(w));
      DEBUG(0, assert(on_attvar_chain(p+1)));
      *o++ = TAG_ATTVAR;
      flags |= FH_ATTVARS;
    } else if ( isIndirect(w) )
    { Word ip = addressIndirect(w);
      size_t sz = wsizeofInd(*ip)+2;

      memcpy(indirects, ip, sz*sizeof(word));
      *o++ = consAddr((char*)indirects-(char*)fht->data, tagex(w));
      indirects += sz;
    } else if ( needs_relocation(w) )
    { *o++ = consAddr(valAddr(w)-offset, tagex(w));
    } else
    { if ( isAtom(w) )
      { if ( local )
	  registerAtomLocally(word2atom(w));
	else
	  PL_register_atom(word2atom(w));
	flags |= FH_ATOMS;
      }
      *o++ = w;
    }
  }
  fht->flags = flags;

  return fht;
}


void
free_fastheap(fastheap_term *fht)
{ if ( (fht->flags&FH_ATOMS) )
  { Word p = fht->data;
    Word e = p + fht->term_len;

    for(; p<e; p++)
    { if ( isAtom(*p) )
	PL_unregister_atom(word2atom(*p));
    }
  }

  free(fht);
}


bool
put_fastheap(DECL_LD fastheap_term *fht, term_t t)
{ Word o, p, e;
  const word *s;
  word delta;

  if ( !ensureGlobalSpace(fht->data_len, ALLOW_GC|ALLOW_SHIFT) )
    return false;

  o = gTop;
  s = fht->data;
  delta = addrDelta(o);
  for(p=o, e=o+fht->term_len; p<e; p++, s++)
  { word w = *s;
    *p = w + (delta & reloc_mask[tagex(w)]);
  }
  if ( fht->data_len > fht->term_len )
    memcpy(e, s, (fht->data_len-fht->term_len)*sizeof(word));

  if ( (fht->flags&FH_ATTVARS) )
  { for(p=o; p<e; p++)
    { if ( *p == TAG_ATTVAR )
      { assert(isAttVar(p[1]));
	register_attvar(p);
	DEBUG(0, assert(on_attvar_chain(p+1)));
      }
    }
  }
  if ( (fht->flags&FH_ATOMS) && GD->atoms.gc_active )
  { for(p=o; p<e; p++)
    { if ( isAtom(*p) )
	pushVolatileAtom(word2atom(*p));
    }
  }

  gTop += fht->data_len;
  *valTermRef(t) = makeRefG(o);
  DEBUG(CHK_SECURE, PL_check_data(t));

  return true;
}


		 /*******************************
		 *	  PROLOG BINDING	*
		 *******************************/

static
PRED_IMPL("copy_term", 2, copy_term, 0)
{ PRED_LD

  if ( PL_is_atomic(A1) )
  { return PL_unify(A1, A2);
  } else
  { term_t copy = PL_new_term_ref();
    const cp_options opts = { .abstract = (size_t)-1,
			      .flags = COPY_SHARE|COPY_ATTRS };

    if ( copy_term_refs(A1, copy, 0, &opts) )
      return PL_unify(copy, A2);

    return false;
  }
}


#define copy_term_4(vs0, t0, vs, t, flags) \
	LDFUNC(copy_term_4, vs0, t0, vs, t, flags)

static bool
copy_term_4(DECL_LD term_t vs0, term_t t0, term_t vs, term_t t, int flags)
{ term_t term, copy;
  const cp_options opts = { .abstract = (size_t)-1,
			    .flags = COPY_SHARE|COPY_MARKED|flags };

  return ( (term = PL_new_term_ref()) &&
	   (copy = PL_new_term_ref()) &&
	   PL_cons_functor(term, FUNCTOR_minus2, vs0, t0) &&
	   copy_term_refs(term, copy, vs0, &opts) &&
	   PL_get_arg(1, copy, term) &&
	   PL_unify(vs, term) &&
	   PL_get_arg(2, copy, term) &&
	   PL_unify(t, term) );
}

static
PRED_IMPL("copy_term", 4, copy_term, 0)
{ return copy_term_4(A1, A2, A3, A4, COPY_ATTRS);
}

static
PRED_IMPL("copy_term_nat", 4, copy_term_nat, 0)
{ return copy_term_4(A1, A2, A3, A4, 0);
}


static
PRED_IMPL("duplicate_term", 2, duplicate_term, 0)
{ PRED_LD

  if ( PL_is_atomic(A1) )
  { return PL_unify(A1, A2);
  } else
  { term_t copy = PL_new_term_ref();

    if ( duplicate_term(A1, copy, 0, 0) )
      return PL_unify(copy, A2);

    return false;
  }
}


static
PRED_IMPL("copy_term_nat", 2, copy_term_nat, 0)
{ PRED_LD
  term_t copy = PL_new_term_ref();
  const cp_options opts = { .abstract = (size_t)-1, .flags = COPY_SHARE };

  if ( copy_term_refs(A1, copy, 0, &opts) )
    return PL_unify(copy, A2);

  return false;
}


static
PRED_IMPL("size_abstract_term", 3, size_abstract_term, 0)
{ PRED_LD
  size_t abstract;

  if ( PL_get_size_ex(A1, &abstract) )
  { term_t copy = PL_new_term_ref();

    if ( size_abstract_term(A2, copy, abstract) )
      return PL_unify(copy, A3);
  }

  return false;
}

		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

BeginPredDefs(copyterm)
  PRED_DEF("copy_term",          2, copy_term,          PL_FA_ISO|PL_FA_LIGHT)
  PRED_DEF("copy_term",          4, copy_term,          PL_FA_LIGHT)
  PRED_DEF("duplicate_term",     2, duplicate_term,     PL_FA_LIGHT)
  PRED_DEF("copy_term_nat",      2, copy_term_nat,      PL_FA_LIGHT)
  PRED_DEF("copy_term_nat",      4, copy_term_nat,      PL_FA_LIGHT)
  PRED_DEF("size_abstract_term", 3, size_abstract_term, PL_FA_LIGHT)
/* Predicates for testing */
  PRED_DEF("$fast_record",       2, fast_record,        0)
  PRED_DEF("$fast_recorded",     2, fast_recorded,      0)
EndPredDefs
