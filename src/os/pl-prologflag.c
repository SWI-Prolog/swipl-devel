/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2011-2026, University of Amsterdam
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
#ifdef __WINDOWS__
#include <winsock2.h>
#include <windows.h>
#include <process.h>			/* getpid() */
#endif
#define _GNU_SOURCE			/* get dladdr() */
#include "pl-prologflag.h"
#include "pl-utf8.h"
#include "pl-ctype.h"
#include "pl-funct.h"
#include "../pl-arith.h"
#include "../pl-index.h"
#include "../pl-tabling.h"
#include "../pl-fli.h"
#include "../pl-write.h"
#include "../pl-read.h"
#include "../pl-pro.h"
#include "../pl-wam.h"
#include "../pl-trace.h"
#include "../pl-setup.h"
#include "../pl-modul.h"
#include "../pl-version.h"
#include "../pl-umap-version.h"
#include <ctype.h>
#include <time.h>
#ifdef HAVE_SYS_TIME_H
#include <sys/time.h>
#endif
#ifdef __WINDOWS__
#include "../pl-nt.h"
#endif
#ifdef HAVE_DLADDR
#include <dlfcn.h>
#endif

		 /*******************************
		 *	PROLOG FLAG HANDLING	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
ISO Prolog flags are properties of the   running  Prolog system. Some of
these flags can be set  by  the   user,  such  as whether read/1 honours
character-escapes, whether garbage-collection is enabled,  etc. Some are
global and read-only, such as whether the operating system is unix.

In  the  multi-threading  version,  Prolog  flags  have  to  be  changed
thread-local. Therefore two flag-tables have been  defined: a global one
which is used as long as there is only  one thread, and a local one that
is used to write changes to  after   multiple  threads  exist. On thread
creation this table is copied from  the   parent  and on destruction the
local table is destroyed.  Note  that   the  flag-mask  for  fast access
(truePrologFlag(*PLFLAG_)) is always copied to the local thread-data.

Altogether  this  module  is  a  bit  too  complex,  but  I  see  little
alternative. I considered creating  copy-on-write   hash-tables,  but in
combination to the table-enumator  objects  this   proves  very  hard to
implement safely. Using plain Prolog is not  a good option too: they are
used before we can  use  any  Prolog   at  startup,  predicates  are not
thread-local and some of the prolog flags  require very fast access from
C (the booleans in the mask).

Just using a local table and  copy   it  on  thread-creation would be an
option, but 90% of the prolog flags   are read-only or never changed and
we want to be able to have a lot of flags and don't harm thread_create/3
too much.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define FLAG_CACHE_INVALIDATE() /* see lookupFlag() */ \
	ATOMIC_INC(&GD->prolog_flag.generation)

static void setArgvPrologFlag(const char *flag, int argc, char **argv);
static void setTmpDirPrologFlag(void);
static void setTZPrologFlag(void);
static void setVersionPrologFlag(void);
static void initPrologFlagTable(void);

#define unify_prolog_flag_value(m, key, f, val) \
  LDFUNC(unify_prolog_flag_value, m, key, f, val)

static bool unify_prolog_flag_value(DECL_LD Module m, atom_t key,
				    prolog_flag *f, term_t val);
static bool unify_prolog_flag_type(prolog_flag *f, term_t type);
static bool set_flag_type(prolog_flag *f, int flags);
static bool set_flag_atom(prolog_flag *f, atom_t a);

#define PSEUDO_FLAG ((prolog_flag*)true)

static const struct flag_special *find_special_flag(atom_t k);
static prolog_flag *copy_prolog_flag(const prolog_flag *f);
#ifdef O_PLMT
static void publish_global_flag(atom_t k, prolog_flag *f);
#endif

#define FF_WARN_NOT_ACCESSED 0x0100
#define FF_ACCESSED          0x0200

/* The value of a shared flag is read by threads that do not hold
 * L_PLFLAG (see unify_shared_prolog_flag()).  They synchronise with the
 * threads that change it using this mutex, which is only held while
 * copying or storing the value.  We cannot use L_PLFLAG for this: it is
 * held while calling Prolog, e.g., to print a warning, and printing a
 * message reads the shared flag `theme`.
 */

static inline void
lock_shared_value(const prolog_flag *f)
{
#ifdef O_PLMT
  if ( ison(f, FF_SHARED) )
    simpleMutexLock(&GD->prolog_flag.shared_mutex);
#endif
}

static inline void
unlock_shared_value(const prolog_flag *f)
{
#ifdef O_PLMT
  if ( ison(f, FF_SHARED) )
    simpleMutexUnlock(&GD->prolog_flag.shared_mutex);
#endif
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
C-interface for defining Prolog  flags.  Depending   on  the  type,  the
following arguments are to be provided:

    FT_BOOL	true/false, *PLFLAG_
    FT_INTEGER  intptr_t
    FT_INT64    int64_t
    FT_FLOAT	double
    FT_ATOM	const char *
    FT_TERM	a term
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
free_oneof(oneof *of)
{ for(size_t i=0; i<of->count; i++)
    PL_unregister_atom(of->values[i]);
  freeHeap(of->values, of->count * sizeof(*of->values));
  freeHeap(of, sizeof(*of));
}

static oneof *
create_oneof(term_t atoms)
{ term_t tail = PL_copy_term_ref(atoms);
  term_t head = PL_new_term_ref();
  tmp_buffer b;

  initBuffer(&b);
  while(PL_get_list(tail, head, tail))
  { atom_t a;

    if ( PL_get_atom_ex(head, &a) )
    { addBuffer(&b, a, atom_t);
    } else
    { error:
      discardBuffer(&b);
      return NULL;
    }
  }
  if ( !PL_get_nil(tail) )
    goto error;

  oneof *of = allocHeapOrHalt(sizeof(*of));
  of->count = entriesBuffer(&b, atom_t);
  of->references = 1;
  of->values = allocHeapOrHalt(of->count*sizeof(atom_t));
  for(size_t i=0; i<of->count; i++)
  { of->values[i] = fetchBuffer(&b, i, atom_t);
    PL_register_atom(of->values[i]);
  }

  return of;
}


static bool
put_oneof(term_t t, const oneof *of)
{ term_t h = PL_new_term_ref();

  PL_put_nil(t);
  for(ssize_t i=(ssize_t)of->count-1; i>=0; i--)
  { if ( !PL_put_atom(h, of->values[i]) ||
	 !PL_cons_list(t, h, t) )
      return false;
  }

  return PL_cons_functor(t, FUNCTOR_oneof1, t);
}

static bool
oneof_equal(const oneof *a, const oneof *b)
{ if ( a == b )
    return true;
  if ( !a || !b || a->count != b->count )
    return false;
  for(size_t i=0; i<a->count; i++)
  { if ( a->values[i] != b->values[i] )
      return false;
  }

  return true;
}

static void
set_oneof(prolog_flag *f, oneof *of, unsigned int flags)
{ if ( f && of && (flags&FF_ISCREATE) &&
       f != PSEUDO_FLAG && !oneof_equal(f->oneof, of) )
  { if ( f->oneof && --f->oneof->references == 0 )
      free_oneof(f->oneof);
    f->oneof = of;
    of->references++;
  }
}

static bool
check_oneof_flag(const oneof *of, atom_t a, int error)
{ if ( of )
  { for(size_t i=0; i<of->count; i++)
    { if ( of->values[i] == a )
	return true;
    }

    if ( error )
    { term_t dom, ex;

      return ( (dom=PL_new_term_ref()) &&
	       (ex=PL_new_term_ref()) &&
	       put_oneof(dom, of) &&
	       PL_unify_term(ex, PL_FUNCTOR, FUNCTOR_error2,
				   PL_FUNCTOR, FUNCTOR_domain_error2,
				     PL_TERM, dom,
				     PL_ATOM, a,
				   PL_VARIABLE) &&
	       PL_raise_exception(ex) );
    } else
      return false;
  }

  return true;
}

void
setPrologFlag(const char *name, unsigned int flags, ...)
{ GET_LD
  atom_t an = PL_new_atom(name);
  prolog_flag *f;
  va_list args;
  int type = (flags & FT_MASK);
  int first_def = false;
  bool copied = false;

  initPrologFlagTable();

  if ( type == FT_INT64 )
    flags = (flags & ~FT_MASK)|FT_INTEGER;

  if ( (f = lookupHTableWP(GD->prolog_flag.table, an)) )
  { assert((f->flags & FT_MASK) == (flags & FT_MASK));
    PL_unregister_atom(an);		/* the table has a reference */
    if ( flags & FF_KEEP )
      return;
#ifdef O_PLMT
    if ( GD->statistics.threads_created > 1 )
    { f = copy_prolog_flag(f);		/* see THREAD SAFETY */
      copied = true;
    }
#endif
  } else
  { f = allocHeapOrHalt(sizeof(*f));
    f->index = 0;
    f->flags = flags;
    f->oneof = NULL;
    f->pushed = NULL;
    f->special = find_special_flag(an);
    first_def = true;
  }

  va_start(args, flags);
  switch(type)
  { case FT_BOOL:
    { int           val = va_arg(args, int);
      unsigned int flag = va_arg(args, unsigned int);

      if ( !first_def && flag && !f->index )	/* type definition */
      { f->index = flag;
	val = (f->value.a == ATOM_true);
      } else if ( first_def )			/* 1st definition */
      { f->index = flag;
	DEBUG(MSG_PROLOG_FLAG,
	      Sdprintf("Prolog flag %s at %d\n", name, flag));
      }

      f->value.a = (val ? ATOM_true : ATOM_false);
      if ( f->index )
      { if ( val )
	  setPrologFlagMask(f->index);
	else
	  clearPrologFlagMask(f->index);
      }
      break;
    }
    case FT_INTEGER:
    { intptr_t val = va_arg(args, intptr_t);
      f->value.i = val;
      break;
    }
    case FT_FLOAT:
    { double val = va_arg(args, double);
      f->value.f = val;
      break;
    }
    case FT_INT64:
    { int64_t val = va_arg(args, int64_t);
      f->value.i = val;
      break;
    }
    case FT_ATOM:
    { PL_chars_t text;

      text.text.t    = va_arg(args, char *);
      text.encoding  = ENC_UTF8;
      text.storage   = PL_CHARS_HEAP;
      text.length    = strlen(text.text.t);
      text.canonical = false;

      if ( !first_def )
	PL_unregister_atom(f->value.a);
      f->value.a = textToAtom(&text);	/* registered: ok */
      PL_free_text(&text);

      break;
    }
    case FT_TERM:
    { term_t t = va_arg(args, term_t);

      if ( !first_def && f->value.t )
	PL_erase(f->value.t);
      f->value.t = PL_record(t);
      break;
    }
    default:
      assert(0);
  }
  va_end(args);

  if ( first_def )
  { addNewHTableWP(GD->prolog_flag.table, an, f);
    FLAG_CACHE_INVALIDATE();
  }
#ifdef O_PLMT
  else if ( copied )
  { publish_global_flag(an, f);
  }
#else
  (void)copied;
#endif
}


static void
clean_prolog_flag(prolog_flag *f)
{ int type = (f->flags & FT_MASK);
  oneof *of;

  set_flag_type(f, FT_INTEGER);
  if ( !(f->flags & FF_PUSH_ABSENT) )
  { switch(type)
    { case FT_TERM:
	PL_erase(f->value.t);
	break;
      case FT_ATOM:
	PL_unregister_atom(f->value.a);
	break;
      default:
	;
    }
  }
  memset(&f->value, 0, sizeof(f->value));

  if ( (of=f->oneof) && --of->references == 0 )
  { f->oneof = NULL;
    free_oneof(of);
  }

  while ( f->pushed )
  { prolog_flag *p = f->pushed;
    f->pushed = p->pushed;
    p->pushed = NULL;
    clean_prolog_flag(p);
    freeHeap(p, sizeof(*p));
  }
}

static prolog_flag *
copy_prolog_flag(const prolog_flag *f)
{ prolog_flag *copy = allocHeapOrHalt(sizeof(*copy));

  *copy = *f;
  copy->pushed = NULL;
  if ( f->oneof )
    f->oneof->references++;
  switch((f->flags & FT_MASK))
  { case FT_TERM:
      copy->value.t = PL_duplicate_record(f->value.t);
      break;
    case FT_ATOM:
      PL_register_atom(copy->value.a);
      break;
    default:
      ;
  }

  return copy;
}


#ifdef O_PLMT
static void
copySymbolPrologFlagTable(table_key_t name, table_value_t *value)
{ atom_t key = (atom_t)name;
  prolog_flag *f = val2ptr(*value);

  PL_register_atom(key);
  *value = ptr2val(copy_prolog_flag(f));
}


static void
freePrologFlag(prolog_flag *f)
{ clean_prolog_flag(f);

  freeHeap(f, sizeof(*f));
}

static void
freeSymbolPrologFlagTable(table_key_t name, table_value_t value)
{ atom_t key = (atom_t)name;

  PL_unregister_atom(key);
  freePrologFlag(val2ptr(value));
}
#endif


bool
setDoubleQuotes(atom_t a, unsigned int *flagp)
{ GET_LD
  unsigned int flags;

  if ( a == ATOM_chars )
    flags = DBLQ_CHARS;
  else if ( a == ATOM_codes )
    flags = 0;
  else if ( a == ATOM_atom )
    flags = DBLQ_ATOM;
  else if ( a == ATOM_string )
    flags = DBLQ_STRING;
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_double_quotes, value);
  }

  *flagp &= ~DBLQ_MASK;
  *flagp |= flags;

  return true;
}


bool
setBackQuotes(atom_t a, unsigned int *flagp)
{ GET_LD
  unsigned int flags;

  if ( a == ATOM_string )
    flags = BQ_STRING;
  else if ( a == ATOM_symbol_char )
    flags = 0;
  else if ( a == ATOM_codes )
    flags = BQ_CODES;
  else if ( a == ATOM_chars )
    flags = BQ_CHARS;
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_back_quotes, value);
  }

  *flagp &= ~BQ_MASK;
  *flagp |= flags;

  return true;
}


bool
setRationalSyntax(atom_t a, unsigned int *flagp)
{ GET_LD
  unsigned int flags;

  if	  ( a == ATOM_natural )
    flags = RAT_NATURAL;
  else if ( a == ATOM_compatibility )
    flags = RAT_COMPAT;
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_rational_syntax, value);
  }

  *flagp &= ~RAT_MASK;
  *flagp |= flags;

  return true;
}

/* setVarPrefix() sets the var_prefix flag of module `m`.  `a` is
 * normalized: `true` is an alias for '_'.
 */

static bool
setVarPrefix(term_t value, atom_t *a, Module m)
{ int c;

  if ( !get_var_prefix_ex(value, &c) )
    return false;

  m->var_prefix = c;
  *a = c ? codeToAtom(c) : ATOM_false;

  return true;
}

bool
setVarTagFlag(atom_t a, unsigned int *flagp)
{ GET_LD
  unsigned int flags;

  if ( a == ATOM_attvar )
    flags = VARTAG_ATTVAR;
  else if ( a == ATOM_dyndict )	/* # */
    flags = VARTAG_DYNDICT;
  else if ( a == ATOM_dict_txt ) /* dict */
    flags = VARTAG_DICT;
  else if ( a == ATOM_error )
    flags = VARTAG_ERROR;
  else if ( a == ATOM_warning )
    flags = VARTAG_WARNING;
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_var_tag, value);
  }

  *flagp &= ~VARTAG_MASK;
  *flagp |= flags;

  return true;
}


static atom_t
getVarTagFlag(unsigned int flags)
{ switch(flags&VARTAG_MASK)
  { case VARTAG_DICT:    return ATOM_dict_txt;
    case VARTAG_DYNDICT: return ATOM_dyndict;
    case VARTAG_ATTVAR:  return ATOM_attvar;
    case VARTAG_ERROR:   return ATOM_error;
    case VARTAG_WARNING: return ATOM_warning;
    default: assert(0);  return (atom_t)0;
  }
}

static bool
setUnknown(term_t value, atom_t a, Module m)
{ unsigned int flags = m->flags & ~(UNKNOWN_MASK);

  if ( a == ATOM_error )
    flags |= UNKNOWN_ERROR;
  else if ( a == ATOM_warning )
    flags |= UNKNOWN_WARNING;
  else if ( a == ATOM_fail )
    flags |= UNKNOWN_FAIL;
  else
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_unknown, value);

  if ( !(flags&UNKNOWN_ERROR) && (m == MODULE_user || m == MODULE_system) )
  { GET_LD

    if ( m == MODULE_system && !SYSTEM_MODE )
    { term_t key = PL_new_term_ref();

      PL_put_atom(key, ATOM_unknown);
      return PL_error(NULL, 0, NULL, ERR_PERMISSION,
		      ATOM_modify, ATOM_flag, key);
    }

    if ( !SYSTEM_MODE )
    { if ( !printMessage(ATOM_warning, PL_CHARS, "unknown_in_module_user") )
	return false;
    }
  }

  m->flags = flags;

  return true;
}


static bool
setUnknownOption(term_t value, atom_t a)
{ GET_LD

  if ( a == ATOM_ignore )
  { LD->prolog_flag.unknown_option = OPT_UNKNOWN_IGNORE;
  } else if ( a == ATOM_warning )
  { LD->prolog_flag.unknown_option = OPT_UNKNOWN_WARNING;
  } else if ( a == ATOM_error )
  { LD->prolog_flag.unknown_option = OPT_UNKNOWN_ERROR;
  } else
    return PL_domain_error("unknown_option", value);

  return true;
}

static bool
checkOnError(term_t value, atom_t a, atom_t key)
{ if ( a == ATOM_print || a == ATOM_halt || a == ATOM_status )
    return true;
  return PL_error(NULL, 0, NULL, ERR_DOMAIN, key, value);
}



/* Also used before Prolog is started, from -Dfile_name_case_handling=...
   (see setEarlyDefines() in pl-init.c), hence the plain string interface.
*/

bool
setFileNameCaseHandlingName(const char *name)
{ GET_LD

  if ( streq(name, "case_sensitive") )
  { setPrologFlagMask(PLFLAG_FILE_CASE);
    setPrologFlagMask(PLFLAG_FILE_CASE_PRESERVING);
  } else if ( streq(name, "case_preserving") )
  { setPrologFlagMask(PLFLAG_FILE_CASE_PRESERVING);
    clearPrologFlagMask(PLFLAG_FILE_CASE);
  } else if ( streq(name, "case_insensitive") )
  { clearPrologFlagMask(PLFLAG_FILE_CASE);
    clearPrologFlagMask(PLFLAG_FILE_CASE_PRESERVING);
  } else
  { return false;
  }

  return true;
}


static bool
setFileNameCaseHandling(atom_t a)
{ if ( !setFileNameCaseHandlingName(PL_atom_chars(a)) )
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_file_name_case_handling, value);
  }

  return true;
}


static atom_t
currentFileNameCaseHandling(void)
{ GET_LD

  if ( truePrologFlag(PLFLAG_FILE_CASE) )
    return ATOM_case_sensitive;
  else if ( truePrologFlag(PLFLAG_FILE_CASE_PRESERVING) )
    return ATOM_case_preserving;
  else
    return ATOM_case_insensitive;
}


static bool
setWriteAttributes(atom_t a)
{ GET_LD
  int mask = writeAttributeMask(a);

  if ( mask )
  { LD->prolog_flag.write_attributes = mask;
    succeed;
  } else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_write_attributes, value);
  }
}


static bool
setAccessLevelFromAtom(atom_t a)
{ GET_LD

  if ( getAccessLevelMask(a, &LD->prolog_flag.access_level) )
  { succeed;
  } else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_access_level, value);
  }
}


static bool
getOccursCheckMask(atom_t a, occurs_check_t *val)
{ if ( a == ATOM_false )
  { *val = OCCURS_CHECK_FALSE;
  } else if ( a == ATOM_true )
  { *val = OCCURS_CHECK_TRUE;
  } else if ( a == ATOM_error )
  { *val = OCCURS_CHECK_ERROR;
  } else
    fail;

  succeed;
}


static bool
setOccursCheck(atom_t a)
{ GET_LD

  if ( getOccursCheckMask(a, &LD->prolog_flag.occurs_check) )
  { updateAlerted(LD);
    return true;
  } else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_occurs_check, value);
  }
}


static bool
setGCCode(atom_t a)
{ gc_code_level level;

  if ( a == ATOM_false )
    level = GC_CODE_FALSE;
  else if ( a == ATOM_clause )
    level = GC_CODE_CLAUSE;
  else if ( a == ATOM_procedure )
    level = GC_CODE_PROCEDURE;
  else if ( a == ATOM_module )
    level = GC_CODE_MODULE;
  else
  { GET_LD
    term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_gc_code, value);
  }

  GD->clauses.gc_level = level;
  return true;
}


static bool
setQlfVerify(atom_t a)
{ qlf_verify_mode mode;

  if ( a == ATOM_auto )
    mode = QLF_VERIFY_AUTO;
  else if ( a == ATOM_load )
    mode = QLF_VERIFY_LOAD;
  else if ( a == ATOM_never )
    mode = QLF_VERIFY_NEVER;
  else
  { GET_LD
    term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_qlf_verify, value);
  }

  GD->qlf.verify = mode;
  return true;
}


static bool
setIncomparable(atom_t a)
{ GET_LD

  if ( a == ATOM_arbitrary || a == ATOM_error )
  { LD->prolog_flag.incomparable_error = (a == ATOM_error);
    return true;
  } else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_incomparable, value);
  }
}


static bool
setIllTyped(atom_t a)
{ GET_LD

  if ( a == ATOM_error || a == ATOM_fail )
  { LD->prolog_flag.ill_typed_fail = (a == ATOM_fail);
    return true;
  } else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_ill_typed, value);
  }
}


static bool
setEncoding(atom_t a)
{ GET_LD
  IOENC enc = PL_atom_to_encoding(a);

  if ( enc == ENC_UNKNOWN )
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_encoding, value);
  }

  LD->encoding = enc;

  return true;
}


/* atom_to_unicode_atoms_ex(a, m, ensure_hook)
 *
 * Validate atom `a` as a unicode_atoms mode; on success store the
 * enum in *m.  On invalid input raise domain_error(unicode_atoms, a)
 * and return false.  When `ensure_hook` is true and the resolved
 * mode is `nfc`, also ensure the kernel normalisation hook is
 * available (auto-loading library(unicode) on demand and propagating
 * its existence_error if the library is unavailable).
 */
bool
atom_to_unicode_atoms_ex(atom_t a, Sunicode_atoms_t *m, bool ensure_hook)
{ if      ( a == ATOM_accept ) *m = S_UATOMS_ACCEPT;
  else if ( a == ATOM_nfc    ) *m = S_UATOMS_NFC;
  else if ( a == ATOM_error  ) *m = S_UATOMS_ERROR;
  else if ( a == ATOM_reject ) *m = S_UATOMS_REJECT;
  else
  { GET_LD
    term_t v;
    return ( (v = PL_new_term_ref()) &&
	     PL_put_atom(v, a) &&
	     PL_error(NULL, 0, NULL, ERR_DOMAIN,
		      ATOM_unicode_atoms, v) );
  }
  if ( ensure_hook && *m == S_UATOMS_NFC )
    return ensure_unicode_normalize_hook(true);
  return true;
}


atom_t
unicode_atoms_to_atom(Sunicode_atoms_t m)
{ switch ( m )
  { case S_UATOMS_ACCEPT: return ATOM_accept;
    case S_UATOMS_NFC:    return ATOM_nfc;
    case S_UATOMS_ERROR:  return ATOM_error;
    case S_UATOMS_REJECT: return ATOM_reject;
  }
  return NULL_ATOM;
}


/* hook_missing_error(): raise existence_error(hook, unicode_normalize). */
static bool
hook_missing_error(void)
{ GET_LD
  term_t obj;

  return ( (obj=PL_new_term_ref()) &&
	   PL_put_atom(obj, ATOM_unicode_normalize) &&
	   PL_error(NULL, 0, NULL, ERR_EXISTENCE, ATOM_hook, obj) );
}


/* ensure_unicode_normalize_hook(mandatory)
 *
 * Make sure the kernel Unicode normalisation hook (registered by
 * library(unicode)) is available.  If it is already there, succeed.
 * Otherwise call system:'$install_unicode_normalize_hook'/0, which
 * does use_module(library(unicode), []).
 *
 * Once an attempt has been made, GD->atoms.normalize_hook_load_attempted
 * is set so subsequent calls don't retry the load.  PL_cleanup zeroes
 * GD on next initialisation, so the cache resets across an embedded
 * Prolog teardown/restart cycle.
 *
 * Returns true iff the hook is registered after the call.
 *
 * When `mandatory` is true and the hook is not available, an exception
 * is left set: on the first attempt the source_sink existence_error
 * from use_module/1 if the library is missing, otherwise the generic
 * existence_error(hook, unicode_normalize).
 *
 * When `mandatory` is false, no exception is propagated; any
 * exception raised by use_module/1 is cleared and the function
 * returns false.
 */
bool
ensure_unicode_normalize_hook(bool mandatory)
{ if ( GD->atoms.normalize_hook )
    return true;

  if ( GD->atoms.normalize_hook_load_attempted )
    return mandatory ? hook_missing_error() : false;

  GD->atoms.normalize_hook_load_attempted = true;

  predicate_t pred =
    PL_predicate("$install_unicode_normalize_hook", 0, "system");
  bool loaded = PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, 0);

  if ( GD->atoms.normalize_hook )
    return true;

  if ( !mandatory )
  { if ( !loaded && PL_exception(0) )
      PL_clear_exception();
    return false;
  }

  if ( loaded )				/* loaded but no hook → defensive */
    return hook_missing_error();
  return false;				/* exception already set */
}


static bool
setUnicodeAtoms(atom_t a)
{ GET_LD
  Sunicode_atoms_t mode;

  if ( !atom_to_unicode_atoms_ex(a, &mode, true) )
    return false;

  LD->unicode_atoms = mode;

  return true;
}


static bool
setStreamTypeCheck(atom_t a)
{ GET_LD
  st_check check;

  if ( a == ATOM_false )
    check = ST_FALSE;
  else if ( a == ATOM_loose )
    check = ST_LOOSE;
  else if ( a == ATOM_true )
    check = ST_TRUE;
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_stream_type_check, value);
  }

  LD->IO.stream_type_check = check;
  return true;
}


static bool
setAutoload(atom_t a)
{ GET_LD

  if ( a == ATOM_false )
    clearPrologFlagMask(PLFLAG_AUTOLOAD);
  else if ( a == ATOM_explicit ||
	    a == ATOM_true ||
	    a == ATOM_user ||
	    a == ATOM_user_or_explicit )
    setPrologFlagMask(PLFLAG_AUTOLOAD);
  else
  { term_t value = PL_new_term_ref();

    PL_put_atom(value, a);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_autoload, value);
  }

  return true;
}


/* Setter for the flag `theme`.  If the value changes, call the hook
 * prolog:theme_hook/1 through '$toplevel':theme_changed/1 and store
 * the new value if the hook did not raise an exception.  The hook may
 * call arbitrary Prolog, so set_prolog_flag_ptr() calls us without
 * L_PLFLAG.
 */

static bool
setTheme(prolog_flag *f, atom_t a)
{ GET_LD

  if ( a == f->value.a )
    return true;

  if ( !GD->bootsession )
  { predicate_t pred = PL_predicate("theme_changed", 1, "$toplevel");
    fid_t fid;
    term_t av;
    bool rc;

    if ( !(fid=PL_open_foreign_frame()) )
      return false;
    rc = ( (av=PL_new_term_ref()) &&
	   PL_put_atom(av, a) &&
	   PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, av) );
    PL_close_foreign_frame(fid);
    if ( !rc )
      return false;
  }

  lock_shared_value(f);
  set_flag_atom(f, a);
  unlock_shared_value(f);

  return true;
}


#define propagateAutoload(val) LDFUNC(propagateAutoload, val)
static bool
propagateAutoload(DECL_LD term_t val)
{ if ( !GD->bootsession )
  { predicate_t pred;
    term_t av;

    pred = PL_predicate("set_autoload", 1, "$autoload");
    return ( (av=PL_new_term_refs(2)) &&
	     PL_put_term(av+0, val) &&
	     PL_call_predicate(NULL, PL_Q_PASS_EXCEPTION, pred, av) );
  } else
  { return true;
  }
}

#define accessed_prolog_flag(f, name) \
	LDFUNC(accessed_prolog_flag, f, name)

static void
accessed_prolog_flag(DECL_LD prolog_flag *f, atom_t name)
{ if ( ison(f, FF_WARN_NOT_ACCESSED) &&
       isoff(f, FF_ACCESSED) )
  { ATOMIC_OR(&f->flags, FF_ACCESSED);

    if ( ison(f, FF_ISLOCAL) )
    { prolog_flag *fg;

      if ( (fg = lookupHTableWP(GD->prolog_flag.table, name)) )
	ATOMIC_OR(&fg->flags, FF_ACCESSED);
    }
  }
}


#if O_XOS
typedef struct access_id
{ char *name;
  int   value;
} access_id;

static const access_id access_id_list[] =
{ { "access",          XOS_ACCESS_ACCESS },
  { "getfilesecurity", XOS_ACCESS_GETFILESECURITY },
  { "openclose",       XOS_ACCESS_OPENCLOSE },
  { NULL,              -1 }
};


static bool
set_win_file_access_check(term_t a)
{ char *s;
  const access_id *p;

  if ( PL_get_chars(a, &s, CVT_ATOM) )
  { for(p=access_id_list; p->name; p++)
    { if ( strcmp(s, p->name) == 0 )
      { _xos_set_win_file_access_check(p->value);
	return true;
      }
    }
  }

  return PL_domain_error("win_file_access_check", a);
}

static char*
get_win_file_access_check(void)
{ const access_id *p;
  int id = _xos_get_win_file_access_check();

  for(p=access_id_list; p->name; p++)
  { if ( p->value == id )
      return p->name;
  }
  return "unknown";
}
#endif

#define FF_COPY_FLAGS (FF_READONLY|FF_WARN_NOT_ACCESSED|FF_SHARED)

static bool
set_flag_type(prolog_flag *f, int flags)
{ f->flags = (f->flags&~FT_MASK) | (flags&FT_MASK);
  return true;
}

static bool
set_flag_atom(prolog_flag *f, atom_t a)
{ if ( f->value.a != a )
  { PL_unregister_atom(f->value.a);
    PL_register_atom(a);
    f->value.a = a;
  }

  return true;
}


#define lookupFlag(ld, key, flags) \
	LDFUNC(lookupFlag, ld, key, flags)

/* Find the flag `key` for thread `ld` (default the calling thread) in
   the tables selected by `flags`.

   The calling thread caches lookups in both tables, including failed
   ones, in LD->prolog_flag.cache.  The cache holds no references and
   is only accessed by its thread, so a hit needs no synchronisation.
   GD->prolog_flag.generation invalidates all caches if the flag a name
   maps to may change: a new global flag, a new local flag of some
   thread (copy on write, push_prolog_flag/2) or a deleted flag (popping
   a flag that was absent).  Changing the value of a flag changes the
   value in the struct, so it needs no invalidation.
*/

static prolog_flag *
lookupFlag(DECL_LD PL_local_data_t *ld, atom_t key, unsigned int flags)
{ prolog_flag *f = NULL;
  unsigned int ci = 0, gen = 0;
  bool cache = ( (!ld || ld == LD) &&
		 (flags&(FF_LOCAL|FF_GLOBAL)) == (FF_LOCAL|FF_GLOBAL) );

  if ( cache )
  { ci = (unsigned int)(indexAtom(key) & (FLAG_CACHE_SIZE-1));
    gen = LOAD_SEQ_CST(GD->prolog_flag.generation);

    if ( likely(LD->prolog_flag.cache.name[ci] == key &&
		LD->prolog_flag.cache.generation == gen) )
    { f = LD->prolog_flag.cache.flag[ci];
      goto out;
    }
    if ( LD->prolog_flag.cache.generation != gen )
    { memset(LD->prolog_flag.cache.name, 0,
	     sizeof(LD->prolog_flag.cache.name));
      LD->prolog_flag.cache.generation = gen;
    }
  }

#ifdef O_PLMT
  if ( (flags&FF_LOCAL) )
  { if ( !ld )
      ld = LD;

    assert(ld == LD || holdsLock(L_THREAD));

    if ( ld->prolog_flag.table )
      f = lookupHTableWP(ld->prolog_flag.table, key);
  }
#endif
  if ( !f && (flags&FF_GLOBAL) )
    f = lookupHTableWP(GD->prolog_flag.table, key);

  if ( cache )
  { LD->prolog_flag.cache.name[ci] = key;
    LD->prolog_flag.cache.flag[ci] = f;
  }

out:
  if ( f )
    accessed_prolog_flag(f, key);

  return f;
}

/* Define a flag, but keep the flag at its current value if it is already
 * defined if `(flags&FF_KEEP)`.  This may cause problems if the
 * existing value is not compatible with the defined type.
 * Returns:
 *
 *   - `true` if the value can be kept.  May implicitly convert the
 *     value, e.g., `on` becomes `true` if the type is `bool`.
 *   - `false` if `(flags&FF_KEEP)` is false or the value cannot be
 *     kept.
 *   - `-1` if an error occurs (resource error, signal, ...)
 */

/* True if keep_flag() keeps f as it is and set_oneof() does not
   change it.
*/

static bool
keep_flag_unchanged(const prolog_flag *f, unsigned int flags, const oneof *of)
{ if ( !(flags&FF_KEEP) )
    return false;
  if ( of )
    return ( check_oneof_flag(of, f->value.a, false) &&
	     (!(flags&FF_ISCREATE) || oneof_equal(f->oneof, of)) );
  return (flags&FT_MASK) == (f->flags&FT_MASK);
}

static int /* false, true or -1 for exception */
keep_flag(atom_t k, prolog_flag *f, unsigned int flags, oneof *of, term_t value)
{ if ( (flags&FF_KEEP) )
  { if ( of )
    { if ( check_oneof_flag(of, f->value.a, false) )
	return true;
    } else if ( (flags&FT_MASK) == (f->flags&FT_MASK) )
    { return true;
    } else
    { int ftype = (f->flags&FT_MASK);
      int rc = -2;			/* not converted */

      lock_shared_value(f);
      switch(flags&FT_MASK)	/* target type */
      { case FT_FROM_VALUE:
	  rc = true;
	  break;
	case FT_ATOM:
	  if ( ftype == FT_BOOL )
	    rc = set_flag_type(f, flags);
	  break;
	case FT_BOOL:
	  if ( ftype == FT_ATOM )
	  { int bv = atom_to_bool(f->value.a);
	    if ( bv >= 0 )
	    { set_flag_type(f, flags);
	      rc = set_flag_atom(f, bv ? ATOM_true : ATOM_false);
	    }
	  }
	  break;
	case FT_FLOAT:
	  if ( ftype == FT_INTEGER )
	  { f->value.f = (double)f->value.i;
	    rc = set_flag_type(f, flags);
	  }
	  break;
	case FT_TERM:
	{ term_t value;

	  if ( (value=PL_new_term_ref()) &&
	       unify_prolog_flag_value(MODULE_user, k, f, value) &&
	       (f->value.t=PL_record(value)) )
	    rc = set_flag_type(f, flags);
	  else
	    rc = -1;
	  break;
	}
	default:
	  break;
      }
      unlock_shared_value(f);
      if ( rc != -2 )
	return rc;
    }

    prolog_flag f2 = *f;
    f2.oneof = of;
    f2.flags = flags;
    term_t type;
    term_t preset;

    if ( !((type = PL_new_term_ref()) &&
	   (preset = PL_new_term_ref()) &&
	   unify_prolog_flag_type(&f2, type) &&
	   unify_prolog_flag_value(MODULE_user, k, f, preset) &&
	   printMessage(ATOM_warning,
			  PL_FUNCTOR_CHARS, "prolog_flag_invalid_preset", 4,
			    PL_ATOM, k,
			    PL_TERM, preset,
			    PL_TERM, type,
			PL_TERM, value) ) )
      return -1;

    clean_prolog_flag(f);
    set_flag_type(f, flags);
    set_oneof(f, of, flags);

    return false;
  }

  return false;
}

#define new_prolog_flag(value, flags) \
	LDFUNC(new_prolog_flag, value, flags)


static prolog_flag *
new_prolog_flag(DECL_LD term_t value, unsigned int flags)
{ atom_t a;
  int64_t i;
  double d;

  prolog_flag *f = allocHeapOrHalt(sizeof(*f));
  f->index = 0;
  f->oneof = NULL;
  f->special = NULL;
  f->pushed = NULL;

  switch( (flags & FT_MASK) )
  { case FT_FROM_VALUE:
    { if ( PL_get_atom(value, &a) )
      { int bv = atom_to_bool(a);

	if ( bv >= 0 )
	{ f->value.a = bv ? ATOM_true : ATOM_false;
	  f->flags = FT_BOOL;
	} else
	{ f->value.a = a;
	  f->flags = FT_ATOM;
	}
	PL_register_atom(f->value.a);
      } else if ( PL_get_int64(value, &i) )
      { f->flags = FT_INTEGER;
	f->value.i = i;
      } else if ( PL_get_float(value, &d) )
      { f->flags = FT_FLOAT;
	f->value.f = d;
      } else
      { f->flags = FT_TERM;
	if ( !PL_is_ground(value) )
	{ PL_error(NULL, 0, NULL, ERR_INSTANTIATION);
	  goto wrong_type;
	}
	if ( !(f->value.t = PL_record(value)) )
	{ freeHeap(f, sizeof(*f));
	  return false;
	}
      }
      break;
    }
    case FT_ATOM:
      if ( !PL_get_atom_ex(value, &f->value.a) )
      { wrong_type:
	freeHeap(f, sizeof(*f));
	return NULL;
      }
      f->flags = FT_ATOM;
      PL_register_atom(f->value.a);
      break;
    case FT_BOOL:
    { bool b;
      if ( !PL_get_stdbool_ex(value, &b) )
	goto wrong_type;
      f->flags = FT_BOOL;
      f->value.a = (b ? ATOM_true : ATOM_false);
      break;
    }
    case FT_INTEGER:
      if ( !PL_get_int64_ex(value, &f->value.i) )
	goto wrong_type;
      f->flags = FT_INTEGER;
      break;
    case FT_FLOAT:
      if ( !PL_get_float_ex(value, &f->value.f) )
	goto wrong_type;
      f->flags = FT_FLOAT;
      break;
    case FT_TERM:
      if ( !PL_is_ground(value) )
      { PL_error(NULL, 0, NULL, ERR_INSTANTIATION);
	goto wrong_type;
      }
      if ( !(f->value.t = PL_record(value)) )
	goto wrong_type;
      f->flags = FT_TERM;
      break;
  }
  f->flags |= (flags&FF_COPY_FLAGS);

  return f;
}

		 /*******************************
		 *	   SPECIAL FLAGS	*
		 *******************************/

/* Some flags are more than the value in their struct.  Their struct
   points at a flag_special that is attached when the struct is created
   (see find_special_flag()):

     - `get`, if not NULL, computes the value.  The value in the struct
       is not used.
     - `set`, if not NULL, validates the new value and realises its
       side effects.  It is called with the value converted to the type
       `type` of the flag in `v`, which it may modify.  It returns
       FLAG_SET_STORE to store `v` in the flag, FLAG_SET_DONE if it
       stored the value itself or `false` on failure.
     - FS_PSEUDO flags keep their value elsewhere.  `set` is called with
       `v` set to NULL and the value is not stored.  These flags are
       never localised.
*/

#define FLAG_SET_STORE	1
#define FLAG_SET_DONE	2

#define FS_PSEUDO	0x1

typedef bool (*flag_getter)(Module m, atom_t k, term_t val);
typedef int  (*flag_setter)(prolog_flag *f, Module m, atom_t k,
			    term_t value, flag_value *v);

typedef struct flag_special
{ atom_t	name;			/* name of the flag */
  int		type;			/* FT_* type `set` expects */
  flag_getter	get;			/* compute the value */
  flag_setter	set;			/* validate and act on a new value */
  unsigned int	flags;			/* FS_* */
} flag_special;

#define SETRC(g) ((g) ? FLAG_SET_STORE : false)
#define BOOLV(v) ((v)->a == ATOM_true)

		 /* Getters */

static bool
fget_character_escapes(Module m, atom_t k, term_t val)
{ return PL_unify_bool(val, ison(m, M_CHARESCAPE));
}

static bool
fget_var_prefix(Module m, atom_t k, term_t val)
{ return PL_unify_atom(val, m->var_prefix ? codeToAtom(m->var_prefix)
					   : ATOM_false);
}

static bool
fget_double_quotes(Module m, atom_t k, term_t val)
{ atom_t v;

  if ( ison(m, DBLQ_CHARS) )
    v = ATOM_chars;
  else if ( ison(m, DBLQ_ATOM) )
    v = ATOM_atom;
  else if ( ison(m, DBLQ_STRING) )
    v = ATOM_string;
  else
    v = ATOM_codes;

  return PL_unify_atom(val, v);
}

static bool
fget_back_quotes(Module m, atom_t k, term_t val)
{ atom_t v;

  if ( ison(m, BQ_STRING) )
    v = ATOM_string;
  else if ( ison(m, BQ_CODES) )
    v = ATOM_codes;
  else if ( ison(m, BQ_CHARS) )
    v = ATOM_chars;
  else
    v = ATOM_symbol_char;

  return PL_unify_atom(val, v);
}

static bool
fget_rational_syntax(Module m, atom_t k, term_t val)
{ atom_t v;

  switch(m->flags&RAT_MASK)
  { case RAT_NATURAL: v = ATOM_natural;       break;
    case RAT_COMPAT:  v = ATOM_compatibility; break;
    default:	      v = 0; assert(0);
  }

  return PL_unify_atom(val, v);
}

static bool
fget_var_tag(Module m, atom_t k, term_t val)
{ return PL_unify_atom(val, getVarTagFlag(m->flags));
}

static bool
fget_unknown(Module m, atom_t k, term_t val)
{ atom_t v;

  switch ( getUnknownModule(m) )
  { case UNKNOWN_ERROR:
      v = ATOM_error;
      break;
    case UNKNOWN_WARNING:
      v = ATOM_warning;
      break;
    case UNKNOWN_FAIL:
      v = ATOM_fail;
      break;
    default:
      assert(0);
      return false;
  }

  return PL_unify_atom(val, v);
}

#ifdef O_PLMT
static bool
fget_system_thread_id(Module m, atom_t k, term_t val)
{ return PL_unify_integer(val, system_thread_id(NULL));
}
#endif

static bool
fget_debug(Module m, atom_t k, term_t val)
{ GET_LD
  return PL_unify_bool_ex(val, debugstatus.debugging);
}

static bool
fget_debugger_show_context(Module m, atom_t k, term_t val)
{ GET_LD
  return PL_unify_bool_ex(val, debugstatus.showContext);
}

static bool
fget_break_level(Module m, atom_t k, term_t val)
{ int bl = currentBreakLevel();

  if ( bl >= 0 )
    return PL_unify_integer(val, bl);
  return false;
}

static bool
fget_access_level(Module m, atom_t k, term_t val)
{ return PL_unify_atom(val, accessLevel());
}

static bool
fget_stack_limit(Module m, atom_t k, term_t val)
{ GET_LD
  return PL_unify_int64(val, LD->stacks.limit);
}

		 /* Setters for booleans */

static int
fset_character_escapes(prolog_flag *f, Module m, atom_t k,
		      term_t value, flag_value *v)
{ if ( BOOLV(v) )
    set(m, M_CHARESCAPE);
  else
    clear(m, M_CHARESCAPE);

  return FLAG_SET_STORE;
}

static int
fset_debug(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v)
{ if ( BOOLV(v) )
    return SETRC(debugmode(NULL, true, NULL, DBG_ALL));
  else
    return SETRC(tracemode(false, NULL) &&
		 debugmode(NULL, false, NULL, 0));
}

static int
fset_debugger_show_context(prolog_flag *f, Module m, atom_t k,
			  term_t value, flag_value *v)
{ GET_LD
  debugstatus.showContext = BOOLV(v);
  return FLAG_SET_STORE;
}

#ifdef O_PLMT
static int
fset_threads(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v)
{ bool val = BOOLV(v);

  if ( val != !!GD->thread.enabled )
    return SETRC(enableThreads(val));
  return FLAG_SET_STORE;
}
#endif

static int
fset_tty_control(prolog_flag *f, Module m, atom_t k,
		term_t value, flag_value *v)
{ bool val = BOOLV(v);

  if ( val != (f->value.a == ATOM_true) )
  { if ( !val && ttymodified )
    { PopTty(Sinput, &ttytab, false);
    } else if ( val )
    { setPrologFlagMask(PLFLAG_TTY_CONTROL);
      PushTty(Sinput, &ttytab, TTY_SAVE);
    }
  }

  return FLAG_SET_STORE;
}

static int
fset_debug_on_interrupt(prolog_flag *f, Module m, atom_t k,
		       term_t value, flag_value *v)
{ return SETRC(enable_debug_on_interrupt(BOOLV(v)));
}

static int
fset_protect_static_code(prolog_flag *f, Module m, atom_t k,
			term_t value, flag_value *v)
{ if ( !BOOLV(v) && f->value.a == ATOM_true )
  { GET_LD
    term_t ex;

    if ( (ex = PL_new_term_ref()) &&
	 PL_put_atom(ex, ATOM_protect_static_code) )
      return PL_permission_error("set", "prolog_flag", ex);
    return false;
  }

  return FLAG_SET_STORE;
}

		 /* Setters for atoms */

static int
fset_double_quotes(prolog_flag *f, Module m, atom_t k,
		  term_t value, flag_value *v)
{ return SETRC(setDoubleQuotes(v->a, &m->flags));
}

static int
fset_back_quotes(prolog_flag *f, Module m, atom_t k,
		term_t value, flag_value *v)
{ return SETRC(setBackQuotes(v->a, &m->flags));
}

static int
fset_rational_syntax(prolog_flag *f, Module m, atom_t k,
		    term_t value, flag_value *v)
{ return SETRC(setRationalSyntax(v->a, &m->flags));
}

static int
fset_var_tag(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v)
{ return SETRC(setVarTagFlag(v->a, &m->flags));
}

static int
fset_var_prefix(prolog_flag *f, Module m, atom_t k,
	       term_t value, flag_value *v)
{ return SETRC(setVarPrefix(value, &v->a, m));
}

static int
fset_unknown(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v)
{ return SETRC(setUnknown(value, v->a, m));
}

static int
fset_unknown_option(prolog_flag *f, Module m, atom_t k,
		   term_t value, flag_value *v)
{ return SETRC(setUnknownOption(value, v->a));
}

static int
fset_on_error(prolog_flag *f, Module m, atom_t k,
	     term_t value, flag_value *v)
{ return SETRC(checkOnError(value, v->a, k));
}

#define ATOM_SETTER(name, func) \
	static int \
	name(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v) \
	{ return SETRC(func(v->a)); \
	}

ATOM_SETTER(fset_write_attributes,	  setWriteAttributes)
ATOM_SETTER(fset_occurs_check,		  setOccursCheck)
ATOM_SETTER(fset_incomparable,		  setIncomparable)
ATOM_SETTER(fset_ill_typed,		  setIllTyped)
ATOM_SETTER(fset_gc_code,		  setGCCode)
ATOM_SETTER(fset_qlf_verify,		  setQlfVerify)
ATOM_SETTER(fset_access_level,		  setAccessLevelFromAtom)
ATOM_SETTER(fset_encoding,		  setEncoding)
ATOM_SETTER(fset_unicode_atoms,		  setUnicodeAtoms)
ATOM_SETTER(fset_stream_type_check,	  setStreamTypeCheck)
ATOM_SETTER(fset_file_name_case_handling, setFileNameCaseHandling)
ATOM_SETTER(fset_autoload,		  setAutoload)
ATOM_SETTER(fset_table_monotonic,	  setMonotonicMode)

static int
fset_theme(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v)
{ return setTheme(f, v->a) ? FLAG_SET_DONE : false;
}

#if O_XOS
static int
fset_win_file_access_check_flag(prolog_flag *f, Module m, atom_t k,
			       term_t value, flag_value *v)
{ return SETRC(set_win_file_access_check(value));
}
#endif

		 /* Setters for integers */

/* Get v as size_t, raising a range error if this is not possible */
static bool
size_flag(term_t value, flag_value *v, size_t *sz)
{ if ( v->i < 0 || (uint64_t)v->i > SIZE_MAX )
    return (int_range_error(value, ATOM_size_t, true),false);
  *sz = (size_t)v->i;
  return true;
}

#ifdef O_ATOMGC
static int
fset_agc_margin(prolog_flag *f, Module m, atom_t k,
	       term_t value, flag_value *v)
{ size_t sz;

  if ( !size_flag(value, v, &sz) )
    return false;
  GD->atoms.margin = sz;
  return FLAG_SET_STORE;
}
#endif

static int
fset_table_space(prolog_flag *f, Module m, atom_t k,
		term_t value, flag_value *v)
{ GET_LD
  size_t sz;

  if ( !size_flag(value, v, &sz) )
    return false;
  if ( !LD->tabling.node_pool )
    LD->tabling.node_pool = new_alloc_pool("private_table_space", sz);
  else
    LD->tabling.node_pool->limit = sz;
  return FLAG_SET_STORE;
}

#ifdef O_PLMT
static int
fset_shared_table_space(prolog_flag *f, Module m, atom_t k,
		       term_t value, flag_value *v)
{ size_t sz;

  if ( !size_flag(value, v, &sz) )
    return false;
  if ( !GD->tabling.node_pool )
  { alloc_pool *pool = new_alloc_pool("shared_table_space", sz);
    if ( pool && !COMPARE_AND_SWAP_PTR(&GD->tabling.node_pool, NULL, pool) )
      free_alloc_pool(pool);
  } else
    GD->tabling.node_pool->limit = sz;
  return FLAG_SET_STORE;
}

static int
fset_table_update_log_size(prolog_flag *f, Module m, atom_t k,
			  term_t value, flag_value *v)
{ if ( v->i < 1 || (uint64_t)v->i > SIZE_MAX/sizeof(tbl_update) )
    return int_range_error(value, ATOM_size_t, true);
  return SETRC(tbl_set_update_log_size((size_t)v->i));
}
#endif

static int
fset_table_compile_threshold(prolog_flag *f, Module m, atom_t k,
			    term_t value, flag_value *v)
{ GET_LD
  return SETRC(size_flag(value, v, &LD->table_flags.compile_threshold));
}

static int
fset_fact_table_threshold(prolog_flag *f, Module m, atom_t k,
			  term_t value, flag_value *v)
{ return SETRC(size_flag(value, v, &GD->facts.threshold));
}

static int
fset_dynamic_fact_table_threshold(prolog_flag *f, Module m, atom_t k,
				  term_t value, flag_value *v)
{ return SETRC(size_flag(value, v, &GD->facts.dynamic_threshold));
}

static int
fset_fact_table_merge_threshold(prolog_flag *f, Module m, atom_t k,
				term_t value, flag_value *v)
{ return SETRC(size_flag(value, v, &GD->facts.merge_threshold));
}

static int
fset_qlf_map_threshold(prolog_flag *f, Module m, atom_t k,
		       term_t value, flag_value *v)
{ return SETRC(size_flag(value, v, &GD->qlf.map_threshold));
}

static int
fset_table_drop_intermediate(prolog_flag *f, Module m, atom_t k,
			    term_t value, flag_value *v)
{ GET_LD
  return SETRC(size_flag(value, v, &LD->table_flags.drop_intermediate));
}

static int
fset_stack_limit(prolog_flag *f, Module m, atom_t k,
		term_t value, flag_value *v)
{ size_t sz;

  return SETRC(size_flag(value, v, &sz) && set_stack_limit(sz));
}

static int
fset_string_stack_tripwire(prolog_flag *f, Module m, atom_t k,
			  term_t value, flag_value *v)
{ GET_LD

  if ( v->i < 0 || v->i > UINT_MAX )
    return int_range_error(value, ATOM_uint, true);
  LD->fli.string_buffers.tripwire = (unsigned int)v->i;
  return FLAG_SET_STORE;
}

static int
fset_heartbeat(prolog_flag *f, Module m, atom_t k,
	      term_t value, flag_value *v)
{ GET_LD

  if ( v->i < 0 )
    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
		    ATOM_not_less_than_zero, value);
  LD->yield.frequency = v->i;
  LD->yield.heartbeat_at = LD->statistics.inferences + v->i;
  LD->yield.next_at = 0;		/* recompute at the next exit */
  return FLAG_SET_STORE;
}

		 /* Pseudo flags: families stored elsewhere */

static bool
fget_restraint_flag(Module m, atom_t k, term_t val)
{ GET_LD
  return tbl_get_restraint_flag(val, k) == true;
}

static int
fset_restraint_flag(prolog_flag *f, Module m, atom_t k,
		   term_t value, flag_value *v)
{ GET_LD
  return SETRC(tbl_set_restraint_flag(value, k));
}

static bool
fget_arith_flag_value(Module m, atom_t k, term_t val)
{ GET_LD
  return get_arith_flag(val, k) == true;
}

static int
fset_arith_flag_value(prolog_flag *f, Module m, atom_t k,
		     term_t value, flag_value *v)
{ GET_LD
  return SETRC(set_arith_flag(value, k));
}

static bool
fget_ci_flag(Module m, atom_t k, term_t val)
{ GET_LD
  return ci_get_flag(val, k);
}

static int
fset_ci_flag(prolog_flag *f, Module m, atom_t k, term_t value, flag_value *v)
{ GET_LD
  return SETRC(ci_set_flag(value, k));
}

static const flag_special restraint_flag =
{ 0, 0, fget_restraint_flag,   fset_restraint_flag,   FS_PSEUDO };
static const flag_special arith_flag =
{ 0, 0, fget_arith_flag_value, fset_arith_flag_value, FS_PSEUDO };
static const flag_special ci_flag_special =
{ 0, 0, fget_ci_flag,	      fset_ci_flag,	    FS_PSEUDO };

#define GET(n, t)    { ATOM_ ## n, t, fget_ ## n, NULL }
#define SET(n, t)    { ATOM_ ## n, t, NULL, fset_ ## n }
#define GETSET(n, t) { ATOM_ ## n, t, fget_ ## n, fset_ ## n }

static const flag_special special_flags[] =
{ GETSET(character_escapes,	  FT_BOOL),
  GETSET(debug,			  FT_BOOL),
  GETSET(debugger_show_context,	  FT_BOOL),
#ifdef O_PLMT
  SET(threads,			  FT_BOOL),
  GET(system_thread_id,		  FT_INTEGER),
#endif
  SET(tty_control,		  FT_BOOL),
  SET(debug_on_interrupt,	  FT_BOOL),
  SET(protect_static_code,	  FT_BOOL),
  GETSET(double_quotes,		  FT_ATOM),
  GETSET(back_quotes,		  FT_ATOM),
  GETSET(rational_syntax,	  FT_ATOM),
  GETSET(var_tag,		  FT_ATOM),
  GETSET(var_prefix,		  FT_ATOM),
  GETSET(unknown,		  FT_ATOM),
  SET(unknown_option,		  FT_ATOM),
  { ATOM_on_error,   FT_ATOM, NULL, fset_on_error },
  { ATOM_on_warning, FT_ATOM, NULL, fset_on_error },
  SET(write_attributes,		  FT_ATOM),
  SET(occurs_check,		  FT_ATOM),
  SET(incomparable,		  FT_ATOM),
  SET(ill_typed,		  FT_ATOM),
  SET(gc_code,			  FT_ATOM),
  GETSET(access_level,		  FT_ATOM),
  SET(encoding,			  FT_ATOM),
  SET(unicode_atoms,		  FT_ATOM),
  SET(stream_type_check,	  FT_ATOM),
  SET(file_name_case_handling,	  FT_ATOM),
  SET(autoload,			  FT_ATOM),
  SET(table_monotonic,		  FT_ATOM),
  SET(theme,			  FT_ATOM),
#if O_XOS
  { ATOM_win_file_access_check, FT_ATOM, NULL,
    fset_win_file_access_check_flag },
#endif
  GET(break_level,		  FT_INTEGER),
#ifdef O_ATOMGC
  SET(agc_margin,		  FT_INTEGER),
#endif
  SET(table_space,		  FT_INTEGER),
#ifdef O_PLMT
  SET(shared_table_space,	  FT_INTEGER),
  SET(table_update_log_size,	  FT_INTEGER),
#endif
  SET(table_compile_threshold,	  FT_INTEGER),
  SET(fact_table_threshold,	  FT_INTEGER),
  SET(dynamic_fact_table_threshold, FT_INTEGER),
  SET(fact_table_merge_threshold, FT_INTEGER),
  SET(qlf_map_threshold,	  FT_INTEGER),
  SET(qlf_verify,		  FT_ATOM),
  SET(table_drop_intermediate,	  FT_INTEGER),
  GETSET(stack_limit,		  FT_INTEGER),
  SET(string_stack_tripwire,	  FT_INTEGER),
  SET(heartbeat,		  FT_INTEGER),
  { 0 }
};

#undef GET
#undef SET
#undef GETSET

/* Find the special handling for the flag named `k`, NULL if there is
   none.  Called when the struct for a flag is created.
*/

static const flag_special *
find_special_flag(atom_t k)
{ for(const flag_special *s = special_flags; s->name; s++)
  { if ( s->name == k )
      return s;
  }

  if ( tbl_is_restraint_flag(k) )
    return &restraint_flag;
  if ( is_arith_flag(k) )
    return &arith_flag;
  if ( ci_is_flag(k) )
    return &ci_flag_special;

  return NULL;
}

/* Run the setter of f, if any, for the new value v */

static inline int
run_flag_setter(prolog_flag *f, Module m, atom_t k,
		term_t value, flag_value *v)
{ const flag_special *s = f->special;

  if ( s && s->set && s->type == (int)(f->flags&FT_MASK) )
    return (*s->set)(f, m, k, value, v);

  return FLAG_SET_STORE;
}

#define set_flag_value(f, m, k, value) \
	LDFUNC(set_flag_value, f, m, k, value)

static bool
set_flag_value(DECL_LD prolog_flag *f, Module m, atom_t k, term_t value)
{ flag_value v;
  int rc;

  switch(f->flags & FT_MASK)
  { case FT_BOOL:
    { bool val;

      if ( !PL_get_stdbool_ex(value, &val) )
	return false;
      v.a = (val ? ATOM_true : ATOM_false);
      if ( (rc=run_flag_setter(f, m, k, value, &v)) != FLAG_SET_STORE )
	return rc;

      if ( f->index )
      { if ( val )
	  setPrologFlagMask(f->index);
	else
	  clearPrologFlagMask(f->index);
      }
      lock_shared_value(f);
      f->value.a = v.a;
      unlock_shared_value(f);

      break;
    }
    case FT_ATOM:
    { if ( !PL_get_atom_ex(value, &v.a) )
	return false;

      if ( !check_oneof_flag(f->oneof, v.a, true) )
	return false;
      if ( (rc=run_flag_setter(f, m, k, value, &v)) != FLAG_SET_STORE )
	return rc;

      lock_shared_value(f);
      if ( f->value.a != v.a )
      { PL_unregister_atom(f->value.a);
	f->value.a = v.a;
	PL_register_atom(v.a);
      }
      unlock_shared_value(f);
      break;
    }
    case FT_INTEGER:
    { if ( !PL_get_int64_ex(value, &v.i) )
	return false;
      if ( (rc=run_flag_setter(f, m, k, value, &v)) != FLAG_SET_STORE )
	return rc;

      lock_shared_value(f);
      f->value.i = v.i;
      unlock_shared_value(f);
      break;
    }
    case FT_FLOAT:
    { double d;

      if ( !PL_get_float_ex(value, &d) )
	return false;
      lock_shared_value(f);
      f->value.f = d;
      unlock_shared_value(f);
      break;
    }
    case FT_TERM:
    { record_t r = PL_record(value);

      lock_shared_value(f);
      if ( f->value.t )
	PL_erase(f->value.t);
      f->value.t = r;
      unlock_shared_value(f);
      break;
    }
    default:
      assert(0);
  }

  return true;
}

		 /*******************************
		 *	  THREAD SAFETY		*
		 *******************************/

/* Threads read flags without locking.  Writers hold L_PLFLAG.  This is
   safe because, once a second thread was created, a flag struct that
   other threads may read is not modified, except for

     - The value of FF_SHARED flags, which readers and writers access
       under GD->prolog_flag.shared_mutex (see lock_shared_value()).
     - Bits that are only set, using ATOMIC_OR(), such as FF_ACCESSED.

   Other updates of a global flag modify a private copy that replaces
   the flag in the global table (publish_global_flag()).  Threads may
   still be using the old struct, so we do not free it.  Local flags
   are only accessed by their thread, except for copying them into a
   new thread, which is done under L_PLFLAG.
*/

#ifdef O_PLMT
typedef struct retired_flag
{ prolog_flag	      *flag;
  struct retired_flag *next;
} retired_flag;

#define must_copy_global_flag(f) \
	( GD->statistics.threads_created > 1 && isoff(f, FF_SHARED) )

static void
retire_flag(prolog_flag *f)
{ retired_flag *r = allocHeapOrHalt(sizeof(*r));

  r->flag = f;
  do
  { r->next = GD->prolog_flag.retired;
  } while( !COMPARE_AND_SWAP_PTR(&GD->prolog_flag.retired, r->next, r) );
}

/* Make f, a modified copy of a global flag, the global flag `k`.  Most
   callers hold L_PLFLAG, but not all (see set_prolog_flag_ptr()) and
   L_PLFLAG is not recursive.  The shared value mutex makes sure we
   retire every struct exactly once.
*/

static void
publish_global_flag(atom_t k, prolog_flag *f)
{ GET_LD
  prolog_flag *old;

  simpleMutexLock(&GD->prolog_flag.shared_mutex);
  old = lookupHTableWP(GD->prolog_flag.table, k);
  updateHTableWP(GD->prolog_flag.table, k, f);
  FLAG_CACHE_INVALIDATE();
  simpleMutexUnlock(&GD->prolog_flag.shared_mutex);

  if ( old && old != f )
    retire_flag(old);
}

static void
free_retired_flags(void)
{ retired_flag *r, *next;

  for(r = GD->prolog_flag.retired; r; r = next)
  { next = r->next;
    freePrologFlag(r->flag);
    freeHeap(r, sizeof(*r));
  }
  GD->prolog_flag.retired = NULL;
}
#else
#define must_copy_global_flag(f) false
#endif

#ifdef O_PLMT
#define register_local_flag(k, f) \
	LDFUNC(register_local_flag, k, f)

static void
register_local_flag(DECL_LD atom_t k, prolog_flag *f)
{ set(f, FF_ISLOCAL);

  if ( !LD->prolog_flag.table )
  { LD->prolog_flag.table = newHTableWP(4);

    LD->prolog_flag.table->copy_symbol = copySymbolPrologFlagTable;
    LD->prolog_flag.table->free_symbol = freeSymbolPrologFlagTable;
  }

  addNewHTableWP(LD->prolog_flag.table, k, f);
  FLAG_CACHE_INVALIDATE();
}
#endif

#define check_flag_write_access(f, k, flags) \
	LDFUNC(check_flag_write_access, f, k, flags)

static bool
check_flag_write_access(DECL_LD prolog_flag *f, atom_t k, unsigned int flags)
{ if ( (f->flags&FF_READONLY) && !(flags&FF_FORCE) )
  { term_t key;

    return ( (key = PL_new_term_ref()) &&
	     PL_put_atom(key, k) &&
	     PL_error(NULL, 0, NULL, ERR_PERMISSION,
		      ATOM_modify, ATOM_flag, key) );
  }

  return true;
}

#define check_create_flag(k, flags) \
	LDFUNC(check_create_flag, k, flags)

static bool
check_create_flag(DECL_LD atom_t k, unsigned int flags)
{ atom_t how;

  if ( !(flags & FF_NOCREATE) )
    return true;

  if ( PL_current_prolog_flag(ATOM_user_flags, PL_ATOM, &how) )
  { if ( how == ATOM_error )
    { term_t key;

      return ( (key = PL_new_term_ref()) &&
	       PL_put_atom(key, k) &&
	       PL_error(NULL, 0, NULL, ERR_EXISTENCE,
			ATOM_prolog_flag, key) );
    } else if ( how == ATOM_warning )
    { if ( !printMessage(ATOM_warning,
			 PL_FUNCTOR_CHARS, "implicit_create_flag", 1,
			   PL_ATOM, k) )
	return false;			/* may not ignore printMessage() */
    }
  }

  return true;
}


#define set_prolog_flag_unlocked(m, k, value, flags, of) \
	LDFUNC(set_prolog_flag_unlocked, m, k, value, flags, of)

static prolog_flag *
set_prolog_flag_unlocked(DECL_LD Module m, atom_t k, term_t value,
			 unsigned int flags, oneof *of)
{ prolog_flag *f;
#ifdef O_PLMT
  bool copied = false;			/* f is a copy of the global flag */
#endif
  bool ok = true;
					/* set existing Prolog flag */
#ifdef O_PLMT
  if ( LD->prolog_flag.table &&
       !(flags & FF_GLOBAL) &&
       (f = lookupHTableWP(LD->prolog_flag.table, k)) )
  { int rc;
    accessed_prolog_flag(f, k);
    if ( !check_flag_write_access(f, k, flags) )
      return NULL;
    DEBUG(MSG_PROLOG_FLAG,
	  Sdprintf("[%d] found flag locally: %s\n",
		   PL_thread_self(), PL_atom_chars(k)));
    if ( (rc=keep_flag(k, f, flags, of, value)) == true )
      return f;
    if ( rc == -1 )
      return NULL;
  } else
#endif
    if ( (f = lookupHTableWP(GD->prolog_flag.table, k)) )
  { int rc;
    accessed_prolog_flag(f, k);
    if ( !check_flag_write_access(f, k, flags) )
      return NULL;

    DEBUG(MSG_PROLOG_FLAG,
	  Sdprintf("[%d] found flag globally: %s\n",
		   PL_thread_self(), PL_atom_chars(k)));
    if ( f->special && (f->special->flags&FS_PSEUDO) )
    { if ( (flags&FF_KEEP) )
	return f;
      return (*f->special->set)(f, m, k, value, NULL) ? PSEUDO_FLAG : NULL;
    }
    if ( keep_flag_unchanged(f, flags, of) )
      return f;

#ifdef O_PLMT
    if ( must_copy_global_flag(f) )	/* see THREAD SAFETY */
    { f = copy_prolog_flag(f);
      if ( (flags&FF_GLOBAL) )
      { copied = true;
      } else
      { register_local_flag(k, f);
	PL_register_atom(k);
	DEBUG(MSG_PROLOG_FLAG,
	      Sdprintf("[%d] localised Prolog flag %s\n",
		       PL_thread_self(), PL_atom_chars(k)));
      }
    }
#endif

    if ( (rc=keep_flag(k, f, flags, of, value)) == true )
      goto out;
    if ( rc == -1 )
    { ok = false;
      goto out;
    }

    if ( (flags&FF_ISCREATE) && (flags&FF_SHARED) && !f->index )
      set(f, FF_SHARED);		/* f is private or no threads */
  } else if ( check_create_flag(k, flags) )	/* define new Prolog flag */
  { PL_register_atom(k);
    prolog_flag *f = new_prolog_flag(value, flags);
    if ( f == NULL )
      return NULL;
    f->special = find_special_flag(k);

#if O_PLMT
    if ( (flags&FF_LOCAL) )
      register_local_flag(k, f);
    else
#endif
      addNewHTableWP(GD->prolog_flag.table, k, f);
    FLAG_CACHE_INVALIDATE();

    return f;
  }

  ok = set_flag_value(f, m, k, value);

out:
#ifdef O_PLMT
  if ( copied )
  { if ( ok )
    { set_oneof(f, of, flags);
      publish_global_flag(k, f);
    } else
    { freePrologFlag(f);
    }
  }
#endif

  return ok ? f : NULL;
}

#define set_prolog_flag_ptr(key, value, flags, of) \
	LDFUNC(set_prolog_flag_ptr, key, value, flags, of)

static prolog_flag *
set_prolog_flag_ptr(DECL_LD term_t key, term_t value,
		    unsigned int flags, oneof *of)
{ atom_t k;
  Module m = MODULE_parse;
  prolog_flag *f;

  if ( !PL_strip_module(key, &m, key) ||
       !PL_get_atom_ex(key, &k) )
    return false;

  if ( k == ATOM_autoload && !propagateAutoload(value) )
    return false;
  if ( k == ATOM_threads || k == ATOM_unicode_atoms || k == ATOM_theme )
    return set_prolog_flag_unlocked(m, k, value, flags, of);

  PL_LOCK(L_PLFLAG);
  f = set_prolog_flag_unlocked(m, k, value, flags, of);
  set_oneof(f, of, flags);
  if ( (flags & FF_GLOBAL) )
  { prolog_flag *lf = lookupFlag(LD, k, FF_LOCAL);
    if ( lf )
    { unsigned lflags = flags & ~FF_GLOBAL;
      set_prolog_flag_unlocked(m, k, value, lflags, of);
    }
  }
  PL_UNLOCK(L_PLFLAG);

  return f;
}

bool
set_prolog_flag(DECL_LD term_t key, term_t value, unsigned int flags)
{ return set_prolog_flag_ptr(key, value, flags, NULL) != NULL;
}

/** set_prolog_flag(+Key, +Value) is det.
*/

static
PRED_IMPL("set_prolog_flag", 2, set_prolog_flag, PL_FA_ISO)
{ PRED_LD

  return set_prolog_flag(A1, A2, FF_NOCREATE|FT_FROM_VALUE);
}


/** create_prolog_flag(+Key, +Value, +Options) is det.
*/

static const PL_option_t prolog_flag_options[] =
{ { ATOM_type,              OPT_TERM },
  { ATOM_access,            OPT_ATOM },
  { ATOM_keep,              OPT_BOOL },
  { ATOM_warn_not_accessed, OPT_BOOL },
  { ATOM_local,		    OPT_BOOL },
  { ATOM_shared,	    OPT_BOOL },
  { NULL_ATOM,              0 }
};

static
PRED_IMPL("create_prolog_flag", 3, create_prolog_flag, PL_FA_ISO)
{ PRED_LD
  unsigned int flags = FF_ISCREATE|FF_GLOBAL;
  term_t type = 0;
  atom_t access = ATOM_read_write;
  int keep = false;
  int warn_not_accessed = false;
  int local = false;
  int shared = false;
  oneof *of = NULL;
  atom_t a;

  if ( !PL_scan_options(A3, 0, "prolog_flag_option", prolog_flag_options,
			&type, &access, &keep, &warn_not_accessed,
			&local, &shared) )
    return false;

  if ( type == 0 )
  { flags |= FT_FROM_VALUE;
  } else if ( PL_get_atom(type, &a) )
  { if ( a == ATOM_boolean )
      flags |= FT_BOOL;
    else if ( a == ATOM_integer )
      flags |= FT_INTEGER;
    else if ( a == ATOM_float )
      flags |= FT_FLOAT;
    else if ( a == ATOM_atom )
      flags |= FT_ATOM;
    else if ( a == ATOM_term )
      flags |= FT_TERM;
    else
      return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_prolog_flag_type, type);
  } else if ( PL_is_functor(type, FUNCTOR_oneof1) )
  { _PL_get_arg(1, type, type);
    if ( !(of=create_oneof(type)) )
      return false;
    flags |= FT_ATOM;
  } else
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_prolog_flag_type, type);

  if ( access == ATOM_read_only )
  { flags |= FF_READONLY;
  } else if ( access != ATOM_read_write )
  { term_t a = PL_new_term_ref();
    PL_put_atom(a, access);
    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_prolog_flag_access, a);
  }

  if ( keep )
    flags |= FF_KEEP;
  if ( warn_not_accessed )
    flags |= FF_WARN_NOT_ACCESSED;
  if ( local && shared )
    return PL_error(NULL, 0, "local(true) conflicts with shared(true)",
		    ERR_DOMAIN, ATOM_prolog_flag_option, A3);
  if ( local )
  { flags &= ~FF_GLOBAL;
    flags |= FF_LOCAL;
  }
  if ( shared )
    flags |= FF_SHARED;

  prolog_flag *f = set_prolog_flag_ptr(A1, A2, flags, of);
  if ( of && --of->references == 0 )
    free_oneof(of);

  return f != NULL;
}


		 /*******************************
		 *	  PUSH / POP FLAGS	*
		 *******************************/

/** push_prolog_flag(+Flag, +Value) is det.

Save the current thread-local value of Flag (or that it does not exist)
and set it to Value.  Nestable.  See pop_prolog_flag/1.
*/

/** pop_prolog_flag(+Flag) is det.

Restore the last state saved by push_prolog_flag/2.  If Flag was absent
at the matching push, it is removed again.  Raises existence_error if
no matching push exists on the current thread.
*/

#define put_saved_flag_value(val, saved) \
	LDFUNC(put_saved_flag_value, val, saved)

static bool
put_saved_flag_value(DECL_LD term_t val, const prolog_flag *saved)
{ switch(saved->flags & FT_MASK)
  { case FT_BOOL:
    case FT_ATOM:
      return PL_put_atom(val, saved->value.a);
    case FT_INTEGER:
      return PL_put_int64(val, saved->value.i);
    case FT_FLOAT:
      return PL_put_float(val, saved->value.f);
    case FT_TERM:
      return PL_recorded(saved->value.t, val);
  }
  assert(0);
  return false;
}

#define ensure_local_flag(k, f) \
	LDFUNC(ensure_local_flag, k, f)

/* Return a thread-local prolog_flag for `k`.  Unlike the copy-on-write
   set_prolog_flag path, we force a local copy even when only one thread
   exists: otherwise a second thread created *between* push and pop
   would cause an internal set_prolog_flag to COW the flag into LD,
   leaving the pushed chain stranded in the GD entry and making pop
   fail to find it.
*/
static prolog_flag *
ensure_local_flag(DECL_LD atom_t k, prolog_flag *f)
{
#ifdef O_PLMT
  if ( !(f->flags & FF_ISLOCAL) )
  { f = copy_prolog_flag(f);
    register_local_flag(k, f);
    PL_register_atom(k);
  }
#endif
  return f;
}

static
PRED_IMPL("push_prolog_flag", 2, push_prolog_flag, 0)
{ PRED_LD
  atom_t k;
  Module m = MODULE_parse;
  term_t key   = PL_new_term_ref();
  term_t value = A2;

  if ( !PL_strip_module(A1, &m, key) ||
       !PL_get_atom_ex(key, &k) )
    return false;

  PL_LOCK(L_PLFLAG);
  prolog_flag *f = NULL;
#ifdef O_PLMT
  if ( LD->prolog_flag.table )
    f = lookupHTableWP(LD->prolog_flag.table, k);
#endif
  if ( !f )
    f = lookupHTableWP(GD->prolog_flag.table, k);

  bool rc;
  if ( f )
  { if ( !check_flag_write_access(f, k, 0) )
    { PL_UNLOCK(L_PLFLAG);
      return false;
    }
    if ( ison(f, FF_SHARED) )		/* pushing is per thread */
    { PL_UNLOCK(L_PLFLAG);
      term_t key = PL_new_term_ref();
      return ( PL_put_atom(key, k) &&
	       PL_error(NULL, 0, "the flag is shared",
			ERR_PERMISSION, ATOM_push, ATOM_prolog_flag, key) );
    }
    f = ensure_local_flag(k, f);
    prolog_flag *saved = copy_prolog_flag(f);
    rc = set_flag_value(f, m, k, value);
    if ( rc )
    { saved->pushed = f->pushed;
      f->pushed = saved;
    } else
    { clean_prolog_flag(saved);
      freeHeap(saved, sizeof(*saved));
    }
  } else
  { prolog_flag *nf = new_prolog_flag(value, FT_FROM_VALUE);
    if ( nf )
    { nf->special = find_special_flag(k); prolog_flag *absent = allocHeapOrHalt(sizeof(*absent));
      memset(absent, 0, sizeof(*absent));
      absent->flags = FT_INTEGER|FF_PUSH_ABSENT;
      nf->pushed = absent;
#ifdef O_PLMT
      register_local_flag(k, nf);
      PL_register_atom(k);
#else
      addNewHTableWP(GD->prolog_flag.table, k, nf);
      FLAG_CACHE_INVALIDATE();
      PL_register_atom(k);
#endif
      rc = true;
    } else
    { rc = false;
    }
  }
  PL_UNLOCK(L_PLFLAG);

  return rc;
}

static
PRED_IMPL("pop_prolog_flag", 1, pop_prolog_flag, 0)
{ PRED_LD
  atom_t k;
  Module m = MODULE_parse;
  term_t key = PL_new_term_ref();

  if ( !PL_strip_module(A1, &m, key) ||
       !PL_get_atom_ex(key, &k) )
    return false;

  PL_LOCK(L_PLFLAG);
  prolog_flag *f = NULL;
#ifdef O_PLMT
  bool in_local = false;
  if ( LD->prolog_flag.table )
  { f = lookupHTableWP(LD->prolog_flag.table, k);
    in_local = (f != NULL);
  }
#endif
  if ( !f )
    f = lookupHTableWP(GD->prolog_flag.table, k);

  if ( !f || !f->pushed )
  { PL_UNLOCK(L_PLFLAG);
    term_t ex = PL_new_term_ref();
    return ( PL_put_atom(ex, k) &&
	     PL_error(NULL, 0, NULL, ERR_EXISTENCE,
		      ATOM_pushed_flag, ex) );
  }

  prolog_flag *prev = f->pushed;
  bool rc;

  if ( prev->flags & FF_PUSH_ABSENT )
  { f->pushed = NULL;
#ifdef O_PLMT
    if ( in_local )
      deleteHTableWP(LD->prolog_flag.table, k);
    else
#endif
      deleteHTableWP(GD->prolog_flag.table, k);
    FLAG_CACHE_INVALIDATE();		/* before freeing f */
    clean_prolog_flag(f);
    freeHeap(f, sizeof(*f));
    PL_unregister_atom(k);
    freeHeap(prev, sizeof(*prev));
    rc = true;
  } else
  { term_t restore = PL_new_term_ref();
    rc = put_saved_flag_value(restore, prev);
    if ( rc )
    { f->pushed = prev->pushed;
      prev->pushed = NULL;
      rc = set_flag_value(f, m, k, restore);
      clean_prolog_flag(prev);
      freeHeap(prev, sizeof(*prev));
    }
  }
  PL_UNLOCK(L_PLFLAG);

  return rc;
}


bool
PL_current_prolog_flag(atom_t name, int type, void *value)
{ prolog_flag *f;

  if ( (f=lookupFlag(NULL, name, FF_LOCAL|FF_GLOBAL)) )
  { switch(type)
    { case PL_ATOM:
	if ( (f->flags&FT_MASK) == FT_ATOM )
	{ atom_t *vp = value;
	  *vp = f->value.a;
	  return true;
	}
	return false;
      case PL_BOOL:
	if ( (f->flags&FT_MASK) == FT_BOOL )
	{ bool *vp = value;
	  *vp = f->value.a == ATOM_true;
	  return true;
	}
	return false;
      case PL_INTEGER:
	if ( (f->flags&FT_MASK) == FT_INTEGER )
	{ int64_t *vp = value;
	  *vp = f->value.i;
	  return true;
	}
	return false;
      case PL_FLOAT:
	if ( (f->flags&FT_MASK) == FT_FLOAT )
	{ double *vp = value;
	  *vp = f->value.f;
	  return true;
	}
	return false;
      case PL_TERM:
	if ( (f->flags&FT_MASK) == FT_TERM )
	{ term_t *vp = value;
	  term_t t = *vp;

	  return PL_recorded(f->value.t, t);
	}
	return false;
    }
  }

  return false;
}

#define unify_prolog_flag_value(m, key, f, val) \
	LDFUNC(unify_prolog_flag_value, m, key, f, val)

static bool
unify_prolog_flag_value(DECL_LD Module m, atom_t key,
			prolog_flag *f, term_t val)
{ if ( unlikely(f->special && f->special->get) )
    return (*f->special->get)(m, key, val);

  switch(f->flags & FT_MASK)
  { case FT_BOOL:
      if ( f->index )
	return PL_unify_bool_ex(val, truePrologFlag(f->index) != false);
      /*FALLTHROUGH*/
    case FT_ATOM:
      return PL_unify_atom(val, f->value.a);
    case FT_INTEGER:
      return PL_unify_int64(val, f->value.i);
    case FT_FLOAT:
      return PL_unify_float(val, f->value.f);
    case FT_TERM:
    { term_t tmp = PL_new_term_ref();

      if ( PL_recorded(f->value.t, tmp) )
	return PL_unify(val, tmp);
      else
	return raiseStackOverflow(GLOBAL_OVERFLOW);
    }
    default:
      assert(0);
      return false;
  }
}


static bool
unify_prolog_flag_access(prolog_flag *f, term_t access)
{ GET_LD

  if ( f->flags & FF_READONLY )
    return PL_unify_atom(access, ATOM_read);
  else
    return PL_unify_atom(access, ATOM_write);
}


static bool
unify_prolog_flag_type(prolog_flag *f, term_t type)
{ GET_LD
  atom_t a;

  switch(f->flags & FT_MASK)
  { case FT_BOOL:
      a = ATOM_boolean;
      break;
    case FT_ATOM:
      if ( f->oneof )
      { term_t t;

	return ( (t=PL_new_term_ref()) &&
		 put_oneof(t, f->oneof) &&
		 PL_unify(t, type) );
      }
      a = ATOM_atom;
      break;
    case FT_INTEGER:
      a = ATOM_integer;
      break;
    case FT_FLOAT:
      a = ATOM_float;
      break;
    case FT_TERM:
      a = ATOM_term;
      break;
    default:
      assert(0);
      return false;
  }

  return PL_unify_atom(type, a);
}

prolog_flag *
current_prolog_flag(const char *name)
{ if ( GD->atoms.initialised )
  { atom_t k;

    k = PL_new_atom(name);
    prolog_flag *f = lookupFlag(NULL, k, FF_LOCAL|FF_GLOBAL);
    PL_unregister_atom(k);

    return f;
  }

  return NULL;
}

typedef struct
{ TableEnum table_enum;
  atom_t scope;
  int explicit_scope;
  Module module;
} prolog_flag_enum;

/* Unify with the value of a shared flag.  Another thread may set it
 * while we read it, which unregisters the atom or erases the record
 * that holds the old value.  Hence we unify with a copy of the value
 * that we take while holding the mutex for shared values.  We unify
 * outside the mutex because that may need to grow the stacks.
 */

#define unify_shared_prolog_flag(m, k, f, value, access, type) \
	LDFUNC(unify_shared_prolog_flag, m, k, f, value, access, type)

static bool
unify_shared_prolog_flag(DECL_LD Module m, atom_t k, prolog_flag *f,
			 term_t value, term_t access, term_t type)
{ prolog_flag copy = {0};

  lock_shared_value(f);
  copy.flags = (f->flags&FT_MASK);
  copy.value = f->value;
  copy.special = f->special;
  switch(copy.flags)
  { case FT_ATOM:
    case FT_BOOL:
      PL_register_atom(copy.value.a);
      break;
    case FT_TERM:
      copy.value.t = PL_duplicate_record(copy.value.t);
      break;
  }
  unlock_shared_value(f);

  bool rc = ( unify_prolog_flag_value(m, k, &copy, value) &&
	      (!access || unify_prolog_flag_access(f, access)) &&
	      (!type   || unify_prolog_flag_type(f, type)) );

  switch(copy.flags)
  { case FT_ATOM:
    case FT_BOOL:
      PL_unregister_atom(copy.value.a);
      break;
    case FT_TERM:
      lock_shared_value(f);		/* PL_erase() is not thread-safe */
      PL_erase(copy.value.t);
      unlock_shared_value(f);
      break;
  }

  return rc;
}


#define pl_prolog_flag5(key, value, scope, access, type, h) \
	LDFUNC(pl_prolog_flag5, key, value, scope, access, type, h)

static foreign_t
pl_prolog_flag5(DECL_LD term_t key, term_t value,
		term_t scope, term_t access, term_t type,
		control_t h)
{ prolog_flag_enum *e;
  fid_t fid;
  Module module;

  switch( ForeignControl(h) )
  { case FRG_FIRST_CALL:
    { atom_t k;

      module = MODULE_parse;
      if ( !PL_strip_module(key, &module, key) )
	return false;

      if ( PL_get_atom(key, &k) )
      { prolog_flag *f = lookupFlag(NULL, k, FF_LOCAL|FF_GLOBAL);

	if ( f && ison(f, FF_SHARED) )
	  return unify_shared_prolog_flag(module, k, f, value, access, type);
	if ( f )
	{ return ( unify_prolog_flag_value(module, k, f, value) &&
		   (!access || unify_prolog_flag_access(f, access)) &&
		   (!type   || unify_prolog_flag_type(f, type)) );
	}

	fail;
      } else if ( PL_is_variable(key) )
      { e = allocHeapOrHalt(sizeof(*e));

	e->module = module;

	if ( scope && PL_get_atom(scope, &e->scope) )
	{ e->explicit_scope = true;
	  if ( !(e->scope == ATOM_local || e->scope == ATOM_global) )
	  { freeHeap(e, sizeof(*e));
	    return PL_error(NULL, 0, NULL, ERR_DOMAIN,
			    PL_new_atom("scope"), scope);
	  }
	} else
	{ e->explicit_scope = false;

	  if ( LD->prolog_flag.table )
	    e->scope = ATOM_local;
	  else
	    e->scope = ATOM_global;
	}

	if ( e->scope == ATOM_local )
	{ if ( !LD->prolog_flag.table )
	  { freeHeap(e, sizeof(*e));
	    fail;
	  }
	  e->table_enum = newTableEnumWP(LD->prolog_flag.table);
	} else
	  e->table_enum = newTableEnumWP(GD->prolog_flag.table);

	break;
      } else
	return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_atom, key);
    }
    case FRG_REDO:
      e = ForeignContextPtr(h);
      break;
    case FRG_CUTTED:
      e = ForeignContextPtr(h);
      if ( e )
      { freeTableEnum(e->table_enum);
	freeHeap(e, sizeof(*e));
      }
    default:
      succeed;
  }

  fid = PL_open_foreign_frame();
  PL_LOCK(L_PLFLAG);
  for(;;)
  { table_key_t tk;
    table_value_t tv;

    while( advanceTableEnum(e->table_enum, &tk, &tv) )
    { atom_t fn = (atom_t)tk;
      prolog_flag *f = val2ptr(tv);

      if ( e->explicit_scope == false &&
	   e->scope == ATOM_global &&
	   LD->prolog_flag.table &&
	   lookupHTableWP(LD->prolog_flag.table, fn) )
	continue;

      if ( PL_unify_atom(key, fn) &&
	   unify_prolog_flag_value(e->module, fn, f, value) &&
	   (!scope  || PL_unify_atom(scope, e->scope)) &&
	   (!access || unify_prolog_flag_access(f, access)) &&
	   (!type   || unify_prolog_flag_type(f, type)) )
      { PL_UNLOCK(L_PLFLAG);
	ForeignRedoPtr(e);
      }
      if ( exception_term )
      { exception_term = 0;
	setVar(*valTermRef(exception_bin));
      }
      PL_rewind_foreign_frame(fid);
    }

    if ( e->scope == ATOM_local )
    { e->scope = ATOM_global;
      freeTableEnum(e->table_enum);
      e->table_enum = newTableEnumWP(GD->prolog_flag.table);
    } else
      break;
  }
  PL_UNLOCK(L_PLFLAG);

  freeTableEnum(e->table_enum);
  freeHeap(e, sizeof(*e));

  fail;
}

bool
PL_get_prolog_flag(atom_t name, term_t value)
{ GET_LD
  fid_t fid;
  term_t key;
  bool rc;

  if ( (fid=PL_open_foreign_frame()) &&
       (key=PL_new_term_ref()) &&
       PL_put_atom(key, name) )
  { struct foreign_context ctx = {
      .context = 0,
      .control = FRG_FIRST_CALL,
      .engine  = LD
    };

    rc = pl_prolog_flag5(key, value, 0, 0, 0, &ctx);
  } else
    rc = false;

  if ( fid )
    PL_close_foreign_frame(fid);

  return rc;
}

static
PRED_IMPL("$current_prolog_flag", 5, dcurrent_prolog_flag, PL_FA_NONDETERMINISTIC)
{ PRED_LD

  return pl_prolog_flag5(A1, A2, A3, A4, A5, PL__ctx);
}

/* '$current_prolog_flag'(+Key, ?Value) is semidet: current_prolog_flag/2
   for an atom Key.  It is a light predicate (PL_FA_LIGHT): the compiler
   compiles current_prolog_flag/2 calls with an atom as first argument to
   I_CALLLIGHT on this predicate (see pl-comp.c).
*/

static
PRED_IMPL("$current_prolog_flag", 2, dcurrent_prolog_flag, 0)
{ PRED_LD
  atom_t k;
  prolog_flag *f;
  Module module = MODULE_parse;

  if ( !PL_get_atom_ex(A1, &k) )
    return false;
  if ( !(f = lookupFlag(NULL, k, FF_LOCAL|FF_GLOBAL)) )
    return false;
  if ( ison(f, FF_SHARED) )
    return unify_shared_prolog_flag(module, k, f, A2, 0, 0);

  return unify_prolog_flag_value(module, k, f, A2);
}

static
PRED_IMPL("current_prolog_flag", 2, current_prolog_flag, PL_FA_ISO|PL_FA_NONDETERMINISTIC)
{ PRED_LD

  return pl_prolog_flag5(A1, A2, 0, 0, 0, PL__ctx);
}


static void
set_arch(void)
{
#ifdef __APPLE__
#include <sys/sysctl.h>
  uint32_t cputype;
  size_t size = sizeof(cputype);

  if ( strcmp(PLARCH, "fat-darwin") == 0 )
  { setPrologFlag("apple_universal_binary", FT_BOOL|FF_READONLY, true, 0);

    if ( sysctlbyname("hw.cputype", &cputype, &size, NULL, 0) == 0 )
    { switch(cputype&0xff)
      { case 7:
	  setPrologFlag("arch", FT_ATOM|FF_READONLY, "x86_64-darwin");
	  return;
	case 12:
	  setPrologFlag("arch", FT_ATOM|FF_READONLY, "arm64-darwin");
	  return;
	default:
	  Sdprintf("sysctlbyname() cputype = %d (unknown)\n", (int)cputype);
      }
    }
  }
#endif

  setPrologFlag("arch", FT_ATOM|FF_READONLY, PLARCH);
}

static void
set_libswipl(void)
{
#ifdef __WINDOWS__
  { char buf[PATH_MAX];
    char *s;
    if ( (s=findModulePath("libswipl.dll", buf, sizeof(buf))) )
    { setPrologFlag("libswipl", FT_ATOM|FF_READONLY, s);
      return;
    }
  }
#endif

#if defined(HAVE_DLADDR) && !defined(O_STATIC_EXTENSIONS)
  Dl_info info;

  if ( dladdr((void*)(intptr_t)PL_initialise, &info) && info.dli_fname )
  { setPrologFlag("libswipl", FT_ATOM|FF_READONLY, info.dli_fname);
    return;
  }
#endif

#ifdef LIBPL_PATH
  setPrologFlag("libswipl", FT_ATOM, LIBPL_PATH);
#endif
}

		 /*******************************
		 *	INITIALISE FEATURES	*
		 *******************************/

#ifndef SO_EXT
#define SO_EXT "so"
#endif
#ifndef SO_PATH
#define SO_PATH "LD_LIBRARY_PATH"
#endif
#ifndef C_LIBPLSO
#define C_LIBPLSO ""
#endif

#ifdef __WINDOWS__
#include "../pl-nt.h"
#endif

static void
initPrologFlagTable(void)
{ if ( !GD->prolog_flag.table )
  { initPrologThreads();	/* may be called before PL_initialise() */

    GD->prolog_flag.table = newHTableWP(256);
#ifdef O_PLMT
    simpleMutexInit(&GD->prolog_flag.shared_mutex);
#endif
  }
}

void
initPrologFlags(void)
{ GET_LD

  setPrologFlag("iso",  FT_BOOL, false, PLFLAG_ISO);
  set_arch();
#if __WINDOWS__
  setPrologFlag("windows",	FT_BOOL|FF_READONLY, true, 0);
  const char *wine_version;
  if ( (wine_version=PL_w32_running_under_wine()) )
    setPrologFlag("wine_version", FT_ATOM|FF_READONLY, wine_version, 0);
#endif
#if O_XOS
  setPrologFlag("win_file_access_check", FT_ATOM,
		get_win_file_access_check(), 0);
#endif
  setPrologFlag("file_name_case_handling", FT_ATOM|FF_READONLY,
		stringAtom(currentFileNameCaseHandling()));
  setPrologFlag("path_max", FT_INTEGER|FF_READONLY, (intptr_t)PATH_MAX);
  setPrologFlag("version", FT_INTEGER|FF_READONLY, (intptr_t)PLVERSION);
  setPrologFlag("dialect", FT_ATOM|FF_READONLY, "swi");
  if ( systemDefaults.home )
    setPrologFlag("home", FT_ATOM|FF_READONLY, systemDefaults.home);
#ifdef PLSHAREDHOME
  setPrologFlag("shared_home", FT_ATOM|FF_READONLY, PLSHAREDHOME);
#endif
  set_libswipl();
#ifdef EXEC_FORMAT
  setPrologFlag("executable_format", FT_ATOM|FF_READONLY, EXEC_FORMAT);
#endif
  if ( GD->paths.executable )
    setPrologFlag("executable", FT_ATOM|FF_READONLY, GD->paths.executable);
#if defined(HAVE_GETPID) || defined(EMULATE_GETPID)
  setPrologFlag("pid", FT_INTEGER|FF_READONLY, (intptr_t)getpid());
#endif
  setPrologFlag("optimise", FT_BOOL, GD->cmdline.optimise, PLFLAG_OPTIMISE);
  setPrologFlag("optimise_unify", FT_BOOL, true, PLFLAG_OPTIMISE_UNIFY);
  setPrologFlag("generate_debug_info", FT_BOOL,
		truePrologFlag(PLFLAG_DEBUGINFO), PLFLAG_DEBUGINFO);
  setPrologFlag("protect_static_code", FT_BOOL, false,
		PLFLAG_PROTECT_STATIC_CODE);
  setPrologFlag("last_call_optimisation", FT_BOOL, true, PLFLAG_LASTCALL);
  setPrologFlag("vmi_builtin", FT_BOOL, true, PLFLAG_VMI_BUILTIN);
  setPrologFlag("warn_override_implicit_import", FT_BOOL, true,
		PLFLAG_WARN_OVERRIDE_IMPLICIT_IMPORT);
  setPrologFlag("tmp_dir", FT_ATOM, SWIPL_TMP_DIR);
#if defined(O_LARGEFILES) || SIZEOF_LONG == 8
  setPrologFlag("large_files", FT_BOOL|FF_READONLY, true, 0);
#endif
  setPrologFlag("unload_foreign_libraries", FT_BOOL, false, 0);
  setPrologFlag("gc",	  FT_BOOL,	       true,  PLFLAG_GC);
  setPrologFlag("trace_gc",  FT_BOOL,	       false, PLFLAG_TRACE_GC);
  setPrologFlag("gc_generational", FT_BOOL,  true, PLFLAG_GC_GENERATIONAL);
  setPrologFlag("head_selection", FT_BOOL,  true, PLFLAG_HEAD_SELECTION);
  setPrologFlag("gc_code", FT_ATOM, "clause");	/* see gc_code_level */
#ifdef O_ATOMGC
  setPrologFlag("agc_margin", FT_INTEGER, (intptr_t)GD->atoms.margin);
  setPrologFlag("agc_close_streams", FT_BOOL, false, PLFLAG_AGC_CLOSE_STREAMS);
#endif
  setPrologFlag("table_space", FT_INTEGER, (intptr_t)GD->options.tableSpace);
  LD->table_flags.compile_threshold = TABLE_COMPILE_THRESHOLD;
  setPrologFlag("table_compile_threshold", FT_INTEGER,
		(intptr_t)LD->table_flags.compile_threshold);
  GD->facts.threshold = FACT_TABLE_THRESHOLD;
  setPrologFlag("fact_table_threshold", FT_INTEGER,
		(intptr_t)GD->facts.threshold);
  GD->facts.dynamic_threshold = DYNAMIC_FACT_TABLE_THRESHOLD;
  setPrologFlag("dynamic_fact_table_threshold", FT_INTEGER,
		(intptr_t)GD->facts.dynamic_threshold);
  GD->facts.merge_threshold = FACT_TABLE_MERGE_THRESHOLD;
  setPrologFlag("fact_table_merge_threshold", FT_INTEGER,
		(intptr_t)GD->facts.merge_threshold);
  GD->qlf.map_threshold = QLF_MAP_THRESHOLD;
  setPrologFlag("qlf_map_threshold", FT_INTEGER,
		(intptr_t)GD->qlf.map_threshold);
  setPrologFlag("qlf_verify", FT_ATOM, "auto");
  LD->table_flags.drop_intermediate = 0;
  setPrologFlag("table_drop_intermediate", FT_INTEGER,
		(intptr_t)LD->table_flags.drop_intermediate);
#ifdef O_PLMT
  setPrologFlag("shared_table_space", FT_INTEGER, (intptr_t)GD->options.sharedTableSpace);
#endif
  setPrologFlag("stack_limit", FT_INTEGER, (intptr_t)LD->stacks.limit);
#ifdef O_DYNAMIC_EXTENSIONS
  setPrologFlag("open_shared_object",	     FT_BOOL|FF_READONLY, true, 0);
  setPrologFlag("shared_object_extension",   FT_ATOM|FF_READONLY, SO_EXT);
  setPrologFlag("shared_object_search_path", FT_ATOM|FF_READONLY, SO_PATH);
  setPrologFlag("c_cc",	     FT_ATOM, C_CC);
  setPrologFlag("c_cxx",     FT_ATOM, C_CXX);
  setPrologFlag("c_libs",    FT_ATOM, C_LIBS);
#ifdef C_LIBDIR
  setPrologFlag("c_libdir",  FT_ATOM, C_LIBDIR);
#endif
  setPrologFlag("c_libplso", FT_ATOM, C_LIBPLSO);
  setPrologFlag("c_ldflags", FT_ATOM, C_LDFLAGS);
  setPrologFlag("c_cflags",  FT_ATOM, C_CFLAGS);
#endif
  setPrologFlag("address_bits", FT_INTEGER|FF_READONLY, (intptr_t)sizeof(void*)*8);
#ifdef HAVE_POPEN
  setPrologFlag("pipe", FT_BOOL, true, 0);
#endif
#ifdef O_PLMT
  setPrologFlag("threads",	FT_BOOL, !GD->options.nothreads, 0);
  setPrologFlag("engines",	FT_BOOL, true, 0);
  if ( GD->options.xpce >= 0 )
    setPrologFlag("xpce",	FT_BOOL, GD->options.xpce, 0);
  setPrologFlag("system_thread_id", FT_INTEGER|FF_READONLY, (intptr_t)0);
  setPrologFlag("gc_thread",    FT_BOOL,
		!GD->options.nothreads &&
		truePrologFlag(PLFLAG_GCTHREAD), PLFLAG_GCTHREAD);
#else
  setPrologFlag("threads",	FT_BOOL|FF_READONLY, false, 0);
  setPrologFlag("gc_thread",    FT_BOOL|FF_READONLY, false, PLFLAG_GCTHREAD);
#ifdef O_ENGINES
  setPrologFlag("engines",	FT_BOOL, true, 0);
#endif
#endif
#ifdef O_DDE
  setPrologFlag("dde", FT_BOOL|FF_READONLY, true, 0);
#endif
#ifdef O_RUNTIME
  setPrologFlag("runtime",	FT_BOOL|FF_READONLY, true, 0);
  setPrologFlag("debug_on_error", FT_BOOL|FF_READONLY, false,
	     PLFLAG_DEBUG_ON_ERROR);
  setPrologFlag("report_error",	FT_BOOL|FF_READONLY, false,
	     PLFLAG_REPORT_ERROR);
#else
  setPrologFlag("debug_on_error",	FT_BOOL, true, PLFLAG_DEBUG_ON_ERROR);
  setPrologFlag("report_error",	FT_BOOL, true, PLFLAG_REPORT_ERROR);
#endif
  setPrologFlag("on_error", FT_ATOM, GD->options.on_error);
  setPrologFlag("on_warning", FT_ATOM, GD->options.on_warning);
  setPrologFlag("break_level", FT_INTEGER|FF_READONLY, (intptr_t)0);
  setPrologFlag("user_flags", FT_ATOM, "silent");
  setPrologFlag("editor", FT_ATOM, "default");
  setPrologFlag("debugger_show_context", FT_BOOL, false, 0);
  setPrologFlag("autoload",  FT_ATOM, "true");
  setPrologFlagMask(PLFLAG_AUTOLOAD);
#ifndef O_BIGNUM
  setPrologFlag("max_integer",	   FT_INT64|FF_READONLY, PLMAXINT);
  setPrologFlag("min_integer",	   FT_INT64|FF_READONLY, PLMININT);
#endif
  setPrologFlag("max_tagged_integer", FT_INT64|FF_READONLY, (int64_t)PLMAXTAGGEDINT);
  setPrologFlag("min_tagged_integer", FT_INT64|FF_READONLY, (int64_t)PLMINTAGGEDINT);
#ifdef O_BIGNUM
  setPrologFlag("bounded",	      FT_BOOL|FF_READONLY,	   false, 0);
  setPrologFlag("rationals",	      FT_BOOL|FF_READONLY,	   true, 0);
  setPrologFlag("prefer_rationals", FT_BOOL, O_PREFER_RATIONALS, PLFLAG_RATIONAL);
  setPrologFlag("rational_syntax",  FT_ATOM,
		O_RATIONAL_SYNTAX == RAT_NATURAL ? "natural" :
						   "compatibility");
#ifdef __GNU_MP__
  setPrologFlag("gmp_version",	   FT_INTEGER|FF_READONLY, (intptr_t)__GNU_MP__);
#endif
#else
  setPrologFlag("bounded",		   FT_BOOL|FF_READONLY,	   true, 0);
#endif
  if ( (-3 / 2) == -2 )
    setPrologFlag("integer_rounding_function", FT_ATOM|FF_READONLY, "down");
  else
    setPrologFlag("integer_rounding_function", FT_ATOM|FF_READONLY, "toward_zero");
  setPrologFlag("max_char_code", FT_INTEGER|FF_READONLY, (intptr_t)UNICODE_MAX);
  setPrologFlag("unicode_syntax_version", FT_ATOM|FF_READONLY, UNICODE_SYNTAX_VERSION);
  setPrologFlag("max_arity", FT_ATOM|FF_READONLY, "unbounded");
  setPrologFlag("max_procedure_arity", FT_INTEGER|FF_READONLY, (intptr_t)MAXARITY);
  setPrologFlag("colon_sets_calling_context", FT_BOOL|FF_READONLY, true, 0);
  setPrologFlag("character_escapes", FT_BOOL, true, PLFLAG_CHARESCAPE);
  setPrologFlag("character_escapes_unicode", FT_BOOL, true,
		PLFLAG_CHARESCAPE_UNICODE);
  setPrologFlag("var_prefix", FT_ATOM, "false");
  setPrologFlag("unicode_atoms", FT_ATOM, "accept");
  setPrologFlag("atom_normalize_hook", FT_BOOL, false, 0);
  setPrologFlag("char_conversion", FT_BOOL, false, PLFLAG_CHARCONVERSION);
#ifdef O_QUASIQUOTATIONS
  setPrologFlag("quasi_quotations", FT_BOOL, true, PLFLAG_QUASI_QUOTES);
#endif
  setPrologFlag("write_attributes", FT_ATOM, "ignore");
  setPrologFlag("stream_type_check", FT_ATOM, "loose");
  setPrologFlag("occurs_check", FT_ATOM, "false");
  setPrologFlag("incomparable", FT_ATOM, "arbitrary");
  setPrologFlag("ill_typed", FT_ATOM, "error");
  setPrologFlag("shift_check", FT_BOOL, false,  PLFLAG_SHIFT_CHECK);
#if O_VALIDATE_API
  setPrologFlag("validate_api", FT_BOOL, !GD->cmdline.optimise,
		PLFLAG_VALIDATE_API);
#else
  setPrologFlag("validate_api", FT_BOOL|FF_READONLY, false, 0);
#endif
  setPrologFlag("access_level", FT_ATOM, "user");
  setPrologFlag("double_quotes", FT_ATOM,
		GD->options.traditional ? "codes" : "string");
  setPrologFlag("back_quotes", FT_ATOM,
		GD->options.traditional ? "symbol_char" : "codes");
  setPrologFlag("var_tag", FT_ATOM, "dict");
  setPrologFlag("portable_vmi", FT_BOOL, true, PLFLAG_PORTABLE_VMI);
  setPrologFlag("traditional", FT_BOOL|FF_READONLY, GD->options.traditional, 0);
  setPrologFlag("unknown", FT_ATOM, "error");
  setPrologFlag("unknown_option", FT_ATOM, "ignore");
  LD->prolog_flag.unknown_option = OPT_UNKNOWN_IGNORE;
  setPrologFlag("debug", FT_BOOL, false, 0);
  setPrologFlag("debug_on_interrupt", FT_BOOL,
		truePrologFlag(PLFLAG_DEBUG_ON_INTERRUPT),
		PLFLAG_DEBUG_ON_INTERRUPT);
  setPrologFlag("verbose", FT_ATOM|FF_KEEP, GD->options.silent ? "silent" : "normal");
  setPrologFlag("verbose_load", FT_ATOM, "silent");
  setPrologFlag("verbose_autoload", FT_BOOL, false, 0);
  setPrologFlag("verbose_file_search", FT_BOOL, false, 0);
  setPrologFlag("source", FT_BOOL, false, 0);
  setPrologFlag("source_search_working_directory", FT_BOOL, true, 0);
  setPrologFlag("sandboxed_load", FT_BOOL, false, 0);
  setPrologFlag("allow_variable_name_as_functor", FT_BOOL, false,
		ALLOW_VARNAME_FUNCTOR);
  setPrologFlag("allow_dot_in_atom", FT_BOOL, false,
		PLFLAG_DOT_IN_ATOM);
  setPrologFlag("toplevel_var_size", FT_INTEGER, (intptr_t)1000);
  setPrologFlag("toplevel_print_anon", FT_BOOL, false, 0);
  setPrologFlag("toplevel_name_variables", FT_BOOL, true, 0);
  setPrologFlag("toplevel_prompt", FT_ATOM, "~m~d~l~! ?- ");
  setPrologFlag("theme", FT_ATOM|FF_SHARED, "default");
  setPrologFlag("file_name_variables", FT_BOOL, false, PLFLAG_FILEVARS);
  setPrologFlag("fileerrors", FT_BOOL, true, PLFLAG_FILEERRORS);
  setPrologFlag("determinism_error", FT_ATOM, "error");
#ifdef O_DEBUG
  setPrologFlag("prolog_debug", FT_BOOL|FF_READONLY, true, 0);
#endif
#ifdef __EMSCRIPTEN__
  setPrologFlag("emscripten", FT_BOOL|FF_READONLY, true, 0);
#else
#ifdef __unix__
  setPrologFlag("unix", FT_BOOL|FF_READONLY, true, 0);
#endif
#ifdef __linux__
  setPrologFlag("linux", FT_BOOL|FF_READONLY, true, 0);
#endif
#ifdef __APPLE__
  setPrologFlag("apple", FT_BOOL|FF_READONLY, true, 0);
#if defined(BUILD_MACOS_BUNDLE) || defined(BUILD_MACOS_FRAMEWORK)
  /* The bundle flag is read by library(shlib) to resolve the foreign
     search path to the PlugIns directory.  Both the .app bundle and a
     standalone .framework use the same Contents/PlugIns layout. */
  setPrologFlag("bundle", FT_BOOL|FF_READONLY, true, 0);
#endif
#endif
#ifdef __ANDROID__
  setPrologFlag("android", FT_BOOL|FF_READONLY, true, 0);
# ifdef __ANDROID_API__
  setPrologFlag("android_api",FT_INTEGER|FF_READONLY, (intptr_t)__ANDROID_API__);
# endif
#endif
#ifdef __CONDA__
  setPrologFlag("conda", FT_BOOL|FF_READONLY, true, 0);
#endif
#endif

#if __WINDOWS__
  #if SWIPL_INSTALL_WIN_BUNDLE
  setPrologFlag("bundle", FT_BOOL|FF_READONLY, true, 0);
  #endif
  #if __CONDA__ || MSYS2
  setPrologFlag("xdg", FT_BOOL, true, 0);
  #endif
#else
  setPrologFlag("xdg", FT_BOOL|FF_READONLY, true, 0);
#endif

  setPrologFlag("encoding", FT_ATOM,
		stringAtom(PL_encoding_to_atom(LD->encoding)));

  setPrologFlag("epilog", FT_BOOL, false, PLFLAG_EPILOG);
  setPrologFlag("tty_control", FT_BOOL,
		truePrologFlag(PLFLAG_TTY_CONTROL), PLFLAG_TTY_CONTROL);
  setPrologFlag("signals", FT_BOOL|FF_READONLY,
		truePrologFlag(PLFLAG_SIGNALS), PLFLAG_SIGNALS);
  setPrologFlag("packs", FT_BOOL, GD->cmdline.packs, 0);
  setPrologFlag("heartbeat", FT_INTEGER, (intptr_t)0);
  setPrologFlag("halt_grace_time", FT_FLOAT, (double)1.0);

#ifdef BUILD_TYPE				/* set from CMake */
  setPrologFlag("build_type", FT_ATOM|FF_READONLY, BUILD_TYPE);
#endif
#if defined(BUILD_TIME) && defined(BUILD_DATE)
  setPrologFlag("compiled_at", FT_ATOM|FF_READONLY, BUILD_DATE ", " BUILD_TIME);
#elif defined(__DATE__) && defined(__TIME__)
  setPrologFlag("compiled_at", FT_ATOM|FF_READONLY, __DATE__ ", " __TIME__);
#endif
  setPrologFlag("error_ambiguous_stream_pair", FT_BOOL, false,
		PLFLAG_ERROR_AMBIGUOUS_STREAM_PAIR);
#ifdef O_MITIGATE_SPECTRE
  setPrologFlag("mitigate_spectre", FT_BOOL, false, PLFLAG_MITIGATE_SPECTRE);
#endif
#ifdef POSIX_SHELL
  setPrologFlag("posix_shell", FT_ATOM, POSIX_SHELL);
#endif
#ifdef __WINDOWS__
  setPrologFlag("path_sep", FT_ATOM|FF_READONLY, ";");
  setPrologFlag("dir_sep", FT_ATOM|FF_READONLY, "\\");
#else
  setPrologFlag("path_sep", FT_ATOM|FF_READONLY, ":");
  setPrologFlag("dir_sep", FT_ATOM|FF_READONLY, "/");
#endif

  setPrologFlag("table_incremental", FT_BOOL, false, PLFLAG_TABLE_INCREMENTAL);
  setPrologFlag("table_subsumptive", FT_BOOL, false, 0);
  setPrologFlag("table_shared",      FT_BOOL, false, PLFLAG_TABLE_SHARED);

  setTmpDirPrologFlag();
  setTZPrologFlag();
  setOSPrologFlags();
  setVersionPrologFlag();
  setArgvPrologFlag("os_argv", GD->cmdline.os_argc,   GD->cmdline.os_argv);
  setArgvPrologFlag("argv",    GD->cmdline.appl_argc, GD->cmdline.appl_argv);
#ifdef __SANITIZE_ADDRESS__
  setPrologFlag("asan", FT_BOOL|FF_READONLY, true, 0);
#endif
  if ( RunningOnValgrind() )
    setPrologFlag("valgrind", FT_BOOL|FF_READONLY, true, 0);
}


static void
setTmpDirPrologFlag(void)
 { char envbuf[PATH_MAX];
   char plbuf[PATH_MAX];
#ifdef O_XOS
   char longbuf[PATH_MAX];
#endif
   char *td = NULL;

#ifdef __unix__
   td=Getenv("TMP", envbuf, sizeof(envbuf));
#elif __WINDOWS__
   td=Getenv("TEMP", envbuf, sizeof(envbuf));
#endif

   if (td == (char *) NULL)
     td = SWIPL_TMP_DIR;

   /* The environment holds a path in the syntax of the OS.  Every path
      Prolog hands out or accepts uses "/", so a file built from this
      one with directory_file_path/3 would not compare equal to the same
      file named any other way.
   */
   if ( PrologPath(td, plbuf, sizeof(plbuf)) )
   { td = plbuf;
#ifdef O_XOS
     /* %TEMP% is often an 8+3 name (C:\Users\RUNNER~1\...), while a
	file loaded from it is known by its long, on-disk name.
     */
     if ( _xos_case_canonical_filename(plbuf, longbuf, sizeof(longbuf)) )
       td = longbuf;
#endif
   }

   setPrologFlag("tmp_dir", FT_ATOM, td);
}

static void
setArgvPrologFlag(const char *flag, int argc, char **argv)
{ GET_LD
  fid_t fid = PL_open_foreign_frame();
  term_t e = PL_new_term_ref();
  term_t l = PL_new_term_ref();
  int n;

  PL_put_nil(l);
  for(n=argc-1; n>= 0; n--)
  { PL_put_variable(e);
    if ( !PL_unify_chars(e, PL_ATOM|REP_FN, (size_t)-1, argv[n]) )
      fatalError("Could not set Prolog flag argv:\n\tcurrent locale cannot represent argv[%d] (%s)", n, argv[n]);
    if ( !PL_cons_list(l, e, l) )
      fatalError("Could not set Prolog flag argv: not enough stack");
  }

  setPrologFlag(flag, FT_TERM, l);
  PL_discard_foreign_frame(fid);
}


static void
setTZPrologFlag(void)
{ tzset();

#if defined(__WINDOWS__) || defined(__CYGWIN__)
#define timezone _timezone
#endif

  setPrologFlag("timezone", FT_INTEGER|FF_READONLY, (intptr_t)timezone);
}


static void
setVersionPrologFlag(void)
{ GET_LD
  fid_t fid = PL_open_foreign_frame();
  term_t t = PL_new_term_ref();
  term_t o = PL_new_term_ref();
  int major = PLVERSION/10000;
  int minor = (PLVERSION/100)%100;
  int patch = (PLVERSION%100);

  PL_put_nil(o);
  initFunctors();

#ifdef PLVERSION_TAG
  { const char *tag = PLVERSION_TAG;
    if ( tag && *tag )
    { int rc;
      term_t tt;

      rc = ( (tt=PL_new_term_ref()) &&
	     PL_put_atom_chars(tt, tag) &&
	     PL_cons_functor(tt, FUNCTOR_tag1, tt) &&
	     PL_cons_functor(o,  FUNCTOR_dot2, tt, o) );
      (void)rc;
    }
  }
#endif

  if ( !PL_unify_term(t,
		      PL_FUNCTOR_CHARS, PLNAME, 4,
			PL_INT, major,
			PL_INT, minor,
			PL_INT, patch,
			PL_TERM, o) )
    sysError("Could not set version");

  setPrologFlag("version_data", FF_READONLY|FT_TERM, t);
  PL_discard_foreign_frame(fid);

  setGITVersion();
}

static bool
abi_version_dict(term_t dict)
{ GET_LD
  const atom_t keys[] = { ATOM_foreign_interface,
			  ATOM_record,
			  ATOM_qlf,
			  ATOM_qlf_min_load,
			  ATOM_vmi,
			  ATOM_built_in };
  term_t values = PL_new_term_refs(6);

  return ( PL_unify_integer(values+0, PL_version_info(PL_VERSION_FLI)) &&
	   PL_unify_integer(values+1, PL_version_info(PL_VERSION_REC)) &&
	   PL_unify_integer(values+2, PL_version_info(PL_VERSION_QLF)) &&
	   PL_unify_integer(values+3, PL_version_info(PL_VERSION_QLF_LOAD)) &&
	   PL_unify_integer(values+4, PL_version_info(PL_VERSION_VM)) &&
	   PL_unify_integer(values+5, PL_version_info(PL_VERSION_BUILT_IN)) &&

	   PL_put_dict(dict, ATOM_abi, 6, keys, values) );
}


void
setABIVersionPrologFlag(void)
{ GET_LD
  fid_t fid = PL_open_foreign_frame();
  term_t t = PL_new_term_ref();

  if ( abi_version_dict(t) )
    setPrologFlag("abi_version", FF_READONLY|FT_TERM, t);

  PL_discard_foreign_frame(fid);
}


bool
checkPrologFlagsAccess(void)
{ bool rc = true;

  if ( GD->prolog_flag.table )
  { if ( HAS_LD )
    { GET_LD
      fid_t fid = lBase ? PL_open_foreign_frame() : 0; /* no stacks */

      if ( fid )
      { term_t list = PL_new_term_ref();
	term_t tail = PL_copy_term_ref(list);
	term_t head = PL_new_term_ref();
	int found = 0;

	FOR_TABLE(GD->prolog_flag.table, n, v)
	{ atom_t name = (atom_t)n;
	  prolog_flag *f = val2ptr(v);

	  if ( ison(f, FF_WARN_NOT_ACCESSED) &&
	       isoff(f, FF_ACCESSED) )
	  { found++;
	    if ( !PL_unify_list(tail, head, tail) ||
		 !PL_unify_atom(head, name) )
	    { rc = false;
	      break;
	    }
	  }
	}
	if ( found && rc )
	{ rc = ( PL_unify_nil(tail) &&
		 printMessage(ATOM_warning,
			      PL_FUNCTOR_CHARS, "not_accessed_flags", 1,
				PL_TERM, list) );
	}

	PL_discard_foreign_frame(fid);
      }
    }
  }

  return rc;
}


void
cleanupPrologFlags(void)
{ if ( GD->prolog_flag.table )
  { TableWP t = GD->prolog_flag.table;

    GD->prolog_flag.table = NULL;
#ifdef O_PLMT
    t->free_symbol = freeSymbolPrologFlagTable;
#else
    t->free_symbol = NULL;
#endif
    destroyHTableWP(t);
#ifdef O_PLMT
    free_retired_flags();
    simpleMutexDelete(&GD->prolog_flag.shared_mutex);
#endif
  }
}



		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

#define NDET PL_FA_NONDETERMINISTIC

BeginPredDefs(prologflag)
  PRED_DEF("set_prolog_flag",      2, set_prolog_flag,      PL_FA_ISO)
  PRED_DEF("create_prolog_flag",   3, create_prolog_flag,   0)
  PRED_DEF("current_prolog_flag",  2, current_prolog_flag,  PL_FA_ISO|NDET)
  PRED_DEF("$current_prolog_flag", 5, dcurrent_prolog_flag, NDET)
  PRED_DEF("$current_prolog_flag", 2, dcurrent_prolog_flag, PL_FA_LIGHT)
  PRED_DEF("push_prolog_flag",     2, push_prolog_flag,     0)
  PRED_DEF("pop_prolog_flag",      1, pop_prolog_flag,      0)
EndPredDefs
