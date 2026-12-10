/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2011-2024, University of Amsterdam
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

#ifndef _PL_PROLOGFLAG_H
#define _PL_PROLOGFLAG_H
#include "../pl-incl.h"

#define FF_ISLOCAL	 0x040000	/* Flag is local (internal) */
#define FF_ISCREATE	 0x080000	/* Called from create_prolog_flag/3 */
#define FF_PUSH_ABSENT	 0x100000	/* Pushed frame: flag was absent */
#define FF_SHARED	 0x200000	/* Never localised: one value for all */
#define FF_MASK		 0x3ff000	/* All FF flags */
static_assert(FF_ISLOCAL == FF_GLOBAL<<1,
	      "Private flags must follow public flags");

typedef struct oneof
{ size_t	count;
  int		references;
  atom_t       *values;
} oneof;

typedef union flag_value
{ atom_t	a;			/* value as atom */
  int64_t	i;			/* value as integer */
  double	f;			/* value as float */
  record_t	t;			/* value as term */
} flag_value;

typedef struct _prolog_flag
{ unsigned int  flags;			/* Type | Flags */
  unsigned int	index;			/* index in LD->prolog_flag.mask */
  flag_value	value;			/* value (see `special`) */
  oneof        *oneof;
  const struct flag_special *special;	/* getter/setter */
  struct _prolog_flag *pushed;		/* push_prolog_flag/2 stack */
} prolog_flag;

		 /*******************************
		 *    FUNCTION DECLARATIONS	*
		 *******************************/

#if USE_LD_MACROS
#define	set_prolog_flag(key, value, flags) \
	LDFUNC(set_prolog_flag, key, value, flags)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS
void		setPrologFlag(const char *name, unsigned int flags, ...);
bool		set_prolog_flag(term_t key, term_t value, unsigned int flags);
bool		PL_get_prolog_flag(atom_t name, term_t value);
bool		setDoubleQuotes(atom_t a, unsigned int *flagp);
bool		setBackQuotes(atom_t a, unsigned int *flagp);
bool		atom_to_unicode_atoms_ex(atom_t a, Sunicode_atoms_t *m,
					 bool ensure_hook);
atom_t		unicode_atoms_to_atom(Sunicode_atoms_t m);
bool		ensure_unicode_normalize_hook(bool mandatory);
bool		setRationalSyntax(atom_t a, unsigned int *flagp);
bool		setFileNameCaseHandlingName(const char *name);
void		initPrologFlags(void);
void		setABIVersionPrologFlag(void);
void		cleanupPrologFlags(void);
bool		checkPrologFlagsAccess(void);
prolog_flag *	current_prolog_flag(const char *name);
#undef LDFUNC_DECLARATIONS

#endif /*_PL_PROLOGFLAG_H*/
