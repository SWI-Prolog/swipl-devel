/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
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

#include "pl-write.h"
#include "pl-arith.h"
#include "pl-dict.h"
#include "pl-fli.h"
#include "pl-read.h"
#include "pl-attvar.h"
#include "pl-op.h"
#include "pl-wam.h"
#include "pl-prims.h"
#include "pl-modul.h"
#include "pl-setup.h"
#include "pl-nt.h"
#include <wchar.h>
#include <math.h>
#include "os/pl-dtoa.h"
#include "os/pl-ctype.h"
#include "os/pl-utf8.h"
#include "os/pl-prologflag.h"
#include "os/pl-fmt.h"
#include "os/pl-stream.h"
#include "pl-termset.h"
#include "pl-proc.h"
#include <stdio.h>			/* sprintf() */
#include <errno.h>
#ifdef HAVE_LOCALE_H
#include <locale.h>
#endif
#ifdef HAVE_FLOAT_H
#include <float.h>
#endif
#ifdef HAVE_IEEEFP_H
#include <ieeefp.h>
#endif

typedef struct
{ unsigned int flags;			/* PL_WRT_* flags */
  int   max_depth;			/* depth limit */
  int   depth;				/* current depth */
  int	max_text;			/* Limit length for atoms/strings */
  int	soft_max_depth;			/* Hide what is deeper */
  int	soft_max_text;			/* Hide text beyond this length */
  bool  truncated;			/* one of the limits was exceeded */
  struct				/* See open_ellipsis() */
  { int		level;			/* nesting of soft ellipses */
    int		max_depth;		/* current soft depth limit */
    int64_t	start;			/* where the outermost started */
    int64_t	total;			/* hidden by completed ones */
  } soft;
  atom_t integer_format;		/* How to format integers */
  atom_t float_format;			/* How to format floats */
  atom_t spacing;			/* Where to insert spaces */
  Module module;			/* Module for operators */
  IOSTREAM *out;			/* stream to write to */
  term_t portray_goal;			/* call/2 activated portray hook */
  term_t write_options;			/* original write options */
  term_t prec_opt;			/* term in write options with prec */
  term_t attvars;			/* attvars whose attributes we write */
} write_options;

#define WRITE_OPTIONS_DEFAULTS \
	{ .spacing = ATOM_standard, \
	  .integer_format = ATOM_int_format_specifier, \
	  .float_format = ATOM_float_format_specifier, \
	  .max_text = -1, \
	  .soft_max_text = -1 \
	}

#define W_OP_ARG	1		/* writeTerm() location argument */

#define W_TOP		0		/* top term */
#define W_LIST_ARG	0		/* normal list argument */
#define W_LIST_TAIL	0		/* List tail (behind |) */
#define W_COMPOUND_ARG	0		/* f(arg) */
#define W_KEY		0		/* dict key */
#define W_VALUE		0		/* dict value */
#define W_TAG		0		/* dict tag */
#define W_BLOCK_OP	0		/* {} or [] block operator */
#define W_PREFIX_ARG	W_OP_ARG	/* f arg */
#define W_POSTFIX_ARG	W_OP_ARG	/* arg f */
#define W_INFIX_ARG1	W_OP_ARG	/* arg1 f arg2 */
#define W_INFIX_ARG2	W_OP_ARG	/* arg1 f arg2 */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
writeTerm() is a state machine over  a   segstack  of `wframe` records in
stead of a recursive function.  Writing used to cost about 450 bytes of C
stack per level of nesting of the  term, limiting the depth to about
18,000 natively and 2,000 on WASM.

A level that has subterms fills a  frame that tells what remains to be
written when a subterm  is  done  (its   `kind`)  and  pushes  it. Leaf
terms are written without touching the stack.

Note that attributed variables (writeAttributes()) and portray/1 do call
writeTerm() recursively: their nesting is bounded by the nesting of the
attributes rather than by the depth of the term.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef enum
{ WF_LEAF = 0,				/* no continuation */
  WF_BRACE,				/* {Term}: the closing `}' */
  WF_BRACKET,				/* «Term»: the closing bracket */
  WF_LIST_ELEM,				/* [...]: after an element */
  WF_LIST_TAIL,				/* [...|Tail]: after the tail */
  WF_DOT_HEAD,				/* '[|]'(H,T): after H */
  WF_DOT_TAIL,				/* '[|]'(H,T): after T */
  WF_DICT_TAG,				/* Tag{...}: after Tag */
  WF_DICT_KEY,				/* after a key */
  WF_DICT_VALUE,			/* after a value */
  WF_PREFIX_BLOCK,			/* after the block of a prefix op */
  WF_PREFIX_ARG,			/* after the arg of a prefix op */
  WF_POSTFIX_ARG,			/* after the arg of a postfix op */
  WF_POSTFIX_BLOCK,			/* after the block of a postfix op */
  WF_INFIX_ARG1,			/* after the left arg of an infix op */
  WF_INFIX_BLOCK,			/* after the block of an infix op */
  WF_INFIX_ARG2,			/* after the right arg of an infix op */
  WF_CANON_ARG,				/* f(...): after an argument */
  WF_ELLIPSIS				/* after a term hidden by `...' */
} wf_kind;

#define WF_SUB 2			/* write the subterm in `sub' */

typedef struct wsub			/* subterm to write next */
{ term_t	t;
  int		prec;
  int		flags;
} wsub;

typedef struct wframe
{ fid_t		fid;			/* foreign frame of the level */
  int		depth;			/* options->depth to restore */
  term_t	t;			/* the term being written */
  term_t	arg;			/* work reference of the level */
  atom_t	functor;
  size_t	arity;
  size_t	n;			/* argument or pair index */
  short		op_pri;
  unsigned char	op_type;
  unsigned	kind : 5;		/* wf_kind */
  unsigned	embrace : 1;		/* emit the closing brace */
  unsigned	space : 1;		/* WF_ELLIPSIS: need a space */
  union
  { int		bclose;			/* WF_BRACKET: closing bracket */
    struct				/* WF_LIST_*, WF_DOT_* */
    { term_t	list;			/* remainder of the list */
      term_t	head;
      size_t	parens;			/* WF_DOT_*: parens to close */
      size_t	ellipses;		/* WF_LIST_*: open soft ellipses */
    } list;
    struct				/* WF_DICT_* */
    { size_t   *order;			/* order of the pairs */
      size_t	pairs;
      term_t	av;			/* key and value */
    } dict;
  } u;
} wframe;



#if USE_LD_MACROS
#define	enterPortray(_)		LDFUNC(enterPortray, _)
#define	leavePortray(_)		LDFUNC(leavePortray, _)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool	is_short_term(term_t t, const write_options *options);
static int	writeTerm2(term_t term, int prec,
			   write_options *options, int flags,
			   wframe *f, wsub *sub) WUNUSED;
static bool	writeTerm(term_t t, int prec,
			  write_options *options, int flags) WUNUSED;
static int	PutToken(const char *s, const write_options *options);
static bool	PutVarPrefix(write_options *options);
static int	writeAtom(atom_t a, write_options *options);
static int	callPortray(term_t arg, int prec, write_options *options);
static bool	enterPortray(void);
static void	leavePortray(void);

#undef LDFUNC_DECLARATIONS

char *
var_name_ptr(DECL_LD Word p, char *name)
{ size_t iref;

  deRef(p);

  if (p > (Word) lBase)
    iref = ((Word)p - (Word)lBase)*2+1;
  else
    iref = ((Word)p - (Word)gBase)*2;

  Ssprintf(name, "_%" PRIi64, (int64_t)iref);

  return name;
}


char *
varName(term_t t, char *name)
{ GET_LD
  Word p = valTermRef(t);

  return var_name_ptr(p, name);
}


/* atomIsVarName() is true if `a` is a valid variable name for the
 * var_prefix `prefix` (see var_prefix_code()).  If `prefix` is 0, the
 * name must start with an uppercase letter or `_`.  Otherwise it must
 * start with `prefix`.  A symbol char prefix must be followed by at
 * least one identifier char.
 */

static bool
atomIsVarName(atom_t a, int prefix)
{ PL_chars_t txt;

  if ( !get_atom_text(a, &txt) || txt.length == 0 )
    return false;

  size_t i = 0;				/* see text_next_code() */
  int c0 = text_next_code(&txt, &i);
  if ( prefix )
  { if ( c0 != prefix || (prefix != '_' && txt.length == 1) )
      return false;
  } else if ( !f_is_prolog_var_start(c0) )
    return false;

  while(i<txt.length)
  { if ( !f_is_prolog_identifier_continue(text_next_code(&txt, &i)) )
      return false;
  }

  return true;
}

/* True if `a` is a valid variable name for some var_prefix */

static bool
atomIsAnyVarName(atom_t a)
{ PL_chars_t txt;

  if ( atomIsVarName(a, 0) )
    return true;
  if ( get_atom_text(a, &txt) && txt.length > 1 )
  { size_t i = 0;
    int c0 = text_next_code(&txt, &i);

    return c0 < 0x80 && f_is_prolog_symbol(c0) && atomIsVarName(a, c0);
  }

  return false;
}

static inline int
out_var_prefix(const write_options *options)
{ return options->module ? options->module->var_prefix : 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Return:	true:  processes
	false: not processed
	-1:    error
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define writeNumberVar(t, options) LDFUNC(writeNumberVar, t, options)
static int
writeNumberVar(DECL_LD term_t t, write_options *options)
{ Word p = valTermRef(t);
  Functor f;

  deRef(p);
  if ( !isTerm(*p) )
    return false;
  f = valueTerm(*p);

  if ( f->definition != FUNCTOR_isovar1 )
    return false;

  if ( LD->var_names.numbervars_frame )
  { FliFrame fr = (FliFrame)valTermRef(LD->var_names.numbervars_frame);

    FLI_ASSERT_VALID(fr);
    if ( isoff(options, PL_WRT_NUMBERVARS) &&
         fr->mark.globaltop.as_ptr > (Word)f )
      return false;			/* older $VAR term */
  }

  p = &f->arguments[0];
  deRef(p);
  if ( isTaggedInt(*p) )
  { int64_t n = valInt(*p);
    char buf[32];			/* Max is H354745078340568300 */

    if ( n < 0 )
    { snprintf(buf, sizeof buf, "S_%" PRId64, -n);
    } else
    { int i = (int)(n % 26);
      int64_t j = n / 26;

      if ( j == 0 )
      { buf[0] = (char)(i+'A');
	buf[1] = EOS;
      } else
      { snprintf(buf, sizeof buf, "%c%" PRId64, i+'A', j);
      }
    }

    if ( out_var_prefix(options) && !PutVarPrefix(options) )
      return -1;
    return PutToken(buf, options) ? true : -1;
  }

  if ( isAtom(*p) )
  { atom_t name = word2atom(*p);
    int prefix = out_var_prefix(options);
    bool std = atomIsVarName(name, 0);
    bool plain = ( atomIsVarName(name, prefix) ||
		   (!std && atomIsAnyVarName(name)) ); /* e.g. ?x */

    if ( plain || (prefix && std) )
    { write_options o2 = *options;
      clear(&o2, PL_WRT_QUOTED);

      if ( !plain && !PutVarPrefix(options) )
	return -1;
      return writeAtom(name, &o2) ? true : -1;
    }
  }

  return false;
}


#define AT_LOWER	0
#define AT_QUOTE	1
#define AT_FULLSTOP	2
#define AT_SYMBOL	3
#define AT_SOLO		4
#define AT_SPECIAL	5

/* Note: this only deals with ISO Latin-1 atoms; wide atoms are handled
   by writeUCSAtom()
*/

static bool
truePrologFlagNoLD(unsigned int flag)
{ GET_LD

  return truePrologFlag(flag);
}


static inline bool
wr_is_symbol(int c, write_options *options)
{ return ( f_is_prolog_symbol(c) ||
	   (c == '`' &&
	    options &&
	    (options->flags & PL_WRT_BACKQUOTE_IS_SYMBOL)) );
}

/* True when `c` may appear as a bare single-character atom.  Always
 * a subset of f_is_prolog_solo() — the writer never bare-prints
 * delimiter-class punctuation like `,` `(` `[`, which f_is_prolog_solo
 * already rejects.  Under PL_WRT_PATTERN_SYNTAX_SOLO we further
 * restrict to the immutable UAX #31 Pattern_Syntax set, so atoms
 * whose class might shift across Unicode versions get quoted.
 */

static inline bool
wr_is_solo(int c, int flags)
{ if ( !f_is_prolog_solo(c) )
    return false;
  if ( flags & PL_WRT_PATTERN_SYNTAX_SOLO )
    return f_is_pattern_syntax(c);
  return true;
}

static bool
code_requires_quoted(int c, IOSTREAM *fd, int flags)
{ if ( c > 0x7f && (flags&PL_WRT_QUOTE_NON_ASCII) )
    return true;
  if ( fd && Scanrepresent(c, fd) != 0 )
    return true;

  return false;
}

/* atom_has_combining(a) returns true when `a` carries any code
 * point whose wcwidth is 0 (combining mark, zero-width joiner,
 * variation selector, ...).  Such atoms are not in NFC if any
 * combining mark could compose with the preceding base character,
 * and even when they are technically NFC (e.g. ZWJ-joined emoji)
 * they are visually surprising as bare identifiers.  The writer
 * uses this to force-quote denormalised atoms under `quoted(true)`.
 *
 * The check is independent of library(unicode); it relies only on
 * the bundled mk_wcwidth tables.  A Latin-1 atom has no combining
 * code points, so the test only needs to walk wide atoms.
 */
static bool
text_has_combining(const char *text, size_t len, IOENC enc)
{ const char *s = text;
  const char *e = &text[len];

  while(s<e)
  { int c = text_next_char(&s, enc);

    if ( c >= 0x300 && PL_wcwidth(c) == 0 )
      return true;
  }

  return false;
}

static bool
atom_has_combining(atom_t a)
{ Atom ap = atomValue(a);

  if ( isoff(ap->type, PL_BLOB_TEXT) )
    return false;

  if ( isUCSAtom(ap) )
    return text_has_combining(ap->name, ap->length, ENC_WCHAR);

  return false;
}

/* True if `a` is a Unicode bracket-pair atom '<open><close>' (exactly
 * the two code points of a matching Ps/Pe pair, e.g. '⟨⟩').  Such atoms
 * are written unquoted and '<open><close>'(X) as <open>X<close>,
 * mirroring how '{}' and '{}'(X) => {X} are handled.
 */

static bool
bracketPairAtom(atom_t a, int *open, int *close)
{ PL_chars_t txt;
  int c0, c1, cl;

  if ( !get_atom_text(a, &txt) || txt.length != 2 )
    return false;

  if ( txt.encoding == ENC_WCHAR )
  { c0 = (int)txt.text.w[0];
    c1 = (int)txt.text.w[1];
  } else
  { c0 = (unsigned char)txt.text.t[0];
    c1 = (unsigned char)txt.text.t[1];
  }

  if ( c0 >= 0x80 &&			/* ASCII () and [] are not bracket terms */
       (cl=f_paren_close(c0)) != -1 && cl == c1 )
  { *open  = c0;
    *close = cl;
    return true;
  }

  return false;
}

static int
atomType(atom_t a, write_options *options)
{ Atom atom = atomValue(a);
  char *s = atom->name;
  size_t len = atom->length;
  IOSTREAM *fd = options ? options->out : NULL;
  Module m = options ? options->module : MODULE_user;
  int flags = options ? options->flags : 0;

  if ( len == 0 )
    return AT_QUOTE;

  if ( f_is_prolog_atom_start((unsigned char)*s) ||
       (m->var_prefix &&
	f_is_prolog_var_start((unsigned char)*s) &&
	*s != m->var_prefix) )
  { if ( code_requires_quoted((unsigned char)*s, fd, flags) )
      return AT_QUOTE;
    do
    { for( ++s;
	   --len > 0 &&
	     f_is_prolog_identifier_continue((unsigned char)*s) &&
	     !code_requires_quoted((unsigned char)*s, fd, flags);
	   s++)
	;
    } while ( len >= 2 &&
	      *s == '.' &&
	      f_is_prolog_identifier_continue((unsigned char)s[1]) &&
	      truePrologFlagNoLD(PLFLAG_DOT_IN_ATOM) &&
	      (!options || isoff(options, PL_WRT_NODOTINATOM))
	    );

    return len == 0 ? AT_LOWER : AT_QUOTE;
  }

  if ( wr_is_symbol((unsigned char)*s, options) )
  { size_t left = len;

    if ( len == 1 && s[0] == '.' )
      return AT_FULLSTOP;
    if ( len >= 2 && s[0] == '/' && s[1] == '*' )
      return AT_QUOTE;

    for( ;
	 left > 0 && wr_is_symbol((unsigned char)*s, options) &&
	 !code_requires_quoted((unsigned char)*s, fd, flags);
	 s++, left--)
      ;
    if ( left > 0 )
      return AT_QUOTE;

    return AT_SYMBOL;
  }

					/* % should be quoted! */
  if ( len == 1 && *s != '%' )
  { if ( wr_is_solo((unsigned char)*s, flags) )
      return AT_SOLO;
  }

  if ( a == ATOM_nil || a == ATOM_curl )
    return AT_SPECIAL;

  return AT_QUOTE;
}


/* unquoted_text() is true if `text` can be written to `fd` as an atom
 * without quotes.  `len` is the length in bytes, also for ENC_WCHAR.
 * `fd` may be NULL if the text is not destined for a stream.
 */

static bool
unquoted_text(const char *text, size_t len, IOENC enc,
	      IOSTREAM *fd, int flags)
{ const char *s = text;
  const char *e = &text[len];
  const char *s1;
  int c;

  if ( len == 0 )
    return false;

  c = text_next_char(&s, enc);
  s1 = s;

  if ( s == e )				/* single character atom */
  { if ( wr_is_solo(c, flags) )
      return true;
  } else if ( c >= 0x80 )		/* '<open><close>' prints like {} */
  { const char *s2 = s;
    int c2 = text_next_char(&s2, enc);

    if ( s2 == e && f_paren_close(c) == c2 )
      return true;
  }

  if ( !f_is_prolog_atom_start(c) )	/* Sequence of symbol chars */
  { for(s=text; s<e; )
    { c = text_next_char(&s, enc);

      if ( !f_is_prolog_symbol(c) ||
	   code_requires_quoted(c, fd, flags) )
	return false;
    }
    return true;
  }

  if ( code_requires_quoted(c, fd, flags) )
    return false;

  s = s1;				/* 1st char is ID_START */
  int dot_in_atom = ( truePrologFlagNoLD(PLFLAG_DOT_IN_ATOM) &&
		      !(flags&PL_WRT_NODOTINATOM) );

  while ( s < e )
  { c = text_next_char(&s, enc);

    if ( c == '.' && dot_in_atom && s < e )
    { c = text_next_char(&s, enc);
      if ( f_is_prolog_identifier_continue(c) &&
	   !code_requires_quoted(c, fd, flags) )
	continue;
      return false;
    }

    if ( !f_is_prolog_identifier_continue(c) ||
	 code_requires_quoted(c, fd, flags) )
      return false;
  }

  return true;
}


static bool
unquoted_atomW(atom_t atom, IOSTREAM *fd, int flags)
{ Atom ap = atomValue(atom);

  return unquoted_text(ap->name, ap->length, ENC_WCHAR, fd, flags);
}


bool
unquoted_atom(atom_t a)
{ Atom ap = atomValue(a);

  if ( ison(ap->type, PL_BLOB_TEXT) )
  { if ( isUCSAtom(ap) )		/* wide atoms (uses write_ex) */
    { return unquoted_atomW(a, NULL, 0);
    } else if ( !ap->type->write && !ap->type->write_ex )
    {					/* ordinary single-byte atoms */
      return atomType(a, NULL) != AT_QUOTE;
    }
  }

  return false;
}


		 /*******************************
		 *	 PRIMITIVE WRITES	*
		 *******************************/

#define TRUE_WITH_SPACE 2		/* OK, and emitted leading space before token */

static bool
Putc(int c, IOSTREAM *s)
{ return Sputcode(c, s) != EOF;
}


static bool
PutString(const char *str, IOSTREAM *s)
{ const unsigned char *q = (const unsigned char *)str;

  for( ; *q != EOS; q++ )
  { if ( Sputcode(*q, s) == EOF )
      return false;
  }

  return true;
}

static bool
PutComma(write_options *options)
{ if ( options->spacing == ATOM_next_argument )
    return PutString(", ", options->out);
  else
    return PutString(",", options->out);
}


static bool
PutBar(write_options *options)
{ if ( options->spacing == ATOM_next_argument )
    return PutString("| ", options->out);
  else
    return PutString("|", options->out);
}


static bool
PutStringN(const char *str, size_t length, IOSTREAM *s)
{ size_t i;
  const unsigned char *q = (const unsigned char *)str;

  for(i=0; i<length; i++, q++)
  { if ( Sputcode(*q, s) == EOF )
      return false;
  }

  return true;
}

/* Write `length` wide characters from `str`.  Note that
 * `length` is in characters, __not__ wchar_t units.
 */

static bool
PutWStringN(const wchar_t *str, size_t length, IOSTREAM *s)
{ while(length-- > 0)
  { int c;
    str = get_wchar(str, &c);
    if ( !Putc(c, s) )
      return false;
  }

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
PutOpenToken() inserts a space in the  output stream if the last-written
and given character require a space to ensure a token-break.

The C_* flags denote special cases handled  using a flag. The first flag
is 0x200000, which is above the Unicode range.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define C_PREFIX_SIGN		0x00200000	/* +/- as prefix op */
#define C_PREFIX_OP		0x00400000	/* any prefix op */
#define C_INFIX_OP		0x00800000	/* any infix op */
#define C_MASK			0xffe00000

static inline bool
isquote(int c, const write_options *options)
{ if ( c == '"' ) return true;
  if ( c == '\'' ) return true;
  if ( c == '`' && !ison(options,PL_WRT_BACKQUOTE_IS_SYMBOL)) return true;
  return false;
}

static bool
needSpace(int c, const write_options *options)
{ IOSTREAM *s = options->out;

  if ( c == EOF )
  { s->lastc = EOF;
    return false;
  }
  if ( s->lastc == EOF )
    return false;

  if ( (s->lastc&C_PREFIX_SIGN) && (isDigit(c) || f_is_prolog_symbol(c)) )
    return true;
  if ( (s->lastc&C_PREFIX_OP) &&
       ( c == '(' || c == '{' ||		/* avoid op(...) */
	 f_is_prolog_symbol(c) ) )		/* avoid not-a: reads as the
						   prefix op, looks infix */
    return true;
  if ( (s->lastc&C_INFIX_OP) && c == '(' )
    return false;

  s->lastc &= ~C_MASK;

  int prefix = out_var_prefix(options);
  if ( prefix && s->lastc == prefix &&	/* avoid ?(a,x) -> a?x */
       f_is_prolog_identifier_continue(c) )
    return true;

  if ( ((f_is_prolog_identifier_continue(s->lastc) &&
	 f_is_prolog_identifier_continue(c)) ||
	(f_is_prolog_symbol(s->lastc) && f_is_prolog_symbol(c)) ||
	(c == '(' && !(isPunctW(s->lastc)||isBlank(s->lastc)) ) ||
	(c == '\'' && (isDigit(s->lastc))) ||
	(isquote(c, options) && s->lastc == c)
       ) )
    return true;

  return false;
}


static int			/* false, true, TRUE_WITH_SPACE */
PutOpenToken(int c, const write_options *options)
{ if ( needSpace(c, options) )
  { TRY(Putc(' ', options->out));
    return TRUE_WITH_SPACE;
  }

  return true;
}


static int			/* false, true, TRUE_WITH_SPACE */
PutToken(const char *s, const write_options *options)
{ if ( s[0] )
  { int rc;

    TRY(rc=PutOpenToken(s[0]&0xff, options));
    TRY(PutString(s, options->out));

    return rc;
  }

  return true;
}


/* PutVarPrefix() writes the var_prefix char of the output module before
 * a variable name that does not start with it, e.g., `?_123` or `?A`
 * if the prefix is `?`.
 */

static bool
PutVarPrefix(write_options *options)
{ int prefix = out_var_prefix(options);

  TRY(PutOpenToken(prefix, options));
  TRY(Putc(prefix, options->out));
  options->out->lastc = EOF;		/* no space after the prefix */

  return true;
}

/* PutVarName() writes the name of an unbound variable (_123) */

static bool
PutVarName(const char *name, write_options *options)
{ int prefix = out_var_prefix(options);

  if ( prefix && name[0] != prefix )
    TRY(PutVarPrefix(options));

  return !!PutToken(name, options);
}


static int			/* false, true, TRUE_WITH_SPACE */
PutTokenN(const char *s, size_t len, const write_options *options)
{ if ( len > 0 )
  { int rc;

    TRY(rc=PutOpenToken(s[0]&0xff, options));
    TRY(PutStringN(s, len, options->out));

    return rc;
  }

  return true;
}

static bool
PutElipsis(bool first, const write_options *options)
{ bool rc = true;

  if ( Scanrepresent(0x2026, options->out) == 0 )
  { if ( first && !(rc=PutOpenToken(0x2026, options)) )
      return false;
    if ( Sputcode(0x2026, options->out) == -1 )
      return false;
    return rc;
  } else
  { if ( first && !(rc=PutOpenToken('.', options)) )
      return false;
    TRY(PutString("...", options->out));
    return rc;
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Soft ellipses

A terminal for which the Prolog flag `ellipsis_term` is true can replace
an ellipsis by the text it stands for.   To that end, what exceeds the
options soft_max_depth(N) and soft_max_text(N) is written as

    ESC ] 8230 ; <hidden> ESC \ <label> ESC ] 8230 ; ESC \

Here, <label> is what the user sees and is replaced by <hidden>.  8230 is
the Unicode code point of the ellipsis.   As ESC can not appear in the
hidden text, an ellipsis inside <hidden> is written as

    SO <hidden> US <label> SI

This keeps the output linear in the size of  the term, regardless of the
nesting.  Quoted output has no control characters, so these are
unambiguous.

The hidden text is written before the label by the state machine of
writeTerm(), i.e., without buffering it or recursion.  Its size may be
exponential in the depth limit.  Therefore, one ellipsis hides at most
about MAX_HIDDEN characters and all ellipses of one write MAX_HIDDEN_TOTAL.
Beyond that we write normal ellipses.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define OSC_ELLIPSIS	 "\033]8230;"
#define OSC_ST		 "\033\\"
#define SO_OPEN		 0x0e
#define SO_LABEL	 0x1f
#define SO_CLOSE	 0x0f
#define MAX_HIDDEN	 50000
#define MAX_HIDDEN_TOTAL 500000

static bool
soft_ellipsis_stream(const write_options *options)
{ IOSTREAM *s = options->out;
  bool enabled;

  return ( ison(options, PL_WRT_QUOTED) &&
	   ison(options, PL_WRT_CHARESCAPES) &&
	   ison(s, SIO_ISATTY) &&
	   s->position &&
	   Scanrepresent(0x2026, s) == 0 &&
	   Scanrepresent(0x1f600, s) == 0 &&	/* i.e., Unicode */
	   PL_current_prolog_flag(ATOM_ellipsis_term, PL_BOOL, &enabled) &&
	   enabled );
}

/* If we cannot write soft ellipses, the soft limits are the limits */

static void
init_soft_limits(write_options *options)
{ int sdepth = options->soft_max_depth;
  int stext  = options->soft_max_text;

  if ( sdepth <= 0 || (options->max_depth && sdepth >= options->max_depth) )
    sdepth = 0;
  if ( stext < 0 || (options->max_text >= 0 && stext >= options->max_text) )
    stext = -1;

  if ( (sdepth || stext >= 0) && !soft_ellipsis_stream(options) )
  { if ( sdepth )
      options->max_depth = sdepth;
    if ( stext >= 0 )
      options->max_text = stext;
    sdepth = 0;
    stext  = -1;
  }

  options->soft_max_depth = sdepth;
  options->soft_max_text  = stext;
  options->soft.max_depth = sdepth;
}

/* Number of characters we may still hide.  Can be negative. */

static int64_t
hidden_room(const write_options *options)
{ int64_t room = MAX_HIDDEN_TOTAL - options->soft.total;

  if ( room > MAX_HIDDEN )
    room = MAX_HIDDEN;
  if ( options->soft.level )
    room -= options->out->position->charno - options->soft.start;

  return room;
}

static inline bool
hidden_full(const write_options *options)
{ return options->soft.level && hidden_room(options) <= 0;
}

/* Everything written until close_ellipsis() is hidden.  Preserves lastc,
 * such that the hidden text has the spaces it needs when it replaces the
 * label.  While writing hidden text the stream is not a terminal, which
 * stops portray/1 and friends from emitting escape sequences.
 */

static bool
open_ellipsis(write_options *options)
{ IOSTREAM *s = options->out;
  int lastc = s->lastc;

  options->truncated = true;
  if ( options->soft.level == 0 )
  { TRY(PutString(OSC_ELLIPSIS, s));
    options->soft.start = s->position->charno;
    clear(s, SIO_ISATTY);
  } else
  { TRY(Putc(SO_OPEN, s));
  }
  options->soft.level++;
  s->lastc = lastc;

  return true;
}

static bool
close_ellipsis(write_options *options, const char *prefix)
{ IOSTREAM *s = options->out;
  int lastc = s->lastc;
  bool rc;

  if ( --options->soft.level == 0 )
  { options->soft.total += s->position->charno - options->soft.start;
    set(s, SIO_ISATTY);
    rc = ( PutString(OSC_ST, s) &&
	   PutString(prefix, s) &&
	   PutElipsis(false, options) &&
	   PutString(OSC_ELLIPSIS OSC_ST, s) );
  } else
  { rc = ( Putc(SO_LABEL, s) &&
	   PutString(prefix, s) &&
	   PutElipsis(false, options) &&
	   Putc(SO_CLOSE, s) );
  }
  s->lastc = lastc;

  return rc;
}

/* Writing failed or raised.  Do not leave the terminal waiting for the
 * end of the hidden text.
 */

static void
abort_ellipsis(write_options *options)
{ if ( options->soft.level )
  { options->soft.level = 1;
    (void)close_ellipsis(options, "");
  }
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
PutOpenBrace()/PutCloseBrace() are used to put  additional braces around
a term to avoid an operator  precedence   problem.  If  the last emitted
character  is  alphanumerical,  there  should  be  a  space  before  the
openbrace to avoid interpretation as a term.   E.g. not (a,b) instead of
not(a,b).  Reported by Stefan.Mueller@dfki.de.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static int			/* false, true, TRUE_WITH_SPACE */
PutOpenBrace(const write_options *options)
{ int rc;

  TRY(rc=PutOpenToken('(', options));
  TRY(Putc('(', options->out));

  return rc;
}


static bool
PutCloseBrace(IOSTREAM *s)
{ return Putc(')', s);
}

/* Write `c` as part of a quoted atom or string.  Returns the number of
   characters written or -1 if the stream raised an error.
*/

static int
putQuoted(int c, int quote, int flags, IOSTREAM *stream)
{ if ( (flags & PL_WRT_CHARESCAPES) )
  { if ( c != 0 && !unicode_quoted_escape(c) && c != quote && c != '\\' &&
	 (!stream || Scanrepresent(c, stream) == 0) )
    { if ( !Putc(c, stream) )
	return -1;
    } else
    { char esc[10];			/* Longest is UXXXXXXXX */

      esc[1] = EOS;

      if ( c == quote )
      { esc[0] = (char)c;
      } else
      { switch(c)
	{ case 0:
	    esc[0] = '0';
	    esc[1] = '\\';
	    esc[2] = EOS;
	    break;
	  case 7:
	    esc[0] = 'a';
	    break;
	  case '\b':
	    esc[0] = 'b';
	    break;
	  case '\t':
	    esc[0] = 't';
	    break;
	  case '\n':
	    esc[0] = 'n';
	    break;
	  case 11:
	    esc[0] = 'v';
	    break;
	  case '\r':
	    esc[0] = 'r';
	    break;
	  case '\f':
	    esc[0] = 'f';
	    break;
	  case '\\':
	    esc[0] = '\\';
	    break;
	  default:
	    if ( (flags & PL_WRT_CHARESCAPES_UNICODE) )
	    { if ( c <= 0xffff )
		Ssprintf(esc, "u%04X", c);
	      else
		Ssprintf(esc, "U%08X", c);
	    } else
	    { Ssprintf(esc, "x%X\\", c);
	    }
	}
      }
      if ( !Putc('\\', stream) ||
	   !PutString(esc, stream) )
	return -1;

      return 1+(int)strlen(esc);		/* `esc` is ASCII */
    }
  } else
  { if ( !Putc(c, stream) )
      return -1;
    if ( c == quote )	/* write '' */
    { if ( !Putc(c, stream) )
	return -1;

      return 2;
    }
  }

  return 1;
}

#if O_ATTVAR
static bool
writeAttributes(term_t t, int prec, write_options *options, int flags)
{ term_t name  = PL_new_term_ref();
  term_t value = PL_new_term_ref();
  term_t att   = PL_new_term_ref();

  for(bool first=true; PL_is_functor(t, FUNCTOR_att3); first = false)
  { _PL_get_arg(1, t, name);
    _PL_get_arg(2, t, value);
    _PL_get_arg(3, t, t);

    if ( !first && !PutComma(options) )
      return false;
    if ( !PL_cons_functor(att, FUNCTOR_colon2, name, value) ||
	 !writeTerm(att, 999, options, W_COMPOUND_ARG) )
      return false;
  }
  if ( !PL_get_nil(t) &&
       !writeTerm(t, 999, options, W_COMPOUND_ARG) )
    return false;

  PL_reset_term_refs(name);
  return true;
}

/* True if we are writing the attributes of `av`, i.e., `av` is in
 * the list `attvars`.
 */

static bool
writing_attvar(term_t av, term_t attvars)
{ GET_LD
  term_t l, h;

  if ( !attvars ||
       !(l=PL_copy_term_ref(attvars)) ||
       !(h=PL_new_term_ref()) )
    return false;

  while( PL_get_list(l, h, l) )
  { if ( PL_compare(h, av) == 0 )
      return true;
  }

  return false;
}

static bool
writeAttVar(term_t av, write_options *options)
{ GET_LD
  char buf[32];

  TRY(PutVarName(varName(av, buf), options));

  if ( (options->flags & PL_WRT_ATTVAR_DOTS) )
  { return (Putc('{', options->out) &&
	    PutElipsis(false, options) &&
	    Putc('}', options->out));
  } else if ( (options->flags & PL_WRT_ATTVAR_WRITE) )
  { fid_t fid;
    term_t a, attvars;
    term_t outer = options->attvars;
    bool rc;

    if ( !(fid = PL_open_foreign_frame()) )
      return false;
    if ( (rc = writing_attvar(av, outer)) )
    { PL_close_foreign_frame(fid);	/* cycle: name only */
      return true;
    }

    if ( (a=PL_new_term_ref()) &&
	 (attvars=PL_new_term_ref()) &&
	 PL_get_attr(av, a) &&
	 (outer ? PL_put_term(attvars, outer) : PL_put_nil(attvars)) &&
	 PL_cons_list(attvars, av, attvars) )
    { options->attvars = attvars;
      rc = ( Putc('{', options->out) &&
	     writeAttributes(a, 1200, options, W_TOP) &&
	     Putc('}', options->out) );
      options->attvars = outer;
    }
    PL_close_foreign_frame(fid);

    return rc;
  } else if ( (options->flags & PL_WRT_ATTVAR_PORTRAY) &&
	      GD->halt.cleaning <= CLN_PROLOG )
  { predicate_t pred;
    IOSTREAM *old;
    wakeup_state wstate;
    int rc;

    pred = _PL_predicate("portray_attvar", 1, "$attvar",
			 &GD->procedures.portray_attvar1);

    if ( !enterPortray() )
      return false;
    if ( !saveWakeup(&wstate, true) )
      return false;
    old = Scurout;
    Scurout = options->out;
    rc = PL_call_predicate(NULL, PL_Q_NODEBUG|PL_Q_PASS_EXCEPTION, pred, av);
    if ( rc != true && !PL_exception(0) )
      rc = true;
    Scurout = old;
    restoreWakeup(&wstate);
    leavePortray();

    return rc;
  }

  succeed;
}
#endif


static bool
writeBlob(atom_t a, write_options *options)
{ Atom atom = atomValue(a);
  unsigned char const *s, *e;

/* For PL_BLOB_NOCOPY, `name' is the foreign object and `length' describes
   what it retains rather than how much of it we may read.  Dumping it is
   not ours to do: print the handle.  Such a type should define write().
*/
  if ( ison(atom->type, PL_BLOB_NOCOPY) )
    return Sfprintf(options->out, "<#%p>", atom->name) >= 0;

  TRY(PutString("<#", options->out));
  s = (unsigned char const *)atom->name;
  for (e = s + atom->length; s != e; s++)
  { static char *digits = "0123456789abcdef";

    TRY(Putc(digits[(*s >> 4) & 0xf], options->out));
    TRY(Putc(digits[(*s     ) & 0xf], options->out));
  }

  return PutString(">", options->out);
}


/* A blob whose data was released using PL_free_blob().  Its type's
   write() must not be called: it would dereference the object that is
   gone.  We print <Type>(freed), which keeps the type visible and is
   acceptable to read_term/2,3 using blob(dead).
*/

static bool
writeReleasedBlob(atom_t a, write_options *options)
{ Atom atom = atomValue(a);

  return ( PutString("<", options->out) &&
	   PutString(atom->type->name, options->out) &&
	   PutString(">(freed)", options->out) );
}


static const wchar_t *
wcs_backskip(const wchar_t *s, size_t len)
{
#if SIZEOF_WCHAR_T == 2
  while(len-- > 0)
  { s--;
    if ( IS_UTF16_TRAIL(s[0]) )
      s--;
  }
  return s;
#else
  return s-len;
#endif
}

static bool
write_chars(const char *str, size_t len, int quote, write_options *options)
{ if ( quote )
  { const unsigned char *s = (const unsigned char*)str;
    const unsigned char *e = &s[len];

    while(s<e)
    { int chr = *s++;

      if ( putQuoted(chr, quote, options->flags, options->out) < 0 )
	return false;
    }

    return true;
  } else
  { return PutStringN(str, len, options->out);
  }
}

static bool
write_wchars(const wchar_t *s, size_t len, int quote, write_options *options)
{ if ( quote )
  { while(len-- > 0)
    { int chr;

      s = get_wchar(s, &chr);

      if ( putQuoted(chr, quote, options->flags, options->out) < 0 )
	return false;
    }
    return true;
  } else
  { return PutWStringN(s, len, options->out);
  }
}


/* write_hidden() writes the text of an atom or string that is hidden by
 * a soft ellipsis: all but `pl' characters at the start and `sl' at the
 * end.  If `max' >= 0, `max' is the limit for the entire text.
 */

static bool
write_hidden(PL_chars_t *txt, size_t len, int pl, int sl, int64_t max,
	     int quote, write_options *options)
{ bool all = (max < 0 || (int64_t)len <= max);
  size_t hsl = all ? 0 : (size_t)(max/2);	/* as in writeText() */
  size_t hpl = all ? 0 : (size_t)max-hsl;

  TRY(open_ellipsis(options));
  if ( txt->encoding == ENC_ISO_LATIN_1 )
  { const char *s = (const char*)txt->text.t;

    if ( all )
    { TRY(write_chars(s+pl, len-sl-pl, quote, options));
    } else
    { TRY(write_chars(s+pl, hpl-pl, quote, options) &&
	  PutElipsis(false, options) &&
	  write_chars(s+len-hsl, hsl-sl, quote, options));
    }
  } else
  { const wchar_t *s = txt->text.w;
    const wchar_t *e = &s[txt->length];
    int c;

    for(int i=0; i<pl; i++)
      s = get_wchar(s, &c);
    if ( all )
    { TRY(write_wchars(s, len-sl-pl, quote, options));
    } else
    { TRY(write_wchars(s, hpl-pl, quote, options) &&
	  PutElipsis(false, options) &&
	  write_wchars(wcs_backskip(e, hsl), hsl-sl, quote, options));
    }
  }

  return close_ellipsis(options, "");
}


static int					/* false, true, TRUE_WITH_SPACE */
writeText(PL_chars_t *txt, int quote, write_options *options)
{ int rc = true;
  size_t len = PL_text_length(txt);

  if ( len == 0 )
    return true;

  int64_t max = options->max_text;
  bool soft = false;

  if ( options->soft.level )
  { int64_t room = hidden_room(options);

    if ( room < 0 )
      room = 0;
    if ( max < 0 || max > room )
      max = room;
  }
  if ( options->soft_max_text >= 0 &&
       (max < 0 || options->soft_max_text < max) &&
       len > options->soft_max_text )
  { int64_t room = hidden_room(options);

    if ( room > 0 )
    { soft = true;
      if ( max < 0 || max > options->soft_max_text + room )
	max = options->soft_max_text + room;
    } else
      max = options->soft_max_text;
  }

  if ( max >= 0 )
  { if ( soft || len > max )
    { int mt = soft ? options->soft_max_text : (int)max;
      int sl = min(mt, mt/2);		/* suffix len */
      int pl = mt-sl;			/* prefix len */
      bool quoted_ellipsis = false;

      options->truncated = true;

      if ( !quote && ison(options, PL_WRT_QUOTED) )
      { quoted_ellipsis = true;
	quote = '\'';
	TRY( (rc=PutOpenToken(quote, options)) &&
	     Putc(quote, options->out) );
      }

      switch(txt->encoding)
      { case ENC_ISO_LATIN_1:
	{ const char *s = (const char*)txt->text.t;
	  if ( pl > 0 )
	  { if ( !quote )
	      TRY(rc=PutOpenToken((unsigned char)s[0], options));
	    TRY(write_chars(s, pl, quote, options));
	  }
	  if ( soft )			/* implies quote */
	    TRY(write_hidden(txt, len, pl, sl, max, quote, options));
	  else if ( pl > 0 )
	    TRY(PutElipsis(false, options));
	  else
	    TRY(rc=PutElipsis(true, options));
	  TRY(write_chars(s+len-sl, sl, quote, options));
	  break;
	}
	case ENC_WCHAR:
	{ const wchar_t *s = txt->text.w;
	  const wchar_t *e = &s[txt->length];
	  const wchar_t *suffix = wcs_backskip(e, sl);

	  if ( pl > 0 )
	  { int c;
	    get_wchar(s, &c);
	    if ( !quote )
	      TRY(rc = PutOpenToken(c, options));
	    TRY(write_wchars(s, pl, quote, options));
	  }
	  if ( soft )			/* implies quote */
	    TRY(write_hidden(txt, len, pl, sl, max, quote, options));
	  else if ( pl > 0 )
	    TRY(PutElipsis(false, options));
	  else
	    TRY(rc=PutElipsis(true, options));
	  TRY(write_wchars(suffix, sl, quote, options));
	  break;
	}
        default:
	  assert(0);
	  return false;
      }
      if ( rc && quoted_ellipsis )
	TRY(Putc(quote, options->out));
      return rc;
    }
  }

  switch(txt->encoding)
  { case ENC_ISO_LATIN_1:
    { const char *s = (const char*)txt->text.t;
      if ( !quote )
	TRY(rc=PutOpenToken((unsigned char)s[0], options));
      TRY(write_chars(s, len, quote, options));
      return rc;
    }
    case ENC_WCHAR:
    { const wchar_t *s = (const wchar_t*)txt->text.t;
      if ( !quote )
	TRY(rc=PutOpenToken(s[0], options));
      TRY(write_wchars(s, len, quote, options));
      return rc;
    }
    default:
      assert(0);
      return false;
  }
}


static int				/* false, true or TRUE_WITH_SPACE */
writeAtom(atom_t a, write_options *options)
{ Atom atom = atomValue(a);

  if ( (options->flags & PL_WRT_BLOB_PORTRAY) &&
       isoff(atom->type, PL_BLOB_TEXT) &&
       GD->halt.cleaning <= CLN_PROLOG &&
       a != ATOM_nil )
  { GET_LD
    int rc;
    fid_t fid;
    term_t av;

    if ( !(fid = PL_open_foreign_frame()) )
      return false;
    av = PL_new_term_ref();
    PL_put_atom(av, a);
    rc = callPortray(av, 1200, options);
    PL_close_foreign_frame(fid);
    switch(rc)
    { case true:
	return true;
      case false:
	break;
      default:
	return false;				/* error */
    }
  }

  if ( !atom->name )				/* released by PL_free_blob() */
    return writeReleasedBlob(a, options);

  if ( atom->type->write_ex )
    return ((*atom->type->write_ex)(a, options) &&
	    !Sferror(options->out));
  if ( atom->type->write )
    return ((*atom->type->write)(options->out, a, options->flags) &&
	    !Sferror(options->out));
  if ( isoff(atom->type, PL_BLOB_TEXT) )
    return writeBlob(a, options);

  PL_chars_t text;

  if ( !get_atom_text(a, &text) )
  { assert(0);
    return false;
  }

  if ( ison(options, PL_WRT_QUOTED) )
  { int t = atomType(a, options);
    if ( t != AT_QUOTE && t != AT_FULLSTOP && atom_has_combining(a) )
      t = AT_QUOTE;
    switch( t )
    { case AT_LOWER:
      case AT_SYMBOL:
      case AT_SOLO:
      case AT_SPECIAL:
	return writeText(&text, 0, options);
      case AT_QUOTE:
      case AT_FULLSTOP:
      default:
      { int rc;
	int quote = '\'';

	if ( !( (rc=PutOpenToken(quote, options)) &&
		Putc(quote, options->out) &&
		writeText(&text, quote, options) &&
		Putc(quote, options->out) ) )
	  return false;

	return rc;
      }
    }
  } else
  { return writeText(&text, 0, options);
  }
}


bool
writeAtomToStream(IOSTREAM *s, atom_t atom)
{ write_options options = WRITE_OPTIONS_DEFAULTS;

  options.out = s;
  options.module = MODULE_user;

  return !!writeAtom(atom, &options);
}


/* writeAtomText() writes `text` to `s` as an atom, quoting and escaping
   it if that is needed to read it back.  `len` is the length in bytes or
   (size_t)-1 if `text` is 0-terminated.  Returns the number of
   characters written or -1.

   This implements the %As of Svfprintf(), which allows a blob write()
   callback to emit a name, file name, pattern, etc. without creating a
   Prolog term.  It does not create atoms and does not call Prolog, so it
   is safe to use while the atom table is being scanned.  Note that it
   always quotes if that is needed: the output must be readable
   regardless of the write options that got us here.  See section "BLOBS"
   in the manual.
*/

ssize_t
writeAtomText(IOSTREAM *s, const char *text, size_t len, IOENC enc)
{ const int flags = PL_WRT_CHARESCAPES;
  const char *p = text;
  const char *e;
  ssize_t printed = 0;

  if ( len == (size_t)-1 )
    len = ( enc == ENC_WCHAR
	    ? wcslen((const wchar_t*)text)*sizeof(wchar_t)
	    : strlen(text) );
  e = &text[len];

  if ( unquoted_text(text, len, enc, s, flags) &&
       !text_has_combining(text, len, enc) )
  { while(p<e)
    { int c = text_next_char(&p, enc);

      if ( !Putc(c, s) )
	return -1;
      printed++;
    }
  } else
  { int quote = '\'';

    if ( !Putc(quote, s) )
      return -1;
    printed++;

    while(p<e)
    { int c = text_next_char(&p, enc);
      int n;

      if ( (n=putQuoted(c, quote, flags, s)) < 0 )
	return -1;
      printed += n;
    }

    if ( !Putc(quote, s) )
      return -1;
    printed++;
  }

  return printed;
}

bool
writeUCSAtom(atom_t atom, void *context)
{ write_options *options = context;
  PL_chars_t text;

  if ( !get_atom_text(atom, &text) )
  { assert(0);
    return false;
  }

  if ( (options->flags&PL_WRT_QUOTED) &&
       (!unquoted_atomW(atom, options->out, options->flags) ||
	atom_has_combining(atom)) )
  { pl_wchar_t quote = L'\'';

    return ( PutOpenToken(quote, options) &&
	     Putc(quote, options->out) &&
	     writeText(&text, quote, options) &&
	     Putc(quote, options->out) );
  } else
  { PL_chars_t text;

    if ( !get_atom_text(atom, &text) )
    { assert(0);
      return false;
    }

    return writeText(&text, 0, options);
  }

  return true;
}

#ifdef O_RESERVED_SYMBOLS
bool
writeReservedSymbol(IOSTREAM *fd, atom_t atom, int flags)
{ Atom a = atomValue(atom);
  const char *s = a->name;
  size_t len = a->length;
  const char *e = &s[len];
  write_options options = {.out = fd};

  if ( atom == ATOM_nil )
    return !!PutToken("[]", &options);

  if ( (flags&PL_WRT_QUOTED) )
  { char quote = '\'';

    if ( PutOpenToken('C', &options) &&
	 Putc('C', fd) &&
	 Putc(quote, fd) )
    { while(s < e)
      { if ( putQuoted(*s++, quote, flags, fd) < 0 )
	  return false;
      }

      return Putc(quote, fd);
    }
  }

  if ( s < e && !PutOpenToken(s[0], &options) )
    return false;
  for( ; s<e; s++)
  { if ( !Putc(*s, fd) )
      return false;
  }

  return true;
}
#endif


#if O_STRING

static bool
writeString(term_t t, write_options *options)
{ GET_LD
  PL_chars_t txt;
  bool rc = true;

  PL_STRINGS_MARK();
  PL_get_text(t, &txt, CVT_STRING);

  if ( ison(options, PL_WRT_QUOTED) )
  { int quote;

    if ( ison(options, PL_WRT_BACKQUOTED_STRING) )
      quote = '`';
    else
      quote = '"';

    rc = ( PutOpenToken(quote, options) &&
	   Putc(quote, options->out) &&
	   writeText(&txt, quote, options) &&
	   Putc(quote, options->out) );
  } else
  { rc = writeText(&txt, 0, options);
  }

  PL_free_text(&txt);
  PL_STRINGS_RELEASE();

  return rc;
}

#endif /*O_STRING*/


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Formatting a float. This used  to  use   sprintf(),  but  there  are two
problems with this. First of all, this uses the current locale, which is
complicated to avoid. Second, it does not provide a mode that guarantees
reliable read-back. Using %g gets closest,   but %.15g doesn't guarantee
read-back and %.17g does, but prints 0.1 as 0.100..001, etc.

This uses dtoa.c. See pl-dtoa.c for how this is packed into SWI-Prolog.

TBD: The number of cases are large. We should see whether it is possible
to clean this up a bit. The 5 cases   as  such are real: there is no way
around these.

NaN         and         Inf         printing           based          on
http://eclipseclp.org/Specs/core_update_float.html, with comments   from
Joachim Schimpf.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#ifdef HAVE_IEEE754_H
#include <ieee754.h>
#else
union ieee754_double
{ double d;
  struct
  {
#ifdef WORDS_BIGENDIAN
    unsigned int negative:1;
    unsigned int exponent:11;
    unsigned int mantissa0:20;
    unsigned int mantissa1:32;
#else
#ifdef FLOAT_WORDS_BIGENDIAN
    unsigned int mantissa0:20;
    unsigned int exponent:11;
    unsigned int negative:1;
    unsigned int mantissa1:32;
#else
    unsigned int mantissa1:32;
    unsigned int mantissa0:20;
    unsigned int exponent:11;
    unsigned int negative:1;
#endif
#endif
  } ieee;
};
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Joachim Schimpf: The exponent is  stored  with   a  "bias"  of  1023, so
3ff=1023 means 0. And 0 means that the   mantissa is to be multiplied by
2^0 = 1, maybe that's where my confusion came from...

To add to the confusion, the mantissa  is a "hidden bit" representation,
i.e. its actual value is 1.<the 52 bits   actually  stored>, so with a 0
exponent the value of the resulting number is always >= 1 and < 2.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

double
NaN_value(double f)
{ union ieee754_double u;

  u.d = f;
  assert(u.ieee.exponent == 0x7ff);	/* NaN exponent */
  u.ieee.exponent = 0x3ff;

  return u.d;
}


strnumstat
make_nan(double *f)
{ union ieee754_double u;

  u.d = *f;
  u.ieee.exponent = 0x7ff;		/* NaN exponent */
  if ( isnan(u.d) )
  { *f = u.d;
    return NUM_OK;
  }

  return NUM_CONSTRANGE;		/* 1.0NaN is in fact 1.0Inf */
}


static size_t
writeNaN(char *buf, size_t len, double f)
{ size_t sz = format_float(buf, len, NaN_value(f), 3, 'e');

  if ( sz+4 < len )
    strcpy(buf+sz, "NaN");
  return sz+3;
}

static size_t
writeINF(char *buf, size_t len, double f)
{ number n;

  n.value.f = f;
  n.type = V_FLOAT;

  if ( ar_signbit(&n) < 0 )
  { if ( len >= 8 )
      strcpy(buf, "-1.0Inf");
    return 7;
  } else
  { if ( len >= 7 )
      strcpy(buf, "1.0Inf");
    return 6;
  }
}


static size_t
format_special_float(char *buf, size_t len, double f)
{ switch(fpclassify(f))
  { case FP_NAN:
      return writeNaN(buf, len, f);
    case FP_INFINITE:
      return writeINF(buf, len, f);
  }

  return 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Format a float in fixed point or exponential notation with the minimal
number of digits such that it is read back to the same value.

Parameters:
  - `buf` is where the result is stored.
  - `size` is the size of `buf`
  - `f` is the float to be formatted
  - `N` is the number as used by format `~Nh`.  See format/2.
  - `E` is 'e' or 'E'

Return:
  - Number of characters output, minus the terminating 0
  - If truncated, the return value >= size
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

size_t
format_float(char *buf, size_t size, double f, int N, char E)
{ char *end, *o=buf, *s;
  int decpt, sign;
  size_t sz;
  char *limit = &buf[size];

  if ( (sz=format_special_float(buf, size, f)) )
    return sz;

  s = dtoa(f, 0, 30, &decpt, &sign, &end);
  DEBUG(MSG_WRITE_FLOAT,
	Sdprintf("dtoa(): decpt=%d, sign=%d, len = %d, '%s'\n",
		 decpt, sign, end-s, s));

#undef OUT				/* minwindef.h */
#define OUT(c) \
	do { if ( o<limit ) *o++ = (c); else o++; } while(0)
#define OUTN(s,n) \
	do { if ( o+(n) <= limit ) memcpy(o, s, (n)); o+=(n); } while(0)
#define OUTS(s) OUTN(s, strlen(s))

  if ( sign )
    OUT('-');

  if ( decpt <= 0 )			/* decimal dot before */
  { int e = decpt-1;
    if ( N < 0 || e < -N-1 )
    { OUT(s[0]);
      OUT('.');
      if ( end-s > 1 )
      { OUTN(s+1, end-s-1);
      } else
	OUT('0');
      char eb[16];
      snprintf(eb, sizeof(eb), "%c%03d", E, e);
      OUTS(eb);
    } else
    { int i;

      OUT('0');
      OUT('.');
      for(i=0; i < -decpt; i++)
	OUT('0');
      OUTN(s, end-s);
    }
  } else if ( N >=0 && end-s > decpt ) /* decimal dot inside */
  { OUTN(s, decpt);
    OUT('.');
    OUTN(s+decpt, end-s-decpt);
  } else				/* decimal dot after */
  { int i;
    int d = (int)(end-s);
    int trailing = decpt-d;
    int exp = trailing+d-1;

    DEBUG(MSG_WRITE_FLOAT,
	  Sdprintf("trailing = %d; exp=%d; d=%d; N=%d\n",
		   trailing, exp, d, N));
    if ( N < 0 || exp >= N+d )	/* over precision: use eE */
    { OUT(s[0]);
      OUT('.');
      if ( d > 1 )
      { OUTN(s+1, d-1);
      } else
	OUT('0');
      char eb[16];
      snprintf(eb, sizeof(eb), "%c+%02d", E, exp);
      OUTS(eb);
    } else				/* within precision trail with .0 */
    { OUTN(s, end-s);

      for(i=d; i<decpt; i++)
	OUT('0');
      OUT('.');
      OUT('0');
    }
  }

#undef OUTN
#undef OUTS
#undef OUT

  freedtoa(s);

  if ( o < limit )
    *o = 0;
  else if ( size > 0 )
    buf[size-1] = 0;
  return o-buf;
}

#ifdef O_BIGNUM
static bool
mpz_get_str_ex(char *buf, int base, mpz_t mpz)
{ int rc;

  /* mpz_get_str() can perform large intermediate allocations */
  EXCEPTION_GUARDED({ mpz_get_str(buf, 10, mpz);
                      rc = true;
		    },
		    { rc = false;
		    });

  return rc;
}


#define writeMPZ(mpz, options) LDFUNC(writeMPZ, mpz, options)
static bool
writeMPZ(DECL_LD mpz_t mpz, write_options *options)
{ char tmp[1024];
  char *buf;
  size_t sz = (mpz_sizeinbase(mpz, 2)*10)/3 + 10; /* log2(10)=3.322 */
  bool rc;

  if ( sz <= sizeof(tmp) )
    buf = tmp;
  else if ( !(buf = tmp_malloc(sz)) )
    return PL_no_memory();

  if ( LD->gmp.context )
  { rc = mpz_get_str_ex(buf, 10, mpz);
  } else
  { AR_CTX;
    AR_BEGIN();
    rc = mpz_get_str_ex(buf, 10, mpz);
    AR_END();
  }

  rc = rc && PutToken(buf, options);
  if ( buf != tmp )
    tmp_free(buf);

  return rc;
}
#endif

static bool
separate_number(IOSTREAM *s, Number n, PL_chars_t *fmt)
{ int c;

  if ( fmt->length > 0 )
  { size_t i = 0;
    c = text_next_code(fmt, &i);
  } else
    c = -1;

  if ( !(c >= 0 && c != '~') )
    c = ar_signbit(n) < 0 ? '-' : '0';

  write_options options = {.out = s};
  if ( needSpace(c, &options) )
    return Putc(' ', s);

  return true;
}

#define writeNumber(t, options) LDFUNC(writeNumber, t, options)

static bool
writeNumber(DECL_LD term_t t, write_options *options)
{ number n;

  PL_get_number(t, &n);

  switch(n.type)
  { case V_INTEGER:
    case V_FLOAT:
#ifdef O_BIGNUM
    case V_MPZ:
#endif
    { PL_chars_t fmt;

      get_atom_text(n.type == V_FLOAT ? options->float_format
				      : options->integer_format,
		    &fmt);
      if ( !separate_number(options->out, &n, &fmt) )
	return false;

      return do_format(options->out, &fmt, 1, t, options->module);
    }
#ifdef O_BIGNUM
    case V_MPQ:
    { mpz_t num, den;			/* num/den */
      char sep = ison(options, PL_WRT_RAT_NATURAL) ? '/' : 'r';
      number copy;			/* n is on the global stack, which */
      bool rc;				/* may move while writing */

      cpNumber(&copy, &n);
      num[0] = *mpq_numref(copy.value.mpq);
      den[0] = *mpq_denref(copy.value.mpq);
      rc = ( writeMPZ(num, options) &&
	     Sputcode(sep, options->out) != EOF &&
	     (options->out->lastc = EOF) &&
	     writeMPZ(den, options) );
      clearNumber(&copy);
      return rc;
    }
#endif
    default:
      assert(0);
      return false;			/* make compiler happy */
  }
}



static bool
writePrimitive(term_t t, write_options *options)
{ GET_LD
  atom_t a;
  char buf[32];

#if O_ATTVAR
  if ( PL_is_attvar(t) )
    return writeAttVar(t, options);
#endif

  if ( PL_is_variable(t) )
    return PutVarName(varName(t, buf), options);

  if ( PL_get_atom(t, &a) )
    return !!writeAtom(a, options);

  if ( PL_is_number(t) )		/* beware of automatic conversion */
    return writeNumber(t, options);

#if O_STRING
  if ( PL_is_string(t) )
    return writeString(t, options);
#endif /* O_STRING */

  assert(0);
  fail;
}


#define pl_nl(stream) LDFUNC(pl_nl, stream)
static bool
pl_nl(DECL_LD term_t stream)
{ IOSTREAM *s;

  if ( getTextOutputStream(stream, &s) )
  { Sputcode('\n', s);
    return streamStatus(s);
  }

  return false;
}


static
PRED_IMPL("nl", 1, nl, PL_FA_ISO)
{ PRED_LD

  return pl_nl(A1);
}

static
PRED_IMPL("nl", 0, nl, PL_FA_ISO)
{ PRED_LD

  return pl_nl(0);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Call user:portray/1 if defined.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
put_write_options(term_t opts_in, write_options *options)
{ GET_LD
  term_t newlist = PL_new_term_ref();
  term_t precopt = PL_new_term_ref();
  fid_t fid = PL_open_foreign_frame();
  term_t head = PL_new_term_ref();
  term_t tail = PL_copy_term_ref(opts_in);
  term_t newhead = PL_new_term_ref();
  term_t newtail = PL_copy_term_ref(newlist);
  bool rc = true;

  while(rc && PL_get_list(tail, head, tail))
  { if ( !PL_is_functor(head, FUNCTOR_priority1) )
      rc = ( PL_unify_list(newtail, newhead, newtail) &&
	     PL_unify(newhead, head) );
  }

  if ( rc )
  { rc = ( PL_unify_list(newtail, head, newtail) &&
	   PL_unify_functor(head, FUNCTOR_priority1) &&
	   PL_get_arg(1, head, precopt) &&
	   PL_unify_nil(newtail) );
  }
  if ( rc )
  { options->write_options = newlist;
    options->prec_opt = precopt;
  }

  PL_close_foreign_frame(fid);
  return rc;
}


static bool
enterPortray(DECL_LD)
{ if ( LD->IO.portray_nesting >= MAX_PORTRAY_NESTING )
    return PL_resource_error("portray_nesting");
  LD->IO.portray_nesting++;
  return true;
}


static void
leavePortray(DECL_LD)
{ LD->IO.portray_nesting--;
}


/* returns: -1: error, false: failed, true: succeeded
*/

static int
callPortray(term_t arg, int prec, write_options *options)
{ predicate_t pred;

  if ( GD->halt.cleaning > CLN_PROLOG )
    fail;				/* avoid dangerous callbacks */

  if ( options->portray_goal )
  { pred = _PL_predicate("call", 3, "user", &GD->procedures.call3);
  } else
  { pred = _PL_predicate("portray", 1, "user", &GD->procedures.portray);
    if ( !isImplemented(pred->definition) )
      return false;
  }

  { GET_LD
    wakeup_state wstate;
    IOSTREAM *old = Scurout;
    int rval;
    term_t av;

    if ( !enterPortray() )
      return -1;
    if ( !saveWakeup(&wstate, true) )
      return -1;
    Scurout = options->out;
    if ( options->portray_goal )
    { av = PL_new_term_refs(3);

      PL_put_term(av+0, options->portray_goal);
      PL_put_term(av+1, arg);
      PL_unify_integer(options->prec_opt, prec);
      PL_put_term(av+2, options->write_options);
    } else
    { av = arg;
    }
    rval = PL_call_predicate(NULL, PL_Q_NODEBUG|PL_Q_PASS_EXCEPTION,
			     pred, av);
    if ( !rval && PL_exception(0) )
      rval = -1;
    Scurout = old;
    restoreWakeup(&wstate);
    leavePortray();

    return rval;
  }

  fail;
}


#define isBlockOp(t, arg, functor) LDFUNC(isBlockOp, t, arg, functor)
static bool
isBlockOp(DECL_LD term_t t, term_t arg, atom_t functor)
{ if ( functor == ATOM_nil || functor == ATOM_curl )
  { _PL_get_arg(1, t, arg);
    if ( (functor == ATOM_nil  && PL_is_pair(arg)) ||
	 (functor == ATOM_curl && PL_is_functor(arg, FUNCTOR_curl1)) )
      return true;
  }

  return false;
}


		 /*******************************
		 *	   WRITE A SUBTERM	*
		 *******************************/

/* sub_term() asks writeTerm() to write `t` next and to resume the
   current level as `kind` when it is done.
*/

static int
sub_term(wframe *f, wf_kind kind, wsub *sub, term_t t, int prec, int flags)
{ f->kind    = kind;
  sub->t     = t;
  sub->prec  = prec;
  sub->flags = flags;

  return WF_SUB;
}


		 /*******************************
		 *	       LISTS		*
		 *******************************/

/* Tail is a term reference to the remainder of the list.  Note that the
   `[a,b|c]` notation writes the elements as subterms, while the dotted
   notation writes `'[|]'(a,'[|]'(b,c))`, closing all brackets at the
   end.
*/

#define writeDotListHead(options, f, sub) \
	LDFUNC(writeDotListHead, options, f, sub)

static int
writeDotListHead(DECL_LD write_options *options, wframe *f, wsub *sub)
{ term_t head = f->u.list.head;
  term_t l    = f->u.list.list;

  PL_get_list(l, head, l);
  if ( ison(options, PL_WRT_DOTLISTS) )
  { if ( !PutToken(".", options) )
      return false;
  } else
  { if ( !writeAtom(ATOM_dot, options) )
      return false;
  }

  if ( !Putc('(', options->out) )
    return false;

  return sub_term(f, WF_DOT_HEAD, sub, head, 999, W_COMPOUND_ARG);
}


#define writeListStart(list, options, f, sub) \
	LDFUNC(writeListStart, list, options, f, sub)

static int
writeListStart(DECL_LD term_t list, write_options *options,
	       wframe *f, wsub *sub)
{ term_t head = PL_new_term_ref();
  term_t l    = PL_copy_term_ref(list);

  f->u.list.head   = head;
  f->u.list.list   = l;
  f->u.list.parens = 0;
  f->u.list.ellipses = 0;

  if ( isoff(options, PL_WRT_DOTLISTS|PL_WRT_NO_LISTS) )
  { if ( !Putc('[', options->out) )
      return false;
    PL_get_list(l, head, l);

    return sub_term(f, WF_LIST_ELEM, sub, head, 999, W_LIST_ARG);
  }

  return writeDotListHead(options, f, sub);
}


/* True if the remainder of a list is not worth an ellipsis: the tail of a
 * partial list or a single last element that is short.
 */

static bool
is_short_tail(term_t l, const write_options *options)
{ GET_LD

  if ( PL_is_functor(l, FUNCTOR_dot2) )
  { term_t tmp = PL_new_term_ref();
    bool rc;

    _PL_get_arg(2, l, tmp);
    rc = PL_get_nil(tmp);
    if ( rc )
    { _PL_get_arg(1, l, tmp);
      rc = is_short_term(tmp, options);
    }
    PL_reset_term_refs(tmp);

    return rc;
  }

  return is_short_term(l, options);
}


/* Close the soft ellipses that hide the remainder of a list and the list */

static bool
writeListEnd(write_options *options, wframe *f)
{ for( ; f->u.list.ellipses > 0; f->u.list.ellipses-- )
  { options->soft.max_depth -= options->soft_max_depth;
    TRY(close_ellipsis(options, "|"));
  }

  return Putc(']', options->out);
}


#define writeListElemDone(options, f, sub) \
	LDFUNC(writeListElemDone, options, f, sub)

static int
writeListElemDone(DECL_LD write_options *options, wframe *f, wsub *sub)
{ term_t head = f->u.list.head;
  term_t l    = f->u.list.list;

  if ( PL_get_nil(l) )
    return writeListEnd(options, f);

  options->depth++;
  bool hard = ( options->max_depth &&
		options->depth >= options->max_depth );
  bool soft = ( options->soft.max_depth &&
		options->depth >= options->soft.max_depth );
  if ( (hard || soft) && is_short_tail(l, options) )
    hard = soft = false;
  if ( hard ||
       hidden_full(options) ||
       (soft && hidden_room(options) <= 0) )
  { options->truncated = true;
    return ( Putc('|', options->out) &&
	     PutElipsis(false, options) &&
	     writeListEnd(options, f) );
  }
  if ( soft )
  { TRY(open_ellipsis(options));
    options->soft.max_depth += options->soft_max_depth;
    f->u.list.ellipses++;
  }

  if ( !PL_is_functor(l, FUNCTOR_dot2) )
  { if ( !Putc('|', options->out) )
      return false;

    return sub_term(f, WF_LIST_TAIL, sub, l, 999, W_LIST_TAIL);
  }

  if ( !PutComma(options) )
    return false;
  PL_get_list(l, head, l);

  return sub_term(f, WF_LIST_ELEM, sub, head, 999, W_LIST_ARG);
}


static bool
writeCloseParens(write_options *options, wframe *f)
{ size_t parens = f->u.list.parens;

  while(parens-- > 0)
  { if ( !Putc(')', options->out) )
      return false;
  }

  return true;
}


#define writeDotHeadDone(options, f, sub) \
	LDFUNC(writeDotHeadDone, options, f, sub)

static int
writeDotHeadDone(DECL_LD write_options *options, wframe *f, wsub *sub)
{ term_t l = f->u.list.list;

  if ( !PutComma(options) )
    return false;
  f->u.list.parens++;

  if ( PL_get_nil(l) )
  { if ( !PutToken("[]", options) )
      return false;

    return writeCloseParens(options, f);
  }

  if ( ++options->depth >= options->max_depth && options->max_depth &&
       !is_short_term(l, options) )
  { options->truncated = true;
    if ( !PutElipsis(true, options) )
      return false;

    return writeCloseParens(options, f);
  }

  if ( !PL_is_functor(l, FUNCTOR_dot2) ||
       (options->soft.max_depth &&	/* writeTerm() hides the tail */
	options->depth >= options->soft.max_depth) )
    return sub_term(f, WF_DOT_TAIL, sub, l, 999, W_COMPOUND_ARG);

  return writeDotListHead(options, f, sub);
}


		 /*******************************
		 *	       DICTS		*
		 *******************************/

#define writeDictKey(options, f, sub) LDFUNC(writeDictKey, options, f, sub)

static int
writeDictKey(DECL_LD write_options *options, wframe *f, wsub *sub)
{ if ( f->n >= f->u.dict.pairs )
    return Putc('}', options->out);

  pl_dict_pair(f->t, f->u.dict.order, f->n, f->u.dict.av);

  return sub_term(f, WF_DICT_KEY, sub, f->u.dict.av+0, 1200, W_KEY);
}


#define writeDictStart(t, options, f, sub) \
	LDFUNC(writeDictStart, t, options, f, sub)

static int
writeDictStart(DECL_LD term_t t, write_options *options, wframe *f, wsub *sub)
{ size_t pairs = pl_dict_pairs(t);
  term_t class;

  f->kind = WF_DICT_TAG;		/* discard_wframe() frees the order */
  if ( !(f->u.dict.order = malloc((pairs?pairs:1)*sizeof(size_t))) )
    return PL_no_memory();
  f->u.dict.pairs = pairs;
  pl_dict_sort_indexes(t, f->u.dict.order, pairs);
  f->n = 0;

  if ( !(f->u.dict.av = PL_new_term_refs(2)) ||
       !(class = PL_new_term_ref()) ||
       !PL_get_arg(1, t, class) )
    return false;

  return sub_term(f, WF_DICT_TAG, sub, class, 1200, W_TAG);
}


		 /*******************************
		 *	     OPERATORS		*
		 *******************************/

#define writePrefixArg(options, f, sub) LDFUNC(writePrefixArg, options, f, sub)

static int
writePrefixArg(DECL_LD write_options *options, wframe *f, wsub *sub)
{				/* +/-(Number) : avoid parsing as number */
  options->out->lastc |= C_PREFIX_OP;
  if ( f->functor == ATOM_minus )
    options->out->lastc |= C_PREFIX_SIGN;

  _PL_get_arg(f->arity, f->t, f->arg);

  return sub_term(f, WF_PREFIX_ARG, sub, f->arg,
		  f->op_type == OP_FX ? f->op_pri-1 : f->op_pri,
		  W_PREFIX_ARG);
}


#define writePostfixOp(options, f, sub) LDFUNC(writePostfixOp, options, f, sub)

static int
writePostfixOp(DECL_LD write_options *options, wframe *f, wsub *sub)
{ if ( f->arity == 1 )
  { if ( !writeAtom(f->functor, options) )
      return false;
  } else
  { if ( f->functor == ATOM_curl &&
	 (PL_is_atom(f->arg) || PL_is_variable(f->arg)) )
    { if ( !Putc(' ', options->out) )
	return false;
    }
    _PL_get_arg(1, f->t, f->arg);

    return sub_term(f, WF_POSTFIX_BLOCK, sub, f->arg, 1200, W_BLOCK_OP);
  }

  return f->embrace ? PutCloseBrace(options->out) : true;
}


#define writeInfixArg2(options, f, sub) LDFUNC(writeInfixArg2, options, f, sub)

static int
writeInfixArg2(DECL_LD write_options *options, wframe *f, wsub *sub)
{ _PL_get_arg(f->arity, f->t, f->arg);

  return sub_term(f, WF_INFIX_ARG2, sub, f->arg,
		  f->op_type == OP_XFX || f->op_type == OP_YFX
			  ? f->op_pri-1 : f->op_pri,
		  W_INFIX_ARG2);
}


#define writeInfixOp(options, f, sub) LDFUNC(writeInfixOp, options, f, sub)

static int
writeInfixOp(DECL_LD write_options *options, wframe *f, wsub *sub)
{ IOSTREAM *out = options->out;

  if ( f->arity == 2 )
  { static atom_t ATOM_fdot = 0;

    if ( !ATOM_fdot )			/* ATOM_dot can be '[|]' */
      ATOM_fdot = PL_new_atom(".");

    if ( f->functor == ATOM_comma )
    { TRY(PutComma(options));
    } else if ( f->functor == ATOM_bar )
    { TRY(PutBar(options));
    } else if ( f->functor == ATOM_fdot )
    { TRY(PutToken(".", options));
    } else if ( f->functor == ATOM_divide &&
		ison(options, PL_WRT_RAT_NATURAL) &&
		PL_is_integer(f->arg) &&
		_PL_get_arg(1, f->t, f->arg) &&
		PL_is_number(f->arg) )
    { TRY(PutString(" / ", out));
    } else
    { switch(writeAtom(f->functor, options))
      { case false:
	  fail;
	case TRUE_WITH_SPACE:
	  TRY(Putc(' ', out));
      }
    }
    out->lastc |= C_INFIX_OP;
  } else				/* block operator */
  { _PL_get_arg(1, f->t, f->arg);

    return sub_term(f, WF_INFIX_BLOCK, sub, f->arg, 1200, W_BLOCK_OP);
  }

  return writeInfixArg2(options, f, sub);
}


		 /*******************************
		 *	    CANONICAL		*
		 *******************************/

#define writeCanonArg(options, f, sub) LDFUNC(writeCanonArg, options, f, sub)

static int
writeCanonArg(DECL_LD write_options *options, wframe *f, wsub *sub)
{ if ( f->n >= f->arity )
    return Putc(')', options->out);

  if ( f->n > 0 && !PutComma(options) )
    return false;
  _PL_get_arg(f->n+1, f->t, f->arg);
  f->n++;

  return sub_term(f, WF_CANON_ARG, sub, f->arg, 999, W_COMPOUND_ARG);
}


		 /*******************************
		 *	     WRITE TERM		*
		 *******************************/

/* writeTerm2() writes `t`, either completely (returns true) or up to the
   first subterm, filling `f` and `sub` and returning WF_SUB.
*/

static int
writeTerm2(term_t t, int prec, write_options *options, int flags,
	   wframe *f, wsub *sub)
{ GET_LD
  atom_t functor;
  size_t arity;
  unsigned char op_type;
  short op_pri;
  atom_t a;
  IOSTREAM *out = options->out;

  if ( !PL_is_variable(t) &&
       ison(options, PL_WRT_PORTRAY) )
  { switch( callPortray(t, prec, options) )
    { case true:
	return true;
      case false:
	break;
      default:					/* error */
	return false;
    }
  }

  if ( PL_get_atom(t, &a) )
  { if ( (flags&W_OP_ARG) && priorityOperator(options->module, a) > 0 )
    { if ( PutOpenBrace(options) &&
	   writeAtom(a, options) &&
	   PutCloseBrace(out) )
	succeed;
    } else
      return !!writeAtom(a, options);
  }

  if ( !PL_get_name_arity(t, &functor, &arity) )
  { return writePrimitive(t, options);
  } else
  { if ( ison(options, PL_WRT_NUMBERVARS|PL_WRT_VARNAMES) )
    { switch( writeNumberVar(t, options) )
      { case -1:
	  return false;
	case true:
	  return true;
      }
    }

    f->t       = t;
    f->functor = functor;
    f->arity   = arity;
    f->n       = 0;
    f->embrace = false;

					/* handle {a,b,c} */
    if ( isoff(options, PL_WRT_BRACETERMS) &&
	 functor == ATOM_curl && arity == 1 )
    { term_t arg;

      if ( (arg=PL_new_term_ref()) &&
	   PL_get_arg(1, t, arg) &&
	   PutToken("{", options) )
	return sub_term(f, WF_BRACE, sub, arg, 1200, W_TOP);

      return false;
    }

					/* handle Unicode <open>X<close> */
    if ( isoff(options, PL_WRT_BRACETERMS) && arity == 1 )
    { int bopen, bclose;

      if ( bracketPairAtom(functor, &bopen, &bclose) )
      { term_t arg;

	if ( (arg=PL_new_term_ref()) &&
	     PL_get_arg(1, t, arg) &&
	     PutOpenToken(bopen, options) &&
	     Putc(bopen, out) )
	{ f->u.bclose = bclose;

	  return sub_term(f, WF_BRACKET, sub, arg, 1200, W_TOP);
	}

	return false;
      }
    }

					/* handle lists */
    if ( functor == ATOM_dot && arity == 2 )
      return writeListStart(t, options, f, sub);

					/* handle dicts */
    if ( isoff(options, PL_WRT_NODICT) &&
	 functor == ATOM_dict && PL_is_dict(t) )
      return writeDictStart(t, options, f, sub);

					/* operators */
    if ( isoff(options, PL_WRT_IGNOREOPS) ||
	 ( functor == ATOM_comma && arity == 2 &&
	   ison(options, PL_WRT_INFIX_COMMA)) )
    { term_t arg;

      if ( !(arg=PL_new_term_ref()) )
	return false;

      if ( arity == 1 ||
	  (arity == 2 && isBlockOp(t, arg, functor)) )
      {
					  /* op <term> */
	if ( currentOperator(options->module, functor, OP_PREFIX,
			     &op_type, &op_pri) )
	{ f->arg     = PL_new_term_ref();
	  f->op_type = op_type;
	  f->op_pri  = op_pri;
	  f->embrace = ( op_pri > prec );

	  if ( f->embrace )
	    TRY(PutOpenBrace(options));
	  if ( arity == 1 )
	  { TRY(writeAtom(functor, options));
	  } else
	  { _PL_get_arg(1, t, f->arg);

	    return sub_term(f, WF_PREFIX_BLOCK, sub, f->arg, 1200, W_BLOCK_OP);
	  }

	  return writePrefixArg(options, f, sub);
	}

					  /* <term> op */
	if ( currentOperator(options->module, functor, OP_POSTFIX,
			     &op_type, &op_pri) )
	{ f->arg     = PL_new_term_ref();
	  f->op_type = op_type;
	  f->op_pri  = op_pri;
	  f->embrace = ( op_pri > prec );

	  if ( f->embrace )
	    TRY(PutOpenBrace(options));
	  _PL_get_arg(arity, t, f->arg);

	  return sub_term(f, WF_POSTFIX_ARG, sub, f->arg,
			  op_type == OP_XF ? op_pri-1 : op_pri,
			  W_POSTFIX_ARG);
	}
      } else if ( arity == 2 ||
		 (arity == 3 && isBlockOp(t, arg, functor)) )
      {					  /* <term> op <term> */
	if ( currentOperator(options->module, functor, OP_INFIX,
			     &op_type, &op_pri) )
	{ f->arg     = arg;
	  f->op_type = op_type;
	  f->op_pri  = op_pri;
	  f->embrace = ( op_pri > prec );

	  if ( f->embrace )
	    TRY(PutOpenBrace(options));
	  _PL_get_arg(arity-1, t, arg);

	  return sub_term(f, WF_INFIX_ARG1, sub, arg,
			  op_type == OP_XFX || op_type == OP_XFY
				  ? op_pri-1 : op_pri,
			  W_INFIX_ARG1);
	}
      }
    }

					/* functor(<args> ...) */
    { f->arg = PL_new_term_ref();

      TRY(writeAtom(functor, options) &&
	  Putc('(', out));

      return writeCanonArg(options, f, sub);
    }
  }
}


/* writeTermResume() continues the level in `f` after its subterm has
   been written.  Same return convention as writeTerm2().
*/

static int
writeTermResume(write_options *options, wframe *f, wsub *sub)
{ GET_LD
  IOSTREAM *out = options->out;

  switch((wf_kind)f->kind)
  { case WF_BRACE:
      return Putc('}', out);
    case WF_BRACKET:
      return Putc(f->u.bclose, out);
    case WF_LIST_ELEM:
      return writeListElemDone(options, f, sub);
    case WF_LIST_TAIL:
      return writeListEnd(options, f);
    case WF_DOT_HEAD:
      return writeDotHeadDone(options, f, sub);
    case WF_DOT_TAIL:
      return writeCloseParens(options, f);
    case WF_DICT_TAG:
      if ( !Putc('{', out) )
	return false;
      return writeDictKey(options, f, sub);
    case WF_DICT_KEY:
      if ( !PutToken(":", options) )
	return false;
      return sub_term(f, WF_DICT_VALUE, sub, f->u.dict.av+1, 999, W_VALUE);
    case WF_DICT_VALUE:
      f->n++;
      if ( f->n < f->u.dict.pairs && !PutComma(options) )
	return false;
      return writeDictKey(options, f, sub);
    case WF_PREFIX_BLOCK:
      return writePrefixArg(options, f, sub);
    case WF_POSTFIX_ARG:
      return writePostfixOp(options, f, sub);
    case WF_INFIX_ARG1:
      return writeInfixOp(options, f, sub);
    case WF_INFIX_BLOCK:
      return writeInfixArg2(options, f, sub);
    case WF_PREFIX_ARG:			/* the operator is complete */
    case WF_POSTFIX_BLOCK:
    case WF_INFIX_ARG2:
      return f->embrace ? PutCloseBrace(out) : true;
    case WF_CANON_ARG:
      return writeCanonArg(options, f, sub);
    case WF_ELLIPSIS:
      options->soft.max_depth -= options->soft_max_depth;
      return close_ellipsis(options, f->space ? " " : "");
    case WF_LEAF:
      break;
  }

  assert(0);
  fail;
}


/* Release the resources of a frame that is removed from the stack. */

static void
discard_wframe(wframe *f)
{ switch((wf_kind)f->kind)
  { case WF_DICT_TAG:
    case WF_DICT_KEY:
    case WF_DICT_VALUE:
      if ( f->u.dict.order )
      { free(f->u.dict.order);
	f->u.dict.order = NULL;
      }
      break;
    default:
      break;
  }
}


/* True if `t' is written as a few characters.  There is no point in
 * replacing such a term by an ellipsis if it exceeds the depth limit.
 * This concerns variables, small numbers and short text.  '$VAR'(X) is
 * a variable if it is written as such.  Attributed variables are not if
 * we also write (portray) their attributes.
 */

#define MAX_SHORT_TEXT 15

static bool
is_short_term(term_t t, const write_options *options)
{ GET_LD
  PL_chars_t text;
  int64_t i;
  atom_t a;

  switch(PL_term_type(t))
  { case PL_VARIABLE:
      return ( !PL_is_attvar(t) ||
	       isoff(options, PL_WRT_ATTVAR_WRITE|PL_WRT_ATTVAR_PORTRAY) );
    case PL_NIL:
    case PL_FLOAT:
      return true;
    case PL_INTEGER:
      return PL_get_int64(t, &i);
    case PL_ATOM:
    case PL_STRING:
      return ( PL_get_text(t, &text, CVT_ATOM|CVT_STRING) &&
	       PL_text_length(&text) <= MAX_SHORT_TEXT );
    case PL_TERM:
    { if ( ison(options, PL_WRT_NUMBERVARS|PL_WRT_VARNAMES) &&
	   PL_is_functor(t, FUNCTOR_isovar1) )
      { term_t arg = PL_new_term_ref();

	_PL_get_arg(1, t, arg);
	return ( PL_get_int64(arg, &i) ||
		 (PL_get_atom(arg, &a) &&
		  atomIsAnyVarName(a) &&
		  is_short_term(arg, options)) );
      }
      return false;
    }
    default:				/* blobs, big numbers, dicts, ... */
      return false;
  }
}


static bool
writeHardEllipsis(write_options *options)
{ options->truncated = true;
  TRY(PutOpenToken('.', options));
  return PutElipsis(true, options);
}


/* True if the current depth exceeds `limit' and the term is worth an
 * ellipsis.
 */

static inline bool
too_deep(term_t t, int limit, const write_options *options)
{ return ( limit && options->depth > limit &&
	   !is_short_term(t, options) );
}


static bool
writeTerm(term_t t, int prec, write_options *options, int flags)
{ GET_LD
  segstack stack;
  double   sbuf[256];
  wframe   frame;
  wframe  *fp;
  wsub	   sub;
  int	   rc;
  bool	   soft;

  initSegStack(&stack, sizeof(wframe), sizeof(sbuf), sbuf);

new_level:
  frame.kind  = WF_LEAF;
  frame.depth = options->depth;
  if ( !(frame.fid = PL_open_foreign_frame()) )
  { rc = false;
    goto unwind;
  }

  if ( PL_handle_signals() < 0 )
  { rc = false;
  } else if ( options->depth++,
	      (soft = too_deep(t, options->soft.max_depth, options)),
	      ( hidden_full(options) ||
		too_deep(t, options->max_depth, options) ||
		(soft && hidden_room(options) <= 0) ) )
  { rc = writeHardEllipsis(options);
  } else if ( soft )
  { int lastc = options->out->lastc;

    frame.space = needSpace('.', options) || needSpace(0x2026, options);
    options->out->lastc = lastc;
    options->depth = frame.depth;	/* same term, inside the ellipsis */
    options->soft.max_depth += options->soft_max_depth;
    if ( open_ellipsis(options) )
      rc = sub_term(&frame, WF_ELLIPSIS, &sub, t, prec, flags);
    else
      rc = false;
  } else
  { rc = writeTerm2(t, prec, options, flags, &frame, &sub);
  }

  if ( rc == WF_SUB )
  { if ( pushSegStack(&stack, frame, wframe) )
    { t     = sub.t;
      prec  = sub.prec;
      flags = sub.flags;

      goto new_level;
    }
    rc = PL_no_memory();
  }

  discard_wframe(&frame);		/* the level is complete */
  options->depth = frame.depth;
  PL_close_foreign_frame(frame.fid);
  if ( !rc )
    goto unwind;

  for(;;)				/* resume the enclosing levels */
  { if ( !(fp=topOfSegStack(&stack)) )
    { clearSegStack(&stack);

      return true;
    }

    rc = writeTermResume(options, fp, &sub);
    if ( rc == WF_SUB )
    { t     = sub.t;
      prec  = sub.prec;
      flags = sub.flags;

      goto new_level;
    }

    options->depth = fp->depth;
    PL_close_foreign_frame(fp->fid);
    discard_wframe(fp);
    popSegStack(&stack, &frame, wframe);
    if ( !rc )
      goto unwind;
  }

unwind:
  while( popSegStack(&stack, &frame, wframe) )
  { options->depth = frame.depth;
    PL_close_foreign_frame(frame.fid);
    discard_wframe(&frame);
  }
  clearSegStack(&stack);

  return false;
}


		 /*******************************
		 *	  CYCLE HANDLING	*
		 *******************************/

static bool
reunify_acyclic_substitutions(term_t substitutions, term_t cycles,
			      write_options *options)
{ GET_LD
  term_t s_tail, c_tail, s_head, c_head, var, value;
  intptr_t count = 0;

  if ( !(s_tail = PL_copy_term_ref(substitutions)) ||
       !(c_tail = PL_copy_term_ref(cycles)) ||
       !(s_head = PL_new_term_ref()) ||
       !(c_head = PL_new_term_ref()) ||
       !(var    = PL_new_term_ref()) ||
       !(value  = PL_new_term_ref()) )
    return false;

  while(PL_get_list(s_tail, s_head, s_tail))
  { _PL_get_arg(1, s_head, var);
    _PL_get_arg(2, s_head, value);

    if ( PL_var_occurs_in(var, value) )
    { if ( (options->flags&PL_WRT_NUMBERVARS) )
      { if ( !PL_unify_term(var,
			    PL_FUNCTOR, FUNCTOR_isovar1,
			      PL_INTPTR, --count) )
	  return false;
      }

      if ( !PL_unify_list(c_tail, c_head, c_tail) ||
	   !PL_unify(c_head, s_head) )
	return false;
    } else if ( !PL_exception(0) )
    { if ( !PL_unify(var, value) )
	return false;
    } else
    { return false;
    }
  }

  return PL_unify_nil(c_tail);
}


static bool
writeTopTerm(term_t term, int prec, write_options *options)
{ GET_LD
  bool rc;
  int wflags;

  if ( ison(options, PL_WRT_PARTIAL) && prec != 999 && prec != 1200 )
    wflags = W_OP_ARG;
  else
    wflags = W_TOP;

  Slock(options->out);
  if ( (!(options->flags&PL_WRT_NO_CYCLES) && options->max_depth) ||
       PL_is_acyclic(term) )
  { rc = writeTerm(term, prec, options, wflags);
  } else
  { fid_t fid;
    term_t template, substitutions, cycles, at_term;

    if ( options->flags & PL_WRT_NO_CYCLES )
      return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_cyclic_term, term);

    if ( !(fid = PL_open_foreign_frame()) ||
	 !(template = PL_new_term_ref()) ||
	 !(substitutions = PL_new_term_ref()) ||
	 !(cycles = PL_new_term_ref()) ||
	 !(at_term = PL_new_term_ref()) ||
	 !PL_factorize_term(term, template, substitutions) ||
	 !reunify_acyclic_substitutions(substitutions, cycles, options) ||
	 !PL_unify_term(at_term,
			PL_FUNCTOR, FUNCTOR_at_sign2,
			  PL_TERM, template,
			  PL_TERM, cycles) )
      return false;
    rc = writeTerm(at_term, prec, options, wflags);
    PL_discard_foreign_frame(fid);
  }
  abort_ellipsis(options);
  Sunlock(options->out);

  return rc;
}


#define bind_varnames(names) LDFUNC(bind_varnames, names)
static bool
bind_varnames(DECL_LD term_t names)
{ term_t tail, head, var, namet;
  int check_cycle_after = 1000;

  if ( !(tail = PL_copy_term_ref(names)) ||
       !(head = PL_new_term_ref()) ||
       !(var  = PL_new_term_ref()) ||
       !(namet = PL_new_term_ref()) )
    return false;

  while(PL_get_list_ex(tail, head, tail))
  { if ( PL_is_functor(head, FUNCTOR_equals2) )
    { atom_t name;

      _PL_get_arg(2, head, var);
      _PL_get_arg(1, head, namet);

      if ( !PL_get_atom_ex(namet, &name) )
	return false;
      if ( !atomIsAnyVarName(name) )
	return PL_domain_error("variable_name", namet);

      if ( PL_is_variable(var) )
      { if ( !PL_unify_term(var,
			    PL_FUNCTOR, FUNCTOR_isovar1,
			      PL_ATOM, name) )
	  return false;
      }
    } else
      return PL_type_error("variable_assignment", head);

    if ( --check_cycle_after == 0 &&
	 lengthList(tail, false) == -1 )
      return PL_type_error("list", head);
  }

  return PL_get_nil_ex(tail);
}


		 /*******************************
		 *	      TOPLEVEL		*
		 *******************************/

int
writeAttributeMask(atom_t a)
{ if ( a == ATOM_ignore )
  { return PL_WRT_ATTVAR_IGNORE;
  } else if ( a == ATOM_dots )
  { return PL_WRT_ATTVAR_DOTS;
  } else if ( a == ATOM_write )
  { return PL_WRT_ATTVAR_WRITE;
  } else if ( a == ATOM_portray )
  { return PL_WRT_ATTVAR_PORTRAY;
  } else
    return 0;
}


static int
writeBlobMask(atom_t a)
{ if ( a == ATOM_default )
  { return 0;
  } else if ( a == ATOM_portray )
  { return PL_WRT_BLOB_PORTRAY;
  } else
    return -1;
}


static const PL_option_t write_term_options[] =
{ { ATOM_quoted,		    OPT_BOOL },
  { ATOM_quote_non_ascii,	    OPT_BOOL },
  { ATOM_pattern_syntax_solo,	    OPT_BOOL },
  { ATOM_ignore_ops,		    OPT_BOOL },
  { ATOM_portable,		    OPT_BOOL },
  { ATOM_dotlists,		    OPT_BOOL },
  { ATOM_brace_terms,		    OPT_BOOL },
  { ATOM_numbervars,		    OPT_BOOL },
  { ATOM_portray,		    OPT_BOOL },
  { ATOM_portrayed,		    OPT_BOOL },
  { ATOM_portray_goal,		    OPT_TERM },
  { ATOM_character_escapes,	    OPT_BOOL },
  { ATOM_character_escapes_unicode, OPT_BOOL },
  { ATOM_max_depth,		    OPT_INT  },
  { ATOM_max_text,		    OPT_INT  },
  { ATOM_soft_max_depth,	    OPT_INT  },
  { ATOM_soft_max_text,		    OPT_INT  },
  { ATOM_truncated,		    OPT_TERM },
  { ATOM_module,		    OPT_ATOM },
  { ATOM_back_quotes,		    OPT_ATOM },
  { ATOM_attributes,		    OPT_ATOM },
  { ATOM_priority,		    OPT_INT  },
  { ATOM_partial,		    OPT_BOOL },
  { ATOM_spacing,		    OPT_ATOM },
  { ATOM_blobs,			    OPT_ATOM },
  { ATOM_cycles,		    OPT_BOOL },
  { ATOM_variable_names,	    OPT_TERM },
  { ATOM_nl,			    OPT_BOOL },
  { ATOM_fullstop,		    OPT_BOOL },
  { ATOM_no_lists,		    OPT_BOOL },
  { ATOM_integer_format,	    OPT_ATOM },
  { ATOM_float_format,		    OPT_ATOM },
  { NULL_ATOM,			    0 }
};

bool
pl_write_term3(term_t stream, term_t term, term_t opts)
{ GET_LD
  int quoted      = false;
  int ignore_ops  = false;
  int portable    = false;
  int dotlists    = false;
  int braceterms  = -1;
  int numbervars  = -1;			/* not set */
  int portray     = false;
  term_t gportray = 0;
  atom_t bq       = 0;
  int  charescape = -1;			/* not set */
  int charescape_unicode = -1;
  int quote_non_ascii = false;
  int pattern_syntax_solo = false;
  atom_t mname    = ATOM_user;
  atom_t attr     = ATOM_nil;
  atom_t blobs    = ATOM_nil;
  int  priority   = 1200;
  int partial     = false;
  int cycles      = true;
  int nl          = false;
  int fullstop    = false;
  int no_lists    = false;
  term_t varnames = 0;
  term_t truncated = 0;
  IOSTREAM *s = NULL;
  write_options options = WRITE_OPTIONS_DEFAULTS;
  int rc;

  if ( !PL_scan_options(opts, 0, "write_option", write_term_options,
			&quoted, &quote_non_ascii, &pattern_syntax_solo,
			&ignore_ops, &portable,
			&dotlists, &braceterms,
			&numbervars, &portray, &portray, &gportray,
			&charescape, &charescape_unicode,
			&options.max_depth, &options.max_text,
			&options.soft_max_depth, &options.soft_max_text,
			&truncated, &mname,
			&bq, &attr, &priority, &partial, &options.spacing,
			&blobs, &cycles, &varnames, &nl, &fullstop,
			&no_lists,
			&options.integer_format,
			&options.float_format) )
    return false;

  if ( attr == ATOM_nil )
  { options.flags |= LD->prolog_flag.write_attributes;
  } else
  { int mask = writeAttributeMask(attr);

    if ( !mask )
      return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_write_option, opts);

    options.flags |= mask;
  }
  if ( blobs != ATOM_nil )
  { int mask = writeBlobMask(blobs);

    if ( mask < 0 )
      return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_write_option, opts);

    options.flags |= mask;
  }
  if ( priority < 0 || priority > OP_MAXPRIORITY )
  { term_t t = PL_new_term_ref();
    PL_put_integer(t, priority);

    return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_operator_priority, t);
  }
  switch( options.spacing )
  { case ATOM_standard:
    case ATOM_next_argument:
      break;
    default:
    { term_t t = PL_new_term_ref();
      PL_put_atom(t, options.spacing);

      return PL_error(NULL, 0, NULL, ERR_DOMAIN, ATOM_spacing, t);
    }
  }

  options.module = isCurrentModule(mname);
  if ( !options.module )
    options.module = MODULE_user;
  if ( charescape == true ||
       (charescape == -1 && ison(options.module, M_CHARESCAPE)) )
    options.flags |= PL_WRT_CHARESCAPES;
  if ( charescape_unicode == true ||
       (charescape_unicode == -1 && truePrologFlag(PLFLAG_CHARESCAPE_UNICODE)) )
    options.flags |= PL_WRT_CHARESCAPES_UNICODE;
  if ( ison(options.module, RAT_NATURAL) )
    options.flags |= PL_WRT_RAT_NATURAL;
  if ( gportray )
  { options.portray_goal = gportray;
    if ( !put_write_options(opts, &options) ||
	 !PL_qualify(options.portray_goal, options.portray_goal) )
      return false;
    if ( isoff(&options, PL_WRT_BLOB_PORTRAY) )
      portray = true;
  }
  if ( numbervars == -1 )
    numbervars = (portray ? true : false);

  if ( quoted )              options.flags |= PL_WRT_QUOTED;
  if ( quote_non_ascii )     options.flags |= PL_WRT_QUOTE_NON_ASCII;
  if ( pattern_syntax_solo ) options.flags |= PL_WRT_PATTERN_SYNTAX_SOLO;
  if ( ignore_ops )          options.flags |= PL_WRT_IGNOREOPS|PL_WRT_BRACETERMS;
  if ( portable )	     options.flags |= PL_WRT_PORTABLE;
  if ( dotlists )            options.flags |= PL_WRT_DOTLISTS;
  if ( braceterms == false ) options.flags |= PL_WRT_BRACETERMS;
  if ( braceterms == true )  options.flags &= ~PL_WRT_BRACETERMS;
  if ( numbervars )          options.flags |= PL_WRT_NUMBERVARS;
  if ( portray )             options.flags |= PL_WRT_PORTRAY;
  if ( !cycles )             options.flags |= PL_WRT_NO_CYCLES;
  if ( no_lists )            options.flags |= PL_WRT_NO_LISTS;
  if ( partial )	     options.flags |= PL_WRT_PARTIAL;

  /* Set backquote handling flags */
  unsigned int flags = options.module->flags;
  if ( bq && !setBackQuotes(bq, &flags) )
    return false;
  if ( (flags&BQ_STRING) )
    options.flags |= PL_WRT_BACKQUOTED_STRING;
  else if ( flags == 0 )
    options.flags |= PL_WRT_BACKQUOTE_IS_SYMBOL;

  BEGIN_NUMBERVARS(varnames);
  if ( varnames )
  { if ( (rc=bind_varnames(varnames)) )
      options.flags |= PL_WRT_VARNAMES;
    else
      goto out;
  }
  if ( !(rc=getTextOutputStream(stream, &s)) )
    goto out;

  options.out = s;
  init_soft_limits(&options);
  if ( !partial )
    PutOpenToken(EOF, &options);		/* reset this */
  if ( (options.flags & PL_WRT_QUOTED) && !(s->flags&(SIO_REPPL|SIO_REPPLU)) )
  { unsigned int flag = truePrologFlag(PLFLAG_CHARESCAPE_UNICODE) ? SIO_REPPLU
								  : SIO_REPPL;
    s->flags |= flag;
    rc = writeTopTerm(term, priority, &options);
    s->flags &= ~flag;
  } else
  { rc = writeTopTerm(term, priority, &options);
  }

  if ( rc && fullstop )
    rc = PutToken(".", &options) && Putc(nl ? '\n' : ' ', s);
  else if ( nl )
    rc = Putc('\n', s);

  if ( rc && truncated )
    rc = PL_unify_bool_ex(truncated, options.truncated);

out:
  END_NUMBERVARS(varnames);

  return (!s || streamStatus(s)) && rc;
}


static
PRED_IMPL("write_term", 2, write_term2, PL_FA_TRANSPARENT|PL_FA_ISO)
{ return pl_write_term3(0, A1, A2);
}

static
PRED_IMPL("write_term", 3, write_term3, PL_FA_TRANSPARENT|PL_FA_ISO)
{ return pl_write_term3(A1, A2, A3);
}

bool
PL_write_term(IOSTREAM *s, term_t term, int precedence, int flags)
{ write_options options = WRITE_OPTIONS_DEFAULTS;
  int rc;

  options.flags	    = flags & ~PL_WRT_NEWLINE;
  options.out	    = s;
  options.module    = MODULE_user;

  if ( !(flags & (PL_WRT_CHARESCAPES|PL_WRT_NO_CHARESCAPES) ) )
  { if ( ison(options.module, M_CHARESCAPE) )
      options.flags |= PL_WRT_CHARESCAPES;
  }

  if ( (s=PL_acquire_stream(s)) )
  { PutOpenToken(EOF, &options);			/* reset this */
    rc = writeTopTerm(term, precedence, &options);
    if ( rc && (flags&PL_WRT_NEWLINE) )
      rc = Putc('\n', s);
    rc = PL_release_stream(s) && rc;
  } else
    rc = false;

  return rc;
}


static foreign_t
do_write2(term_t stream, term_t term, unsigned int flags, bool canonical)
{ GET_LD
  IOSTREAM *s;

  if ( getTextOutputStream(stream, &s) )
  { write_options options = WRITE_OPTIONS_DEFAULTS;
    bool rc;

    options.flags     = flags;
    if ( !canonical )
      options.flags |= LD->prolog_flag.write_attributes;
    options.out	      = s;
    options.module    = MODULE_user;
    if ( ison(options.module, M_CHARESCAPE) )
      options.flags |= PL_WRT_CHARESCAPES;
    if ( ison(options.module, BQ_STRING) )
      options.flags |= PL_WRT_BACKQUOTED_STRING;
    if ( ison(options.module, RAT_NATURAL) )
      options.flags |= PL_WRT_RAT_NATURAL;

    PutOpenToken(EOF, &options);		/* reset this */
    rc = writeTopTerm(term, 1200, &options);
    if ( rc && (flags&PL_WRT_NEWLINE) )
      rc = Putc('\n', s);

    return streamStatus(s) && rc;
  }

  return false;
}


foreign_t
pl_write2(term_t stream, term_t term)
{ return do_write2(stream, term, PL_WRT_NUMBERVARS, false);
}

foreign_t
pl_writeln2(term_t stream, term_t term)
{ return do_write2(stream, term, PL_WRT_NUMBERVARS|PL_WRT_NEWLINE, false);
}

foreign_t
pl_writeq2(term_t stream, term_t term)
{ return do_write2(stream, term, PL_WRT_QUOTED|PL_WRT_NUMBERVARS, false);
}

foreign_t
pl_print2(term_t stream, term_t term)
{ GET_LD
  fid_t fid = PL_open_foreign_frame();
  term_t opts = PL_new_term_ref();
  bool rc;

  if ( PL_current_prolog_flag(ATOM_print_write_options, PL_TERM, &opts) )
    rc = pl_write_term3(stream, term, opts);
  else
    rc = do_write2(stream, term,
		   PL_WRT_PORTRAY|PL_WRT_NUMBERVARS|PL_WRT_QUOTED, false);

  PL_discard_foreign_frame(fid);

  return rc;
}

foreign_t
pl_write_canonical2(term_t stream, term_t term)
{ GET_LD
  nv_options options;
  foreign_t rc;

  BEGIN_NUMBERVARS(true);

  options.functor = FUNCTOR_isovar1;
  options.on_attvar = AV_SKIP;
  options.singletons = PL_is_acyclic(term);
  options.numbered_check = false;

  rc = ( numberVars(term, &options, 0) != NV_ERROR &&
	 do_write2(stream, term,
		   PL_WRT_QUOTED|PL_WRT_QUOTE_NON_ASCII|
		   PL_WRT_PATTERN_SYNTAX_SOLO|
		   PL_WRT_IGNOREOPS|PL_WRT_VARNAMES|
		   PL_WRT_NODOTINATOM|PL_WRT_BRACETERMS, true)
       );

  END_NUMBERVARS(true);

  return rc;
}

foreign_t
pl_write(term_t term)
{ return pl_write2(0, term);
}

foreign_t
pl_writeq(term_t term)
{ return pl_writeq2(0, term);
}

foreign_t
pl_print(term_t term)
{ return pl_print2(0, term);
}

foreign_t
pl_write_canonical(term_t term)
{ return pl_write_canonical2(0, term);
}

foreign_t
pl_writeln(term_t term)
{ return do_write2(0, term, PL_WRT_NUMBERVARS|PL_WRT_NEWLINE, false);
}


static
PRED_IMPL("$put_token", 2, put_token, 0)
{ char *s;
  size_t len;
  IOSTREAM *out;

  if ( !PL_get_stream_handle(A1, &out) )
    fail;
  if ( !PL_get_nchars(A2, &len, &s, CVT_ATOM|CVT_STRING|CVT_EXCEPTION) )
    fail;

  write_options options = {.out = out };
  if ( PutTokenN(s, len, &options) )
    return PL_release_stream(out);

  PL_release_stream(out);
  fail;
}

/** '$needs_quotes'(+Atom) is semidet.

True when writing Atom with the `quoted(true)` write option would
emit it surrounded by single quotes — i.e. the atom is not an
identifier-form atom in the current Prolog syntax.  Wraps the
internal unquoted_atom() helper that writeq/1 itself consults.
*/

static
PRED_IMPL("$needs_quotes", 1, needs_quotes, 0)
{ atom_t a;

  if ( !PL_get_atom_ex(A1, &a) )
    return false;

  return !unquoted_atom(a);
}

/** '$put_quoted'(+Stream, +Quote, +Codes, +Options)

Emit Codes using the escaped character  syntax,   but  does not emit the
start and end-code itself.
*/

static const PL_option_t put_quoted_options[] =
{ { ATOM_character_escapes_unicode, OPT_BOOL },
  { NULL_ATOM,			    0 }
};


static
PRED_IMPL("$put_quoted", 4, put_quoted_codes, 0)
{ PRED_LD
  IOSTREAM *out;
  pl_wchar_t *w;
  size_t i, len;
  int quote;
  int flags = PL_WRT_CHARESCAPES;
  int rc = true;
  int charescape_unicode = -1;

  if ( !PL_scan_options(A4, 0, "write_option", put_quoted_options,
			&charescape_unicode) )
    return false;

  if ( charescape_unicode == true ||
       (charescape_unicode == -1 && truePrologFlag(PLFLAG_CHARESCAPE_UNICODE)) )
    flags |= PL_WRT_CHARESCAPES_UNICODE;

  if ( !PL_get_stream_handle(A1, &out) ||
       !PL_get_char_ex(A2, &quote, false) ||
       !PL_get_wchars(A3, &len, &w, CVT_LIST|CVT_STRING|CVT_EXCEPTION) )
    return false;

  for(i=0; rc && i<len; i++)
    rc = putQuoted(w[i], quote, flags, out) >= 0;

  if ( rc )
    rc = PL_release_stream(out);

  return rc;
}


		 /*******************************
		 *	   PRINT LENGTH		*
		 *******************************/

typedef struct limit_size_stream
{ IOSTREAM	*stream;		/* Limited stream */
  int64_t	 max_width;		/* Max line pos */
  int64_t	 max_height;		/* Max line count */
  int64_t	 width;			/* Max width reached */
  IOPOS		 position;		/* Current position */
#if SIZEOF_WCHAR_T == 2
  wchar_t	 lead;
#endif
} limit_size_stream;

static ssize_t
Swrite_lss(void *handle, char *buf, size_t size)
{ limit_size_stream *lss = handle;
  wchar_t *wbuf = (wchar_t*)buf;
  const wchar_t *data = (const wchar_t*)wbuf;
  const wchar_t *end  = &data[size/sizeof(wchar_t)];

  assert(size % sizeof(wchar_t) == 0);

#if SIZEOF_WCHAR_T == 2
  if ( lss->lead )   /* Note that buf has space for one wchar_t before it */
  { wbuf[-1] = lss->lead;
    data--;
    lss->lead = 0;
  }
#endif

  while(data < end)
  { int chr = *data++;

#if SIZEOF_WCHAR_T == 2
    if ( IS_UTF16_LEAD(chr) )
    { if ( data == end )
      { lss->lead = chr;
	break;
      } else
      { data = get_wchar(data-1, &chr);
      }
    }
#endif

    Supdatepos(&lss->position, chr);
    if ( lss->position.linepos > lss->width )
      lss->width = lss->position.linepos;
  }

  /* Height is 0 when nothing was written, otherwise lineno + 1
   * (newlines seen plus the current line).  Normal write_term output
   * advances either width (via any printable char) or lineno (via a
   * newline), so `width > 0 || lineno > 0` reliably detects "any
   * output was produced". */
  int64_t height = (lss->width > 0 || lss->position.lineno > 0)
                 ? lss->position.lineno + 1
                 : 0;
  if ( lss->width > lss->max_width ||
       height > lss->max_height )
  { errno = EINVAL;
    return -1;
  }

  return size;
}

static int
Sclose_lss(void *handle)
{ (void)handle;

  return 0;
}

static const IOFUNCTIONS lss_functions =
{ NULL,
  Swrite_lss,
  NULL,
  Sclose_lss
};

/** write_size(+Term, -Width, -Height, +Options) is det.
*/

static const PL_option_t write_length_options[] =
{ { ATOM_max_width,  OPT_INT64 },
  { ATOM_max_height, OPT_INT64 },
  { NULL_ATOM,       0 }
};


static
PRED_IMPL("write_size", 4, write_size, 0)
{ PRED_LD
  limit_size_stream lss = {0};
  int sflags = SIO_NBUF|SIO_RECORDPOS|SIO_OUTPUT|SIO_TEXT;
  IOSTREAM *s;
  /* Room for 100 wchar_t entries, plus one extra wchar_t slot at the
   * front that Swrite_lss uses to stash a pending UTF-16 lead surrogate
   * across buffer boundaries on platforms with sizeof(wchar_t)==2
   * (Windows). */
  char buf[(100+1)*sizeof(wchar_t)];

  lss.max_width  = PLMAXINT;
  lss.max_height = PLMAXINT;
  if ( !PL_scan_options(A4, 0, "write_length_option", write_length_options,
			&lss.max_width, &lss.max_height) )
    return false;

  if ( (s = Snew(&lss, sflags, (IOFUNCTIONS *)&lss_functions)) )
  { pl_features_t oldmask = LD->prolog_flag.mask; /* (*) */

    lss.stream = s;
    s->encoding = ENC_WCHAR;
    Ssetbuffer(s, buf+sizeof(wchar_t), 100*sizeof(wchar_t));
    s->flags |= SIO_USERBUF;

    clearPrologFlagMask(PLFLAG_ISO);
    pushOutputContext(s);
    bool rc = pl_write_term3(0, A1, A4);
    popOutputContext();
    LD->prolog_flag.mask = oldmask;
    Sclose(s);

    int64_t height = (lss.width > 0 || lss.position.lineno > 0)
                   ? lss.position.lineno + 1
                   : 0;
    if ( rc &&
	 lss.width <= lss.max_width &&
	 height <= lss.max_height )
      return ( PL_unify_int64(A2, lss.width) &&
	       PL_unify_int64(A3, height) );
    /* Swrite_lss returned -1 when it hit our limit; that surfaces as
     * an I/O-error exception from pl_write_term3.  Clear it so callers
     * get a clean fail instead of an exception — but only when the
     * failure really is our abort, not some unrelated write error. */
    if ( lss.width > lss.max_width || height > lss.max_height )
      PL_clear_exception();
  }

  return false;
}


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

#define META    PL_FA_TRANSPARENT
#define ISO	PL_FA_ISO

BeginPredDefs(write)
  PRED_DEF("write_term",   2, write_term2,	META|ISO)
  PRED_DEF("write_term",   3, write_term3,	META|ISO)
  PRED_DEF("nl",	   0, nl,		ISO)
  PRED_DEF("nl",	   1, nl,		ISO)
  PRED_DEF("$put_token",   2, put_token,	0)
  PRED_DEF("$put_quoted",  4, put_quoted_codes,	0)
  PRED_DEF("$needs_quotes",1, needs_quotes,	0)
  PRED_DEF("write_size",   4, write_size,	META)
EndPredDefs
