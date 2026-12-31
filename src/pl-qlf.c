/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1985-2025, University of Amsterdam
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
#include "pl-qlf.h"
#include "pl-comp.h"
#include "pl-arith.h"
#include "os/pl-utf8.h"
#include "pl-dbref.h"
#include "pl-dict.h"
#include "pl-funct.h"
#include "pl-proc.h"
#include "pl-util.h"
#include "pl-modul.h"
#include "pl-srcfile.h"
#include "pl-pro.h"
#include "pl-fli.h"
#include "pl-prims.h"
#include "pl-write.h"
#include "pl-read.h"
#include "os/pl-ctype.h"
#ifdef HAVE_SYS_PARAM_H
#include <sys/param.h>
#endif
#ifdef HAVE_UNISTD_H
#include <unistd.h>
#endif
#ifdef HAVE_SYS_STAT_H
#include <sys/stat.h>
#endif
#ifdef HAVE_SYS_RESOURCE_H
#include <sys/resource.h>
#endif

#ifdef O_DEBUG
#define Qgetc(s) Sgetc(s)
#define TRACK_POS ""
#else
#define Qgetc(s) Snpgetc(s)		/* ignore position recording */
#define TRACK_POS "r"
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
SWI-Prolog can compile Prolog source files into intermediate code files,
which can be loaded very  fast.   They  can  be  saved  as  stand  alone
executables using Unix #! magic number.

A wic file consists of the magic code and a version check code.  This is
followed by the command line option   defaults.  Then an optional series
of `include' statements follow.  Finally   the predicates and directives
are  described.   Predicates  are  described    close  to  the  internal
representation.  Directives are stored as  binary terms representing the
query.

The default options and include statements are written incrementally  in
each  wic  file.   In  the  normal  boot  cycle  first  the boot file is
determined.  Then the option structure is filled with the default option
found in this boot file.  Next the command line arguments are scanned to
obtain all options.  Then stacks, built  in's,  etc.   are  initialised.
The  the  boot  file is read again, but now only scanning for directives
and predicates.

IF YOU CHANGE ANYTHING TO THIS FILE, SO THAT OLD WIC-FILES CAN NO LONGER
BE READ, PLEASE DO NOT FORGET TO INCREMENT THE VERSION NUMBER!

Below is an informal description of the format of a `.qlf' file:

<wic-file>	::=	<magic code>
			<version number>
			<vm signature>
			<home>				% a <string>
			{<statement>}
			'T'
----------------------------------------------------------------
<qlf-file>	::=	<qlf-magic>
			<version-number>
			<vm signature>
			{'L' <include>}
			'Q' <qlf-part>
			<trailer>
<qlf-magic>	::=	<string>
<qlf-module>	::=	<qlf-header>
			<size>				% size in bytes
			{<statement>}
			'X'
<qlf-header>	::=	'M' <XR/modulename>		% module name
			<source>			% file + time
			<line>
			{'S' <XR/supername>}
			{<qlf-export>}
			'X'
		      | <source>			% not a module
			<time>
<qlf-export>	::=	'E' <XR/functor>
<source>	::=	'F' <string> <hash> <time> <system>
		      | '-'
----------------------------------------------------------------
<magic code>	::=	<string>			% normally #!<path>
<version number>::=	<num>
<statement>	::=	'W' <string>			% include wic file
		      | 'P' <XR/functor>		% predicate
			    <flags>
			    {<clause>} <pattern>
		      |	'O' <XR/modulename>		% pred out of module
			    <XR/functor>
			    <flags>
			    {<clause>} <pattern>
		      | 'D'
			<lineno>			% source line number
			<term>				% directive
		      | 'E' <XR/functor>		% export predicate
		      | 'I' <XR/procedure> <flags>	% import predicate
		      | 'L' <include>			% record included file
		      | 'Q' <qlf-module>		% include module
		      | 'M' <XR/modulename>		% load-in-module
			    {<statement>}
			    'X'
<flags>		::=	<num>				% Bitwise or of PRED_*
<clause>	::=	'C' <#codes>
			    <line_no>
			    <owner_file>
			    <source_file>
			    <# prolog vars> <# vars>
			    <is_fact>			% 0 or 1
			    <#n subclause> <codes>
		      | 'X'				% end of list
<XR>		::=	XR_REF     <num>		% XR id from table
			XR_NIL				% []
			XR_CONS				% functor of [_|_]
			XR_ATOM    <len><chars>		% atom
			XR_BLOB	   <blob><private>	% typed atom (blob)
			XR_INT     <num>		% number
			XR_FLOAT   <word>*		% float (double)
			XR_STRING  <string>		% string
			XR_STRING_UTF8  <utf-8 string>	% wide string
			XR_FUNCTOR <XR/name> <num>	% functor
			XR_PRED    <XR/fdef> <XR/module>% predicate
			XR_MODULE  <XR/name>		% module
			XR_FILE	   's'|'u'|'S'|'U' <XR/atom> <time>
				   '-'
			XR_BLOB_TYPE <len><chars>	% blob type-name
<term>		::=	<num>				% # variables in term
			<theterm>
<theterm>	::=	<XR/atomic>			% atomic data
		      | 'v' <num>			% variable
		      | 't' <XR/functor> {<theterm>}	% compound
<system>	::=	's' | 'S'			% system source file
		      | 'u' | 'U'			% user source file
<time>		::=	<word>				% time file was loaded
<line>		::=	<num>
<codes>		::=	<num> {<code>}
<string>	::=	{<non-zero byte>} <0>
<word>		::=	<4 byte entity>
<include>	::=	<file> <hash> <owner> <parent> <line> <time>
			(files as UTF-8 strings)
<hash>		::=	<num>				% content of <file>
<trailer>	::=	{'D' <file> <hash>}		% file dependencies
			[<qlf-directory>]		% optional; see QLF_DIRECTORY_MAGIC
			{<mark-offset>}			% file offset of files
			<offset-count>			% #mark offsets

Integers are stored in  a  packed  format   to  reduce  the  size of the
intermediate code file as  99%  of  them   is  normally  small,  but  in
principle not limited (virtual  machine   codes,  arities,  table sizes,
etc). We use the "zigzag" encoding to   deal  with negative integers and
write the positive value in chunks  of   7  bits, least significant bits
first. The last byte has its 0x80 mask set.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define QLFMAGICNUM 0x716c7374		/* "qlst" on little-endian machine */

#define XR_REF		0		/* reference to previous */
#define XR_NIL		1		/* [] */
#define XR_CONS		2		/* functor of [_|_] */
#define XR_ATOM		3		/* atom */
#define XR_FUNCTOR	4		/* functor */
#define XR_PRED		5		/* procedure */
#define XR_INT		6		/* int */
#define XR_FLOAT	7		/* float */
#define XR_STRING	8		/* string */
#define XR_FILE		9		/* source file */
#define XR_MODULE      10		/* a module */
#define XR_BLOB	       11		/* a typed atom (blob) */
#define XR_BLOB_TYPE   12		/* name of atom-type declaration */
#define XR_STRING_UTF8 13		/* Wide character string */
#define XR_NULL	       14		/* NULL pointer */
#define XR_ATOMIC      15		/* expected type only; not a stream tag */

#define V_LABEL	      0x10000		/* Label pseudo opcode */
#define V_H_INTEGER   0x10001		/* Abstract various H_INT variations */
#define V_B_INTEGER   0x10002		/* Abstract various B_INT variations */
#define V_A_INTEGER   0x10003		/* Abstract various A_INT variations */

#define PRED_SYSTEM	   0x01		/* system predicate */
#define PRED_HIDE_CHILDS   0x02		/* hide my childs */
#define PRED_DET           0x04		/* Determinism flag */
#define PRED_MULTIFILE	   0x08		/* Multifile */
#define PRED_DYNAMIC	   0x10		/* Dynamic */
#define PRED_NON_TERMINAL  0x20		/* DCG rule */

#define CLAUSE_UNIT_CLAUSE 0x01
#define CLAUSE_SSU_COMMIT  0x02
#define CLAUSE_SSU_CHOICE  0x04
#define CLAUSE_HEAD_TERMS  0x08
#define CLAUSE_SHARED_SLOTS 0x10		/* followed by shared_base */
#define CLAUSE_ARGS_REUSED 0xffff0000	/* as CL_ARGS_REUSED */

static char saveMagic[] = "SWI-Prolog state (www.swi-prolog.org)\n";
static char qlfMagic[]  = "SWI-Prolog .qlf file\n";


typedef struct path_translated
{ struct path_translated *next;
  atom_t from;
  atom_t to;
} path_translated;

typedef struct qlf_state
{ char *save_dir;			/* Directory saved */
  char *load_dir;			/* Directory loading */
  bool	has_moved;			/* Paths must be translated */
  path_translated *translated;		/* Translated paths */
  struct qlf_state *previous;		/* previous saved state (reentrance) */
} qlf_state;


typedef struct qlf_part_module
{ Module		  module;	/* module of the part */
  struct qlf_part_module *parent;	/* enclosing part */
} qlf_part_module;

/* A page is a range of ordinary 'C' records.  Keep the clause stream
   unchanged: old readers stop at the end of the part, and find the
   source marks relative to EOF.  Only the writer and lazy reader need
   to know about the directory inserted before the source marks. */

#define QLF_PAGE_SIZE  1024		/* maximum rows, not an eligibility test */
#define QLF_PAGE_BYTES (64*SIO_BUFSIZE) /* bound decoding of large facts */
#define QLF_DIRECTORY_MAGIC 0x514c4431	/* "QLD1": Quick Load Directory, version 1 */

typedef struct
{ functor_t functor;
  int64_t start, end;			/* absolute byte positions */
  unsigned int xr, next_xr;		/* preceding and last XR id */
  unsigned int count;
  size_t native, refs;			/* clause space and encoded XR bytes */
} qlf_page;

typedef struct
{ Module module;
  tmp_buffer refs;			/* encoded positive XR position deltas */
  int64_t last_xr;
  unsigned int count;			/* sealed at the root part's X */
  tmp_buffer pages;			/* qlf_page[] in source order */
  size_t first;				/* start of current predicate */
  bool collecting;
  bool disabled;
} qlf_page_writer;

typedef struct
{ functor_t functor;
  int64_t start, end;
  unsigned int xr, next_xr, count;
  bool indexed, eager;
} qlf_region;

typedef struct
{ int64_t size, start;			/* file size and start of directory */
  uint64_t modified;
  atom_t module;
  size_t nregions;
  qlf_region *regions;			/* sorted, non-overlapping predicates */
  size_t deferred;			/* clauses still owned by the directory */
  int version;				/* e.g., encoding of CA1_LPROC */
  unsigned int count;
  unsigned char *types;			/* kind of each resolved XR */
  word *values;				/* resolved XRs, shared across pages */
  int64_t positions[];			/* one-based XR offsets, 0 sentinel */
} qlf_page_reader;

typedef struct wic_state
{ char *wicFile;			/* name of output file */
  char *mkWicFile;			/* Wic file under construction */
  IOSTREAM *wicFd;			/* file descriptor of wic file */

  Definition currentPred;		/* current procedure */
  SourceFile currentSource;		/* current source file */
  qlf_part_module *part_module;		/* see openPredicateWic() */

  Table idMap;				/* mapped identifiers */
  TableWW savedXRTable;			/* saved XR entries */
  unsigned int savedXRTableId;		/* last assigned XR id */

  int        saved_version;		/* Version saved */
  int	     obfuscate;			/* Obfuscate source */
  int	     load_nesting;		/* Nesting level of loadPart() */
  qlf_state *load_state;		/* current load-state */

  unsigned int xr_id;			/* last XR before the read cursor */
  union
  { tmp_buffer xrs;			/* sequential reader's symbol values */
    tmp_buffer source_marks;		/* all QLF writers, not saved states */
  };
  qlf_page_writer *page_writer;		/* only for directory(true) */
  qlf_page_reader *page_reader;
  size_t region;			/* next predicate to skip on initial load */
  term_t eager_pis;			/* mount only: tail of non-deferred PIs */
  bool preflight;			/* check replacement before startConsult() */
  Module page_owner;			/* loading a deferred range */
  bool read_error;			/* distinguish an error from a null XR */

  struct
  { int		invalid_wide_chars;	/* Cannot represent due to UCS-2 */
  } errors;

  struct wic_state *parent;		/* parent state */
} wic_state;

#if USE_LD_MACROS
#define	loadPredicate(state, skip)	LDFUNC(loadPredicate, state, skip)
#define loadClauses(state, proc, skip, count) \
	LDFUNC(loadClauses, state, proc, skip, count)
#define	loadImport(state, skip)		LDFUNC(loadImport, state, skip)
#define	loadXRc(state, c, type)		LDFUNC(loadXRc, state, c, type)
#define	getBlob(state)			LDFUNC(getBlob, state)
#define	loadStatement(state, c, skip)	LDFUNC(loadStatement, state, c, skip)
#define	loadPart(state, module, skip)	LDFUNC(loadPart, state, module, skip)
#define	loadInModule(state, skip)	LDFUNC(loadInModule, state, skip)
#define loadInclude(state, skip)	LDFUNC(loadInclude, state, skip)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool	loadWicFd(wic_state *state);
static bool	loadPredicate(wic_state *state, int skip);
static bool	loadClauses(wic_state *state, Procedure proc, int skip,
			    size_t count);
static bool	loadImport(wic_state *state, int skip);
static void	saveXRBlobType(wic_state *state, PL_blob_t *type);
static void	saveWicClause(wic_state *state, Clause cl);
static void	closePredicateWic(wic_state *state);
static word	loadXRc(wic_state *state, int c, int type);
static atom_t	getBlob(wic_state *state);
static atom_t	getAtom(wic_state *state, PL_blob_t *type);
static bool	loadStatement(wic_state *state, int c, int skip);
static bool	loadPart(wic_state *state, Module *module, int skip);
static bool	loadInModule(wic_state *state, int skip);
static bool	loadInclude(wic_state *state, int skip);
static COLD bool qlfError(wic_state *state, const char *error, ...);
static bool	qlfVersion(wic_state *state, const char *magic, int *vp);
static atom_t	qlfFixSourcePath(wic_state *state, const char *raw);
static bool	pushPathTranslation(wic_state *state, const char *loadname, int flags);
static void	popPathTranslation(wic_state *state);
static bool	qlfIsCompatible(wic_state *state, const char *magic);
static void	qlfPutInt64(int64_t len, IOSTREAM *fd);
static int64_t	qlfGetInt64(IOSTREAM *fd);

#undef LDFUNC_DECLARATIONS

/* Convert CA1_VAR arguments to VM independent and back
*/
#define VAR_OFFSET(i) ((intptr_t)((i) - (ARGOFFSET / (intptr_t) sizeof(word))))
#define OFFSET_VAR(i) ((intptr_t)((i) + (ARGOFFSET / (intptr_t) sizeof(word))))

#undef LD
#define LD LOCAL_LD


		 /*******************************
		 *     LOADED XR ID HANDLING	*
		 *******************************/

/* Each read has its own cursor. Sequential reads append to a temporary
   buffer. The QLF directory gives the XR count up front, so lazy reads
   share one table. Only atoms need an explicit release in either case. */
static void
releaseXRs(Word values, size_t count)
{ for(size_t i=0; i<count; i++)
  { if ( isAtom(values[i]) )
      PL_unregister_atom(word2atom(values[i]));
  }
}

static void
discardXRs(wic_state *state)
{ releaseXRs(baseBuffer(&state->xrs, word), entriesBuffer(&state->xrs, word));
  discardBuffer(&state->xrs);
}


		 /*******************************
		 *	 PRIMITIVE LOADING	*
		 *******************************/

#define PATH_ISDIR	0x1		/* pushPathTranslation() flags */

#define qlfLoadError(state) qlfError(state, "Invalid QLF record at %" PRId64, \
				    Stell64((state)->wicFd))

/* Primitive readers are also used by blob callbacks and the public QLF
   API.  Latch a short read on the stream, preserving any original I/O
   error or exception. Never interpret EOF (-1) as a final packed byte. */
static COLD int
qlfReadError(IOSTREAM *s)
{ if ( !Sferror(s) )
    Sseterr(s, SIO_FERR, "Invalid or truncated QLF data");
  return 0;
}

static bool
fitsPayload(wic_state *state, uint64_t len)
{ if ( state->page_reader )
  { int64_t pos = Stell64(state->wicFd);
    int64_t end = state->page_reader->start;
    return pos >= 0 && pos < end && len <= (uint64_t)(end-pos);
  }
  return true;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Load a string from the input stream.   There are two cases: 0-terminated
short strings (files, etc) have  length  set   to  NULL  and the general
Prolog string case has length pointing to  a pointer. The latter is used
only for saved (directive) terms and the   result  is thus pushed to the
global stack.

Returns NULL if the string is too large.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

char *
qlfGetString(IOSTREAM *fd, size_t *length)
{ GET_LD
  int64_t n = qlfGetInt64(fd);

  if ( n < 0 || (uint64_t)n > SIZE_MAX-1024 )
  { qlfReadError(fd);
    return NULL;
  }
  if ( Sferror(fd) )
    return NULL;
  size_t len = (size_t)n;
  if ( len > (length ? globalStackLimit() : PATH_MAX) )
    return NULL;

  if ( LD->qlf.getstr_buffer_size < len+1 )
  { size_t size = ((len+1+1023)/1024)*1024;
    char *tmp = realloc(LD->qlf.getstr_buffer, size);

    if ( !tmp )
    { PL_no_memory();
      return NULL;
    }
    LD->qlf.getstr_buffer = tmp;
    LD->qlf.getstr_buffer_size = size;
  }

  if ( Sfread(LD->qlf.getstr_buffer, 1, len, fd) != len )
  { qlfReadError(fd);
    return NULL;
  }
  LD->qlf.getstr_buffer[len] = EOS;

  if ( length )
    *length = len;

  return LD->qlf.getstr_buffer;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
qlfGetStringW() reads a string written by PL_qlf_putStringW() into
a buffer of wchar_t objects.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
qlfGetStringW(IOSTREAM *fd, Buffer buf)
{ int64_t len = qlfGetInt64(fd);
  IOENC oenc = fd->encoding;

  if ( len < 0 || (uint64_t)len > SIZE_MAX/sizeof(wchar_t) )
  { qlfReadError(fd);
    return;
  }
  fd->encoding = ENC_UTF8;
  for(int64_t i=0; i<len; i++)
  { int c = Sgetcode(fd);

    if ( c < 0 )
    { qlfReadError(fd);
      break;
    }

#if SIZEOF_WCHAR_T == 2
    if ( c <= 0xffff )
    { addBuffer(buf, c, wchar_t);
    } else
    { int lp, tp;
      utf16_encode(c, &lp, &tp);
      addBuffer(buf, lp, wchar_t);
      addBuffer(buf, tp, wchar_t);
    }
#else
    addBuffer(buf, c, wchar_t);
#endif
  }
  fd->encoding = oenc;
}



static atom_t
getAtom(wic_state *state, PL_blob_t *type)
{ GET_LD
  IOSTREAM *fd = state->wicFd;
  char buf[1024];
  char *tmp = buf;
  int64_t n = qlfGetInt64(fd);
  atom_t a;

  if ( n < 0 || (uint64_t)n > SIZE_MAX-1 || Sferror(fd) ||
       (n >= (int64_t)sizeof(buf) && !fitsPayload(state, n)) )
    return qlfError(state, "Invalid QLF atom size");
  size_t len = (size_t)n;
  if ( len >= sizeof(buf) && !(tmp = malloc(len)) )
    return PL_no_memory();
  if ( Sfread(tmp, 1, len, fd) != len )
    a = qlfError(state, "Truncated QLF atom");
  else if ( type )
  { bool new;

    a = lookupBlob(tmp, len, type, &new);
  } else
  { a = lookupAtom(tmp, len);
  }

  if ( tmp != buf )
    free(tmp);

  return a;
}


static PL_blob_t *
getBlobType(IOSTREAM *fd)
{ const char *name;

  if ( !(name = qlfGetString(fd, NULL)) )
    return NULL;

  return PL_find_blob_type(name);
}


static char *
getMagicString(IOSTREAM *fd, char *buf, int maxlen)
{ char *s;
  int c;

  for( s = buf; --maxlen >= 0 && (*s = (char)(c = Sgetc(fd))); s++ )
  { if ( c == EOF )
      return NULL;
  }

  if ( maxlen > 0 )
    return buf;

  return NULL;
}


static inline uint64_t
zigzag_encode(int64_t n)
{ return ((uint64_t)n << 1) ^ (n >> 63);
}


static inline int64_t
zigzag_decode(uint64_t n)
{ return (n >> 1) ^ -(n&1);
}


static int64_t
qlfGetInt64(IOSTREAM *fd)
{ int c = Qgetc(fd);

  if ( unlikely(c == EOF) )
    return qlfReadError(fd);
  if ( c&0x80 )
  { DEBUG(MSG_QLF_INTEGER, Sdprintf("%" PRId64 "\n", zigzag_decode(c&0x7f)));
    return zigzag_decode(c&0x7f);
  } else
  { uint64_t v = c&0x7f;
    int shift = 7;

    for(;;)
    { c = Qgetc(fd);

      if ( unlikely(c == EOF || (shift == 63 && c != 0x81)) )
	return qlfReadError(fd);
      if ( c&0x80 )
      { uint64_t l = (c&0x7f);
	v |= l<<shift;
	DEBUG(MSG_QLF_INTEGER, Sdprintf("%" PRId64 "\n", zigzag_decode(v)));
	return zigzag_decode(v);
      } else
      { uint64_t b = c;
	v |= b<<shift;
	shift += 7;
      }
    }
  }
}


int32_t
qlfGetInt32(IOSTREAM *fd)
{ int64_t val = qlfGetInt64(fd);

  /* The VM signature can be an unsigned 32-bit bit pattern. */
  if ( unlikely(val < INT32_MIN || val > UINT32_MAX) )
    return qlfReadError(fd);
  return (int)val;
}


/* Most opcodes, flags and small references fit in a single byte. Keep
   this path inline, without treating EOF as a terminal packed byte. */
static unsigned int
qlfGetUInt32Tail(IOSTREAM *fd, unsigned int v)
{ if ( unlikely(v > 0x7f) )
    return qlfReadError(fd);
  for(unsigned int shift=7; shift<=28; shift+=7)
  { int c = Qgetc(fd);
    if ( unlikely(c == EOF || (shift == 28 && (c < 0x80 || c > 0x8f))) )
      return qlfReadError(fd);
    v |= (unsigned int)(c&0x7f) << shift;
    if ( c&0x80 )
      return v;
  }
  return qlfReadError(fd);
}

static inline unsigned int
qlfGetUInt32(IOSTREAM *fd)
{ int c = Qgetc(fd);
  unsigned int v = c >= 0x80 ? c-0x80 : qlfGetUInt32Tail(fd, c);

  DEBUG(MSG_QLF_INTEGER, Sdprintf("%u\n", v));
  return v;
}


#ifdef WORDS_BIGENDIAN
static const int double_byte_order[] = { 7,6,5,4,3,2,1,0 };
#else
static const int double_byte_order[] = { 0,1,2,3,4,5,6,7 };
#endif

#define BYTES_PER_DOUBLE (sizeof(double_byte_order)/sizeof(int))

double
qlfGetDouble(IOSTREAM *fd)
{ double f;
  unsigned char *cl = (unsigned char *)&f;
  unsigned int i;

  for(i=0; i<BYTES_PER_DOUBLE; i++)
  { int c = Qgetc(fd);

    if ( c == EOF )
      return qlfReadError(fd);
    cl[double_byte_order[i]] = (unsigned char)(c&0xff);
  }

  DEBUG(MSG_QLF_FLOAT, Sdprintf("qlfGetDouble() --> %f\n", f));

  return f;
}


static bool
qlfGet4BytesInt(IOSTREAM *s, uint32_t *vp)
{ uint32_t v = 0;

  for(int i=0; i<4; i++)
  { int c = Sgetc(s);
    if ( c == EOF )
      return false;
    v = (v<<8) | c;
  }
  *vp = v;
  return true;
}


#define loadXR(state, type) loadXRToken(state, Qgetc((state)->wicFd), type)

static inline bool
xrDefinition(int c)
{ return c == XR_ATOM || c == XR_FUNCTOR || c == XR_MODULE ||
	 c == XR_PRED || c == XR_FILE || c == XR_BLOB_TYPE || c == XR_BLOB;
}

/* The reserved symbol used as a dict functor is an interned byte string,
   like a text atom. Do not run arbitrary blob callbacks out of order. */
static bool
canLoadBlobOnDemand(const PL_blob_t *type)
{ return (type->flags&PL_BLOB_TEXT) || type == atomValue(ATOM_dict)->type;
}

/* A raw word alone does not distinguish a module, a source file and a
   procedure. Validate the tag before using any deferred XR as a pointer. */
static inline bool
xrMatches(int c, int type)
{ if ( type == XR_ATOMIC )
  { if ( c == XR_INT || c == XR_FLOAT || c == XR_STRING || c == XR_STRING_UTF8 )
      return true;
    type = XR_ATOM;
  }
  return c == type ||
	 (type == XR_ATOM && (c == XR_NIL || c == XR_CONS || c == XR_BLOB)) ||
	 (type == XR_MODULE && c == XR_NULL);
}

/* In a lazy load an XR_REF can refer to a definition in a page that
   has never been read. Decode that definition in place, caching it for
   the lifetime of this open file. Nested XRs use the normal decoder. */

static word
fetchPageXR(wic_state *state, unsigned int id, int type)
{ GET_LD
  qlf_page_reader *r = state->page_reader;
  IOSTREAM *fd = state->wicFd;
  int64_t here = Stell64(fd);
  unsigned int current = state->xr_id;

  if ( here < 0 || r->positions[id] >= here ||
       Sseek64(fd, r->positions[id], SIO_SEEK_SET) < 0 )
    return qlfError(state, "Cannot seek to QLF symbol %u", id);
  int c = Qgetc(fd);
  state->xr_id = id-1;
  word result = xrDefinition(c) ? loadXRc(state, c, type)
				: qlfError(state, "Invalid QLF symbol %u", id);
  state->xr_id = current;
  if ( Sseek64(fd, here, SIO_SEEK_SET) < 0 )
    return qlfError(state, "Cannot resume after QLF symbol %u", id);
  return result;
}


/* Leave a reused symbol out of the general decoder's allocation and
   recursion path. The expected type is a constant at each call site. */
#define loadXRToken(state, c, type) LDFUNC(loadXRToken, state, c, type)
static inline word
loadXRToken(DECL_LD wic_state *state, int c, int type)
{ if ( likely(c == XR_REF) )
  { unsigned int ref = qlfGetUInt32(state->wicFd);
    qlf_page_reader *r = state->page_reader;
    DEBUG(MSG_QLF_XR, Sdprintf("Reuse XR(%u)\n", ref));
    if ( unlikely(!ref || ref > state->xr_id) )
      return qlfError(state, "Invalid QLF symbol reference %u", ref);
    if ( unlikely(r != NULL) )
    { if ( ref > r->count )
	return qlfError(state, "QLF symbol %u outside directory", ref);
      if ( !r->types[ref] )
	return fetchPageXR(state, ref, type);
      if ( !xrMatches(r->types[ref], type) )
	return qlfError(state, "Wrong kind of QLF symbol %u", ref);
      return r->values[ref];
    }
    word xr = fetchBuffer(&state->xrs, ref-1, word);
    /* The ordinary table holds tagged atoms/functors and aligned pointers.
       It does not need the deferred reader's type or position arrays. */
    if ( type == XR_ATOM || type == XR_ATOMIC )
    { if ( unlikely(!isAtom(xr)) )
	return qlfError(state, "Expected atom at QLF symbol %u", ref);
    } else if ( type == XR_FUNCTOR )
    { if ( unlikely(!isFunctor(xr)) )
	return qlfError(state, "Expected functor at QLF symbol %u", ref);
    } else if ( unlikely((xr&3) || (!xr && type != XR_FILE)) )
      return qlfError(state, "Expected pointer at QLF symbol %u", ref);
    return xr;
  }
  return loadXRc(state, c, type);
}

/* Decode a new XR or an immediate value. Some constants may cause
   garbage collection or stack shifts. */
static word
loadXRc(DECL_LD wic_state *state, int c, int type)
{ IOSTREAM *fd = state->wicFd;
  qlf_page_reader *r = state->page_reader;
  word xr;
  unsigned int id = 0;

  if ( unlikely(!xrMatches(c, type)) )
    return qlfError(state, "Unexpected QLF symbol tag %d (expected %d)", c, type);

  if ( xrDefinition(c) )
  { if ( unlikely(state->xr_id == UINT32_MAX) )
      return qlfError(state, "Too many QLF symbols");
    id = ++state->xr_id;
    if ( likely(!r) )
    { /* Reserve before recursion. Nested symbols can move the buffer,
	 so keep the index, not a pointer, until decoding succeeds. */
      if ( (uint64_t)id*sizeof(word) > SIZE_MAX/2 )
	return PL_no_memory();
      addBuffer(&state->xrs, 0, word);
    } else if ( id > r->count || Stell64(fd) != r->positions[id]+1 ||
		(r->types[id] && r->types[id] != c) )
      return qlfError(state, "Invalid position of QLF symbol %u", id);
  }

  switch( c )
  { case XR_NIL:
      return ATOM_nil;
    case XR_CONS:
      return ATOM_dot;
    case XR_ATOM:
    { if ( !(xr=getAtom(state, NULL)) )
	return 0;
      DEBUG(MSG_QLF_XR, Sdprintf("XR(%d) = '%s'\n", id, stringAtom(xr)));
      break;
    }
    case XR_BLOB:
    { xr = getBlob(state);
      if ( !xr || Sferror(fd) )
      { if ( xr )
	  PL_unregister_atom(word2atom(xr));
	return qlfError(state, "Cannot load QLF blob");
      }
      DEBUG(MSG_QLF_XR, Sdprintf("XR(%d) = <blob>\n", id));
      break;
    }
    case XR_BLOB_TYPE:
    { PL_blob_t *bt = getBlobType(fd);
      if ( !bt || (r && !canLoadBlobOnDemand(bt)) )
	return qlfError(state, "Invalid QLF blob type");
      xr = ptr2word(bt);
      DEBUG(MSG_QLF_XR,
	    Sdprintf("XR(%d) = <blob-type>%s", id, word2ptr(PL_blob_t*, xr)->name));
      break;
    }
    case XR_FUNCTOR:
    { atom_t name;
      int64_t arity;

      name = word2atom(loadXR(state, XR_ATOM));
      if ( !name || (arity=qlfGetInt64(fd)) < 0 || arity > INT_MAX || Sferror(fd) )
	return qlfError(state, "Invalid QLF functor");
      xr = (word) lookupFunctorDef(name, (size_t)arity);
      DEBUG(MSG_QLF_XR,
	    Sdprintf("XR(%u) = %s/%" PRId64 "\n", id, stringAtom(name), arity));
      break;
    }
    case XR_PRED:
    { functor_t f;
      Module m;

      f = word2functor(loadXR(state, XR_FUNCTOR));
      if ( !isFunctor(f) || arityFunctor(f) > MAXARITY ||
	   !(m=word2ptr(Module, loadXR(state, XR_MODULE))) )
	return qlfError(state, "Invalid QLF procedure");
      xr = ptr2word(lookupProcedure(f, m));
      /* A temporary module may drop the pins of its procedures while
         the file is open. Re-resolve these on subsequent references. */
      if ( state->page_reader && !isPermanentModule(m) )
	return xr;
      DEBUG(MSG_QLF_XR,
	    Sdprintf("XR(%d) = proc %s\n", id, procedureName(word2ptr(Procedure, xr))));
      break;
    }
    case XR_MODULE:
    { GET_LD
      atom_t name = word2atom(loadXR(state, XR_ATOM));
      if ( !name )
	return 0;
      xr = ptr2word(lookupModule(name));
      if ( state->page_reader && !isPermanentModule(word2ptr(Module, xr)) )
	return xr;
      DEBUG(MSG_QLF_XR, Sdprintf("XR(%d) = module %s\n", id, stringAtom(name)));
      break;
    }
    case XR_INT:
    { int64_t i = qlfGetInt64(fd);
      word w;

      if ( Sferror(fd) || !put_int64(&w, i) )
	return 0;

      return w;
    }
    case XR_FLOAT:
    { word w;
      double f = qlfGetDouble(fd);

      if ( Sferror(fd) || !put_double(&w, f) )
	return 0;

      return w;
    }
#if O_STRING
    case XR_STRING:
    { char *s;
      size_t len;

      if ( (s = qlfGetString(fd, &len)) )
      { return globalString(len, s);
      } else
      { if ( Sferror(fd) )
	  return qlfError(state, "Truncated QLF string");
	if ( !PL_exception(0) )
	  raiseStackOverflow(GLOBAL_OVERFLOW);
	return 0;
      }
    }
    case XR_STRING_UTF8:
    { tmp_buffer buf;
      word s;

      initBuffer(&buf);
      qlfGetStringW(fd, (Buffer)&buf);
      s = Sferror(fd) ? 0 : globalWString(entriesBuffer(&buf, wchar_t),
					  baseBuffer(&buf, wchar_t));
      discardBuffer(&buf);

      return s;
    }
#endif
    case XR_FILE:
    { int c;

      switch( (c=Qgetc(fd)) )
      { case 'u':
	case 's':
	case 'U':
	case 'S':
	{ atom_t name   = word2atom(loadXR(state, XR_ATOM));
	  double time   = qlfGetDouble(fd);
	  PL_chars_t text;
	  SourceFile sf;

	  if ( !name || Sferror(fd) )
	    return qlfError(state, "Invalid QLF source reference");
	  if ( state->page_owner )	/* only single-source pages */
	  { xr = ptr2word(state->page_owner->file);
	    break;
	  }
	  atom_t path;
	  PL_STRINGS_MARK();
	  path = (get_atom_text(name, &text) && PL_mb_text(&text, REP_UTF8))
	       ? qlfFixSourcePath(state, text.text.t) : 0;
	  PL_STRINGS_RELEASE();
	  if ( !path )
	    return qlfError(state, "Invalid QLF source path");
	  sf = lookupSourceFile(path, true);

	  if ( sf->mtime == 0.0 )
	  { sf->mtime  = time;
	    sf->system = !!(c == 's' || c == 'S');
	    sf->isfile = !!(c == 's' || c == 'u');
	  }
	  sf->count++;
	  xr = ptr2word(sf);
	  /* do not release sf; part of state */
	  break;
	}
	case '-':
	  xr = 0;
	  break;
	default:
	  return qlfError(state, "Invalid QLF source file tag %d", c);
      }

      break;
    }
    case XR_NULL:
      return 0;
    default:
      return qlfError(state, "Illegal QLF symbol tag %d", c);
  }

  if ( unlikely(r != NULL) )
  {
    /* We may now be reading a definition already fetched by fetchPageXR(). */
    if ( isAtom(r->values[id]) )
      PL_unregister_atom(word2atom(r->values[id]));
    r->values[id] = xr;
    r->types[id] = c;
  } else
    fetchBuffer(&state->xrs, id-1, word) = xr;

  return xr;
}


static atom_t
getBlob(DECL_LD wic_state *state)
{ PL_blob_t *type = word2ptr(PL_blob_t*, loadXR(state, XR_BLOB_TYPE));

  if ( !type )
    return 0;
  if ( type->load )
  { atom_t a;
    wic_state *save = LD->qlf.read_state;

    LD->qlf.read_state = state;
    a = (*type->load)(state->wicFd);
    LD->qlf.read_state = save;

    return a;
  } else
  { return getAtom(state, type);
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Returns false while leaving a resource exception if the term cannot be
allocated.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define do_load_qlf_term(state, vars, nvars, term) \
	LDFUNC(do_load_qlf_term, state, vars, nvars, term)
static int
do_load_qlf_term(DECL_LD wic_state *state, term_t vars[], int nvars,
		 term_t term)
{ IOSTREAM *fd = state->wicFd;
  int c = Qgetc(fd);

  if ( c == 'v' )
  { int id = qlfGetInt32(fd);

    if ( id < 0 || id >= nvars )
      return qlfLoadError(state);
    if ( vars[id] )
    { return PL_unify(term, vars[id]);
    } else
    { if ( (vars[id] = PL_new_term_ref()) )
      { PL_put_term(vars[id], term);
	return true;
      }
      return false;
    }
  } else if ( c == 't' )
  { functor_t f;
    term_t c2;

    if ( (f = (functor_t) loadXR(state, XR_FUNCTOR)) &&
	 (c2 = PL_new_term_ref()) &&
	 PL_unify_functor(term, f) )
    { size_t arity = arityFunctor(f);
      size_t n;

      for(n=0; n < arity; n++)
      { _PL_get_arg(n+1, term, c2);
	if ( !do_load_qlf_term(state, vars, nvars, c2) )
	  return false;
      }

      return true;
    }

    return false;
  } else
  { word w;

    if ( (w=loadXRToken(state, c, XR_ATOMIC)) )
      return PL_unify_atomic(term, w);

    return false;
  }
}


#define loadQlfTerm(state, term) LDFUNC(loadQlfTerm, state, term)
static int
loadQlfTerm(DECL_LD wic_state *state, term_t term)
{ IOSTREAM *fd = state->wicFd;
  int nvars;
  term_t fast[32];
  term_t *vars;
  int rc;

  DEBUG(MSG_QLF_TERM, Sdprintf("Loading from %" PRId64 " ...", Stell64(fd)));

  nvars = qlfGetInt32(fd);
  if ( nvars < 0 || (uint64_t)nvars*sizeof(*vars) > SIZE_MAX || Sferror(fd) )
    return qlfLoadError(state);
  if ( nvars <= (int)(sizeof(fast)/sizeof(*fast)) )
  { vars = fast;
  } else if ( !(vars = tmp_malloc(nvars * sizeof(*vars))) )
    return PL_no_memory();
  memset(vars, 0, nvars * sizeof(*vars));

  PL_put_variable(term);
  rc = do_load_qlf_term(state, vars, nvars, term);
  if ( vars != fast )
    tmp_free(vars);
  if ( rc )
    resortDictsInTerm(term);
  DEBUG(MSG_QLF_TERM,
	Sdprintf("Loaded ");
	PL_write_term(Serror, term, 1200, 0);
	Sdprintf(" to %" PRId64 "\n", Stell64(fd)));
  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Load intermediate code state from the  specified stream. rcpath contains
the ZIP file name.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

bool
loadWicFromStream(const char *rcpath, IOSTREAM *fd)
{ wic_state state;
  int rval;

  memset(&state, 0, sizeof(state));
  state.wicFd = fd;
  state.wicFile = (char*)rcpath;

  initBuffer(&state.xrs);
  rval = loadWicFd(&state);
  discardXRs(&state);

  return rval;
}


static bool
loadWicFile(const char *file)
{ IOSTREAM *fd;
  int rval;

  if ( !(fd = Sopen_file(file, "rb" TRACK_POS)) )
  { warning("Cannot open Quick Load File %s: %s", file, OsError());
    return false;
  }

  rval = loadWicFromStream(file, fd);
  Sclose(fd);

  return rval;
}


static bool
loadWicFd(wic_state *state)
{ GET_LD
  IOSTREAM *fd = state->wicFd;

  if ( !qlfIsCompatible(state, saveMagic) ||
       !pushPathTranslation(state, systemDefaults.home, PATH_ISDIR) )
    return false;

  for(;;)
  { int c = Qgetc(fd);

    switch( c )
    { case EOF:
      case 'T':				/* trailer */
	popPathTranslation(state);
	succeed;
      case 'W':
	{ char *name;
	  if ( !qlfGetString(fd, NULL) || !(name=qlfGetString(fd, NULL)) )
	  { popPathTranslation(state);
	    return qlfError(state, "Invalid WIC file name");
	  }
	  name = store_string(name);
	  loadWicFile(name);
	  remove_string(name);
	  continue;
	}
      case 'X':
	break;
      default:
	{ if ( !loadStatement(state, c, false) && state->read_error )
	  { popPathTranslation(state);
	    return false;
	  }
	  continue;
	}
    }
  }
}


static bool
loadStatement(DECL_LD wic_state *state, int c, int skip)
{ IOSTREAM *fd = state->wicFd;

  if ( state->page_reader && (c == 'Q' || c == 'M' || c == 'L') )
    return qlfError(state, "Unexpected nested part in lazy QLF");
  switch(c)
  { case 'P':
      return loadPredicate(state, skip);

    case 'O':
    { atom_t mname = word2atom(loadXR(state, XR_ATOM));
      Module om = LD->modules.source;
      bool rval;

      if ( !mname )
	return false;
      LD->modules.source = lookupModule(mname);
      rval = loadPredicate(state, skip);
      LD->modules.source = om;

      return rval;
    }
    case 'I':
      return loadImport(state, skip);
    case 'L':
      return loadInclude(state, skip);
    case 'D':
    { fid_t cid;

      if ( (cid=PL_open_foreign_frame()) )
      { term_t goal = PL_new_term_ref();
	atom_t  osf = source_file_name;
	int     oln = source_line_no;

	source_file_name = (state->currentSource ? state->currentSource->name
						 : NULL_ATOM);
	source_line_no   = qlfGetInt32(fd);

	if ( !goal || !loadQlfTerm(state, goal) )
	{ PL_discard_foreign_frame(cid);
	  source_file_name = osf;
	  source_line_no = oln;
	  return qlfError(state, "Invalid QLF directive");
	}
	DEBUG(MSG_QLF_DIRECTIVE,
	      if ( source_file_name )
	      { Sdprintf("%s:%d: Directive: ",
			  PL_atom_chars(source_file_name), source_line_no);
	      } else
	      { Sdprintf("Directive: ");
	      }
	      PL_write_term(Serror, goal, 1200, PL_WRT_NEWLINE));
	if ( !skip )
	{ if ( !callProlog(MODULE_user, goal, PL_Q_NODEBUG, NULL) )
	  { if ( !printMessage(ATOM_warning,
			       PL_FUNCTOR_CHARS, "goal_failed", 2,
				 PL_CHARS, "directive",
				 PL_TERM, goal) )
	      PL_clear_exception();
	  }
	}
	PL_discard_foreign_frame(cid);

	source_file_name = osf;
	source_line_no   = oln;

	succeed;
      }

      return false;
    }

    case 'Q':
    { bool rc;

      state->load_nesting++;
      rc = loadPart(state, NULL, skip);
      state->load_nesting--;

      return rc;
    }
    case 'M':
      return loadInModule(state, skip);

    default:
      return qlfLoadError(state);
  }
}


static void
loadPredicateFlags(wic_state *state, Definition def, int skip)
{ unsigned int flags = qlfGetUInt32(state->wicFd);

  if ( !skip )
  { GET_LD
    uint64_t lflags = 0;

    if ( flags & PRED_SYSTEM )	     lflags |= P_LOCKED;
    if ( flags & PRED_HIDE_CHILDS )  lflags |= HIDE_CHILDS;
    if ( flags & PRED_DET )          lflags |= P_DET;
    if ( flags & PRED_NON_TERMINAL ) lflags |= P_NON_TERMINAL;
    if ( !hasClausesDefinition(def) )
    { /* As for dynamic/1, do not undo an earlier '$notransact'/1
	 declaration (in particular for the loader's own bookkeeping). */
      if ( (flags & PRED_DYNAMIC) && isoff(def, P_DYNAMIC) )
	lflags |= P_DYNAMIC|P_TRANSACT;
      if ( flags & PRED_MULTIFILE )  lflags |= P_MULTIFILE;
    }

    set(def, lflags);
    MCALL_CACHE_INVALIDATE();
  }
}

#ifdef O_GMP

static void
mpz_hdr_size(ssize_t hdrsize, mpz_t mpz, size_t *wszp)
{ size_t size     = hdrsize >= 0 ? hdrsize : -hdrsize;
  size_t limpsize = (size+sizeof(mp_limb_t)-1)/sizeof(mp_limb_t);
  size_t wsize    = (limpsize*sizeof(mp_limb_t)+sizeof(word)-1)/sizeof(word);

  /* In pl-gmp.c, we have
   * DEBUG(0, assert(sizeof(mpz->_mp_size) == sizeof(int)));
   */
  mpz->_mp_size  = (int) limpsize; /* dubious */
  mpz->_mp_alloc = (int) limpsize;

  *wszp = wsize;
}

#endif /*O_GMP*/

#ifdef O_BIGNUM
#define ABS(x) ((x) >= 0 ? (x) : -(x))
#define BF_WSIZE(bf) (bf.len*sizeof(mp_limb_t)+sizeof(word)-1)/sizeof(word)

static int
mp_cpsign(ssize_t hdrsize, int mpsize)
{ return hdrsize >= 0 ? mpsize : -mpsize;
}

/* Reject signed-size overflow and impossible limb counts before allocating
   the temporary byte string or importing a truncated number. */
static bool
qlf_mp_size(IOSTREAM *fd, ssize_t *size)
{ int64_t n = qlfGetInt64(fd);
  int64_t max = (int64_t)INT_MAX*sizeof(mp_limb_t);
  if ( !n || n < -max || n > max ||
       (uint64_t)ABS(n) > wsizeofInd(~(word)0)/2*sizeof(word)-8*sizeof(word) )
    return false;
  *size = (ssize_t)n;
  return true;
}

static bool
qlf_mpz_load(wic_state *state, Buffer buf)
{ IOSTREAM *fd = state->wicFd;
  ssize_t hdrsize;
  size_t wsize;			/* limb size in words */
  word m;
  Word p;
  char fast[1024];
  char *cbuf = fast;

  if ( !qlf_mp_size(fd, &hdrsize) )
    return false;
  size_t bytes = ABS(hdrsize);

  if ( !fitsPayload(state, bytes) )
    return false;
  if ( bytes >= sizeof(fast) && !(cbuf = malloc(bytes)) )
    return PL_no_memory();
  if ( Sfread(cbuf, 1, bytes, fd) != bytes || !cbuf[0] )
    goto error;

#if O_BF
  bf_t bf;
  bf_import_dimension(&bf, (const unsigned char*)cbuf, bytes);
  wsize = BF_WSIZE(bf);
  m = mkIndHdr(wsize+2, TAG_INTEGER);
  if ( !(p = allocFromBuffer(buf, sizeof(word)*(wsize+3))) )
    goto error;
  *p++ = m;
  *p++ = mpz_size_stack(mp_cpsign(hdrsize, bf.len));
  *p++ = bf.expn;
  p[wsize-1] = 0;			/* padding */
  bf.tab = (mp_limb_t*)p;
  mpz_import(&bf, bytes, 1, 1, 1, 0, cbuf);
#else
  mpz_t mpz;
  mpz_hdr_size(hdrsize, mpz, &wsize);
  m = mkIndHdr(wsize+1, TAG_INTEGER);
  if ( !(p = allocFromBuffer(buf, sizeof(word)*(wsize+2))) )
    goto error;

  *p++ = m;
  *p++ = mpz_size_stack(mp_cpsign(hdrsize, mpz->_mp_size));
  p[wsize-1] = 0;			/* padding */
  mpz->_mp_d = (mp_limb_t*)p;
  mpz_import(mpz, bytes, 1, 1, 1, 0, cbuf);
  assert((Word)mpz->_mp_d == p);
#endif

  if ( cbuf != fast )
    free(cbuf);
  return true;
error:
  if ( cbuf != fast )
    free(cbuf);
  return false;
}

static bool
qlf_mpq_load(wic_state *state, Buffer buf)
{ IOSTREAM *fd = state->wicFd;
  ssize_t num_hdrsize, den_hdrsize;
  if ( !qlf_mp_size(fd, &num_hdrsize) || !qlf_mp_size(fd, &den_hdrsize) ||
       den_hdrsize < 0 )
    return false;
  size_t num_bytes = ABS(num_hdrsize);
  size_t den_bytes = ABS(den_hdrsize);
  size_t bytes = num_bytes+den_bytes;
  char fast[1024];
  char *nbuf = fast, *dbuf;
  size_t wsize, num_wsize, den_wsize;
  word m;
  Word p;

  if ( !fitsPayload(state, bytes) )
    return false;
  if ( bytes >= sizeof(fast) && !(nbuf = malloc(bytes)) )
    return PL_no_memory();
  dbuf = nbuf+num_bytes;
  if ( Sfread(nbuf, 1, bytes, fd) != bytes || !nbuf[0] || !dbuf[0] )
    goto error;

#if O_BF
  bf_t nbf, dbf;
  bf_import_dimension(&nbf, (const unsigned char*)nbuf, num_bytes);
  num_wsize = BF_WSIZE(nbf);
  bf_import_dimension(&dbf, (const unsigned char*)dbuf, den_bytes);
  den_wsize = BF_WSIZE(dbf);
  wsize = num_wsize + den_wsize;
  m     = mkIndHdr(wsize+4, KIND_MPQ);
  if ( !(p = allocFromBuffer(buf, sizeof(word)*(wsize+5))) )
    goto error;

  *p++ = m;
  *p++ = mpz_size_stack(mp_cpsign(num_hdrsize, nbf.len));
  *p++ = nbf.expn;
  *p++ = mpz_size_stack(mp_cpsign(den_hdrsize, dbf.len));
  *p++ = dbf.expn;
  p[num_wsize-1] = 0;
  nbf.tab = (mp_limb_t*)p;
  mpz_import(&nbf, num_bytes, 1, 1, 1, 0, nbuf);
  p += num_wsize;
  p[den_wsize-1] = 0;
  dbf.tab = (mp_limb_t*)p;
  mpz_import(&dbf, den_bytes, 1, 1, 1, 0, dbuf);
#else
  mpz_t num;
  mpz_t den;
  mpz_hdr_size(num_hdrsize, num, &num_wsize);
  mpz_hdr_size(den_hdrsize, den, &den_wsize);
  wsize = num_wsize + den_wsize;
  m     = mkIndHdr(wsize+2, KIND_MPQ);
  if ( !(p = allocFromBuffer(buf, sizeof(word)*(wsize+3))) )
    goto error;

  *p++ = m;
  *p++ = mpz_size_stack(mp_cpsign(num_hdrsize, num->_mp_size));
  *p++ = mpz_size_stack(mp_cpsign(den_hdrsize, den->_mp_size));
  p[num_wsize-1] = 0;
  num->_mp_d = (mp_limb_t*)p;
  mpz_import(num, num_bytes, 1, 1, 1, 0, nbuf);
  p += num_wsize;
  p[den_wsize-1] = 0;
  den->_mp_d = (mp_limb_t*)p;
  mpz_import(den, den_bytes, 1, 1, 1, 0, dbuf);
#endif

  if ( nbuf != fast )
    free(nbuf);
  return true;
error:
  if ( nbuf != fast )
    free(nbuf);
  return false;
}

#endif /*O_BIGNUM*/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Label handling
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct vm_rlabel
{ size_t        offset;			/* location of jump */
  size_t	soi;			/* start of instruction */
  unsigned int	id;			/* label id */
} vm_rlabel;

typedef struct vm_rlabel_state
{ size_t	soi;			/* offset for start of instruction */
  tmp_buffer	buf;			/* buffer labels */
} vm_rlabel_state;

static void
init_rlabels(vm_rlabel_state *state)
{ initBuffer(&state->buf);
}

static void
exit_rlabels(vm_rlabel_state *state)
{ discardBuffer(&state->buf);
}

static void
push_rlabel(vm_rlabel_state *state, unsigned int id, size_t offset)
{ vm_rlabel *top    = allocFromBuffer(&state->buf, sizeof(*top));
  vm_rlabel *bottom = baseBuffer(&state->buf, vm_rlabel);
  vm_rlabel *prev   = top;

  while(prev > bottom && id > prev[-1].id)
    prev--;
  memmove(prev+1, prev, (char*)top - (char*)prev);
  prev->id     = id;
  prev->soi    = state->soi;
  prev->offset = offset;
}

static bool
resolve_rlabel(vm_rlabel_state *state, unsigned int id, Code base, Clause clause)
{ vm_rlabel *top    = topBuffer(&state->buf, vm_rlabel);
  vm_rlabel *bottom = baseBuffer(&state->buf, vm_rlabel);
  size_t copy = 0;

  DEBUG(MSG_QLF_LABEL,
	Sdprintf("%s: V_LABEL %d\n", predicateName(clause->predicate), id));

  while(top > bottom)
  { --top;
    if ( top->id < id )
    { copy++;
      continue;
    }

    if ( top->id == id )
    { Code pc = &base[top->soi];
      size_t jmp;

      pc = stepPC(pc);				/* end of instruction */
      if ( base[top->offset] != (code)id )
	return false;
      jmp = &base[state->soi] - pc;
      base[top->offset] = jmp;
      DEBUG(MSG_QLF_LABEL,
	    Sdprintf("  Put %d at %zd\n", (int)jmp, top->offset));
      continue;
    }

    if ( top->id > id )
    { top++;

      if ( copy	)
      { vm_rlabel *cptop  = topBuffer(&state->buf, vm_rlabel);
	size_t     cpsize = copy*sizeof(*cptop);

	memmove(top, cptop - copy, cpsize);
	state->buf.top = (char*)(top+copy);
      } else
      { state->buf.top = (char*)top;
      }

      break;
    }
  }
  return true;
}


static void
loadClauseFlags(wic_state *state, Clause cl, int skip)
{ unsigned int flags = qlfGetUInt32(state->wicFd);

  if ( !skip )
  { unsigned int lflags = 0;

    if ( (flags&CLAUSE_UNIT_CLAUSE) ) lflags |= UNIT_CLAUSE;
    if ( (flags&CLAUSE_SSU_COMMIT) )  lflags |= SSU_COMMIT_CLAUSE;
    if ( (flags&CLAUSE_SSU_CHOICE) )  lflags |= SSU_CHOICE_CLAUSE;
    if ( (flags&CLAUSE_HEAD_TERMS) )  lflags |= CL_HEAD_TERMS;
    if ( (flags&CLAUSE_SHARED_SLOTS) ) lflags |= CL_SHARED_SLOTS;
    lflags |= (flags&CLAUSE_ARGS_REUSED); /* mask of reused arguments */

    cl->flags = lflags;
  }
  if ( (flags&CLAUSE_SHARED_SLOTS) )
  { clsize_t base = qlfGetUInt32(state->wicFd);

    if ( !skip )
      cl->shared_base = base;
  }
}


static bool
loadPredicate(DECL_LD wic_state *state, int skip)
{ Procedure proc;
  Definition def;
  functor_t f = (functor_t) loadXR(state, XR_FUNCTOR);

  if ( !isFunctor(f) || arityFunctor(f) > MAXARITY )
    return qlfError(state, "Invalid predicate functor");
  proc = skip ? lookupProcedure(f, LD->modules.source)
	      : lookupProcedureToDefine(f, LD->modules.source);
  if ( !proc )
    return qlfError(state, "Cannot define QLF predicate");
  DEBUG(MSG_QLF_PREDICATE, Sdprintf("Loading %s%s",
				    procedureName(proc),
				    skip ? " (skip)" : ""));

  def = proc->definition;
  if ( !skip && state->currentSource )
  { if ( def->impl.any.defined )
    { if ( !redefineProcedure(proc, state->currentSource, DISCONTIGUOUS_STYLE) )
      { if ( state->page_reader )
	  return false;
	bool rc = printMessage(ATOM_error, exception_term);
	(void)rc;
	PL_clear_exception();
	skip = true;
      }
    }
    if ( !skip )
      addProcedureSourceFile(state->currentSource, proc);
  }
  loadPredicateFlags(state, def, skip);

  qlf_page_reader *r = state->page_reader;
  if ( r && state->region < r->nregions )
  { qlf_region *p = &r->regions[state->region];
    int64_t here = Stell64(state->wicFd);

    if ( here < 0 || here > p->start )
      return qlfError(state, "Missed deferred predicate boundary");
    if ( here == p->start )
    { if ( !state->currentSource || LD->modules.source->name != r->module ||
	   p->functor != f || state->xr_id != p->xr || p->count > SIZE_MAX-r->deferred )
	return qlfError(state, "Invalid deferred predicate at %" PRId64, here);

      /* This is the last point at which we can choose ordinary loading
	 without replaying a directive. A duplicate module is skipped just
	 as in an eager load. Never attach a handler to the other owner. */
      if ( state->eager_pis &&
	   (skip || def->module->name != r->module ||
	    !deferQLFPredicate(def, state->currentSource, p->indexed)) )
      { term_t pi = PL_new_term_ref();
	if ( !pi || !PL_unify_list(state->eager_pis, pi, state->eager_pis) ||
	     !unify_functor(pi, f, GP_NAMEARITY) ||
	     !loadClauses(state, proc, skip, SIZE_MAX) )
	  return false;
	if ( Stell64(state->wicFd) != p->end || state->xr_id != p->next_xr )
	  return qlfError(state, "Invalid eager predicate boundary");
	p->eager = true;
	state->region++;
	return true;
      }
      if ( Qgetc(state->wicFd) != 'C' ||
	   Sseek64(state->wicFd, p->end-1, SIO_SEEK_SET) < 0 ||
	   Qgetc(state->wicFd) != 'X' )
	return qlfError(state, "Invalid deferred predicate at %" PRId64, here);
      if ( !state->preflight )
      { if ( !registerDeferredProcedureSource(state->currentSource, proc) )
	  return false;
	r->deferred += p->count;
      }
      state->xr_id = p->next_xr;
      state->region++;
      return true;
    }
  }

  return loadClauses(state, proc, skip, SIZE_MAX);
}

/* A full predicate ends with 'X'. A single page stops after count
   clauses. Both paths install normal, heap-owned VM clauses. */

static bool
loadClauses(DECL_LD wic_state *state, Procedure proc, int skip, size_t count)
{ IOSTREAM *fd = state->wicFd;
  Definition def = proc->definition;
  Clause clause;
  SourceFile csf = NULL;

  while ( count > 0 )
  { switch(Qgetc(fd) )
    { case 'X':
      { DEBUG(MSG_QLF_PREDICATE, Sdprintf("ok\n"));
	return !state->page_owner;
      }
      case 'L':
	if ( state->page_reader || !loadInclude(state, skip) )
	  return qlfError(state, "Unexpected include in QLF clause range");
	continue;
      case 'C':			/* next clause */
      { int has_dicts = 0;
	tmp_buffer buf;
	vm_rlabel_state lstate;
	Module ctx = def->module;

	DEBUG(MSG_QLF_PREDICATE, Sdprintf("."));
	initBuffer(&buf);
	init_rlabels(&lstate);
	clause = (Clause)allocFromBuffer(&buf, sizeofClause(0));
	clause->references   = 0;
	clause->tr_erased_no = 0;
	clause->shared_base  = 0;
	clause->line_no	     = qlfGetUInt32(fd);

	SourceFile of = word2ptr(SourceFile, loadXR(state, XR_FILE));
	if ( state->read_error )
	  goto bad_clause;
	SourceFile sf = word2ptr(SourceFile, loadXR(state, XR_FILE));
	if ( state->read_error || (!!sf != !!of) ||
	     (state->page_owner && (of != sf || sf != state->page_owner->file)) )
	  goto bad_clause;
	clause->owner_no  = of ? of->index : 0;
	clause->source_no = sf ? sf->index : 0;

	clause->prolog_vars = (clsize_t) qlfGetUInt32(fd);
	clause->variables   = (clsize_t) qlfGetUInt32(fd);
	loadClauseFlags(state, clause, skip);
	clause->predicate = def;

#define addCode(c) addBuffer(&buf, (code)(c), code)
#define addWord(c) addBuffer(&buf, (word)(c), word)

	for(;;)
	{ code op = qlfGetUInt32(fd);
	  const char *ats;
	  int n = 0;

	  if ( unlikely(ison(fd, SIO_FERR|SIO_FEOF)) )
	    goto bad_clause;
	  lstate.soi = entriesBuffer(&buf, code);
	  switch(op)
	  { case V_LABEL:
	    { unsigned lbl = qlfGetUInt32(fd);
	      if ( !resolve_rlabel(&lstate, lbl, baseBuffer(&buf, code),
				   baseBuffer(&buf, struct clause)) )
		goto bad_clause;
	      continue;
	    }
	    case V_H_INTEGER:
	    case V_B_INTEGER:
	    case V_A_INTEGER:
	    { int64_t val = qlfGetInt64(fd);

#if CODES_PER_WORD == 1
	      addCode(encode(op==V_H_INTEGER ? H_SMALLINT : op==V_B_INTEGER ? B_SMALLINT : A_INTEGER));
	      addCode((scode)val);
#else
	      if ( (scode)val== val )
	      { addCode(encode(op==V_H_INTEGER ? H_SMALLINT : op==V_B_INTEGER ? B_SMALLINT : A_INTEGER));
		addCode((scode)val);
	      } else
	      { addCode(encode(op==V_H_INTEGER ? H_SMALLINTW : op==V_B_INTEGER ? B_SMALLINTW : A_INTEGERW));
		addMultipleBuffer(&buf, &val, CODES_PER_WORD, code);
	      }
#endif
	      continue;
	    }
	  }

	  if ( op >= I_HIGHEST )
	    goto bad_clause;

	  ats = VM_ARGTYPES(&codeTable[op]);
	  DEBUG(MSG_QLF_VMI,
		Sdprintf("\t%s from %" PRId64 "\n", codeTable[op].name, Stell64(fd)));
	  if ( op == I_CONTEXT && !skip )
	  { clause = baseBuffer(&buf, struct clause);
	    set(clause, CL_BODY_CONTEXT);
	    set(def, P_MFCONTEXT);
	  }
	  addCode(encode(op));
	  DEBUG(0,
		{ const char ca1_float[2] = {CA1_FLOAT};
		  const char ca1_word[2] = {CA1_WORD};
		  assert(codeTable[op].arguments == VM_DYNARGC ||
			 (size_t)codeTable[op].arguments == strlen(ats) ||
			 (streq(ats, ca1_float) &&
			  codeTable[op].arguments == CODES_PER_DOUBLE) ||
			 (streq(ats, ca1_word) &&
			  codeTable[op].arguments == CODES_PER_WORD));
		});

	  for(n=0; ats[n]; n++)
	  { switch(ats[n])
	    { case CA1_LPROC:
	      { if ( state->saved_version >= 71 )
		{ functor_t f = word2functor(loadXR(state, XR_FUNCTOR));
		  if ( !isFunctor(f) || arityFunctor(f) > MAXARITY )
		    goto bad_clause;
		  Procedure proc = isCurrentProcedure(f, MODULE_system);

		  if ( !proc || isoff(proc->definition, P_ISO) )
		    proc = lookupProcedure(f, ctx);
		  if ( !proc )
		    goto bad_clause;
		  addCode(ptr2code(proc));
		  break;
		}
	      }
	      /*FALLTHROUGH*/
	      case CA1_PROC:
	      { word w = loadXR(state, XR_PRED);
		if ( !w )
		  goto bad_clause;
		addCode(w);
		break;
	      }
	      case CA1_FUNC:
	      { word w = loadXR(state, XR_FUNCTOR);
		if ( !isFunctor(w) )
		  goto bad_clause;
		FunctorDef fd = valueFunctor(w);
		if ( fd->name == ATOM_dict )
		  has_dicts++;

		addCode(w);
		break;
	      }
	      case CA1_DATA:
	      { word w = loadXR(state, XR_ATOMIC);
		if ( !isAtom(w) && !isTaggedInt(w) )
		  goto bad_clause;
		addCode(w);
		break;
	      }
	      case CA1_AFUNC:
	      { functor_t f = word2functor(loadXR(state, XR_FUNCTOR));
		if ( !isFunctor(f) )
		  goto bad_clause;
		int  i = indexArithFunction(f);
		if ( i <= 0 )
		  goto bad_clause;
		addCode(i);
		break;
	      }
	      case CA1_MODULE:
	      { Module m = word2ptr(Module, loadXR(state, XR_MODULE));
		if ( state->read_error || (!m && op == I_CONTEXT) )
		  goto bad_clause;
		addCode(m);
		if ( op == I_CONTEXT )
		  ctx = m;
		break;
	      }
	      case CA1_JUMP:
	      { unsigned lbl = qlfGetUInt32(fd);
		size_t off = entriesBuffer(&buf, code);
		addCode(lbl);
		push_rlabel(&lstate, lbl, off);
		break;
	      }
	      case CA1_INTEGER:
		addCode((code)qlfGetInt64(fd));
		break;
	      case CA1_VAR:
	      case CA1_FVAR:
	      case CA1_CHP:
	      { int64_t var = qlfGetInt64(fd);
		if ( var < INT32_MIN || var > UINT32_MAX )
		  goto bad_clause;
		addCode((code)OFFSET_VAR(var));
		break;
	      }
	      case CA1_WORD:
	      { sword val = qlfGetInt64(fd);

		addMultipleBuffer(&buf, &val, CODES_PER_WORD, code);
		break;
	      }
	      case CA1_FLOAT:
	      { double f = qlfGetDouble(fd);

		addMultipleBuffer(&buf, (char*)&f, sizeof(double), char);
		break;
	      }
	      case CA1_STRING:		/* <n> chars */
	      { int64_t len = qlfGetInt64(fd);
		int   c0 = Qgetc(fd);

		size_t max = wsizeofInd(~(word)0)*sizeof(word);
		if ( len < 0 || (c0 != 'B' && c0 != 'W') ||
		     (c0 == 'B' && (!len || (uint64_t)len >= max)) ||
		     (c0 == 'W' && (uint64_t)len+1 >= max/sizeof(pl_wchar_t)) ||
		     !fitsPayload(state, len-(c0=='B')) )
		  goto bad_clause;
		size_t l = (size_t)len;
		if ( c0 == 'B' )
		{ size_t lw = (l+sizeof(word))/sizeof(word);
		  size_t pad = (lw*sizeof(word) - l);
		  Word bp;
		  char *s;

		  DEBUG(MSG_QLF_VMI, Sdprintf("String of %ld bytes\n", l));
		  if ( !(bp=allocFromBuffer(&buf, sizeof(word)*(lw+1))) )
		  { PL_no_memory();
		    goto bad_clause;
		  }
		  s = (char *)&bp[1];
		  *bp = mkBlobHdr(lw, pad, TAG_STRING);
		  bp += lw;
		  *bp++ = 0L;
		  *s++ = 'B';
		  l--;
		  if ( Sfread(s, 1, l, fd) != l )
		    goto bad_clause;
		} else
		{ size_t i;
		  size_t  bs = (l+1)*sizeof(pl_wchar_t);
		  size_t  lw = (bs+sizeof(word))/sizeof(word);
		  size_t  pad = (lw*sizeof(word) - bs);
		  word	   m = mkBlobHdr(lw, pad, TAG_STRING);
		  IOENC oenc = fd->encoding;

		  DEBUG(MSG_QLF_VMI,
			Sdprintf("Wide string of %zd chars; lw=%zd; pad=%d\n",
				 l, lw, pad));

		  addWord(m);		/* The header */
		  addBuffer(&buf, 'W', char);
		  for(i=1; i<sizeof(pl_wchar_t); i++)
		    addBuffer(&buf, 0, char);

		  fd->encoding = ENC_UTF8;
		  for(i=0; i<l; i++)
		  { int code = Sgetcode(fd);
		    pl_wchar_t c = code;

		    if ( code < 0 )
		    { fd->encoding = oenc;
		      goto bad_clause;
		    }
		    if ( (int)c != code )
		    { state->errors.invalid_wide_chars++;
		      c = UTF8_MALFORMED_REPLACEMENT;
		    }

		    addBuffer(&buf, c, pl_wchar_t);
		  }
		  fd->encoding = oenc;

		  for(i=0; i<pad; i++)
		    addBuffer(&buf, 0, char);
		}
		break;
	      }
#ifdef O_BIGNUM
	      case CA1_MPZ:
		DEBUG(MSG_QLF_VMI, Sdprintf("Loading MPZ from %" PRId64 "\n", Stell64(fd)));
		if ( !qlf_mpz_load(state, (Buffer)&buf) )
		  goto bad_clause;

		DEBUG(MSG_QLF_VMI, Sdprintf("Loaded MPZ to %" PRId64 "\n", Stell64(fd)));
		break;
	      case CA1_MPQ:
		DEBUG(MSG_QLF_VMI, Sdprintf("Loading MPQ from %" PRId64 "\n", Stell64(fd)));
		if ( !qlf_mpq_load(state, (Buffer)&buf) )
		  goto bad_clause;
		DEBUG(MSG_QLF_VMI, Sdprintf("Loaded MPQ to %" PRId64 "\n", Stell64(fd)));
		break;
#endif
	      default:
		goto bad_clause;
	    }
	  }
	  switch(op)
	  { case I_EXITFACT:
	    case I_EXIT:			/* fact */
	      goto done;
	  }
	}

      done:
	if ( !skip )
	{ size_t csize  = sizeOfBuffer(&buf);
	  size_t ncodes = (csize-sizeofClause(0))/sizeof(code);
	  Clause bcl    = baseBuffer(&buf, struct clause);

	  if ( ncodes > UINT32_MAX )
	    goto bad_clause;
	  bcl->code_size = (clsize_t)ncodes;
	  if ( has_dicts && !resortDictsInClause(bcl) )
	    goto bad_clause;

	  /* Private page modules must not register as source owners.
	     All clauses, including evicted pages, need the matching
	     counts and source references released by unallocClause(). */
	  if ( of && of != csf && !state->page_owner )
	  { addProcedureSourceFile(sf, proc);
	    csf = of;
	  }
	  clause = (Clause)PL_malloc_atomic(csize);
	  memcpy(clause, bcl, csize);
	  register_clause_symbols(clause, false);

	  if ( csf )
	    csf->current_procedure = proc;

	  countNewClause(clause);
	  ATOMIC_ADD(&def->module->code_size, csize + SIZEOF_CREF_CLAUSE);
	  if ( !assertProcedureSource(csf, proc, clause) && state->page_reader )
	    goto bad_clause;
	}

	exit_rlabels(&lstate);
	discardBuffer(&buf);
	if ( state->page_owner )
	  count--;
	break;

      bad_clause:
	exit_rlabels(&lstate);
	discardBuffer(&buf);
	return qlfError(state, "Invalid or truncated QLF clause at %" PRId64,
			Stell64(fd));
      }
      default:
	return qlfError(state, "Invalid clause record");
    }
  }
  return true;
}


static bool
runInitialization(SourceFile sf)
{ int rc = false;

  if ( sf )
  { GET_LD
    fid_t fid = PL_open_foreign_frame();
    term_t av = PL_new_term_refs(2);
    predicate_t pred;

    pred = _PL_predicate("$run_initialization", 2, "system",
			 &GD->procedures.drun_initialization2);

    PL_put_atom(av+0, sf->name);
    PL_put_nil( av+1);
    rc = PL_call_predicate(MODULE_system, PL_Q_NORMAL, pred, av);

    PL_discard_foreign_frame(fid);
  }

  return rc;
}


static bool
loadImport(DECL_LD wic_state *state, int skip)
{ Procedure proc = word2ptr(Procedure, loadXR(state, XR_PRED));
  int flags = qlfGetInt32(state->wicFd);

  if ( !proc || Sferror(state->wicFd) )
    return qlfError(state, "Invalid QLF import");
  if ( !skip )
    return importDefinitionModule(LD->modules.source, proc->definition, flags);

  succeed;
}


static atom_t
qlfFixSourcePath(wic_state *state, const char *raw)
{ char buf[PATH_MAX];
  char *canonical;

  if ( state->load_state->has_moved &&
       strprefix(raw, state->load_state->save_dir) )
  { char *s;
    size_t lensave = strlen(state->load_state->save_dir);
    const char *tail = &raw[lensave];

    if ( strlen(state->load_state->load_dir)+1+strlen(tail)+1 > PATH_MAX )
      return qlfError(state, "Path name too long: %s", raw);

    strcpy(buf, state->load_state->load_dir);
    s = &buf[strlen(buf)];
    strcpy(s, tail);
  } else
  { if ( strlen(raw)+1 > PATH_MAX )
      return qlfError(state, "Path name too long: %s", raw);
    strcpy(buf, raw);
  }

  if ( (canonical=canonicalisePath(buf, sizeof(buf))) )
  { atom_t translated = file_name_to_atom(canonical);

    if ( strcmp(raw, canonical) )
    { path_translated *tr = PL_malloc(sizeof(*tr));

      tr->from = file_name_to_atom(raw);
      tr->to   = translated;
      tr->next = state->load_state->translated;
      state->load_state->translated = tr;
    }

    return translated;
  } else
    return qlfError(state, "Path name too long: %s", buf);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
(**) Note. When loading a qlf  file   we  must do the possible reconsult
stuff associated with loading sourcefiles. If we are loading a state all
is nice and fresh, so we can skip that. Actually, we *must* skip that as
a state is  created  based  on   modules  rather  than  files. Multifile
predicates are stored with the module. If   we  take no measures loading
the file from which a clause originates  will remove the one loaded with
the module where it is a multifile one.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static atom_t
loadFileName(wic_state *state)
{ char *str = qlfGetString(state->wicFd, NULL);
  if ( !str )
    return qlfError(state, "Invalid QLF file name");
  atom_t fname = qlfFixSourcePath(state, str);
  if ( !fname )
    return 0;

  DEBUG(MSG_QLF_PATH,
	if ( !streq(stringAtom(fname), str) )
	  Sdprintf("Replaced path %s --> %s\n", str, stringAtom(fname)));

  return fname;
}

		 /*******************************
		 *	  SOURCE HASHES		*
		 *******************************/

/* A .QLF file records a hash of the content of every source that went
   into it, so that a source can be compared with the copy that was
   compiled.  Modification times cannot do that: a tree that arrives by
   checkout, copy, unpack or install carries times of its own, in either
   direction, at the resolution of whatever file system it landed on.
   The time still says cheaply that a file *may* have changed; the hash
   settles it.

   This is FNV-1a, 64 bits: cheap, needs no state but the hash, and is
   only ever asked whether two byte strings are the same.  0 means "not
   known" -- a file that could not be read, or one compiled by a version
   that did not record hashes yet.  A file whose content hashes to 0 (one
   in 2^64) is simply compared by time, as it was before.
*/

#define FNV1A_64_OFFSET	((uint64_t)0xcbf29ce484222325)
#define FNV1A_64_PRIME	((uint64_t)0x100000001b3)

static inline uint64_t
hashBytes(uint64_t hash, const char *buf, size_t n)
{ for(size_t i=0; i<n; i++)
  { hash ^= (unsigned char)buf[i];
    hash *= FNV1A_64_PRIME;
  }
  return hash;
}

static uint64_t
hashStreamContent(IOSTREAM *s)
{ uint64_t hash = FNV1A_64_OFFSET;
  char buf[4096];
  size_t n;

  while( (n=Sfread(buf, 1, sizeof(buf), s)) > 0 )
    hash = hashBytes(hash, buf, n);

  return Sferror(s) ? 0 : hash;
}


static uint64_t
fileContentHash(const char *name)	/* name in file name encoding */
{ IOSTREAM *s;
  uint64_t hash = 0;

  if ( (s=Sopen_file(name, "rbr")) )
  { hash = hashStreamContent(s);
    Sclose(s);
  }

  return hash;
}


static uint64_t
atomFileContentHash(atom_t name)
{ PL_chars_t text;
  uint64_t hash = 0;

  if ( get_atom_text(name, &text) )
  { if ( PL_mb_text(&text, REP_FN) )
      hash = fileContentHash(text.text.t);
    PL_free_text(&text);
  }

  return hash;
}


static void
qlfSaveFileHash(wic_state *state, atom_t name)
{ qlfPutInt64((int64_t)atomFileContentHash(name), state->wicFd);
}


static uint64_t
qlfLoadFileHash(wic_state *state)	/* since version 72 */
{ if ( state->saved_version >= 72 )
    return (uint64_t)qlfGetInt64(state->wicFd);

  return 0;
}


static bool
qlfLoadSource(wic_state *state, SourceFile sf)
{ IOSTREAM *fd = state->wicFd;
  atom_t fname = loadFileName(state);
  if ( !fname )
    return false;
  (void)qlfLoadFileHash(state);
  double time = qlfGetDouble(fd);
  int ftype = Qgetc(fd);

  if ( Sferror(fd) || (ftype != 'u' && ftype != 's' && ftype != 'U' && ftype != 'S') )
  { PL_unregister_atom(fname);
    return qlfError(state, "Invalid QLF source record");
  }
  memset(sf, 0, sizeof(*sf));
  sf->name   = fname;
  sf->mtime  = time;
  sf->system = !!(ftype == 's' || ftype == 'S');
  sf->isfile = !!(ftype == 's' || ftype == 'u');

  return true;
}

static bool
qlfActivateSource(wic_state *state, SourceFile sf)
{ state->currentSource = lookupSourceFile(sf->name, true);
  PL_unregister_atom(sf->name);		/* locked with sourceFile */
  state->currentSource->mtime  = sf->mtime;
  state->currentSource->system = sf->system;
  state->currentSource->isfile = sf->isfile;

  if ( GD->bootsession )		/* (**) */
    state->currentSource->count++;
  else
    return startConsult(state->currentSource);

  return true;
}

#define loadModuleProperties(state, m, skip) LDFUNC(loadModuleProperties, state, m, skip)
static bool
loadModuleProperties(DECL_LD wic_state *state, Module m, int skip)
{ IOSTREAM *fd = state->wicFd;

  if ( !skip )
    clearSupersModule(m);

  for(;;)
  { switch(Qgetc(fd))
    { case 'C':
      { atom_t cname = word2atom(loadXR(state, XR_ATOM));

	if ( !cname )
	  return false;
	if ( !skip )
	  m->class = cname;

	continue;
      }
      case 'S':
      { atom_t sname = word2atom(loadXR(state, XR_ATOM));
	if ( !sname )
	  return false;
	Module s = lookupModule(sname);

	if ( !skip )
	  addSuperModule(m, s, 'Z');

	continue;
      }
      case 'E':
      { functor_t f = (functor_t) loadXR(state, XR_FUNCTOR);

	if ( !isFunctor(f) || arityFunctor(f) > MAXARITY )
	  return qlfError(state, "Invalid QLF export");
	if ( !skip )
	{ Procedure proc = lookupProcedure(f, LD->modules.source);

	  addNewHTableWP(LD->modules.source->public, f, proc);
	  if ( state->currentSource )
	    exportProcedureSource(state->currentSource, m, proc);
	} else if ( !state->preflight && !lookupHTableWP(m->public, f) )
	{ if ( !printMessage(ATOM_error,
			     PL_FUNCTOR_CHARS, "qlf", 1,
			     PL_FUNCTOR_CHARS, "missing_export", 3,
			       PL_CHARS, state->wicFile ? state->wicFile : "<stream>",
			       PL_ATOM, m->name, PL_FUNCTOR, FUNCTOR_divide2,
				 PL_ATOM, nameFunctor(f), PL_INT, (int)arityFunctor(f)) )
	    PL_clear_exception();
	}

	continue;
      }
      case 'X':
	break;
      default:
	return qlfLoadError(state);
    }
    break;
  }

  return true;
}


#define loadPartStatements(state, skip) LDFUNC(loadPartStatements, state, skip)
static bool
loadPartStatements(DECL_LD wic_state *state, int skip)
{ IOSTREAM *fd = state->wicFd;
  int c;

  while ( (c=Qgetc(fd)) != 'X' )
  { if ( !loadStatement(state, c, skip) &&
	 (state->page_reader || state->read_error || Sferror(fd)) )
      return false;
  }
  qlf_page_reader *r = state->page_reader;
  if ( r )
  { /* If the directory counts caller imports after X, consume only
       well-formed I records. Check each XR's position and kind without
       importing anything or replaying any goals. */
    while(state->xr_id < r->count)
    { int64_t at = Stell64(fd);
      if ( at < 0 || at >= r->start || Qgetc(fd) != 'I' ||
	   !loadImport(state, true) || Stell64(fd) > r->start )
	return qlfError(state, "Invalid trailing QLF import");
    }
    if ( state->region != r->nregions || state->xr_id != r->count )
      return qlfError(state, "Unmatched QLF directory");
  }
  return true;
}

/* endConsult() commits even when a read fails. On a real reconsult,
   walk the new part first, using the normal decoder in skip mode. No
   directives, imports or source changes; cold ranges are still seeks.
   Rewind the same stream and reuse its validated XR cache. */
static bool
checkReplacement(wic_state *state, Module m)
{ GET_LD
  wic_state probe = *state;
  Module old = LD->modules.source;
  int64_t start = Stell64(state->wicFd);

  probe.preflight = true;
  probe.eager_pis = 0;
  probe.currentSource = m->file;
  LD->modules.source = m;
  bool ok = loadModuleProperties(&probe, m, true) &&
	    loadPartStatements(&probe, true);
  LD->modules.source = old;
  if ( start < 0 || Sseek64(state->wicFd, start, SIO_SEEK_SET) < 0 )
    return qlfError(state, "Cannot rewind QLF replacement");
  return ok;
}

static bool
loadPart(DECL_LD wic_state *state, Module *module, int skip)
{ IOSTREAM *fd		= state->wicFd;
  Module om		= LD->modules.source;
  SourceFile of		= state->currentSource;
  int stchk		= debugstatus.styleCheck;
  access_level_t alevel = LD->prolog_flag.access_level;
  bool rc = false;

  switch(Qgetc(fd))
  { case 'M':
    { atom_t mname = word2atom(loadXR(state, XR_ATOM));
      int c = Qgetc(fd);

      if ( !mname || (state->page_reader && mname != state->page_reader->module) )
	return qlfError(state, "Invalid QLF module name");
      DEBUG(MSG_QLF_SECTION,
	    Sdprintf("Loading module %s\n", PL_atom_chars(mname)));

      switch( c )
      { case '-':
	{ LD->modules.source = lookupModule(mname);
					/* TBD: clear module? */
	  DEBUG(MSG_QLF_SECTION, Sdprintf("\tNo source\n"));
	  break;
	}
	case 'F':
	{ struct sourceFile sf;
	  int line;

	  if ( !qlfLoadSource(state, &sf) )
	    return false;
	  line = qlfGetInt32(fd);
	  if ( Sferror(fd) )
	  { PL_unregister_atom(sf.name);
	    return qlfLoadError(state);
	  }
	  Module m = lookupModule(mname);
	  if ( state->eager_pis && m->file && m->file->name == sf.name &&
	       !checkReplacement(state, m) )
	  { PL_unregister_atom(sf.name);
	    return false;
	  }
	  if ( !qlfActivateSource(state, &sf) )
	    return false;
	  DEBUG(MSG_QLF_SECTION,
		Sdprintf("\tSource = %s:%d\n",
			 PL_atom_chars(state->currentSource->name), line));

	  if ( m->file && m->file != state->currentSource )
	  { /* warning() also closes the caller's current string output. */
	    if ( !printMessage(ATOM_error,
			       PL_FUNCTOR_CHARS, "qlf", 1,
			       PL_FUNCTOR_CHARS, "module_conflict", 3,
				 PL_CHARS, state->wicFile ? state->wicFile : "<stream>",
				 PL_ATOM, m->name, PL_ATOM, m->file->name) )
	      PL_clear_exception();
	    skip = true;
	    LD->modules.source = m;
	  } else
	  { if ( !declareModule(mname, NULL_ATOM, NULL_ATOM,
				state->currentSource, line, false) )
	      goto out;
	  }

	  if ( module )
	    *module = LD->modules.source;

	  break;
	}
	default:
	  return qlfLoadError(state);
      }

      if ( !loadModuleProperties(state, LD->modules.source, skip) )
	goto out;

      break;
    }
    case 'F':
    { struct sourceFile sf;
      if ( !qlfLoadSource(state, &sf) || !qlfActivateSource(state, &sf) )
	return false;

      if ( module )
	*module = NULL;

      break;
    }
    default:
      return qlfLoadError(state);
  }

  rc = loadPartStatements(state, skip);
out:
  if ( !GD->bootsession )
  { /* A managed mount runs after_load goals immediately after publishing
       its policies. At this point their clauses are not callable yet. */
    if ( rc && !(state->eager_pis && state->page_reader->deferred) )
      runInitialization(state->currentSource);
    if ( state->currentSource && !endConsult(state->currentSource) )
      rc = false;
  }
  LD->modules.source = om;
  state->currentSource = of;
  debugstatus.styleCheck = stchk;
  setAccessLevel(alevel);

  return rc;
}


static bool
loadInModule(DECL_LD wic_state *state, int skip)
{ IOSTREAM *fd = state->wicFd;
  atom_t mname = word2atom(loadXR(state, XR_ATOM));
  Module om = LD->modules.source;

  if ( !mname )
    return false;
  LD->modules.source = lookupModule(mname);

  for(;;)
  { int c = Qgetc(fd);

    switch(c)
    { case 'X':
      { LD->modules.source = om;
	succeed;
      }
      default:
	if ( !loadStatement(state, c, skip) &&
	     (state->page_reader || state->read_error || Sferror(fd)) )
	{ LD->modules.source = om;
	  return false;
	}
    }
  }
}


static bool
loadInclude(DECL_LD wic_state *state, int skip)
{ IOSTREAM *fd = state->wicFd;
  atom_t owner, pn, fn;
  int line;
  double time;
  fid_t fid = PL_open_foreign_frame();
  term_t t = PL_new_term_ref();
  sourceloc loc;

  DEBUG(MSG_QLF_INCLUDE, Sdprintf("Loading include from %" PRId64 " ",
				  Stell64(state->wicFd)));

  if ( state->saved_version >= 70 )
  { fn    = loadFileName(state);
    (void)qlfLoadFileHash(state);
    owner = loadFileName(state);
    pn    = loadFileName(state);
    line  = qlfGetInt32(fd);
    time  = qlfGetDouble(fd);
  } else
  { owner = word2atom(loadXR(state, XR_ATOM));
    pn    = word2atom(loadXR(state, XR_ATOM));
    line  = qlfGetInt32(fd);
    fn    = word2atom(loadXR(state, XR_ATOM));
    time  = qlfGetDouble(fd);
  }

  if ( !owner || !pn || !fn || Sferror(fd) )
  { PL_discard_foreign_frame(fid);
    return qlfError(state, "Invalid QLF include");
  }
  DEBUG(MSG_QLF_INCLUDE, Sdprintf("(%s)\n ", PL_atom_chars(fn)));

  if ( !skip )
  { if ( !PL_unify_term(t,
			PL_FUNCTOR, FUNCTOR_colon2,
			  PL_ATOM, ATOM_system,
			  PL_FUNCTOR_CHARS, "$included", 4,
			    PL_ATOM, pn,
			    PL_INT, line,
			    PL_ATOM, fn,
			    PL_FLOAT, time) )
      return false;

    loc.file = pn;
    loc.line = line;

    assert_term(t, NULL, CL_END, owner, &loc, 0, 0);
  }

  PL_discard_foreign_frame(fid);
  return true;
}

#define qlfLoadIncludes(state, skip) LDFUNC(qlfLoadIncludes, state, skip)

static bool
qlfLoadIncludes(DECL_LD wic_state *state, bool skip)
{ IOSTREAM *fd = state->wicFd;

  for(;;)
  { int c = Qgetc(fd);

    switch(c)
    { case 'Q':
	return true;
      case 'I':			/* load version 68 files */
      case 'L':
	if ( !loadInclude(state, skip) )
	  return false;
	continue;
      default:
	return qlfLoadError(state);
    }
  }
}

		 /*******************************
		 *	WRITING .QLF FILES	*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The code below handles the creation of `wic' files.  It offers a  number
of  predicates  which  enables  us  to write the compilation toplevel in
Prolog.

Note that we keep track of the `current procedure' to keep  all  clauses
of a predicate together.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define STR_NOLEN ((size_t)-1)

void
qlfPutString(const char *s, size_t len, IOSTREAM *fd)
{ const char *e;

  if ( len == STR_NOLEN )
    len = strlen(s);
  e = &s[len];

  qlfPutInt64(len, fd);
  while(s<e)
  { Sputc(*s, fd);
    s++;
  }
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
qlfPutStringW() writes the  length in code points,  followed by an
UTF-8 encoding of the text.  This is read by qlfGetStringW().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
qlfPutStringW(const pl_wchar_t *s, size_t len, IOSTREAM *fd)
{ const pl_wchar_t *e;
  IOENC oenc = fd->encoding;
  size_t chlen;

  if ( len == STR_NOLEN )
    len = wcslen(s);
  e = &s[len];

#if SIZEOF_WCHAR_T == 2
  PL_chars_t tmp = {
    .canonical = true,
    .length = len,
    .encoding = ENC_WCHAR,
    .text.w = (wchar_t*)s
  };
  chlen = PL_text_length(&tmp);
#else
  chlen = len;
#endif

  qlfPutInt64(chlen, fd);
  fd->encoding = ENC_UTF8;
  while(s<e)
  { int c;

    s = get_wchar(s, &c);
    Sputcode(c, fd);
  }
  fd->encoding = oenc;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
putAtom(wic_state *state, atom_t w)

Write an atom/blob.

(*) If the blob type defines a `save` function that returns an error, we
currently have no way to propagate this. As a quick fix we set the error
on the stream. That will eventually   re-raise  the exception, currently
when the stream is closed.  Future   versions  should  propagate errors.
Unfortunalely the Prolog code using this (qsave_program/2 and especially
qcompile/2) do not implement proper exception handling and recovery.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
putAtom(wic_state *state, atom_t w)
{ GET_LD
  IOSTREAM *fd = state->wicFd;
  atom_t mapped;
  Atom a;
  static PL_blob_t *text_blob;

  if ( state->idMap &&
       (mapped = (atom_t)lookupHTable(state->idMap, (table_key_t)w)) )
  { assert(isAtom(mapped));
    w = mapped;
  }

  if ( !text_blob )
    text_blob = PL_find_blob_type("text");

  a = atomValue(w);
  if ( a->type != text_blob )
  { Sputc(XR_BLOB, fd);
    saveXRBlobType(state, a->type);
    if ( a->type->save )
    { if ( !(*a->type->save)(a->atom, fd) )
      { term_t ex;

	if ( (ex=PL_exception(0)) )	/* see (*) */
	{ Sset_exception(fd, ex);
	  PL_clear_exception();
	} else
	{ Sdprintf("Blob save hook for type %s failed\n",  a->type->name);
	  Sseterr(fd, SIO_FERR, "Failed to save blob");
	}
      }
    } else
    { qlfPutString(a->name, a->length, fd);
    }
  } else
  { Sputc(XR_ATOM, fd);
    qlfPutString(a->name, a->length, fd);
  }
}


static inline void
qlfPutUnsigned(uint64_t i, IOSTREAM *fd)
{ while ( i >= 0x80 )
  { Sputc(i&0x7f, fd);
    i >>= 7;
  }
  Sputc(i|0x80, fd);
}

static void
qlfPutInt64(int64_t n, IOSTREAM *fd)
{ qlfPutUnsigned(zigzag_encode(n), fd);
}

static inline void
qlfPutUInt32(unsigned int i, IOSTREAM *fd)
{ qlfPutUnsigned(i, fd);
}

void
qlfPutDouble(double f, IOSTREAM *fd)
{ unsigned char *cl = (unsigned char *)&f;
  unsigned int i;

  DEBUG(MSG_QLF_FLOAT, Sdprintf("qlfPutDouble(%f)\n", f));

  for(i=0; i<BYTES_PER_DOUBLE; i++)
    Sputc(cl[double_byte_order[i]], fd);
}


static bool
qlfPut4BytesInt(uint32_t v, IOSTREAM *fd)
{ return ( Sputc((v>>24)&0xff, fd) >= 0 &&
	   Sputc((v>>16)&0xff, fd) >= 0 &&
	   Sputc((v>>8)&0xff, fd) >= 0 &&
	   Sputc(v&0xff, fd) >= 0 );
}

void
qlfPutInt32(int32_t v, IOSTREAM *fd)
{ qlfPutInt64(v, fd);
}

static void
freeXRSymbol(table_key_t name, table_value_t value)
{ word w = (word)name;
  (void)value;

  if ( w&0x1 )
  { w &= ~0x1;
    if ( isAtom(w) )
    { PL_unregister_atom(word2atom(w));
      DEBUG(5, Sdprintf("UNREG: %s\n", stringAtom(w)));
    }
  }
}


static void
initXR(wic_state *state)
{ state->currentPred		   = NULL;
  state->currentSource		   = NULL;
  state->savedXRTable		   = newHTable(256);
  state->savedXRTable->free_symbol = freeXRSymbol;
  state->savedXRTableId		   = 0;
}


static void
destroyXR(wic_state *state)
{ destroyHTable(state->savedXRTable);
  state->savedXRTable = NULL;
  if ( state->idMap )
  { destroyHTable(state->idMap);
    state->idMap = NULL;
  }
}

/* Assign the implicit XR id and record its position in the same place.
   This includes definitions nested inside other XRs. The low bit of
   the key distinguishes atoms and functors from aligned pointers. */
#define savedXR(state, key) LDFUNC(savedXR, state, key)
static bool
savedXR(DECL_LD wic_state *state, table_key_t key)
{ uint32_t id = (uint32_t)lookupHTable(state->savedXRTable, key);
  IOSTREAM *fd = state->wicFd;

  if ( id )
  { Sputc(XR_REF, fd);
    qlfPutUInt32(id, fd);
    return true;
  }
  if ( state->savedXRTableId == UINT32_MAX )
  { Sseterr(fd, SIO_FERR, "Too many QLF external references");
    return true;
  }

  qlf_page_writer *w = state->page_writer;
  if ( w && !w->disabled && !w->count )
  { int64_t pos = Stell64(fd);
    if ( pos <= w->last_xr )
      w->disabled = true;
    else
    { /* Like qlfPutUInt32(), but deltas can be up to INT64_MAX. */
      uint64_t delta = pos-w->last_xr;
      w->last_xr = pos;
      do
      { unsigned int b = delta&0x7f;
	delta >>= 7;
	addBuffer(&w->refs, b | (delta ? 0 : 0x80), unsigned char);
      } while(delta);
    }
  }

  addNewHTable(state->savedXRTable, key, ++state->savedXRTableId);
  return false;
}

#define savedXRConstant(state, w) LDFUNC(savedXRConstant, state, w)
static inline bool
savedXRConstant(DECL_LD wic_state *state, word w)
{ assert(tag(w) == TAG_ATOM);
  if ( savedXR(state, w|0x1) )
    return true;
  if ( isAtom(w) )
    PL_register_atom(word2atom(w));	/* balanced by freeXRSymbol() */
  return false;
}

#define savedXRPointer(state, p) LDFUNC(savedXRPointer, state, p)
static inline bool
savedXRPointer(DECL_LD wic_state *state, void *p)
{ static int XRNullPointer;
  assert((ptr2word(p)&0x1) == 0);
  return savedXR(state, ptr2key(p ? p : &XRNullPointer));
}


#define saveXR(state, xr) LDFUNC(saveXR, state, xr)
static void
saveXR(DECL_LD wic_state *state, word xr)
{ IOSTREAM *fd = state->wicFd;

  if ( isTaggedInt(xr) )		/* TBD: switch */
  { Sputc(XR_INT, fd);
    qlfPutInt64(valInt(xr), fd);
    return;
  } else if ( isFloat(xr) )
  { Sputc(XR_FLOAT, fd);
    qlfPutDouble(valFloat(xr), fd);
    return;
#if O_STRING
  } else if ( isString(xr) )
  { char *s;
    pl_wchar_t *w;
    size_t len;

    if ( (s = getCharsString(xr, &len)) )
    { Sputc(XR_STRING, fd);
      qlfPutString(s, len, fd);
    } else if ( (w=getCharsWString(xr, &len)) )
    { Sputc(XR_STRING_UTF8, fd);
      qlfPutStringW(w, len, fd);
    }
    return;
#endif /* O_STRING */
  }

  if ( xr == ATOM_nil )
  { Sputc(XR_NIL, fd);
    return;
  }
  if ( xr == ATOM_dot )
  { Sputc(XR_CONS, fd);
    return;
  }


  if ( savedXRConstant(state, xr) )
    return;

  if ( isAtom(xr) )
  { DEBUG(MSG_QLF_XR,
	  Sdprintf("XR(%d) = '%s'\n", state->savedXRTableId, stringAtom(xr)));
    putAtom(state, word2atom(xr));
    return;
  }

  assert(0);
}


static void
saveXRBlobType(wic_state *state, PL_blob_t *type)
{ GET_LD
  IOSTREAM *fd = state->wicFd;

  if ( state->page_writer && !canLoadBlobOnDemand(type) )
    state->page_writer->disabled = true;
  if ( savedXRPointer(state, type) )
    return;

  Sputc(XR_BLOB_TYPE, fd);
  qlfPutString(type->name, STR_NOLEN, fd);
}


#define saveXRModule(state, m) LDFUNC(saveXRModule, state, m)
static void
saveXRModule(DECL_LD wic_state *state, Module m)
{ IOSTREAM *fd = state->wicFd;

  if ( !m )
  { Sputc(XR_NULL, fd);
    return;
  }

  if ( savedXRPointer(state, m) )
    return;

  Sputc(XR_MODULE, fd);
  DEBUG(MSG_QLF_XR,
	Sdprintf("XR(%d) = module %s\n",
		 state->savedXRTableId, stringAtom(m->name)));
  saveXR(state, m->name);
}


#define saveXRFunctor(state, f) LDFUNC(saveXRFunctor, state, f)
static void
saveXRFunctor(DECL_LD wic_state *state, functor_t f)
{ IOSTREAM *fd = state->wicFd;
  FunctorDef fdef;
  functor_t mapped;

  if ( savedXRConstant(state, f) )
    return;

  if ( state->idMap &&
       (mapped = (functor_t)lookupHTable(state->idMap, (table_key_t)f)) )
    f = mapped;

  fdef = valueFunctor(f);

  DEBUG(MSG_QLF_XR,
	Sdprintf("XR(%d) = %s/%d\n",
		 state->savedXRTableId, stringAtom(fdef->name), fdef->arity));
  Sputc(XR_FUNCTOR, fd);
  saveXR(state, fdef->name);
  qlfPutInt64(fdef->arity, fd);
}


#define saveXRProc(state, p) LDFUNC(saveXRProc, state, p)
static void
saveXRProc(DECL_LD wic_state *state, Procedure p)
{ IOSTREAM *fd = state->wicFd;

  if ( savedXRPointer(state, p) )
    return;

  DEBUG(MSG_QLF_XR, Sdprintf("XR(%d) = proc %s\n",
			     state->savedXRTableId, procedureName(p)));
  Sputc(XR_PRED, fd);
  saveXRFunctor(state, p->definition->functor->functor);
  saveXRModule(state, p->definition->module);
}

static inline int
src_file_status(const SourceFile f)
{ if ( f->isfile )
    return f->system ? 's' : 'u';
  else
    return f->system ? 'S' : 'U';
}

#define saveXRSourceFile(state, f) LDFUNC(saveXRSourceFile, state, f)
static void
saveXRSourceFile(DECL_LD wic_state *state, SourceFile f)
{ IOSTREAM *fd = state->wicFd;

  if ( savedXRPointer(state, f) )
    return;

  Sputc(XR_FILE, fd);

  if ( f )
  { DEBUG(MSG_QLF_XR, Sdprintf("XR(%d) = file %s\n",
			       state->savedXRTableId, stringAtom(f->name)));
    Sputc(src_file_status(f), fd);
    saveXR(state, f->name);
    qlfPutDouble(f->mtime, fd);
  } else
  { DEBUG(MSG_QLF_XR, Sdprintf("XR(%d) = <no file>\n", state->savedXRTableId));
    Sputc('-', fd);
  }
}



#define do_save_qlf_term(state, t) LDFUNC(do_save_qlf_term, state, t)
static void
do_save_qlf_term(DECL_LD wic_state *state, Word t)
{ IOSTREAM *fd = state->wicFd;

  deRef(t);
  if ( isTerm(*t) )
  { functor_t f = functorTerm(*t);

    if ( f == FUNCTOR_dvard1 )
    { int id = (int)valInt(argTerm(*t, 0));

      Sputc('v', fd);
      qlfPutInt64(id, fd);
    } else
    { Word q = argTermP(*t, 0);
      size_t n, arity = arityFunctor(f);

      Sputc('t', fd);
      saveXRFunctor(state, f);
      for(n=0; n < arity; n++, q++)
	do_save_qlf_term(state, q);
    }
  } else
  { assert(isAtomic(*t));
    saveXR(state, *t);
  }
}


#define saveQlfTerm(state, t) LDFUNC(saveQlfTerm, state, t)
static bool
saveQlfTerm(DECL_LD wic_state *state, term_t t)
{ IOSTREAM *fd = state->wicFd;
  intptr_t nvars;
  bool rc=true;
  fid_t cid;
  nv_options options;

  cid = PL_open_foreign_frame();

  DEBUG(MSG_QLF_TERM,
	Sdprintf("Saving ");
	PL_write_term(Serror, t, 1200, 0);
	Sdprintf(" from %" PRId64 " ... ", Stell64(fd)));

  options.functor = FUNCTOR_dvard1;
  options.on_attvar = AV_SKIP;
  options.singletons = false;		/* TBD: true may be better! */
  options.numbered_check = true;	/* otherwise may be wrong */

  if ( (nvars = numberVars(t, &options, 0)) != NV_ERROR )
  { qlfPutInt64(nvars, fd);
    do_save_qlf_term(state, valTermRef(t));	/* TBD */
    DEBUG(MSG_QLF_TERM, Sdprintf("to %" PRId64 "\n", Stell64(fd)));
  } else
  { rc = false;
  }

  PL_discard_foreign_frame(cid);

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Label handling
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct vm_wlabel
{ Code		address;
  unsigned int	id;
} vm_wlabel;

typedef struct vm_wlabel_state
{ tmp_buffer	buf;
  vm_wlabel	current;
  unsigned int  next_id;
} vm_wlabel_state;

static void
init_wlabels(vm_wlabel_state *state)
{ initBuffer(&state->buf);
  state->current.address = NULL;
  state->next_id = 0;
}

static void
exit_wlabels(vm_wlabel_state *state)
{ assert(entriesBuffer(&state->buf, vm_wlabel) == 0);
  discardBuffer(&state->buf);
}

static vm_wlabel *
push_wlabel(vm_wlabel_state *state, Code to, Clause clause)
{ vm_wlabel *lbl;

  if ( state->current.address )
  { if ( to == state->current.address )
    { lbl = &state->current;
    } else if ( to < state->current.address )
    { addBuffer(&state->buf, state->current, vm_wlabel);
      state->current.address = to;
      state->current.id = ++state->next_id;
      lbl = &state->current;
    } else
    { vm_wlabel *top    = allocFromBuffer(&state->buf, sizeof(*top));
      vm_wlabel *bottom = baseBuffer(&state->buf, vm_wlabel);
      vm_wlabel *prev   = top;

      while(prev > bottom && to > prev[-1].address)
	prev--;
      if ( prev > bottom && prev[-1].address == to )
      { (void)popBuffer(&state->buf, vm_wlabel);
	lbl = &prev[-1];
      } else
      { memmove(prev+1, prev, (char*)top - (char*)prev);
	prev->address = to;
	prev->id = ++state->next_id;
	lbl = prev;
      }
    }
  } else
  { state->current.address = to;
    state->current.id = ++state->next_id;
    lbl = &state->current;
  }

  DEBUG(MSG_QLF_LABEL,
	{ Sdprintf("%s, clause %d: current: %d at %p\n",
		   predicateName(clause->predicate),
		   clauseNo(clause, 0),
		   state->current.id, state->current.address);
	  vm_wlabel *top    = topBuffer(&state->buf, vm_wlabel);
	  vm_wlabel *bottom = baseBuffer(&state->buf, vm_wlabel);
	  for(--top; top >= bottom; top--)
	    Sdprintf("    %d at %p\n", top->id, top->address);
	});

  return lbl;
}

static void
emit_wlabels(vm_wlabel_state *state, Code here, IOSTREAM *fd)
{ while(state->current.address == here)
  { qlfPutUInt32(V_LABEL, fd);
    qlfPutUInt32(state->current.id, fd);

    if ( entriesBuffer(&state->buf, vm_wlabel) != 0 )
      state->current = popBuffer(&state->buf, vm_wlabel);
    else
      state->current.address = NULL;
  }
}


#ifdef O_BIGNUM
static void
put_mpz_size(IOSTREAM *fd, mpz_t mpz, size_t *szp)
{ size_t size = (mpz_sizeinbase(mpz, 2)+7)/8;
  ssize_t hdrsize;

  if ( mpz_sgn(mpz) < 0 )
    hdrsize = -(ssize_t)size;
  else
    hdrsize = (ssize_t)size;

  *szp = size;
  qlfPutInt64(hdrsize, fd);
}

static void
put_mpz_bits(IOSTREAM *fd, mpz_t mpz, size_t size)
{ size_t i, count;
  char fast[1024];
  char *buf;

  if ( size < sizeof(fast) )
    buf = fast;
  else
    buf = PL_malloc(size);

  mpz_export(buf, &count, 1, 1, 1, 0, mpz);
  assert(count == size);
  for(i=0; i<count; i++)
    Sputc(buf[i]&0xff, fd);
  if ( buf != fast )
    PL_free(buf);
}

#endif


static unsigned int
clauseFlags(const Clause clause)
{ unsigned int flags = 0;

  if ( ison(clause, UNIT_CLAUSE) )       flags |= CLAUSE_UNIT_CLAUSE;
  if ( ison(clause, SSU_COMMIT_CLAUSE) ) flags |= CLAUSE_SSU_COMMIT;
  if ( ison(clause, SSU_CHOICE_CLAUSE) ) flags |= CLAUSE_SSU_CHOICE;
  if ( ison(clause, CL_HEAD_TERMS) )     flags |= CLAUSE_HEAD_TERMS;
  if ( ison(clause, CL_SHARED_SLOTS) )   flags |= CLAUSE_SHARED_SLOTS;
  flags |= (clause->flags & CL_ARGS_REUSED); /* mask of reused arguments */

  return flags;
}

/* Collect measurements, not an index. Each end is either the next
   clause's position or the byte following the predicate's final X. */

static void
endPage(qlf_page_writer *w, int64_t pos, unsigned int xr)
{ qlf_page *p = topBuffer(&w->pages, qlf_page)-1;

  p->end = pos;
  p->next_xr = xr;
  p->refs = sizeOfBuffer(&w->refs)-p->refs;
  if ( pos <= p->start )
    w->disabled = true;
}

static void
markClause(wic_state *state, Clause cl)
{ qlf_page_writer *w = state->page_writer;

  if ( w->disabled || cl->source_no != w->module->file->index ||
       cl->owner_no != cl->source_no )
  { w->collecting = false;
    return;
  }

  size_t bytes = sizeofClause(cl->code_size) + SIZEOF_CREF_CLAUSE;
  qlf_page *p = entriesBuffer(&w->pages, qlf_page) == w->first
	      ? NULL : topBuffer(&w->pages, qlf_page)-1;
  if ( !p || p->count == QLF_PAGE_SIZE ||
       bytes > QLF_PAGE_BYTES || p->native > QLF_PAGE_BYTES-bytes )
  { int64_t pos = Stell64(state->wicFd);
    if ( pos <= 0 )
    { w->disabled = true;
      return;
    }
    if ( p )
      endPage(w, pos, state->savedXRTableId);
    qlf_page page = { .functor = cl->predicate->functor->functor,
		      .start = pos, .xr = state->savedXRTableId,
		      .refs = sizeOfBuffer(&w->refs) };
    addBuffer(&w->pages, page, qlf_page);
    p = topBuffer(&w->pages, qlf_page)-1;
  }
  p->count++;
  p->native += bytes;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
saveWicClause()  saves  a  clause  to  the  .qlf  file.   For  predicate
references of I_CALL and I_DEPART, we  cannot store the predicate itself
as this would lead to an inconsistency if   the .qlf file is loaded into
another context module.  Therefore we just   store the functor.  For now
this is ok as constructs of the   form  module:goal are translated using
the meta-call mechanism.  This needs consideration   if we optimise this
(which is not that likely as I	think  module:goal, where `module' is an
atom,  should  be  restricted  to  very    special  cases  and  toplevel
interaction.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
saveWicClause(wic_state *state, Clause clause)
{ GET_LD
  IOSTREAM *fd = state->wicFd;
  Code bp, ep;
  vm_wlabel_state lstate;

  if ( state->page_writer && state->page_writer->collecting )
    markClause(state, clause);
  Sputc('C', fd);
  qlfPutUInt32(state->obfuscate ? 0 : clause->line_no, fd);
  saveXRSourceFile(state,
		   state->obfuscate ? NULL
				    : indexToSourceFile(clause->owner_no));
  saveXRSourceFile(state,
		   state->obfuscate ? NULL
				    : indexToSourceFile(clause->source_no));
  qlfPutUInt32((uint32_t) clause->prolog_vars, fd);
  qlfPutUInt32((uint32_t) clause->variables, fd);
  qlfPutUInt32(clauseFlags(clause), fd);
  if ( ison(clause, CL_SHARED_SLOTS) )
    qlfPutUInt32(clause->shared_base, fd);

  bp = clause->codes;
  ep = bp + clause->code_size;
  init_wlabels(&lstate);

  DEBUG(MSG_QLF_PREDICATE,
	Sdprintf("Saving %d-th clause of %s\n",
		 clauseNo(clause, 0), predicateName(clause->predicate)));

  while( bp < ep )
  { Code si = bp;				/* start instruction */
    unsigned int op = decode(*bp++);
    const char *ats = VM_ARGTYPES(&codeTable[op]);
    int n;

    emit_wlabels(&lstate, si, fd);

    switch(op)
    { int64_t v;
      int vop;

      case H_SMALLINT:
	vop = V_H_INTEGER;
	goto common_smallint;
      case B_SMALLINT:
	vop = V_B_INTEGER;
	goto common_smallint;
      case A_INTEGER:
	vop = V_A_INTEGER;
      common_smallint:
	v = (scode)*bp++;
#if CODES_PER_WORD > 1
	goto vh_int;
      case H_SMALLINTW:
	vop = V_H_INTEGER;
	goto common_smallintw;
      case B_SMALLINTW:
	vop = V_B_INTEGER;
	goto common_smallintw;
      case A_INTEGERW:
	vop = V_A_INTEGER;
      common_smallintw:
	{ word w;
	  bp = code_get_word(bp, &w);
	  v = (sword)w;
	}
      vh_int:
#endif
	qlfPutUInt32(vop, fd);
	qlfPutInt64(v, fd);
	continue;
    }

    qlfPutUInt32(op, fd);

    DEBUG(MSG_QLF_VMI, Sdprintf("\t%s at %" PRId64 "\n", codeTable[op].name, Stell64(fd)));
    for(n=0; ats[n]; n++)
    { switch(ats[n])
      { case CA1_PROC:
	{ Procedure p = code2ptr(Procedure, *bp++);
	  saveXRProc(state, p);
	  break;
	}
	case CA1_LPROC:
	{ Procedure p = code2ptr(Procedure, *bp++);
	  saveXRFunctor(state, p->definition->functor->functor);
	  break;
	}
	case CA1_MODULE:
	{ Module m = code2ptr(Module, *bp++);	/* can be NULL, see I_CALLATMV */
	  saveXRModule(state, m);
	  break;
	}
	case CA1_FUNC:
	{ functor_t f = (functor_t) *bp++;
	  saveXRFunctor(state, f);
	  break;
	}
	case CA1_AFUNC:
	{ functor_t f = functorArithFunction((unsigned int)*bp++);
	  saveXRFunctor(state, f);
	  break;
	}
	case CA1_DATA:
	{ word xr = code2word(*bp++);
	  saveXR(state, xr);
	  break;
	}
	case CA1_JUMP:
	{ Code to = stepPC(si) + *bp++;
	  vm_wlabel *lbl = push_wlabel(&lstate, to, clause);
	  qlfPutUInt32(lbl->id, fd);
	  break;
	}
	case CA1_INTEGER:
	{ qlfPutInt64((scode)*bp++, fd);
	  break;
	}
	case CA1_VAR:
	case CA1_FVAR:
	case CA1_CHP:
	{ intptr_t var = *bp++;
	  qlfPutInt64(VAR_OFFSET(var), fd);
	  break;
	}
	case CA1_WORD:
	{ word w;
	  bp = code_get_word(bp, &w);
	  qlfPutInt64((sword)w, fd);
	  break;
	}
	case CA1_FLOAT:
	{ double val;
	  static_assertion(sizeof(double)%sizeof(code) == 0);
	  memcpy(&val, bp, sizeof(double));
	  bp = addPointer(bp, sizeof(double));
	  qlfPutDouble(val, fd);
	  break;
	}
	case CA1_STRING:
	{ word m;
	  Word data;

	  bp = code_get_indirect(bp, &m, &data);

	  char *s = (char *)data;
	  size_t wn = wsizeofInd(m);
	  size_t l = wn*sizeof(word) - padHdr(m);

	  if ( *s == 'B' )
	  { qlfPutInt64(l, fd);
	    while( l-- > 0 )
	      Sputc(*s++&0xff, fd);
	  } else
	  { const pl_wchar_t *w = (const pl_wchar_t*)s + 1;
	    l = l/sizeof(*w) - 1;
	    const pl_wchar_t *e = w+l;
	    IOENC oenc = fd->encoding;

	    assert(*s == 'W');

	    qlfPutInt64(l, fd);
	    Sputc('W', fd);
	    fd->encoding = ENC_UTF8;
	    while(w < e)
	    { int chr;

	      w = get_wchar(w, &chr);
	      Sputcode(chr, fd);
	    }
	    fd->encoding = oenc;
	  }

	  break;
	}
#ifdef O_BIGNUM
	case CA1_MPZ:
	{ mpz_t mpz;
	  size_t size;

	  bp = get_mpz_from_code(bp, mpz);
	  put_mpz_size(fd, mpz, &size);
	  put_mpz_bits(fd, mpz, size);

	  DEBUG(MSG_QLF_VMI, Sdprintf("Saved MPZ to %" PRId64 "\n", Stell64(fd)));
	  break;
	}
	case CA1_MPQ:
	{ mpq_t mpq;
	  size_t num_size;
	  size_t den_size;

	  bp = get_mpq_from_code(bp, mpq);
	  put_mpz_size(fd, mpq_numref(mpq), &num_size);
	  put_mpz_size(fd, mpq_denref(mpq), &den_size);
	  put_mpz_bits(fd, mpq_numref(mpq), num_size);
	  put_mpz_bits(fd, mpq_denref(mpq), den_size);

	  DEBUG(MSG_QLF_VMI, Sdprintf("Saved MPQ to %" PRId64 "\n", Stell64(fd)));
	  break;
	}
#endif
	default:
	  fatalError("No support for VM argtype %d (arg %d of %s)",
		     ats[n], n, codeTable[op].name);
      }
    }
  }

  exit_wlabels(&lstate);
}


		/********************************
		*         COMPILATION           *
		*********************************/

static void
closePredicateWic(wic_state *state)
{ if ( state->currentPred )
  { Sputc('X', state->wicFd);
    qlf_page_writer *w = state->page_writer;
    if ( w && entriesBuffer(&w->pages, qlf_page) > w->first )
    { if ( w->collecting )
	endPage(w, Stell64(state->wicFd), state->savedXRTableId);
      else
	seekBuffer(&w->pages, w->first, qlf_page);
    }
    state->currentPred = NULL;
  }
}


static unsigned int
predicateFlags(Definition def, atom_t sclass)
{ unsigned int flags = 0;

  if ( sclass == ATOM_kernel )
  { if ( ison(def, P_LOCKED) && isoff(def, HIDE_CHILDS) )
      return PRED_SYSTEM;
    return (PRED_SYSTEM|PRED_HIDE_CHILDS);
  }

  if ( ison(def, P_LOCKED) )       flags |= PRED_SYSTEM;
  if ( ison(def, HIDE_CHILDS) )    flags |= PRED_HIDE_CHILDS;
  if ( ison(def, P_DET) )          flags |= PRED_DET;
  if ( ison(def, P_MULTIFILE) )    flags |= PRED_MULTIFILE;
  if ( ison(def, P_DYNAMIC) )      flags |= PRED_DYNAMIC;
  if ( ison(def, P_NON_TERMINAL) ) flags |= PRED_NON_TERMINAL;

  return flags;
}


/* 'P' defines a predicate in the module the loader is in at that
   point.  That is normally the source module while writing, which
   directives that are replayed when loading may change.  The source
   module may also be changed temporarily, e.g., expand_goal/2 makes M
   the source module while expanding M:Goal.  Auxiliary clauses compiled
   while expanding (see compile_aux_clauses/1) are defined in M, but the
   loader is in the module of the enclosing part.  We use 'P' only if
   both agree and use 'O', which names the module, otherwise.
*/

#define wic_load_module(state, def) LDFUNC(wic_load_module, state, def)
static inline bool
wic_load_module(DECL_LD wic_state *state, Definition def)
{ return ( def->module == LD->modules.source &&
	   (!state->part_module ||
	    state->part_module->module == LD->modules.source) );
}

static void
push_part_module(wic_state *state, Module m)
{ qlf_part_module *pm = allocHeapOrHalt(sizeof(*pm));

  pm->module = m;
  pm->parent = state->part_module;
  state->part_module = pm;
}

static void
pop_part_module(wic_state *state)
{ qlf_part_module *pm;

  if ( (pm = state->part_module) )
  { state->part_module = pm->parent;
    freeHeap(pm, sizeof(*pm));
  }
}

static void
freeWriteState(wic_state *state)
{ while(state->part_module)
    pop_part_module(state);
  discardBuffer(&state->source_marks);
  if ( state->page_writer )
  { qlf_page_writer *w = state->page_writer;
    discardBuffer(&w->refs);
    discardBuffer(&w->pages);
    freeHeap(w, sizeof(*w));
  }
  freeHeap(state, sizeof(*state));
}

#define openPredicateWic(state, def, sclass) \
	LDFUNC(openPredicateWic, state, def, sclass)

static void
openPredicateWic(DECL_LD wic_state *state, Definition def, atom_t sclass)
{ if ( def != state->currentPred)
  { IOSTREAM *fd = state->wicFd;
    unsigned int mode = predicateFlags(def, sclass);

    closePredicateWic(state);
    state->currentPred = def;
    qlf_page_writer *w = state->page_writer;
    if ( w )
    { w->first = entriesBuffer(&w->pages, qlf_page);
      w->collecting = (!w->disabled && w->module == def->module &&
		       w->module->file &&
		       isoff(def, P_MULTIFILE|P_THREAD_LOCAL|P_VOLATILE|
			          P_DISCONTIGUOUS|P_TRANSPARENT|P_META|P_LOCKED));
    }

    if ( !wic_load_module(state, def) )
    { Sputc('O', fd);
      saveXR(state, def->module->name);
    } else
    { Sputc('P', fd);
    }

    saveXRFunctor(state, def->functor->functor);
    qlfPutUInt32(mode, fd);
  }
}


static bool
putMagic(const char *s, IOSTREAM *fd)
{ for(; *s; s++)
    Sputc(*s, fd);
  Sputc(EOS, fd);

  succeed;
}


static bool
writeWicHeader(wic_state *state)
{ IOSTREAM *fd = state->wicFd;

  putMagic(saveMagic, fd);
  qlfPutInt64(PL_QLF_VERSION, fd);
  qlfPutInt64(VM_SIGNATURE, fd);
  if ( systemDefaults.home )
    qlfPutString(systemDefaults.home, STR_NOLEN, fd);
  else
    qlfPutString("<no home>",  STR_NOLEN, fd);

  initXR(state);

  DEBUG(MSG_QLF_SECTION, Sdprintf("Header complete ...\n"));
  succeed;
}


static bool
writeWicTrailer(wic_state *state)
{ IOSTREAM *fd = state->wicFd;

  closePredicateWic(state);
  Sputc('X', fd);
  destroyXR(state);
  Sputc('T', fd);

  state->wicFd = NULL;
  if ( state->wicFile )
  { remove_string(state->wicFile);
    state->wicFile = NULL;
  }

  succeed;
}

/* FIXME: Deal with owner/real location in saved state
*/

#define addClauseWic(state, term, file) LDFUNC(addClauseWic, state, term, file)
static bool
addClauseWic(DECL_LD wic_state *state, term_t term, atom_t file)
{ Clause clause;
  sourceloc loc;

  loc.file = file;
  loc.line = source_line_no;

  if ( (clause = assert_term(term, NULL, CL_END, file, &loc, 0, 0)) )
  { openPredicateWic(state, clause->predicate, ATOM_development);
    saveWicClause(state, clause);

    succeed;
  }

  Sdprintf("Failed to compile: "); pl_write(term); Sdprintf("\n");
  fail;
}

#define addDirectiveWic(state, term) LDFUNC(addDirectiveWic, state, term)
static bool
addDirectiveWic(DECL_LD wic_state *state, term_t term)
{ IOSTREAM *fd = state->wicFd;

  closePredicateWic(state);
  Sputc('D', fd);
  qlfPutInt64(source_line_no, fd);

  return saveQlfTerm(state, term);
}


#define importWic(state, proc, strength) \
	LDFUNC(importWic, state, proc, strength)

static bool
importWic(DECL_LD wic_state *state, Procedure proc, atom_t strength)
{ int flags = atomToImportStrength(strength);

  assert(flags >= 0);
  closePredicateWic(state);

  DEBUG(MSG_QLF_IMPORT, Sdprintf("Save %s import %s from %" PRId64 "\n",
				 PL_atom_chars(strength), procedureName(proc),
				 Stell64(state->wicFd)));
  Sputc('I', state->wicFd);
  saveXRProc(state, proc);
  qlfPutInt64(flags, state->wicFd);

  succeed;
}

		 /*******************************
		 *	    PART MARKS		*
		 *******************************/

static void
sourceMark(wic_state *state)
{ if ( state->source_marks.base )
    addBuffer(&state->source_marks, Stell64(state->wicFd), int64_t);
}

/* These offsets are part of ordinary QLF, not the optional directory.
   Never silently wrap a late include/dependency onto an earlier source. */
static bool
writeSourceMarks(wic_state *state)
{ tmp_buffer *marks = &state->source_marks;
  size_t n = entriesBuffer(marks, int64_t);

  if ( Sferror(state->wicFd) )
    return false;
  if ( n > INT32_MAX )
    return PL_representation_error("qlf_source_mark");
  for(size_t i=0; i<n; i++)
  { int64_t pos = fetchBuffer(marks, i, int64_t);
    if ( pos < 0 || pos > UINT32_MAX )
      return PL_representation_error("qlf_source_mark");
    if ( !qlfPut4BytesInt((uint32_t)pos, state->wicFd) )
      return false;
  }
  DEBUG(MSG_QLF_SECTION, Sdprintf("\nWritten %zd marks\n", n));
  return qlfPut4BytesInt((uint32_t)n, state->wicFd);
}

/* Raise an error of the format

	error(qlf_format_error(File, Message), _)
*/

static bool
qlfError(wic_state *state, const char *error, ...)
{ GET_LD
  va_list args;
  char message[LINESIZ];
  const char *file = state->wicFile;
  atom_t name = 0;

  state->read_error = true;
  if ( PL_exception(0) )
    return false;
  if ( state->wicFd && state->wicFd->exception )
  { reportStreamError(state->wicFd);
    return false;
  }
  if ( !file && state->wicFd )
    name = fileNameStream(state->wicFd);
  if ( !file )
    file = "<unknown>";

  va_start(args, error);
  Svsnprintf(message, sizeof(message), error, args);
  va_end(args);

  term_t ex, fn;
  return ( (ex=PL_new_term_ref()) &&
	   (fn=PL_new_term_ref()) &&
	   (name ? PL_put_atom(fn, name)
		 : PL_unify_chars(fn, PL_ATOM|REP_FN, (size_t)-1, file)) &&
	   PL_unify_term(ex,
			 PL_FUNCTOR, FUNCTOR_error2,
			   PL_FUNCTOR_CHARS, "qlf_format_error", 2,
			     PL_TERM, fn,
			     PL_CHARS, message,
			   PL_VARIABLE) &&
	   PL_raise_exception(ex) );
}


#define qlfSourceInfo(state, offset, list) \
	LDFUNC(qlfSourceInfo, state, offset, list)

static bool
qlfSourceInfo(DECL_LD wic_state *state, int64_t offset, term_t list)
{ IOSTREAM *s = state->wicFd;
  term_t head = PL_new_term_ref();
  term_t tmp  = PL_new_term_ref();
  atom_t fname;
  functor_t type;

  if ( Sseek64(s, offset, SIO_SEEK_SET) != 0 )
    return qlfError(state, "seek to %" PRId64 " failed: %s", offset, OsError());
  switch(Sgetc(s))
  { case 'F': type = FUNCTOR_source2;     break;
    case 'L': type = FUNCTOR_include2;    break;
    case 'D': type = FUNCTOR_dependency2; break;
    default:
      return qlfError(state, "No file at offset %" PRId64, offset);
  }
  fname = loadFileName(state);		/* the hash follows the name in */
  uint64_t hash = qlfLoadFileHash(state); /* every one of the three */
  if ( !fname || Sferror(s) )
    return qlfError(state, "Invalid QLF source mark");

  term_t av = PL_new_term_refs(2);
  bool rc = ( PL_put_atom(av+0, fname) &&
	      PL_put_uint64(av+1, hash) &&
	      PL_cons_functor_v(tmp, type, av) &&
	      PL_unify_list(list, head, list) &&
	      PL_unify(head, tmp) );
  PL_reset_term_refs(head);
  return rc;
}


/* Return information about the primary module of a QLF file.
 * This unifies `minfo` with a dict holding
 *   - module:Name
 *   - class:ModuleClass
 *   - file:File
 *   - exports:list(PI)
 * The caller owns the temporary XR buffer.
 */

static const atom_t mkeys[] =
{ ATOM_module,
  ATOM_class,
  ATOM_exports,
  ATOM_file
};

#define qlfModuleInfo(state, info) LDFUNC(qlfModuleInfo, state, info)

static bool
qlfModuleInfo(DECL_LD wic_state *state, term_t minfo)
{ IOSTREAM *fd = state->wicFd;

  if ( !qlfLoadIncludes(state, true) )	/* Skip {'L' <include>} */
    return false;

  switch(Qgetc(fd))
  { case 'M':
    { atom_t mname = word2atom(loadXR(state, XR_ATOM));
      int c = Qgetc(fd);
      term_t av;		/* dict keys */
      term_t exports;		/* export list */
      term_t extail;		/* tail of exports */
      term_t head;		/* tmp for building exports */
      size_t dlen = 3;		/* #used dict keys */

      if ( !mname || !(av = PL_new_term_refs(4)) ||
	   !(exports = av+2) ||
	   !(head    = PL_new_term_ref()) ||
	   !(extail  = PL_copy_term_ref(exports)) )
	return false;

      PL_unify_atom(av+0, mname);	/* XR atoms are owned by the XR table */

      /* deal with the source */
      switch(c)
      { case '-':
	  break;		/* no source */
	case 'F':
	{ struct sourceFile sf = {0};
	  if ( !qlfLoadSource(state, &sf) )
	    return false;
	  if ( !PL_unify_atom(av+3, sf.name) )
	    return false;
	  PL_unregister_atom(sf.name);
	  dlen++;
	  int line = qlfGetInt32(fd);
	  (void)line;
	  break;
	}
	default:
	  return qlfLoadError(state);
      }

      /* deal with the properties */
      for(;;)
      { switch(Qgetc(fd))
	{ case 'C':		/* module class */
	  { atom_t class = word2atom(loadXR(state, XR_ATOM));
	    if ( !class || !PL_unify_atom(av+1, class) )
	      return false;
	    continue;
	  }
	  case 'S':		/* super */
	  { if ( !loadXR(state, XR_ATOM) )
	      return false;
	    continue;
	  }
	  case 'E':
	  { functor_t f = (functor_t) loadXR(state, XR_FUNCTOR);

	    if ( isFunctor(f) && PL_unify_list(extail, head, extail) &&
		 unify_functor(head, f, GP_NAMEARITY) )
	      continue;
	    return false;
	  }
	  case 'X':
	    break;
	  default:
	    return qlfLoadError(state);
	}
	break;
      }
      if ( !PL_unify_nil(extail) )
	return false;

      bool rc = ( PL_put_dict(head, ATOM_dyndict, dlen, mkeys, av) &&
		  PL_unify(minfo, head) );
      PL_reset_term_refs(av);
      return rc;
    }
    case 'F':
      return false;
    default:
      return qlfLoadError(state);
  }

  return false;
}

static bool
open_qlf_file(const char *file, IOSTREAM **sp)
{ if ( file_name_is_iri(file) )
  { IOSTREAM *s;

    if ( !iri_hook(file, IRI_OPEN, ATOM_read, 0, &s) )
      return false;
    s->encoding = ENC_OCTET;
    clear(s, SIO_TEXT);

    *sp = s;

    return true;
  } else
  { if ( (*sp = Sopen_file(file, "rbr")) )
    { return true;
    } else
    { GET_LD
      term_t f = PL_new_term_ref();

      PL_put_atom_chars(f, file);
      return PL_error(NULL, 0, MSG_ERRNO, ERR_FILE_OPERATION,
		      ATOM_open, ATOM_source_sink, f);
    }
  }
}

/* Both source inspection and the directory probe locate the original
   source mark table relative to EOF, with or without a directory. */
static int64_t
sourceMarkOffset(IOSTREAM *s, uint32_t *count)
{ if ( Sseek64(s, -4, SIO_SEEK_END) < 0 ||
       !qlfGet4BytesInt(s, count) || *count > INT32_MAX )
    return -1;
  return Stell64(s)-4-4*(int64_t)*count;
}

#define Q_VERSION 0x01

#define qlfInfo(file, cversion, minload, fversion, csig, fsig,		\
		minfo, files0, flags)					\
	LDFUNC(qlfInfo, file, cversion, minload, fversion, csig, fsig,  \
	       minfo, files0, flags)

static bool
qlfInfo(DECL_LD const char *file,
	term_t cversion, term_t minload, term_t fversion,
	term_t csig, term_t fsig,
	term_t minfo,
	term_t files0, int flags)
{ IOSTREAM *s = NULL;
  int lversion;
  uint32_t nqlf, i;
  uint32_t *qlfstart = NULL;
  bool rval = false;
  wic_state state;

  memset(&state, 0, sizeof(state));
  state.wicFile = (char*)file;

  if ( !open_qlf_file(file, &s) )
    return false;
  state.wicFd = s;

  if ( (flags&Q_VERSION) )
  { int vm_signature;

    /* Current system QLF versions */
    if ( !PL_unify_integer(cversion, PL_QLF_VERSION) ||
	 !PL_unify_integer(minload, PL_QLF_LOADVERSION) ||
	 !PL_unify_int64(csig, (unsigned int)VM_SIGNATURE) )
      goto out;

    if ( !qlfVersion(&state, qlfMagic, &lversion) ||
	 !PL_unify_integer(fversion, lversion) )
      goto out;

    vm_signature = qlfGetInt32(s);
    if ( Sferror(s) )
    { qlfError(&state, "Invalid QLF VM signature");
      goto out;
    }
    if ( !PL_unify_int64(fsig, (unsigned int)vm_signature) )
      goto out;
  } else
  { if ( !qlfIsCompatible(&state, qlfMagic) )
      goto out;
  }

  if ( minfo || files0 )
  { if ( !pushPathTranslation(&state, file, 0) )
      goto out;
  }

  if ( minfo )
  { initBuffer(&state.xrs);
    bool rc = qlfModuleInfo(&state, minfo);
    discardXRs(&state);
    if ( !rc )
      goto out;
  }

  if ( files0 )
  { term_t files = PL_copy_term_ref(files0);

    int64_t index = sourceMarkOffset(s, &nqlf);
    if ( index < 0 || (uint64_t)nqlf*sizeof(*qlfstart) > SIZE_MAX )
    { qlfError(&state, "invalid source mark count");
      goto out;
    }
    if ( Sseek64(s, index, SIO_SEEK_SET) < 0 )
    { qlfError(&state, "seek to files failed: %s", OsError());
      goto out;
    }

    DEBUG(MSG_QLF_SECTION, Sdprintf("Found %u sources at", nqlf));
    if ( nqlf && !(qlfstart = malloc(sizeof(*qlfstart)*nqlf)) )
    { PL_no_memory();
      goto out;
    }
    for(i=0; i<nqlf; i++)
    { if ( !qlfGet4BytesInt(s, &qlfstart[i]) || qlfstart[i] >= index )
      { qlfError(&state, "invalid source mark");
	goto out;
      }
      DEBUG(MSG_QLF_SECTION, Sdprintf(" %u", qlfstart[i]));
    }
    DEBUG(MSG_QLF_SECTION, Sdprintf("\n"));

    for(i=0; i<nqlf; i++)
    { if ( !qlfSourceInfo(&state, qlfstart[i], files) )
	goto out;
    }

    rval = PL_unify_nil(files);
  } else
    rval = true;

out:
  if ( minfo || files0 )
    popPathTranslation(&state);
  free(qlfstart);
  if ( s )
    Sclose(s);

  return rval;
}


/** '$qlf_versions'(+File,
		    -CurrentVersion, -MinLOadVersion, -FileVersion,
		    -CurrentSignature, -FileSignature)

Provide version information about a QLF file.  This predicate does
__not__ verify that the QLF file is compatible.

@arg CurrentVersion is the current save version
@arg FileVersion is the version of the file
@arg CurrentSignature is the current VM signature
@arg FileSignature is the signature of the file
*/

static
PRED_IMPL("$qlf_versions", 6, qlf_versions, 0)
{ PRED_LD
  char *name;

  if ( !PL_get_file_name(A1, &name, PL_FILE_ABSOLUTE) )
    return false;

  return qlfInfo(name, A2, A3, A4, A5, A6, 0, 0, Q_VERSION);
}

/** '$qlf_is_compatible'(+File) is det.
 *
 * Raises an exception of File is not compatible with the current
 * Prolog version.
 */

static
PRED_IMPL("$qlf_is_compatible", 1, qlf_is_compatible, 0)
{ PRED_LD
  char *name;

  if ( !PL_get_file_name(A1, &name, PL_FILE_ABSOLUTE) )
    return false;

  return qlfInfo(name, 0, 0, 0, 0, 0, 0, 0, 0);
}

/** '$qlf_sources'(+File, -SourceFiles) is det.
 *
 * Unify SourceFiles with the files that are  embedded into the QLF file
 * File, as source(File, Hash), include(File, Hash) or dependency(File,
 * Hash). Hash is the content of the file as it was compiled, or 0 if it
 * was not recorded -- see '$file_hash'/2.  Like '$qlf_is_compatible'/1,
 * this raises an exception if File is not compatible with the current
 * Prolog version, so '$qlf_out_of_date'/3 needs to open File only once
 * to find both.
 */

static
PRED_IMPL("$qlf_sources", 2, qlf_sources, 0)
{ PRED_LD
  char *name;

  if ( !PL_get_file_name(A1, &name, PL_FILE_ABSOLUTE) )
    fail;

  return qlfInfo(name, 0, 0, 0, 0, 0, 0, A2, 0);
}


/** '$file_hash'(+File, -Hash) is det.
 *
 * Unify Hash with the hash of the content  of File, the way the QLF
 * writer computes it for the sources it embeds. Hash is 0 if File
 * cannot be read. Comparing this with the hash '$qlf_sources'/2
 * reports tells whether a source really changed since it was compiled;
 * see '$qlf_out_of_date'/3.
 */

static
PRED_IMPL("$file_hash", 2, file_hash, 0)
{ char *name;

  if ( !PL_get_file_name(A1, &name, PL_FILE_ABSOLUTE) )
    return false;

  return PL_unify_uint64(A2, fileContentHash(name));
}


/** '$qlf_module'(+File, -ModuleInfo:dict) is det.
 *
 * Extract  the principal  module  defined  by the  Qlf  file and  its
 * properties.  Fails (silently) if File does not define a module.
 */

static
PRED_IMPL("$qlf_module", 2, qlf_module, 0)
{ PRED_LD
  char *name;

  if ( !PL_get_file_name(A1, &name, PL_FILE_ABSOLUTE) )
    return false;

  return qlfInfo(name, 0, 0, 0, 0, 0, A2, 0, 0);
}


		 /*******************************
		 *	NEW MODULE SUPPORT	*
		 *******************************/

static wic_state *
qlfOpen(term_t file, bool directory)
{ char *name;
  char *absname;
  char tmp[PATH_MAX];
  IOSTREAM *out;
  wic_state *state;

  if ( !PL_get_file_name(file, &name, 0) ||
       !(absname = AbsoluteFile(name, tmp, sizeof(tmp))) )
    return NULL;

  if ( !(out = Sopen_file(name, "wb" TRACK_POS)) )
  { PL_error(NULL, 0, NULL, ERR_PERMISSION, ATOM_write, ATOM_file, file);
    return NULL;
  }

  state = allocHeapOrHalt(sizeof(*state));
  memset(state, 0, sizeof(*state));
  state->wicFile = store_string(name);
  state->mkWicFile = store_string(name);
  state->wicFd = out;
  initXR(state);
  initBuffer(&state->source_marks);
  if ( directory )
  { qlf_page_writer *w = allocHeapOrHalt(sizeof(*w));
    memset(w, 0, sizeof(*w));
    initBuffer(&w->refs);
    initBuffer(&w->pages);
    state->page_writer = w;
  }

  putMagic(qlfMagic, state->wicFd);
  qlfPutInt64(PL_QLF_VERSION, state->wicFd);
  qlfPutInt64(VM_SIGNATURE, state->wicFd);

  qlfPutString(absname, STR_NOLEN, state->wicFd);

  return state;
}


#define qlfClose(state) LDFUNC(qlfClose, state)
static bool
qlfClose(DECL_LD wic_state *state)
{ int rc;

  closePredicateWic(state);
  bool marks = writeSourceMarks(state);
  if ( !marks && Sferror(state->wicFd) && !PL_exception(0) )
    reportStreamError(state->wicFd);
  rc = Sclose(state->wicFd);
  state->wicFd = NULL;
  if ( (!marks || rc != 0) && !PL_exception(0) )
    qlfError(state, "Cannot write QLF file");
  if ( state->wicFile )
  { remove_string(state->wicFile);
    state->wicFile = NULL;
  }
  if ( state->mkWicFile )
  { remove_string(state->mkWicFile);
    state->mkWicFile = NULL;
  }
  destroyXR(state);

  LD->qlf.write_state = state->parent;
  freeWriteState(state);

  return marks && rc == 0;
}


/* Verify magic and read file version */
static bool
qlfVersion(wic_state *state, const char *exp_magic, int *vp)
{ IOSTREAM *s = state->wicFd;
  char mbuf[100];
  char *magic;

  if ( !(magic = getMagicString(s, mbuf, sizeof(mbuf))) ||
       !streq(magic, exp_magic) )
    return qlfError(state, "Not a %s", exp_magic);

  *vp = qlfGetInt32(s);
  if ( Sferror(s) )
    return qlfError(state, "Invalid QLF version");
  return true;
}


static bool
pushPathTranslation(wic_state *state, const char *absloadname, int flags)
{ IOSTREAM *fd = state->wicFd;
  char *abssavename;
  qlf_state *new = allocHeapOrHalt(sizeof(*new));

  memset(new, 0, sizeof(*new));
  new->previous = state->load_state;
  state->load_state = new;

  if ( !(abssavename = qlfGetString(fd, NULL)) )
    return qlfError(state, "bad string");

  if ( absloadname && !streq(absloadname, abssavename) )
  { char load[PATH_MAX];
    char save[PATH_MAX];
    char *l, *s, *le, *se;

    if ( ( strlen(abssavename)+1 > PATH_MAX ||
	   strlen(absloadname)+1 > PATH_MAX
	 ) )
      return PL_representation_error("max_path_length");

    new->has_moved = true;

    if ( (flags & PATH_ISDIR) )
    { l = strcpy(load, absloadname);
      s = strcpy(save, abssavename);
    } else
    { l = DirName(absloadname, load);
      s = DirName(abssavename, save);
    }
    le = l+strlen(l);
    se = s+strlen(s);
    for( ;le>l && se>s && le[-1] == se[-1]; le--, se--)
    { if ( le[-1] == '/' )
      { *le = EOS;
	*se = EOS;
      }
    }

    new->load_dir = store_string(l);
    new->save_dir = store_string(s);
    DEBUG(MSG_QLF_PATH,
	  Sdprintf("QLF file has moved; replacing %s --> %s\n",
		   state->load_state->save_dir,
		   state->load_state->load_dir));
  }

  return true;
}


static void
popPathTranslation(wic_state *state)
{ if ( state->load_state )
  { qlf_state *old = state->load_state;

    state->load_state = old->previous;

    if ( old->has_moved )
    { path_translated *tr;

      remove_string(old->load_dir);
      remove_string(old->save_dir);

      if ( (tr=old->translated) )
      { GET_LD
	path_translated *n;
	predicate_t pred;
	fid_t fid = PL_open_foreign_frame();
	term_t av = PL_new_term_refs(2);

	pred = _PL_predicate("$translated_source", 2, "system",
			     &GD->procedures.dtranslated_source2);

	for(; tr; tr=n)
	{ n = tr->next;

	  PL_put_atom(av+0, tr->from);
	  PL_put_atom(av+1, tr->to);
	  PL_unregister_atom(tr->from);

	  if ( !PL_call_predicate(NULL, PL_Q_NORMAL, pred, av) )
	    Sdprintf("$translated_source/2 failed~n");

	  PL_free(tr);
	}

	PL_discard_foreign_frame(fid);
      }
    }
    freeHeap(old, sizeof(*old));
  }
}

static bool
qlfIsCompatible(wic_state *state, const char *magic)
{ int lversion;
  int vm_signature;

  if ( !qlfVersion(state, magic, &lversion) )
    return false;
  if ( lversion < PL_QLF_LOADVERSION )
    return qlfError(state, "incompatible version (file: %d, Prolog: %d)",
		    lversion, PL_QLF_VERSION);
  state->saved_version = lversion;

  vm_signature = qlfGetInt32(state->wicFd);
  if ( Sferror(state->wicFd) )
    return qlfError(state, "Invalid QLF VM signature");
  if ( vm_signature != (int)VM_SIGNATURE )
    return qlfError(state, "incompatible VM-signature (file: 0x%x; Prolog: 0x%x)",
		    (unsigned int)vm_signature, (unsigned int)VM_SIGNATURE);

  return true;
}

#define qlfLoad(state, module) LDFUNC(qlfLoad, state, module)
static bool
qlfLoad(DECL_LD wic_state *state, Module *module)
{ IOSTREAM *fd = state->wicFd;
  bool rval;
  const char *absloadname;
  char tmp[PATH_MAX];
  atom_t file;

  if ( (file = fileNameStream(fd)) )
  { PL_chars_t text;

    if ( !get_atom_text(file, &text) )
      return false;
    if ( !PL_mb_text(&text, REP_FN) )
    { PL_free_text(&text);
      return false;
    }
    state->wicFile = store_string(text.text.t);
    if ( !(absloadname = AbsoluteFile(state->wicFile, tmp, sizeof(tmp))) )
      return false;
    PL_free_text(&text);
  } else
  { absloadname = NULL;
  }

  if ( !qlfIsCompatible(state, qlfMagic) )
    return false;

  if ( !pushPathTranslation(state, absloadname, 0) )
  { popPathTranslation(state);
    return false;
  }

  initBuffer(&state->xrs);
  rval = qlfLoadIncludes(state, false) && loadPart(state, module, false);
  if ( rval && state->page_reader )
  { qlf_page_reader *r = state->page_reader;
    if ( !*module || (*module)->name != r->module )
      rval = qlfError(state, "Unmatched QLF directory");
    else
      r->version = state->saved_version;
  }
  discardXRs(state);
  popPathTranslation(state);

  if ( state->errors.invalid_wide_chars ) /* TODO: Should no longer be needed */
    Sdprintf("WARNING: %d wide characters could not be represented as UCS-2\n",
	     state->errors.invalid_wide_chars);

  return rval;
}


static bool
qlfSaveFileName(wic_state *state, atom_t name)
{ GET_LD
  IOSTREAM *fd = state->wicFd;
  PL_chars_t text;

  PL_STRINGS_MARK();
  get_atom_text(name, &text);
  PL_mb_text(&text, REP_UTF8);
  qlfPutString(text.text.t, text.length, fd);
  PL_STRINGS_RELEASE();

  return true;
}


static bool
qlfSaveSource(wic_state *state, SourceFile f)
{ IOSTREAM *fd = state->wicFd;

  sourceMark(state);
  Sputc('F', fd);
  qlfSaveFileName(state, f->name);
  qlfSaveFileHash(state, f->name);
  qlfPutDouble(f->mtime, fd);
  Sputc(src_file_status(f), fd);
  state->currentSource = f;

  return true;
}


#define qlfStartModule(state, m) LDFUNC(qlfStartModule, state, m)
static bool
qlfStartModule(DECL_LD wic_state *state, Module m)
{ IOSTREAM *fd = state->wicFd;
  ListCell c;
  closePredicateWic(state);
  if ( state->page_writer )
  { if ( state->part_module || state->page_writer->module )
      state->page_writer->disabled = true;
    else
      state->page_writer->module = m;
  }
  push_part_module(state, m);
  Sputc('Q', fd);
  Sputc('M', fd);
  saveXR(state, m->name);

  if ( m->file )
  { qlfSaveSource(state, m->file);
    qlfPutInt64(m->line_no, fd);
  } else
  { Sputc('-', fd);
  }

  Sputc('C', fd);
  saveXR(state, m->class);
  for(c=m->supers; c; c=c->next)
  { Module s = c->value;

    Sputc('S', fd);
    saveXR(state, s->name);
  }

  DEBUG(MSG_QLF_SECTION, Sdprintf("MODULE %s\n", stringAtom(m->name)));
  FOR_TABLE(m->public, name, value)
  { functor_t f = (functor_t)name;

    DEBUG(MSG_QLF_EXPORT,
	  Sdprintf("Exported %s/%d\n",
		   stringAtom(nameFunctor(f)),
		   arityFunctor(f)));
    Sputc('E', fd);
    saveXRFunctor(state, f);
  }

  Sputc('X', fd);

  succeed;
}


#define qlfStartSubModule(state, m) LDFUNC(qlfStartSubModule, state, m)
static bool
qlfStartSubModule(DECL_LD wic_state *state, Module m)
{ IOSTREAM *fd = state->wicFd;

  if ( state->page_writer )
    state->page_writer->disabled = true;
  closePredicateWic(state);
  push_part_module(state, m);
  Sputc('M', fd);
  saveXR(state, m->name);

  succeed;
}


static bool
qlfStartFile(wic_state *state, SourceFile f)
{ GET_LD
  IOSTREAM *fd = state->wicFd;

  if ( state->page_writer )
    state->page_writer->disabled = true;
  closePredicateWic(state);
  push_part_module(state, LD->modules.source);
  Sputc('Q', fd);
  qlfSaveSource(state, f);

  succeed;
}


static bool
qlfEndPart(wic_state *state)
{ IOSTREAM *fd = state->wicFd;

  closePredicateWic(state);
  pop_part_module(state);
  Sputc('X', fd);
  /* qcompile/2 can still emit imports for its caller. These are not
     part of the module read by loadPart(), nor of its XR namespace. */
  if ( state->page_writer && !state->part_module )
    state->page_writer->count = state->savedXRTableId;

  succeed;
}


/** '$qlf_start_module'(+Module)

Start emitting a module.
*/

static
PRED_IMPL("$qlf_start_module", 1, qlf_start_module, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { Module m;

    if ( !PL_get_module_ex(A1, &m) )
      return false;

    return qlfStartModule(state, m);
  }

  succeed;
}


static
PRED_IMPL("$qlf_start_sub_module", 1, qlf_start_sub_module, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { Module m;

    if ( !PL_get_module_ex(A1, &m) )
      return false;

    return qlfStartSubModule(state, m);
  }

  succeed;
}


static
PRED_IMPL("$qlf_start_file", 1, qlf_start_file, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { atom_t a;

    if ( !PL_get_atom_ex(A1, &a) )
      return false;

    return qlfStartFile(state, lookupSourceFile(a, true));
  }

  succeed;
}


static
PRED_IMPL("$qlf_current_source", 1, qlf_current_source, 0)
{ PRED_LD
  wic_state *state;
  SourceFile sf;

  if ( (state=LD->qlf.write_state) &&
       (sf = state->currentSource) )
  { return PL_unify_atom(A1, sf->name);
  }

  return false;
}


static
PRED_IMPL("$qlf_include", 5, qlf_include, 0)
{ PRED_LD
  atom_t owner, pn, fn;
  int line;
  double time;
  wic_state *state;

  if ( PL_get_atom_ex(A1, &owner) &&
       PL_get_atom_ex(A2, &pn) &&
       PL_get_integer_ex(A3, &line) &&
       PL_get_atom_ex(A4, &fn) &&
       PL_get_float(A5, &time) &&
       (state=LD->qlf.write_state) )
  { IOSTREAM *fd = state->wicFd;

    DEBUG(MSG_QLF_INCLUDE, Sdprintf("Saving include of %s from %" PRId64 "\n",
				    PL_atom_chars(fn),
				    Stell64(state->wicFd)));
    if ( state->page_writer )
      state->page_writer->disabled = true;
    sourceMark(state);
    Sputc('L', fd);
    qlfSaveFileName(state, fn);
    qlfSaveFileHash(state, fn);
    qlfSaveFileName(state, owner);
    qlfSaveFileName(state, pn);
    qlfPutInt64(line, fd);
    qlfPutDouble(time, fd);

    return true;
  }

  return false;
}


static
PRED_IMPL("$qlf_dependency", 1, $qlf_dependency, 0)
{ PRED_LD
  atom_t file;
  wic_state *state;

  if ( PL_get_atom_ex(A1, &file) &&
       (state=LD->qlf.write_state) )
  { sourceMark(state);
    Sputc('D', state->wicFd);
    qlfSaveFileName(state, file);
    qlfSaveFileHash(state, file);

    return true;
  }

  return false;
}


static
PRED_IMPL("$qlf_end_part", 0, qlf_end_part, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { return qlfEndPart(state);
  }

  succeed;
}


static
PRED_IMPL("$qlf_open", va, qlf_open, 0)
{ PRED_LD
  bool directory = false;
  if ( CTX_ARITY == 2 && !PL_get_stdbool_ex(A2, &directory) )
    return false;

  wic_state *state = qlfOpen(A1, directory);
  if ( !state )
    return false;
  state->parent = LD->qlf.write_state;
  LD->qlf.write_state = state;
  return true;
}


static
PRED_IMPL("$qlf_close", 0, qlf_close, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
    return qlfClose(state);

  succeed;
}

		 /*******************************
		 *        QLF DIRECTORY		*
		 *******************************/

/* Report the byte costs of each candidate clause range to the planner.
   Only ground facts can be split across independent page modules;
   other predicates are decoded in their entirety in the owner. */

static
PRED_IMPL("$qlf_page_candidates", 3, qlf_page_candidates, 0)
{ PRED_LD
  wic_state *state = LD->qlf.write_state;
  qlf_page_writer *w;

  if ( !state || !(w=state->page_writer) || w->disabled || !w->count ||
       !w->module || isEmptyBuffer(&w->pages) )
    return false;

  term_t tail = PL_copy_term_ref(A3);
  term_t h = PL_new_term_ref();
  for(qlf_page *p=baseBuffer(&w->pages, qlf_page);
      p<topBuffer(&w->pages, qlf_page); p++)
  { if ( !PL_unify_list(tail, h, tail) ||
	 !PL_unify_term(h, PL_FUNCTOR_CHARS, "mark", 9,
			PL_ATOM, nameFunctor(p->functor),
			PL_INT, (int)arityFunctor(p->functor),
			PL_INT, (int)p->count, PL_INT64, p->start,
			PL_INT64, (int64_t)p->xr, PL_INT64, p->end,
			PL_INT64, (int64_t)p->next_xr,
			PL_INT64, (int64_t)p->native,
			PL_INT64, (int64_t)p->refs) )
      return false;
  }

  return ( PL_unify_atom(A1, w->module->name) &&
	   PL_unify_integer(A2, SIO_BUFSIZE) &&
	   PL_unify_nil(tail) );
}

/* See man/qlf-directory.md. The QLF directory and its optional
   postings both use the external record format. If the representation
   differs on this runtime we load the ordinary QLF stream eagerly. */

static uint32_t
pageRecordABI(void)
{ uint32_t flags = 0;
#ifdef WORDS_BIGENDIAN
  flags |= 1;
#endif
#if O_GMP
  flags |= 2;
#elif O_BF
  flags |= 4;
#endif
  return (PL_REC_VERSION<<24) | (SIZEOF_WORD<<16) | (SIZEOF_WCHAR_T<<8) | flags;
}

static uint64_t
hashPageHeader(uint32_t abi, uint32_t count)
{ uint64_t hash = FNV1A_64_OFFSET;
  uint64_t header = ((uint64_t)abi<<32) | count;

  for(int shift=56; shift>=0; shift-=8)
    hash = (hash ^ (unsigned char)(header>>shift)) * FNV1A_64_PRIME;
  return hash;
}

static bool
putPageWord(IOSTREAM *s, uint64_t n)
{ return qlfPut4BytesInt((uint32_t)(n>>32), s) &&
	 qlfPut4BytesInt((uint32_t)n, s);
}

static bool
getPageWord(IOSTREAM *s, uint64_t *n)
{ uint32_t hi, lo;
  if ( !qlfGet4BytesInt(s, &hi) || !qlfGet4BytesInt(s, &lo) )
    return false;
  *n = ((uint64_t)hi<<32) | lo;
  return true;
}

static
PRED_IMPL("$qlf_write_directory", 1, qlf_write_directory, 0)
{ PRED_LD
  wic_state *state = LD->qlf.write_state;
  qlf_page_writer *w;
  size_t len;
  char *record;

  if ( !state || !(w=state->page_writer) || w->disabled ||
       !(record=PL_record_external(A1, &len)) )
    return false;

  IOSTREAM *s = state->wicFd;
  int64_t start = Stell64(s);
  size_t refs = sizeOfBuffer(&w->refs);
  uint32_t count = w->count;
  bool rc = true;

  if ( Sferror(s) || start <= w->last_xr )
    rc = qlfError(state, "Cannot determine QLF directory position");
  else if ( len <= INT_MAX && (uint64_t)refs+len+28 <= (uint64_t)(INT64_MAX-start) )
  { /* pl-rec.c currently encodes the code size through an int.  If
       the record itself would overflow, omit the optional directory. */
    uint32_t abi = pageRecordABI();
    uint64_t hash = hashPageHeader(abi, count);
    hash = hashBytes(hash, w->refs.base, refs);
    hash = hashBytes(hash, record, len);

    if ( !qlfPut4BytesInt(abi, s) || !qlfPut4BytesInt(count, s) ||
	 Sfwrite(w->refs.base, 1, refs, s) != refs ||
	 Sfwrite(record, 1, len, s) != len ||
	 !putPageWord(s, hash) || !putPageWord(s, start) ||
	 !qlfPut4BytesInt(QLF_DIRECTORY_MAGIC, s) || Sferror(s) )
      rc = qlfError(state, "Cannot write QLF directory");
  }
  PL_erase_external(record);
  return rc;
}

/* The stream is the generation. Its one close hook owns all resources,
   including on failed consults and eager fallback. Never replace a hook
   installed by another stream provider. */
static void
freePageReader(void *ctx)
{ qlf_page_reader *r = ctx;

  if ( r->values )
    releaseXRs(r->values+1, r->count);
  if ( r->module )
    PL_unregister_atom(r->module);
  free(r->regions);
  free(r->types);
  free(r->values);
  free(r);
}

/* Inspect the open file, never its possibly replaced pathname. Detect
   ordinary in-place edits; only atomic replacement guarantees isolation. */
static uint64_t
pageFileTime(IOSTREAM *s)
{
#ifdef HAVE_FSTAT
  struct stat st;
  int fd = Sfileno(s);
  if ( fd >= 0 && fstat(fd, &st) == 0 )
  {
#if defined(HAVE_STRUCT_STAT_ST_MTIM)
    return (uint64_t)st.st_mtim.tv_sec*1000000000 + st.st_mtim.tv_nsec;
#elif defined(__APPLE__)
    return (uint64_t)st.st_mtimespec.tv_sec*1000000000 + st.st_mtimespec.tv_nsec;
#else
    return st.st_mtime;
#endif
  }
#endif
  return 0;
}

static qlf_page_reader *
pageReader(IOSTREAM *s, term_t stream)
{ GET_LD
  qlf_page_reader *r = s->close_hook == freePageReader ? s->closure : NULL;

  if ( r && r->size == Ssize(s) && r->modified == pageFileTime(s) )
    return r;
  PL_existence_error("qlf_generation", stream);
  return NULL;
}

static bool
releaseQLFStream(IOSTREAM *s)
{ if ( PL_exception(0) )
  { PL_release_stream_noerror(s);
    return false;
  }
  return PL_release_stream(s);
}

/* XR positions are strictly increasing, positive byte offsets. Decode
   the packed deltas directly from the checked body, leaving at least
   one byte for the external record. */
static bool
decodeDirectory(qlf_page_reader *r, const unsigned char *data, size_t len,
		term_t directory)
{ const unsigned char *end = data+len;
  int64_t pos = 0;

  for(size_t i=1; i<=r->count; i++)
  { uint64_t delta = 0;
    for(unsigned int shift=0; ; shift+=7)
    { if ( shift >= 63 || data >= end-1 )
	return false;
      unsigned int c = *data++;
      delta |= (uint64_t)(c&0x7f)<<shift;
      if ( c&0x80 )
      { if ( c == 0x80 || delta >= (uint64_t)(r->start-pos) )
	  return false;
	break;
      }
    }
    pos += (int64_t)delta;
    r->positions[i] = pos;
  }
  return end-data <= INT_MAX &&
	 PL_recorded_external_len((const char *)data, end-data, directory);
}

/* Read the QLF directory only if we recognise its footer.
   Its outer term and all indexing policy belong to library(qlf_lazy). */
static bool
readDirectory(wic_state *state, term_t directory)
{ IOSTREAM *s = state->wicFd;
  int64_t size = Ssize(s);
  uint32_t marks, magic, abi, count;
  uint64_t checksum, start;

  if ( size < 0 )
    return qlfLoadError(state);
  if ( size < 8 || s->close_hook || s->closure )
    return false;
  int64_t footer = sourceMarkOffset(s, &marks);
  if ( footer < 4 )
    return false;
  if ( Sseek64(s, footer-4, SIO_SEEK_SET) < 0 || !qlfGet4BytesInt(s, &magic) )
    return qlfLoadError(state);
  if ( magic != QLF_DIRECTORY_MAGIC )
    return false;

  footer -= 20;
  if ( footer <= 8 || Sseek64(s, footer, SIO_SEEK_SET) < 0 ||
       !getPageWord(s, &checksum) || !getPageWord(s, &start) ||
       !start || start >= (uint64_t)(footer-8) ||
       Sseek64(s, (int64_t)start, SIO_SEEK_SET) < 0 ||
       !qlfGet4BytesInt(s, &abi) || !qlfGet4BytesInt(s, &count) )
    return qlfError(state, "Invalid QLF directory header");
  if ( abi != pageRecordABI() )
  { atom_t file = fileNameStream(s);
    bool printed = printMessage(ATOM_warning,
				PL_FUNCTOR_CHARS, "qlf", 1,
				PL_FUNCTOR_CHARS, "incompatible_directory", 1,
				  PL_ATOM, file ? file : ATOM_stream);
    (void)printed;
    return false;
  }

  uint64_t bytes = footer-start-8;
  uint64_t storage = sizeof(qlf_page_reader)+((uint64_t)count+1)*sizeof(int64_t);
  if ( !count || count >= start || bytes <= count || bytes > SIZE_MAX ||
       bytes > (uint64_t)count*9+INT_MAX || storage > SIZE_MAX )
    return qlfError(state, "Invalid QLF directory size");
  qlf_page_reader *r = calloc(1, (size_t)storage);
  char *data = malloc((size_t)bytes);
  if ( !r || !data )
  { free(r);
    free(data);
    return PL_no_memory();
  }
  r->size = size;
  r->modified = pageFileTime(s);
  r->start = (int64_t)start;
  r->count = count;
  bool ok = Sfread(data, 1, bytes, s) == bytes &&
	    hashBytes(hashPageHeader(abi, count), data, bytes) == checksum &&
	    decodeDirectory(r, (const unsigned char *)data, bytes, directory);
  free(data);
  if ( !ok )
  { freePageReader(r);
    return qlfError(state, "Invalid QLF directory or checksum");
  }
  s->close_hook = freePageReader;
  s->closure = r;
  return true;
}

static
PRED_IMPL("$qlf_directory", 2, qlf_directory, 0)
{ PRED_LD
  wic_state state = {0};
  term_t dir = PL_new_term_ref();
  if ( !dir || !PL_get_stream_handle(A1, &state.wicFd) )
    return false;
  bool ok = readDirectory(&state, dir);
  if ( Sseek64(state.wicFd, 0, SIO_SEEK_SET) < 0 )
    ok = qlfError(&state, "Cannot rewind QLF file");
  return releaseQLFStream(state.wicFd) && ok && PL_unify(A2, dir);
}

static
PRED_IMPL("$qlf_file_limit", 1, qlf_file_limit, 0)
{
#if defined(HAVE_GETRLIMIT) && defined(RLIMIT_NOFILE)
  PRED_LD
  struct rlimit rl;
  if ( getrlimit(RLIMIT_NOFILE, &rl) == 0 )
    return PL_unify_integer(A1, rl.rlim_cur == RLIM_INFINITY || rl.rlim_cur > INT_MAX
			    ? INT_MAX : (int)rl.rlim_cur);
#endif
  return false;
}

/* The planner has checked the term grammar. Keep only the execution
   bounds, verifying them against the symbol table before any skip. */
static bool
pageXRAt(const qlf_page_reader *r, int64_t pos, unsigned int xr)
{ return xr <= r->count && r->positions[xr] < pos &&
	 (xr == r->count || r->positions[xr+1] > pos);
}

static bool
pageNumber(term_t t, int i, term_t arg, unsigned int *v)
{ uint64_t n;
  if ( !PL_get_arg(i, t, arg) || !PL_get_uint64(arg, &n) || n > UINT32_MAX )
    return false;
  *v = (unsigned int)n;
  return true;
}

static bool
pageSpan(term_t t, term_t arg, int64_t *pos, unsigned int *xr, unsigned int *n)
{ GET_LD
  return PL_get_arg(1, t, arg) && PL_get_int64(arg, pos) && *pos > 0 &&
	 pageNumber(t, 2, arg, xr) && pageNumber(t, 3, arg, n) && *n > 0;
}

static bool
mountRegions(wic_state *state, term_t module, term_t regions)
{ GET_LD
  qlf_page_reader *r = state->page_reader;
  term_t list = PL_copy_term_ref(regions);
  term_t h = PL_new_term_refs(3);
  term_t field = h+1, arg = h+2;
  int64_t prev = 0;
  size_t slots = (size_t)r->count+1;

  if ( !list || !h || r->module || !PL_get_atom(module, &r->module) )
    return false;
  PL_register_atom(r->module);
  if ( PL_skip_list(list, 0, &r->nregions) != PL_LIST || !r->nregions )
    return false;
  if ( !(r->regions=calloc(r->nregions, sizeof(*r->regions))) ||
       !(r->types=calloc(slots, sizeof(*r->types))) ||
       !(r->values=calloc(slots, sizeof(*r->values))) )
    return PL_no_memory();
  for(size_t i=0; i<r->nregions; i++)
  { qlf_region *p = &r->regions[i];
    if ( !PL_get_list(list, h, list) || !PL_get_arg(1, h, field) ||
	 !get_functor(field, &p->functor, NULL, 0, GP_NOT_QUALIFIED|GF_NAMEARITY|GF_PROCEDURE) ||
	 !PL_get_arg(3, h, field) || !pageSpan(field, arg, &p->start, &p->xr, &p->count) ||
	 !PL_get_arg(4, h, arg) || !PL_get_int64(arg, &p->end) ||
	 !pageNumber(h, 5, arg, &p->next_xr) || !PL_get_arg(6, h, field) ||
	 p->start <= prev || p->end >= r->start || p->end <= p->start ||
	 p->end-p->start <= p->count || !pageXRAt(r, p->start, p->xr) ||
	 !pageXRAt(r, p->end, p->next_xr) )
      return false;
    p->indexed = PL_is_compound(field);
    prev = p->end;
    PL_reset_term_refs(arg+1);
  }
  return true;
}

/* Only successful publication changes the physical source count. */
static
PRED_IMPL("$qlf_commit_ranges", 3, qlf_commit_ranges, 0)
{ PRED_LD
  Module m;
  IOSTREAM *s;
  size_t n;
  if ( !PL_get_module_ex(A2, &m) || !m->file || !PL_get_size_ex(A3, &n) ||
       !PL_get_stream_handle(A1, &s) )
    return false;
  qlf_page_reader *r = pageReader(s, A1);
  bool rc = r && r->version && m->name == r->module &&
	    n <= r->deferred && n <= UINT32_MAX-m->file->number_of_clauses;
  if ( rc )
  { m->file->number_of_clauses += n;
    r->deferred -= n;
  }
  return releaseQLFStream(s) && rc;
}

/* Restrict whole reads to the original definition, and private reads
   to a page inside the corresponding indexed predicate. */
static const qlf_region *
pageRegion(const qlf_page_reader *r, Module owner, Definition def,
	   int64_t start, unsigned int xr, unsigned int count)
{ size_t lo = 0, hi = r->nregions;

  if ( !r->version || owner->name != r->module || count > r->deferred ||
       !pageXRAt(r, start, xr) )
    return NULL;
  while(lo < hi)
  { size_t mid = lo+(hi-lo)/2;
    const qlf_region *p = &r->regions[mid];
    if ( start < p->start )
      hi = mid;
    else if ( start >= p->end )
      lo = mid+1;
    else
    { if ( p->eager || p->functor != def->functor->functor || count > p->count ||
	   count >= p->end-start || (count == p->count && start != p->start) )
	return NULL;
      if ( def->module == owner )
	return count == p->count ? p : NULL;
      return p->indexed && count <= QLF_PAGE_SIZE ? p : NULL;
    }
  }
  return NULL;
}

static
PRED_IMPL("$qlf_load_page", 4, qlf_load_page, 0)
{ PRED_LD
  wic_state state = {0};
  IOSTREAM *s;
  Procedure proc;
  int64_t start;
  unsigned int xr, count;
  term_t arg = PL_new_term_ref();
  bool rc = false;

  if ( !arg || !pageSpan(A4, arg, &start, &xr, &count) )
    return qlfError(&state, "Invalid deferred QLF span");
  if ( !PL_get_module_ex(A2, &state.page_owner) ||
       !get_procedure(A3, &proc, 0, GP_CREATE|GP_NAMEARITY) ||
       !PL_get_stream_handle(A1, &s) )
    return false;
  state.wicFd = s;
  qlf_page_reader *r = state.page_reader = pageReader(s, A1);
  const qlf_region *p;
  if ( r && !s->position && state.page_owner->file &&
       (p=pageRegion(r, state.page_owner, proc->definition, start, xr, count)) &&
       Sseek64(s, start, SIO_SEEK_SET) == 0 )
  { Module oldsrc = LD->modules.source;
    LD->modules.source = state.page_owner;
    state.saved_version = r->version;
    state.xr_id = xr;
    if ( loadClauses(&state, proc, false, count) )
    { int64_t end = Stell64(s);
      bool last = end == p->end-1;
      rc = ( end > start && end < p->end &&
	     pageXRAt(r, end, state.xr_id) &&
	     (start != p->start || last == (count == p->count)) &&
	     Qgetc(s) == (last ? 'X' : 'C') && pageReader(s, A1) );
    }
    LD->modules.source = oldsrc;
  }
  if ( !rc )
    qlfError(&state, "Cannot load deferred QLF range at %" PRId64, start);
  return releaseQLFStream(s) && rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
$qlf_load(:Stream, -ModuleOut)

Load QLF data from Stream.

@param	ModuleOut is unified to an atom holding the name of the
	loaded module or the integer 0 if the loaded object is
	not a module.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static
PRED_IMPL("$qlf_load", va, qlf_load, PL_FA_TRANSPARENT)
{ PRED_LD
  Module m, oldsrc = LD->modules.source;
  term_t stream = PL_new_term_ref();
  IOSTREAM *fd;
  wic_state state = {0};

  m = oldsrc;
  if ( !stream || !PL_strip_module(A1, &m, stream) || !PL_get_stream_handle(stream, &fd) )
    return false;
  state.wicFd = fd;
  if ( CTX_ARITY == 4 )			/* $qlf_mount/4 */
  { if ( fd->position || !(state.page_reader = pageReader(fd, stream)) ||
	 !(state.eager_pis=PL_copy_term_ref(A4)) || !mountRegions(&state, A2, A3) )
    { qlfError(&state, "Invalid predicate ranges in QLF directory");
      PL_release_stream_noerror(fd);
      return false;
    }
  }
  IOENC saved_enc = fd->encoding;
  fd->encoding = ENC_OCTET;
  LD->modules.source = m;
  bool rval = qlfLoad(&state, &m);
  LD->modules.source = oldsrc;
  fd->encoding = saved_enc;
  if ( rval && state.page_reader )
    rval = PL_unify_nil(state.eager_pis) && pageReader(fd, stream);
  if ( state.wicFile )
    remove_string(state.wicFile);
  return releaseQLFStream(fd) && rval &&
	 (m ? PL_unify_atom(A2, m->name) : PL_unify_integer(A2, 0));
}

		/********************************
		*        PROLOG SUPPORT         *
		*********************************/

/** '$open_wic'(+Stream) is det.

Write a header for a QLF-stream
*/

static const PL_option_t open_wic_options[] =
{ { ATOM_obfuscate,	    OPT_BOOL },
  { NULL_ATOM,		    0 }
};


static
PRED_IMPL("$open_wic", 2, open_wic, 0)
{ GET_LD
  IOSTREAM *fd;
  int obfuscate = false;

  assert(V_LABEL > I_HIGHEST);

  if ( !PL_scan_options(A2, 0, "state_option", open_wic_options,
			&obfuscate) )
    return false;

  if ( PL_get_stream_handle(A1, &fd) )
  { wic_state *state = allocHeapOrHalt(sizeof(*state));

    memset(state, 0, sizeof(*state));
    state->obfuscate = obfuscate;
    state->wicFd = fd;
    writeWicHeader(state);
    state->parent = LD->qlf.write_state;
    LD->qlf.write_state = state;

    succeed;
  }

  return false;					/* PL_get_stream_handle() */
					/* throws exception */
}


static
PRED_IMPL("$close_wic", 0, close_wic, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { writeWicTrailer(state);

    LD->qlf.write_state = state->parent;
    freeWriteState(state);

    succeed;
  }

  return false;
}

/* TBD: The mapping table maps atom->atom or functor->functor and can
 * thus be uintptr_t */

static void
freeMapping(table_key_t name, table_value_t value)
{ word id_from = (word)name;
  word id_to   = (word)value;

  if ( isAtom(id_from) ) PL_unregister_atom(word2atom(id_from));
  if ( isAtom(id_to) )   PL_unregister_atom(word2atom(id_to));
}

static bool
get_id(term_t t, Word id)
{ GET_LD
  atom_t a;
  functor_t f;

  if ( PL_get_atom(t, &a) )
  { *id = a;
  } else if ( PL_get_functor(t, &f) )
  { if ( f == FUNCTOR_colon2 )
    { Procedure proc;

      if ( get_procedure(t, &proc, 0, GP_FINDHERE|GP_EXISTENCE_ERROR) )
      { *id = (word)(uintptr_t)proc->definition;
      } else
      { return false;
      }
    }
    *id = f;
  } else
  { return PL_type_error("identifier", t),false;
  }

  return true;
}

/** '$map_id'(+IdFrom, +IdTo) is det.

Add a mapping between an identifier when saving a state.
@arg IdFrom, IdTo are either atoms or compound terms.  In the
latter case the functor is mapped.
*/

static
PRED_IMPL("$map_id", 2, map_id, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { word id_from, id_to, old;

    if ( !get_id(A1, &id_from) ||
	 !get_id(A2, &id_to) )
      return false;

    if ( (isAtom(id_from)    && !isAtom(id_to)) ||
	 (isFunctor(id_from) && !isFunctor(id_to)) )
      return PL_permission_error("map", "identifier", A1);

    if ( !state->idMap )
    { state->idMap = newHTable(256);
      state->idMap->free_symbol = freeMapping;
    }

    if ( (old=(word)lookupHTable(state->idMap, (table_key_t)id_from)) )
    { if ( old == id_to )
	return true;
      else
	return PL_permission_error("map", "identifier", A1);
    } else
    { addNewHTable(state->idMap, (table_key_t)id_from, (table_value_t)id_to);
      if ( isAtom(id_from) )
      { PL_register_atom(word2atom(id_from));
	PL_register_atom(word2atom(id_to));
      }
      return true;
    }
  } else {
    return PL_permission_error("map", "identifier", A1);
  }
}

static
PRED_IMPL("$unmap_id", 1, unmap_id, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { word id_from;

    if ( !get_id(A1, &id_from) )
      return false;

    if ( state->idMap )
      deleteHTable(state->idMap, (table_key_t)id_from);
  }

  return true;
}


static
PRED_IMPL("$add_directive_wic", va, add_directive_wic, PL_FA_TRANSPARENT)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { Module m = MODULE_system;
    term_t term = PL_new_term_ref();
    term_t qterm = PL_new_term_ref();

    if ( !PL_strip_module(A1, &m, term) )
      return false;
    if ( !(PL_is_callable(term)) )
      return PL_error(NULL, 0, NULL, ERR_TYPE, ATOM_callable, A1);

    qlf_page_writer *w = state->page_writer;
    if ( w && !w->disabled )
    { atom_t action = ATOM_eager;
      if ( CTX_ARITY == 2 && !PL_get_atom_ex(A2, &action) )
	return false;
      if ( action == ATOM_reset )
      { closePredicateWic(state);
	seekBuffer(&w->pages, 0, qlf_page);
      } else if ( action != ATOM_keep )
	w->disabled = action != ATOM_begin || state->currentPred || !isEmptyBuffer(&w->pages);
    }

    if ( !PL_unify_term(qterm,
			PL_FUNCTOR, FUNCTOR_colon2,
			  PL_ATOM, m->name,
			  PL_TERM, term) )
      return false;

    return addDirectiveWic(state, qterm);
  }

  succeed;
}


/** '$import_wic'(+Module, +PredicateIndicator, +Strength)
*/

static
PRED_IMPL("$import_wic", 3, import_wic, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { Module m = NULL;
    functor_t fd;
    atom_t strength;

    if ( !PL_get_module(A1, &m) ||
	 !get_functor(A2, &fd, &m, 0, GF_PROCEDURE) ||
	 !PL_get_atom_ex(A3, &strength) )
      return false;

    return importWic(state, lookupProcedure(fd, m), strength);
  }

  succeed;
}


/** '$qlf_assert_clause'(+ClauseRef, +Class) is det.
*/

static
PRED_IMPL("$qlf_assert_clause", 2, qlf_assert_clause, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
  { Clause clause;
    atom_t sclass;
    int rc;

    if ( ((rc=PL_get_clref(A1, &clause)) != true) ||
	 !PL_get_atom_ex(A2, &sclass) )
    { if ( rc == -1 )
	return PL_existence_error("clause", A1);
      return false;
    }

    openPredicateWic(state, clause->predicate, sclass);
    saveWicClause(state, clause);
  }

  return true;
}


		/********************************
		*     BOOTSTRAP COMPILATION     *
		*********************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
The code below offers a restricted compilation  toplevel  used  for  the
bootstrap  compilation  (-b  option).  It handles most things the Prolog
defined compiler handles as well, except:

  - Be carefull to define  a  predicate  first  before  using  it  as  a
    directive
  - It does not offer `consult', `ensure_loaded' or the  list  notation.
    (there is no way to include other files).
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Check whether clause is  of  the  form   :-  directive.  If  so, put the
directive in directive and succeed. If the   term has no explicit module
tag, add one from the current source-module.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
directiveClause(term_t directive, term_t clause, const char *functor)
{ GET_LD
  atom_t name;
  size_t arity;
  term_t d0 = PL_new_term_ref();
  functor_t f;

  if ( !PL_get_name_arity(clause, &name, &arity) ||
       arity != 1 ||
       !streq(stringAtom(name), functor) )
    return false;

  _PL_get_arg(1, clause, d0);
  if ( PL_get_functor(d0, &f) && f == FUNCTOR_colon2 )
  { PL_put_term(directive, d0);
  } else
  { term_t m;

    if ( !(m = PL_new_term_ref()) )
      return false;
    PL_put_atom(m, LD->modules.source->name);
    return PL_cons_functor(directive, FUNCTOR_colon2, m, d0);
  }

  succeed;
}


typedef enum
{ IF_FALSE,
  IF_TRUE,
  IF_ELSE_FALSE
} iftrue;

#define MAX_IFDEF_NEST 3

typedef struct condc
{ int    depth;
  iftrue ctrue[MAX_IFDEF_NEST];
} condc;

static bool
cond_true(const condc *cond)
{ return cond->ctrue[cond->depth] == IF_TRUE;
}

#define update_conditional_compilation(term, cond) \
  LDFUNC(update_conditional_compilation, term, cond)

static int
update_conditional_compilation(DECL_LD term_t term, condc *cond)
{ if ( !PL_is_functor(term, FUNCTOR_colon2) )
    return false;

  term_t g = PL_new_term_ref();
  _PL_get_arg(2, term, g);
  int rc = false;
  int ctrue = cond_true(cond);
  atom_t a;

  if ( PL_is_functor(g, FUNCTOR_if1) )
  { iftrue new;

    if ( cond->depth+1 >= MAX_IFDEF_NEST )
      fatalError("To deeply nested :- if");

    if ( ctrue )
    { term_t arg = PL_new_term_ref();

      _PL_get_arg(1, g, arg);
      if ( callProlog(MODULE_user, arg, PL_Q_NODEBUG, NULL) )
	new = IF_TRUE;
      else
	new = IF_FALSE;
    } else
      new = IF_ELSE_FALSE;

    cond->ctrue[++cond->depth] = new;
    rc = true;
  } else if ( PL_get_atom(g, &a) )
  { iftrue new;

    if ( a == ATOM_else )
    { switch(cond->ctrue[cond->depth])
      { case IF_TRUE:
	  new = IF_FALSE;
	  break;
	case IF_FALSE:
	  new = IF_TRUE;
	  break;
	default:
	  new = IF_ELSE_FALSE;
      }
      cond->ctrue[cond->depth] = new;
      rc = true;
    } else if ( a == ATOM_endif )
    { if ( cond->depth == 0 )
	fatalError("Too many :- endif\n");
      cond->depth--;
      rc = true;
    }
  }

  PL_reset_term_refs(g);

  return rc;
}

/*  Compile an entire file into intermediate code.

 ** Thu Apr 28 13:44:43 1988  jan@swivax.UUCP (Jan Wielemaker)  */

static bool
compileFile(wic_state *state, const char *file)
{ GET_LD
  char tmp[PATH_MAX];
  char *path;
  term_t f = PL_new_term_ref();
  SourceFile sf;
  atom_t nf;
  condc cond = {.depth = 0, .ctrue[0] = IF_TRUE};

  DEBUG(MSG_QLF_BOOT, Sdprintf("Boot compilation of %s\n", file));
  if ( !(path = AbsoluteFile(file, tmp, sizeof(tmp))) )
    return false;
  DEBUG(MSG_QLF_PATH, Sdprintf("Expanded to %s\n", path));

  if ( PL_unify_chars(f, PL_ATOM|REP_MB, (size_t)-1, path) )
    PL_get_atom(f, &nf);
  else
    fatalError("Could not unify path");
  DEBUG(MSG_QLF_BOOT, Sdprintf("Opening\n"));
  if ( !pl_see(f) )
  { Sdprintf("Failed to open %s\n", path);
    return false;
  }
  DEBUG(MSG_QLF_BOOT, Sdprintf("pl_start_consult()\n"));
  sf = lookupSourceFile(nf, true);
  startConsult(sf);
  if ( !LastModifiedFile(path, &sf->mtime) )
    Sdprintf("Failed to get time from %s\n", path);
  qlfStartFile(state, sf);

  for(;;)
  { fid_t	 cid = PL_open_foreign_frame();
    term_t         t = PL_new_term_ref();
    term_t directive = PL_new_term_ref();
    atom_t eof;

    DEBUG(2, Sdprintf("pl_read_clause() -> "));
    PL_put_variable(t);
    if ( !read_clause(Scurin, t, 0) ) /* syntax error */
    { Sdprintf("%s:%d: Syntax error\n",
	       PL_atom_chars(source_file_name),
	       source_line_no);
      continue;
    }
    if ( PL_get_atom(t, &eof) && eof == ATOM_end_of_file )
      break;

    DEBUG(MSG_QLF_BOOT_READ,
	  Sdprintf(""); /* To output line header */
	  PL_write_term(Serror, t, 1200, PL_WRT_NUMBERVARS);
	  Sdprintf("\n"));

    if ( directiveClause(directive, t, ":-") )
    { DEBUG(MSG_QLF_DIRECTIVE,
	    Sdprintf(":- ");
	    PL_write_term(Serror, directive, 1200, 0);
	    Sdprintf(".\n") );
      if ( !update_conditional_compilation(directive, &cond) )
      { if ( cond_true(&cond) )
	{ addDirectiveWic(state, directive);
	  if ( !callProlog(MODULE_user, directive, PL_Q_NODEBUG, NULL) )
	    Sdprintf("%s:%d: directive failed\n",
		     PL_atom_chars(source_file_name),
		     source_line_no);
	}
      }
    } else if ( cond_true(&cond) )
    { if ( directiveClause(directive, t, "$:-") )
      { DEBUG(MSG_QLF_DIRECTIVE,
	      Sdprintf("$:- ");
	      PL_write_term(Serror, directive, 1200, 0);
	      Sdprintf(".\n"));
	callProlog(MODULE_user, directive, PL_Q_NODEBUG, NULL);
      } else
	addClauseWic(state, t, nf);
    }

    PL_discard_foreign_frame(cid);
  }

  qlfEndPart(state);
  pl_seen();

  succeed;
}


bool
compileFileList(IOSTREAM *fd, int argc, char **argv)
{ GET_LD
  wic_state *state = allocHeapOrHalt(sizeof(*state));
  predicate_t pred;
  int rc;
  access_level_t alevel;

  memset(state, 0, sizeof(*state));
  state->wicFd = fd;

  if ( !writeWicHeader(state) )
    return false;

  alevel = setAccessLevel(ACCESS_LEVEL_SYSTEM);
  PL_set_prolog_flag("autoload", PL_BOOL, false);

  LD->qlf.write_state = state; /* make Prolog compilation go into state */
  for(;argc > 0; argc--, argv++)
  { if ( streq(argv[0], "-c" ) )
      break;
    if ( !compileFile(state, argv[0]) )
      return false;
  }

  PL_set_prolog_flag("autoload", PL_BOOL, true);
  setAccessLevel(alevel);

  pred = PL_predicate("$load_additional_boot_files", 0, "user");
  rc = PL_call_predicate(MODULE_user, true, pred, 0);
  if ( rc )
    rc = writeWicTrailer(state);

  LD->qlf.write_state = NULL;
  freeWriteState(state);

  return rc;
}


		 /*******************************
		 *	     CLEANUP		*
		 *******************************/

void
qlfCleanup(void)
{ GET_LD
  wic_state *state;
  char *buf;

  while ( (state=LD->qlf.write_state) )
  { if ( state->mkWicFile )
    { if ( !printMessage(ATOM_warning,
			 PL_FUNCTOR_CHARS, "qlf", 1,
			   PL_FUNCTOR_CHARS, "removed_after_error", 1,
			     PL_CHARS, state->mkWicFile) )
	PL_clear_exception();
      RemoveFile(state->mkWicFile);
      remove_string(state->mkWicFile);
      state->mkWicFile = NULL;
    }

    LD->qlf.write_state = state->parent;
    freeWriteState(state);
  }

  if ( (buf=LD->qlf.getstr_buffer) )
  { LD->qlf.getstr_buffer = NULL;
    LD->qlf.getstr_buffer_size = 0;
    free(buf);
  }
}


		 /*******************************
		 *          PUBLIC API          *
		 *******************************/


int
PL_qlf_put_int64(int64_t i, IOSTREAM *s)
{ qlfPutInt64(i, s);
  return !Sferror(s);
}

int
PL_qlf_put_int32(int32_t i, IOSTREAM *s)
{ qlfPutInt32(i, s);
  return !Sferror(s);
}

int
PL_qlf_put_uint32(uint32_t i, IOSTREAM *s)
{ qlfPutUInt32(i, s);
  return !Sferror(s);
}

int
PL_qlf_put_double(double f, IOSTREAM *s)
{ qlfPutDouble(f, s);
  return !Sferror(s);
}


int
PL_qlf_put_atom(atom_t a, IOSTREAM *s)
{ GET_LD

  if ( !LD->qlf.write_state || s != LD->qlf.write_state->wicFd )
  { fatalError("PL_qlf_put_atom() can only be used "
	       "from a blob save function");
    return false;
  }

  putAtom(LD->qlf.write_state, a);
  return true;
}


int
PL_qlf_get_atom(IOSTREAM *s, atom_t *a)
{ GET_LD
  word w;

  if ( !LD->qlf.read_state || s != LD->qlf.read_state->wicFd )
  { fatalError("PL_qlf_get_atom() can only be used "
	       "from a blob load function (at index %" PRId64 ")", Stell64(s));
    return false;
  }

  w = loadXR(LD->qlf.read_state, XR_ATOM);
  if ( !isAtom(w) )
    return qlfError(LD->qlf.read_state, "Expected atom in QLF blob");

  *a = word2atom(w);
  return true;
}


int
PL_qlf_get_int64(IOSTREAM *s, int64_t *ip)
{ *ip = qlfGetInt64(s);
  return !Sferror(s);
}

int
PL_qlf_get_int32(IOSTREAM *s, int32_t *ip)
{ *ip = qlfGetInt32(s);
  return !Sferror(s);
}

int
PL_qlf_get_uint32(IOSTREAM *s, uint32_t *ip)
{ *ip = qlfGetUInt32(s);
  return !Sferror(s);
}

int
PL_qlf_get_double(IOSTREAM *s, double *fp)
{ *fp = qlfGetDouble(s);
  return !Sferror(s);
}


		 /*******************************
		 *      PUBLISH PREDICATES	*
		 *******************************/

BeginPredDefs(wic)
  PRED_DEF("$qlf_versions",	    6, qlf_versions,	     0)
  PRED_DEF("$qlf_is_compatible",    1, qlf_is_compatible,    0)
  PRED_DEF("$qlf_sources",	    2, qlf_sources,	     0)
  PRED_DEF("$file_hash",	    2, file_hash,	     0)
  PRED_DEF("$qlf_module",	    2, qlf_module,	     0)
  PRED_SHARE("$qlf_load",	    2, qlf_load,	     PL_FA_TRANSPARENT)
  PRED_SHARE("$qlf_mount",	    4, qlf_load,	     PL_FA_TRANSPARENT)
  PRED_DEF("$qlf_file_limit",	    1, qlf_file_limit,	     0)
  PRED_DEF("$qlf_load_page",	    4, qlf_load_page,	     0)
  PRED_DEF("$qlf_page_candidates",   3, qlf_page_candidates, 0)
  PRED_DEF("$qlf_write_directory",   1, qlf_write_directory, 0)
  PRED_DEF("$qlf_directory",         2, qlf_directory,       0)
  PRED_DEF("$qlf_commit_ranges",     3, qlf_commit_ranges,   0)
  PRED_SHARE("$add_directive_wic",   1, add_directive_wic,   PL_FA_TRANSPARENT)
  PRED_SHARE("$add_directive_wic",   2, add_directive_wic,   PL_FA_TRANSPARENT)
  PRED_DEF("$qlf_start_module",	    1, qlf_start_module,     0)
  PRED_DEF("$qlf_start_sub_module", 1, qlf_start_sub_module, 0)
  PRED_DEF("$qlf_start_file",	    1, qlf_start_file,	     0)
  PRED_DEF("$qlf_current_source",   1, qlf_current_source,   0)
  PRED_DEF("$qlf_include",          5, qlf_include,          0)
  PRED_DEF("$qlf_dependency",       1, $qlf_dependency,      0)
  PRED_DEF("$qlf_end_part",	    0, qlf_end_part,	     0)
  PRED_SHARE("$qlf_open",	    1, qlf_open,	     0)
  PRED_SHARE("$qlf_open",	    2, qlf_open,	     0)
  PRED_DEF("$qlf_close",	    0, qlf_close,	     0)
  PRED_DEF("$qlf_assert_clause",    2, qlf_assert_clause,    0)
  PRED_DEF("$open_wic",		    2, open_wic,	     0)
  PRED_DEF("$close_wic",	    0, close_wic,	     0)
  PRED_DEF("$map_id",               2, map_id,		     0)
  PRED_DEF("$unmap_id",             1, unmap_id,             0)
  PRED_DEF("$import_wic",	    3, import_wic,	     0)
EndPredDefs
