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
#include <zlib.h>
#include "pl-qlf.h"
#include "pl-facts.h"
#include "pl-comp.h"
#include "pl-arith.h"
#include "os/pl-utf8.h"
#include "pl-dbref.h"
#include "pl-dict.h"
#include "pl-funct.h"
#include "pl-proc.h"
#include "pl-supervisor.h"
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
/* Windows cannot replace a mapped file */
#if defined(HAVE_MMAP) && !defined(__WINDOWS__) && !defined(__EMSCRIPTEN__)
#define O_QLF_MAP 1
#include <sys/mman.h>
#include <sys/stat.h>
#endif

#define Qgetc(s) Snpgetc(s)		/* we read from memory */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
SWI-Prolog can compile Prolog source files into intermediate code files,
which can be loaded very fast.  The same format is used for .qlf files,
which result from compiling a file, and for the Prolog part of a saved
state, including the boot file.

IF YOU CHANGE ANYTHING TO THIS FILE, SO THAT OLD WIC-FILES CAN NO LONGER
BE READ, PLEASE DO NOT FORGET TO INCREMENT THE VERSION NUMBER!

See doc/lazy-qlf.md for the design.  A file consists of a header followed
by four sections.  The sections are collected in memory while writing.
For reading, we read the sections we need into memory and close the file.
Each section is accessed as a stream over this memory.  Large .qlf files
are mapped if the system supports this.  See mapLoadFile().

<qlf-file>	::=	<magic>				% also of states
			<version-number>
			<vm signature>
			<path>				% <string>: .qlf file
							% or home (state)
			{<size> <stored> <checksum>}	% for each section
			<checksum>			% of the above line
			<sources> <symbols> <statements> <blocks>
			{<padding> <block>}

These up to <path> never change, such that we can always tell the version.
Sizes and checksums are 8 bytes, little endian.  A section or block whose
<stored> size is smaller than its <size> is compressed (zlib).  This is
used for states.  The checksum is over the data as stored.  The <padding>
aligns large blocks to 64 bytes in a .qlf file, such that a fact table can
be used from a mapped file.

----------------------------------------------------------------
<sources>	::=	{<source>}
<source>	::=	'F' <file> <hash> <time> <system>
							% loaded file
		      | 'L' <file> <hash>		% included file
			    <file/owner> <file/parent> <line> <time>
		      | 'D' <file> <hash>		% dependency
<file>		::=	<string>			% UTF-8
<hash>		::=	<num>				% content of <file>
<system>	::=	's' | 'S'			% system source file
		      | 'u' | 'U'			% user source file
----------------------------------------------------------------
<symbols>	::=	<count>
			{<size>}			% for each symbol
			{<symbol>}
<symbol>	::=	XR_ATOM      <chars>
		      | XR_BLOB	     <ref/type> <private>
		      | XR_BLOB_TYPE <chars>
		      | XR_NIL				% []
		      | XR_CONS				% functor of [_|_]
		      | XR_FUNCTOR   <ref/name> <num>
		      | XR_PRED	     <ref/functor> <ref/module>
		      | XR_MODULE    <ref/name>
		      | XR_FILE	     <system> <ref/name> <time>

A symbol only refers to symbols with a lower number.  Symbols are created
when they are first used.

<ref>		::=	<num>				% symbol number, 0: NULL
----------------------------------------------------------------
<statements>	::=	{<statement>}			% saved state
		      | {<include>} 'Q' <part>		% .qlf file
<statement>	::=	'P' <body>			% predicate
		      |	'O' <ref/modulename> <body>	% pred out of module
		      | 'D' <lineno> <term>		% directive
		      | 'I' <ref/procedure> <flags>	% import predicate
		      | <include>			% record included file
		      | 'Q' <part>			% load a file
		      | 'M' <ref/modulename>		% load-in-module
			    {<statement>}
			    'X'
<include>	::=	'L' <offset in sources>
<part>		::=	'M' <ref/modulename>		% module file
			    'F' <offset in sources> <line>
			    <properties> {<statement>} 'X'
		      | 'M' <ref/modulename> '-'	% no source
			    <properties> {<statement>} 'X'
		      | 'F' <offset in sources>		% not a module
			    {<statement>} 'X'
<properties>	::=	'C' <ref/class>
			{'S' <ref/supername>}
			{'E' <ref/functor>}		% export
			'X'
<body>		::=	<ref/functor>
			<flags>				% bitwise or of PRED_*
			<# clauses>
			[<ref/owner> <ref/source>]	% if # clauses > 0
			<block> <offset in block> <size>
<term>		::=	<num>				% # variables in term
			<value>
<value>		::=	XV_NIL				% []
		      | XV_CONS				% functor of [_|_]
		      | XV_INT <num>
		      | XV_FLOAT <double>
		      | XV_STRING <string>
		      | XV_STRING_UTF8 <utf-8 string>
		      | XV_VAR <num>			% terms only
		      | XV_TERM <ref/functor> {<value>}	% terms only
		      | XV_SYMBOL+<ref>
----------------------------------------------------------------
<blocks>	::=	{<size> <stored> <checksum> <# bodies> <# padding>}
<block>		::=	{<clauses> | <fact table>}	% for each body
<fact table>	::=	see pl-facts.c			% PRED_FACTS
<clauses>	::=	{<clause>}
<clause>	::=	[0 <ref/owner> <ref/source>]	% if changed
			<line>				% > 0, see below
			<# prolog vars> <# vars>
			<flags> [<shared base>]
			<codes>
<codes>		::=	{<code>}

The clauses of a predicate (body) are stored in blocks of about
QLF_BLOCK_SIZE bytes.  A larger body has its own block.  A block is
verified, decompressed and discarded as a unit.  This avoids decompressing
blocks we do not need and keeping the data of a predicate with many
clauses in memory because some other predicate is never called.

The <line> is one more than the zigzag encoded difference to the line of
the previous clause in the body.
----------------------------------------------------------------
<string>	::=	<length> <chars>
<time>		::=	<double>			% 8 bytes

Integers are stored in  a  packed  format   to  reduce  the  size of the
intermediate code file as  99%  of  them   is  normally  small,  but  in
principle not limited (virtual  machine   codes,  arities,  table sizes,
etc). We use the "zigzag" encoding to   deal  with negative integers and
write the positive value in chunks  of   7  bits, least significant bits
first. The last byte has its 0x80 mask set.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define XR_ATOM		1		/* atom */
#define XR_FUNCTOR	2		/* functor */
#define XR_PRED		3		/* procedure */
#define XR_FILE		4		/* source file */
#define XR_MODULE	5		/* a module */
#define XR_BLOB		6		/* a typed atom (blob) */
#define XR_BLOB_TYPE	7		/* name of atom-type declaration */
#define XR_NIL		8		/* [] */
#define XR_CONS		9		/* functor of [_|_] */

#define XV_NULL		0		/* not used */
#define XV_NIL		1		/* [] */
#define XV_CONS		2		/* functor of [_|_] */
#define XV_INT		3		/* int */
#define XV_FLOAT	4		/* float */
#define XV_STRING	5		/* string */
#define XV_STRING_UTF8	6		/* Wide character string */
#define XV_VAR		7		/* variable */
#define XV_TERM		8		/* compound */
#define XV_SYMBOL	15		/* symbol 1 is 16, etc. */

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
#define PRED_MULTI_OWNER   0x40		/* Clauses are owned by several files */
#define PRED_BLOBS	   0x80		/* Has blobs for which loading may fail */
#define PRED_FACTS	   0x100	/* Body is a fact table (pl-facts.c) */

#define QLF_BLOCK_SIZE	   (16*1024)	/* Size for starting a new block */

#define CLAUSE_UNIT_CLAUSE 0x01
#define CLAUSE_SSU_COMMIT  0x02
#define CLAUSE_SSU_CHOICE  0x04
#define CLAUSE_HEAD_TERMS  0x08
#define CLAUSE_SHARED_SLOTS 0x10		/* followed by shared_base */
#define CLAUSE_ARGS_REUSED 0xffff0000	/* as CL_ARGS_REUSED */

static char saveMagic[] = "SWI-Prolog state (www.swi-prolog.org)\n";
static char qlfMagic[]  = "SWI-Prolog .qlf file\n";

/* Sections, in the order in which they are in the file */

typedef enum
{ QS_SOURCES = 0,
  QS_SYMBOLS,
  QS_STATEMENTS,
  QS_BLOCKS
} qlf_section_id;

#define QS_COUNT (QS_BLOCKS+1)

/* A mapped file.  Used by the wic_state and the fact tables. */

typedef struct qlf_map
{ char	      *start;
  size_t       size;
  unsigned int references;
} qlf_map;

typedef struct qlf_section
{ IOSTREAM *fd;			/* write to data or read from data */
  char	   *data;		/* content */
  size_t    size;		/* size of the content */
  bool	    mapped;		/* data is in the mapped file */
  IOSTREAM  input;		/* Used for `fd` when reading */
} qlf_section;

#define QLF_DESC_SIZE	(3*8)			/* see describeData() */
#define QLF_BLOCK_DESC_SIZE (QLF_DESC_SIZE+2*8)
#define QLF_ALIGN	64		/* alignment of large blocks */
#define QLF_HEADER_SIZE (QS_COUNT*QLF_DESC_SIZE+8)

typedef struct qlf_data			/* Possibly compressed data */
{ char	   *data;
  size_t    size;		/* size of the content */
  size_t    stored;		/* size of `data` */
  uint64_t  checksum;		/* of `data` */
  bool	    mapped;		/* data is in the mapped file */
  bool	    verified;		/* checksum is verified */
} qlf_data;

typedef struct qlf_block		/* A block holding bodies */
{ qlf_data  content;
  uint64_t  bodies;		/* number of (not yet loaded) bodies */
  uint32_t  padding;		/* writing: bytes before the block */
} qlf_block;

typedef struct xr_table			/* Symbols while reading */
{ uint32_t	count;			/* number of symbols */
  uint32_t	max;			/* highest we may access */
  word	       *values;			/* resolved symbols */
  uint32_t     *offsets;		/* location of the definition */
} xr_table;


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

typedef struct wic_state
{ char *wicFile;			/* name of output file */
  char *mkWicFile;			/* Wic file under construction */
  IOSTREAM *file;			/* the file we read or write */
  IOSTREAM *wicFd;			/* where we currently read or write */
  qlf_section section[QS_COUNT];	/* sections of the file */
  qlf_section bodies;			/* access to the bodies */
  tmp_buffer blocks;			/* blocks with bodies (qlf_block) */
  qlf_map *map;				/* mapped file we read */
  IOSTREAM map_stream;			/* `file` if we use map */
  qlf_verify_mode verify;		/* when to verify blocks */
  size_t block_start;			/* writing: start of the last block */
  bool compress;			/* writing: compress the data */

  struct				/* predicate we are writing */
  { Definition	def;			/* the predicate */
    uint32_t	module;			/* symbol if not in current module */
    uint32_t	functor;		/* symbol */
    unsigned	flags;			/* PRED_* */
    uint32_t	clauses;		/* # clauses written */
    int64_t	offset;			/* start in state->bodies */
    uint32_t	first_owner;		/* `owner` of first clause */
    uint32_t	first_source;		/* `source` of first clause */
    uint32_t	owner;			/* current owner file */
    uint32_t	source;			/* current source file */
    int64_t	line;			/* current line */
    FactBuilder facts;			/* the clauses written are in here */
    unsigned int owner_no;		/* owner of the facts */
    unsigned int source_no;		/* source of the facts */
  } pred;

  SourceFile currentSource;		/* current source file */
  qlf_part_module *part_module;		/* see openPredicateWic() */

  Table idMap;				/* mapped identifiers */
  TableWW savedXRTable;			/* saved XR entries */
  tmp_buffer savedXROffsets;		/* offsets of the symbols */

  int        saved_version;		/* Version saved */
  int	     obfuscate;			/* Obfuscate source */
  int	     load_nesting;		/* Nesting level of loadPart() */
  qlf_state *load_state;		/* current load-state */

  xr_table XR;				/* external references */
  bool read_error;			/* distinguish a failed read from a null XR */

  struct wic_state *parent;		/* parent state */

  unsigned int references;		/* 1 + # pending bodies */
  bool detached;			/* only used for pending bodies */
  tmp_buffer volatile_ids;		/* see resetVolatileSymbols() */
#ifdef O_PLMT
  recursiveMutex lock;			/* Guards reading pending bodies */
#endif
} wic_state;

/* Clauses of a predicate that are not yet loaded */

typedef struct qlf_body
{ wic_state *state;			/* file (counted reference) */
  SourceFile owner;			/* owner of the first clause */
  SourceFile source;			/* source of the first clause */
  uint64_t   block;			/* index of the block */
  uint64_t   offset;			/* location in the block */
  uint64_t   size;
  uint32_t   count;			/* number of clauses */
  bool	     is_facts;			/* PRED_FACTS */
  FactTable  facts;			/* opened table */
  gen_t	     generation;		/* generation at which we attached */
} qlf_body;

#if USE_LD_MACROS
#define	loadPredicate(state, skip)	LDFUNC(loadPredicate, state, skip)
#define	loadImport(state, skip)		LDFUNC(loadImport, state, skip)
#define	loadSymbol(state, id)		LDFUNC(loadSymbol, state, id)
#define	resolveSymbol(state, id)	LDFUNC(resolveSymbol, state, id)
#define	loadValue(state, c)		LDFUNC(loadValue, state, c)
#define	loadStatement(state, c, skip)	LDFUNC(loadStatement, state, c, skip)
#define	loadPart(state, module, skip)	LDFUNC(loadPart, state, module, skip)
#define	loadInModule(state, skip)	LDFUNC(loadInModule, state, skip)
#define loadInclude(state, skip)	LDFUNC(loadInclude, state, skip)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

static bool	loadWicFd(wic_state *state);
static wic_state *newLoadState(IOSTREAM *fd);
static void	releaseLoadState(wic_state *state);
static bool	detachLoadState(wic_state *state);
static void	resetVolatileSymbols(wic_state *state);
static void	lockLoadState(wic_state *state);
static void	unlockLoadState(wic_state *state);
static bool	loadPredicate(wic_state *state, int skip);
static bool	loadImport(wic_state *state, int skip);
static void	saveWicClause(wic_state *state, Clause cl);
static void	writeWicClause(wic_state *state, Clause cl);
static void	closePredicateWic(wic_state *state);
static word	resolveSymbol(wic_state *state, uint32_t id);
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
static unsigned int qlfGetUInt32(IOSTREAM *fd);

#undef LDFUNC_DECLARATIONS

/* Convert CA1_VAR arguments to VM independent and back
*/
#define VAR_OFFSET(i) ((intptr_t)((i) - (ARGOFFSET / (intptr_t) sizeof(word))))
#define OFFSET_VAR(i) ((intptr_t)((i) + (ARGOFFSET / (intptr_t) sizeof(word))))

#undef LD
#define LD LOCAL_LD


		 /*******************************
		 *	   SYMBOL TABLE		*
		 *******************************/

static inline uint32_t
get_le32(const char *data)
{ const unsigned char *s = (const unsigned char*)data;

  return ((uint32_t)s[0]     | (uint32_t)s[1]<<8 |
	  (uint32_t)s[2]<<16 | (uint32_t)s[3]<<24);
}

static inline uint64_t
get_le64(const char *data)
{ return (uint64_t)get_le32(data) | (uint64_t)get_le32(data+4)<<32;
}

/* Symbols are numbered from 1.  The section starts with the number of
   symbols, followed by the size of each of them.  We turn the sizes into
   offsets in the section, where offsets[count+1] is the end of the last
   symbol. */

static bool
openSymbols(wic_state *state)
{ qlf_section *sec = &state->section[QS_SYMBOLS];
  IOSTREAM *fd = sec->fd;
  uint32_t count = qlfGetUInt32(fd);

  if ( Sferror(fd) || count > sec->size || sec->size > UINT32_MAX )
    return qlfError(state, "Invalid QLF symbol table");
  if ( !(state->XR.values  = calloc((size_t)count+1, sizeof(word))) ||
       !(state->XR.offsets = malloc(((size_t)count+2)*sizeof(uint32_t))) )
    return PL_no_memory();

  uint32_t *offsets = state->XR.offsets;
  uint64_t end = 0;
  for(uint32_t id=1; id<=count; id++)
  { offsets[id] = (uint32_t)end;
    end += qlfGetUInt32(fd);
  }
  size_t start = fd->bufp - sec->data;
  if ( Sferror(fd) || end != sec->size-start )
    return qlfError(state, "Invalid QLF symbol table");
  for(uint32_t id=1; id<=count; id++)
    offsets[id] += (uint32_t)start;
  offsets[count+1] = (uint32_t)sec->size;

  state->XR.count = count;
  state->XR.max   = count;

  return true;
}

static void
closeSymbols(wic_state *state)
{ if ( state->XR.values )
  { for(size_t id=1; id <= state->XR.count; id++)
    { word w = state->XR.values[id];

      if ( isAtom(w) )
	PL_unregister_atom(word2atom(w));
    }
    free(state->XR.values);
    state->XR.values = NULL;
  }
  free(state->XR.offsets);
  state->XR.offsets = NULL;
}


		 /*******************************
		 *	     SECTIONS		*
		 *******************************/

/* Checksum for the sections.  Changing any 8 byte block always changes
   the result as each step is a bijection. */

static uint64_t
qlfChecksum(const char *data, size_t size)
{ const uint64_t m = 0x9e3779b97f4a7c15;
  uint64_t h = (uint64_t)size*m;

  for(; size >= 8; data += 8, size -= 8)
  { h = (h^get_le64(data))*m;
    h ^= h>>32;
  }
  if ( size )
  { char last[8] = {0};

    memcpy(last, data, size);
    h = (h^get_le64(last))*m;
    h ^= h>>32;
  }

  return h;
}


static void
setInput(IOSTREAM *fd, char *data, size_t size)
{ if ( unlikely(ison(fd, SIO_FEOF|SIO_FERR)) )
    Sclearerr(fd);
  fd->buffer = fd->unbuffer = fd->bufp = data;
  fd->limitp = fd->bufp+size;
}

/* Read from `size` bytes at `offset` in a section. */

static bool
seekSection(wic_state *state, qlf_section_id id, uint64_t offset, uint64_t size)
{ qlf_section *sec = &state->section[id];
  IOSTREAM *fd = sec->fd;

  if ( !fd || offset > sec->size || size > sec->size-offset )
    return qlfError(state, "Invalid offset in QLF section %d", (int)id);

  setInput(fd, sec->data+offset, (size_t)size);

  return true;
}

static void
freeData(qlf_data *d)
{ if ( !d->mapped )
    free(d->data);
  d->data = NULL;
}

/* Verify the data if this is not yet done. */

static bool
verifyData(wic_state *state, qlf_data *d)
{ if ( !d->verified )
  { if ( qlfChecksum(d->data, d->stored) != d->checksum )
      return qlfError(state, "Invalid checksum in QLF file");
    d->verified = true;
  }

  return true;
}

/* Decompress data if needed */

static bool
inflateData(wic_state *state, qlf_data *d)
{ if ( d->stored < d->size )
  { uLongf len = (uLongf)d->size;
    char *data;

    if ( !(data = malloc(d->size)) )
    { state->read_error = true;
      return PL_no_memory();
    }
    if ( uncompress((Bytef*)data, &len,
		    (const Bytef*)d->data, (uLong)d->stored) != Z_OK ||
	 len != d->size )
    { free(data);
      return qlfError(state, "Invalid compressed data in QLF file");
    }
    freeData(d);
    d->data = data;
    d->stored = d->size;
    d->mapped = false;
  }

  return true;
}

/* Make reader->wicFd read the body of a predicate.  The caller must restore
   reader->wicFd.  `reader` is `state` or a reader for it.  See openReader().
   As the block has our body, it remains after unlocking. */

static bool
openBody(wic_state *state, wic_state *reader, const qlf_body *body)
{ uint64_t block = body->block;
  bool rc;

  lockLoadState(state);
  if ( block >= entriesBuffer(&state->blocks, qlf_block) )
  { rc = qlfError(reader, "Invalid block for QLF body");
  } else
  { qlf_data *d = &fetchBuffer(&state->blocks, block, qlf_block).content;

    if ( !d->data || body->offset > d->size ||
	 body->size > d->size-body->offset )
    { rc = qlfError(reader, "Invalid offset for QLF body");
    } else if ( (rc = verifyData(reader, d) && inflateData(reader, d)) )
    { setInput(reader->bodies.fd, d->data+body->offset, (size_t)body->size);
      reader->wicFd = reader->bodies.fd;
    }
  }
  unlockLoadState(state);

  return rc;
}

/* The clauses of a body have been loaded */

static void
discardBody(wic_state *state, uint64_t block)
{ lockLoadState(state);
  qlf_block *b = &fetchBuffer(&state->blocks, block, qlf_block);

  if ( b->bodies > 0 && --b->bodies == 0 )
    freeData(&b->content);
  unlockLoadState(state);
}

static inline bool
atEndOfSection(const IOSTREAM *fd)
{ return fd->bufp >= fd->limitp;
}

/* Current read location relative to the start of the section or body.  Only
   used for messages. */

static int64_t
qlfOffset(const wic_state *state)
{ return state->wicFd && state->wicFd != state->file
		? state->wicFd->bufp - state->wicFd->buffer
		: -1;
}


/* Read the data described by `desc`.  See describeData().  This does not
   verify the data.  If the file is mapped, the data is in the map. */

static bool
readData(wic_state *state, const char *desc, qlf_data *d)
{ uint64_t size   = get_le64(desc);
  uint64_t stored = get_le64(desc+8);

  if ( stored > size )
    return qlfError(state, "Invalid size in QLF file");
  if ( size >= SIZE_MAX )
    return PL_no_memory();
  d->size     = (size_t)size;
  d->stored   = (size_t)stored;
  d->checksum = get_le64(desc+16);
  d->verified = state->verify == QLF_VERIFY_NEVER;
  if ( state->map )
  { IOSTREAM *fd = state->file;

    if ( d->stored > (size_t)(fd->limitp-fd->bufp) )
      return qlfError(state, "Truncated QLF file");
    d->data   = fd->bufp;
    d->mapped = true;
    fd->bufp += d->stored;
  } else
  { if ( !(d->data = malloc(d->stored+1)) )
    { state->read_error = true;
      return PL_no_memory();
    }
    if ( Sfread(d->data, 1, d->stored, state->file) != d->stored )
    { freeData(d);
      return qlfError(state, "Truncated QLF file");
    }
  }

  return true;
}

static bool
skipPadding(wic_state *state, uint64_t padding)
{ char buf[QLF_ALIGN];

  if ( padding >= QLF_ALIGN ||
       Sfread(buf, 1, (size_t)padding, state->file) != padding )
    return qlfError(state, "Invalid padding in QLF file");

  return true;
}

static bool
readBlocks(wic_state *state)
{ qlf_section *sec = &state->section[QS_BLOCKS];

  if ( sec->size%QLF_BLOCK_DESC_SIZE != 0 )
    return qlfError(state, "Invalid QLF section for blocks");
  for(size_t i=0; i<sec->size; i += QLF_BLOCK_DESC_SIZE)
  { const char *desc = &sec->data[i];
    qlf_block block = {0};

    if ( !skipPadding(state, get_le64(desc+QLF_DESC_SIZE+8)) ||
	 !readData(state, desc, &block.content) )
      return false;
    block.bodies = get_le64(desc+QLF_DESC_SIZE);
    if ( (!state->map || state->verify == QLF_VERIFY_LOAD) &&
	 !verifyData(state, &block.content) )
    { freeData(&block.content);
      return false;
    }
    addBuffer(&state->blocks, block, qlf_block);
  }
  state->bodies.fd = Sopen_string(&state->bodies.input, "", 0, "r");

  return true;
}

/* Read the section table and all sections up to and including `last`.
   The header before the section table is already processed. */

static bool
readSections(wic_state *state, qlf_section_id last)
{ char header[QLF_HEADER_SIZE];
  const size_t table = QS_COUNT*QLF_DESC_SIZE;

  if ( Sfread(header, 1, sizeof(header), state->file) != sizeof(header) ||
       get_le64(&header[table]) != qlfChecksum(header, table) )
    return qlfError(state, "Invalid QLF header");

  for(int i=0; i<=(int)last; i++)
  { qlf_section *sec = &state->section[i];
    qlf_data d = {0};
    bool rc = readData(state, &header[i*QLF_DESC_SIZE], &d);

    d.verified = false;			/* always verify */
    rc = rc && verifyData(state, &d) && inflateData(state, &d);

    sec->data   = d.data;		/* see closeSections() */
    sec->mapped = d.mapped;
    if ( !rc )
      return false;
    sec->size = d.size;
    sec->fd = Sopen_string(&sec->input, sec->data, sec->size, "r");
  }
  if ( last >= QS_BLOCKS && !readBlocks(state) )
    return false;

  if ( last >= QS_SYMBOLS && !openSymbols(state) )
    return false;
  if ( last >= QS_STATEMENTS )
    state->wicFd = state->section[QS_STATEMENTS].fd;

  return true;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Mapped files.  Mapping makes loading independent from the size of the fact
tables and shares their data between processes.  It is only used for files
of at least GD->qlf.map_threshold bytes, as reading a small file is faster.
The sections are verified while loading and the blocks on first use.

Replacing the file is safe because the map refers to the old file.  This is
what qcompile/1 does.  If the file is overwritten or truncated we get wrong
data or the process crashes.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static void
releaseMap(void *ptr)
{ qlf_map *map = ptr;

  if ( ATOMIC_DEC(&map->references) == 0 )
  {
#ifdef O_QLF_MAP
    munmap(map->start, map->size);
#endif
    free(map);
  }
}

/* Called before reading.  If we can map the file, replace state->file by a
   stream on the mapped memory.  Otherwise do nothing. */

static void
mapLoadFile(wic_state *state)
{
#ifdef O_QLF_MAP
  int fno = Sfileno(state->file);
  struct stat buf;
  char *start;
  qlf_map *map;

  if ( fno >= 0 && fstat(fno, &buf) == 0 && S_ISREG(buf.st_mode) &&
       buf.st_size > 0 && (uint64_t)buf.st_size < SIZE_MAX &&
       (size_t)buf.st_size >= GD->qlf.map_threshold &&
       lseek(fno, 0, SEEK_CUR) == 0 &&	/* nothing read */
       (map=malloc(sizeof(*map))) )
  { start = mmap(NULL, (size_t)buf.st_size, PROT_READ, MAP_SHARED, fno, 0);
    if ( start == MAP_FAILED )
    { free(map);
      return;
    }
    map->start	    = start;
    map->size	    = (size_t)buf.st_size;
    map->references = 1;
    state->map	    = map;
    state->file	    = Sopen_string(&state->map_stream, start, map->size, "r");
    state->wicFd    = state->file;
  }
#endif
}


static void
closeSection(qlf_section *sec)
{ if ( sec->fd )
  { Sclearerr(sec->fd);
    sec->fd = NULL;
  }
  if ( !sec->mapped )
    free(sec->data);
  sec->data = NULL;
  sec->size = 0;
}

static void
closeSections(wic_state *state)
{ size_t count = entriesBuffer(&state->blocks, qlf_block);

  closeSymbols(state);
  for(int i=0; i<QS_COUNT; i++)
    closeSection(&state->section[i]);
  closeSection(&state->bodies);
  for(size_t i=0; i<count; i++)
    freeData(&fetchBuffer(&state->blocks, i, qlf_block).content);
  emptyBuffer(&state->blocks, 0);
  state->wicFd = state->file;
}


		 /*******************************
		 *	 PRIMITIVE LOADING	*
		 *******************************/

#define PATH_ISDIR	0x1		/* pushPathTranslation() flags */

#define qlfLoadError(state) qlfError(state, "Invalid QLF record at %" PRId64, \
				    qlfOffset(state))

/* Primitive readers are also used by blob callbacks and the public QLF
   API.  Latch a short read on the stream, preserving any original I/O
   error or exception. Never interpret EOF (-1) as a final packed byte. */
static COLD int
qlfReadError(IOSTREAM *s)
{ if ( !Sferror(s) )
    Sseterr(s, SIO_FERR, "Invalid or truncated QLF data");
  return 0;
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
qlfGetWChars() reads `len` UTF-8 encoded code points, adding them to buf
as wchar_t objects.  If wchar_t is 16 bits,  code points above 0xffff are
added as a surrogate pair and thus `buf` may get more than `len` objects.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
qlfGetWChars(IOSTREAM *fd, size_t len, Buffer buf)
{ IOENC oenc = fd->encoding;
  bool rc = true;

  fd->encoding = ENC_UTF8;
  for(size_t i=0; i<len; i++)
  { int c = Sgetcode(fd);
    wchar_t w[2];

    if ( c < 0 )
    { rc = false;
      break;
    }
    addMultipleBuffer(buf, w, put_wchar(w, c)-w, wchar_t);
  }
  fd->encoding = oenc;

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
qlfGetStringW() reads a string written by PL_qlf_putStringW() into
a buffer of wchar_t objects.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
qlfGetStringW(IOSTREAM *fd, Buffer buf)
{ int64_t len = qlfGetInt64(fd);

  if ( len < 0 || (uint64_t)len > SIZE_MAX/sizeof(wchar_t) ||
       !qlfGetWChars(fd, (size_t)len, buf) )
    qlfReadError(fd);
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


static uint64_t
qlfGetUInt64(IOSTREAM *fd)
{ int c = Qgetc(fd);

  if ( unlikely(c == EOF) )
    return qlfReadError(fd);
  if ( c&0x80 )
  { return c&0x7f;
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
	return v;
      } else
      { uint64_t b = c;
	v |= b<<shift;
	shift += 7;
      }
    }
  }
}


static inline int64_t
qlfGetInt64(IOSTREAM *fd)
{ int64_t v = zigzag_decode(qlfGetUInt64(fd));

  DEBUG(MSG_QLF_INTEGER, Sdprintf("%" PRId64 "\n", v));
  return v;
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


		 /*******************************
		 *	      SYMBOLS		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
loadSymbol() finds a symbol from its number, creating it if this is the
first time we need it.  Returns 0 after raising an exception on errors.

As a symbol may only refer to lower numbers, we temporary lower the
maximum.  This way a corrupt file cannot make this loop.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static inline word
loadSymbol(DECL_LD wic_state *state, uint32_t id)
{ if ( unlikely(!id || id > state->XR.max) )
    return qlfError(state, "Undeclared QLF symbol %u", id);
  word w = state->XR.values[id];
  return likely(w!=0) ? w : resolveSymbol(state, id);
}

/* As loadSymbol(), for symbols that are pointers.  These do not tell what
   they point to, so we verify the type in the file. */

#define loadPointer(state, id, type) LDFUNC(loadPointer, state, id, type)
static inline word
loadPointer(DECL_LD wic_state *state, uint32_t id, int type)
{ word w = loadSymbol(state, id);

  if ( w && state->section[QS_SYMBOLS].data[state->XR.offsets[id]] != type )
    return qlfError(state, "QLF symbol %u has the wrong type", id);

  return w;
}

static atom_t
loadBlob(wic_state *state, PL_blob_t *type, char *data, size_t size)
{ GET_LD
  atom_t a;

  if ( type->load )
  { IOSTREAM s;
    IOSTREAM *fd = state->wicFd;
    wic_state *save = LD->qlf.read_state;

    LD->qlf.read_state = state;
    state->wicFd = Sopen_string(&s, data, size, "r");
    a = (*type->load)(&s);
    if ( a && Sferror(&s) )
    { PL_unregister_atom(a);
      a = 0;
    }
    Sclearerr(&s);
    state->wicFd = fd;
    LD->qlf.read_state = save;
  } else
  { bool new;

    a = lookupBlob(data, size, type, &new);
  }

  return a ? a : (atom_t)qlfError(state, "Cannot load QLF blob");
}

static word
resolveSymbol(DECL_LD wic_state *state, uint32_t id)
{ IOSTREAM *fd = state->section[QS_SYMBOLS].fd;
  size_t start = state->XR.offsets[id];
  size_t end = state->XR.offsets[id+1];
  uint32_t omax = state->XR.max;
  word xr = 0;
  int tag;

  if ( end <= start || !seekSection(state, QS_SYMBOLS, start, end-start) )
    return qlfError(state, "Invalid QLF symbol %u", id);

  state->XR.max = id-1;
  switch( (tag=Qgetc(fd)) )
  { case XR_ATOM:
      xr = lookupAtom(fd->bufp, fd->limitp-fd->bufp);
      DEBUG(MSG_QLF_XR, Sdprintf("XR(%u) = '%s'\n", id, stringAtom(xr)));
      break;
    case XR_NIL:
      xr = ATOM_nil;
      PL_register_atom(ATOM_nil);
      break;
    case XR_CONS:
      xr = ATOM_dot;
      PL_register_atom(ATOM_dot);
      break;
    case XR_BLOB_TYPE:
    { char name[256];
      size_t len = fd->limitp-fd->bufp;

      if ( len < sizeof(name) )
      { memcpy(name, fd->bufp, len);
	name[len] = EOS;
	xr = ptr2word(PL_find_blob_type(name));
      }
      break;
    }
    case XR_BLOB:
    { uint32_t tid = qlfGetUInt32(fd);
      char *data   = fd->bufp;		/* `fd` is used for nested symbols */
      size_t size  = fd->limitp-data;
      PL_blob_t *type;

      if ( !Sferror(fd) &&
	   (type = word2ptr(PL_blob_t*, loadPointer(state, tid, XR_BLOB_TYPE))) )
	xr = loadBlob(state, type, data, size);
      DEBUG(MSG_QLF_XR, Sdprintf("XR(%u) = <blob>\n", id));
      break;
    }
    case XR_FUNCTOR:
    { uint32_t nid  = qlfGetUInt32(fd);
      int64_t arity = qlfGetInt64(fd);
      word name;

      if ( !Sferror(fd) && arity >= 0 && arity <= INT_MAX &&
	   (name = loadSymbol(state, nid)) && isAtom(name) )
      { xr = (word)lookupFunctorDef(word2atom(name), (size_t)arity);
	DEBUG(MSG_QLF_XR,
	      Sdprintf("XR(%u) = %s/%" PRId64 "\n",
		       id, stringAtom(name), arity));
      }
      break;
    }
    case XR_PRED:
    { uint32_t fid = qlfGetUInt32(fd);
      uint32_t mid = qlfGetUInt32(fd);
      word f;
      Module m;

      if ( !Sferror(fd) &&
	   (f = loadSymbol(state, fid)) && isFunctor(f) &&
	   arityFunctor(word2functor(f)) <= MAXARITY &&
	   (m = word2ptr(Module, loadPointer(state, mid, XR_MODULE))) )
      { Procedure proc = lookupProcedure(word2functor(f), m);

	xr = ptr2word(proc);
	DEBUG(MSG_QLF_XR,
	      Sdprintf("XR(%u) = proc %s\n", id, procedureName(proc)));
      }
      break;
    }
    case XR_MODULE:
    { uint32_t nid = qlfGetUInt32(fd);
      word name;

      if ( !Sferror(fd) && (name = loadSymbol(state, nid)) && isAtom(name) )
      { xr = ptr2word(lookupModule(word2atom(name)));
	DEBUG(MSG_QLF_XR,
	      Sdprintf("XR(%u) = module %s\n", id, stringAtom(name)));
      }
      break;
    }
    case XR_FILE:
    { int c        = Qgetc(fd);
      uint32_t nid = qlfGetUInt32(fd);
      double time  = qlfGetDouble(fd);
      word name;

      if ( !Sferror(fd) && (c == 'u' || c == 's' || c == 'U' || c == 'S') &&
	   (name = loadSymbol(state, nid)) && isAtom(name) )
      { PL_chars_t text;
	atom_t path;

	PL_STRINGS_MARK();
	path = (get_atom_text(word2atom(name), &text) &&
		PL_mb_text(&text, REP_UTF8))
	     ? qlfFixSourcePath(state, text.text.t) : 0;
	PL_STRINGS_RELEASE();
	if ( path )
	{ SourceFile sf = lookupSourceFile(path, true);

	  if ( sf->mtime == 0.0 )
	  { sf->mtime  = time;
	    sf->system = !!(c == 's' || c == 'S');
	    sf->isfile = !!(c == 's' || c == 'u');
	  }
	  sf->count++;
	  xr = ptr2word(sf);
	  /* do not release sf; part of state */
	}
      }
      break;
    }
  }
  state->XR.max = omax;

  if ( !xr )
    return qlfError(state, "Invalid QLF symbol %u (type %d)", id, tag);
  if ( !COMPARE_AND_SWAP_WORD(&state->XR.values[id], 0, xr) )
  { word w = LOAD_SEQ_CST(state->XR.values[id]);

    /* Another reader was first.  See openReader().  The symbol may be
       volatile and thus already be forgotten. */
    if ( isAtom(xr) )
      PL_unregister_atom(word2atom(xr));
    else if ( tag == XR_FILE )
      word2ptr(SourceFile, xr)->count--;
    return w ? w : xr;
  }
  if ( state->detached && (tag == XR_PRED || tag == XR_MODULE) )
    addBuffer(&state->volatile_ids, id, uint32_t);

  return xr;
}


/* Load a reference to a symbol of a specific type.  All return 0 and set
   state->read_error on errors. */

#define loadAtomRef(state) LDFUNC(loadAtomRef, state)
static inline atom_t
loadAtomRef(DECL_LD wic_state *state)
{ word w = loadSymbol(state, qlfGetUInt32(state->wicFd));

  return isAtom(w) ? word2atom(w) : (atom_t)qlfLoadError(state);
}

#define loadFunctorRef(state) LDFUNC(loadFunctorRef, state)
static inline functor_t
loadFunctorRef(DECL_LD wic_state *state)
{ word w = loadSymbol(state, qlfGetUInt32(state->wicFd));

  return isFunctor(w) ? word2functor(w) : (functor_t)qlfLoadError(state);
}

/* Returns 0 without error if the symbol number is 0 */
#define loadPointerRef(state, type) LDFUNC(loadPointerRef, state, type)
static inline word
loadPointerRef(DECL_LD wic_state *state, int type)
{ uint32_t id = qlfGetUInt32(state->wicFd);

  if ( id )
    return loadPointer(state, id, type);
  if ( Sferror(state->wicFd) )
    return qlfLoadError(state);
  return 0;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
loadValue() loads an atomic value.  Note that integers, floats and strings
can cause GC or stack-shifts.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static word
loadValue(DECL_LD wic_state *state, uint32_t c)
{ IOSTREAM *fd = state->wicFd;

  if ( c > XV_SYMBOL )
    return loadSymbol(state, c-XV_SYMBOL);

  switch( c )
  { case XV_NIL:
      return ATOM_nil;
    case XV_CONS:
      return ATOM_dot;
    case XV_INT:
    { int64_t i = qlfGetInt64(fd);
      word w;

      if ( Sferror(fd) )
	return qlfLoadError(state);

      return put_int64(&w, i) ? w : 0;
    }
    case XV_FLOAT:
    { word w;
      double f = qlfGetDouble(fd);

      if ( Sferror(fd) )
	return qlfLoadError(state);

      return put_double(&w, f) ? w : 0;
    }
#if O_STRING
    case XV_STRING:
    { char *s;
      size_t len;

      if ( (s = qlfGetString(fd, &len)) )
	return globalString(len, s);
      if ( Sferror(fd) )
	return qlfLoadError(state);
      raiseStackOverflow(GLOBAL_OVERFLOW);
      return 0;
    }
    case XV_STRING_UTF8:
    { tmp_buffer buf;
      word s;

      initBuffer(&buf);
      qlfGetStringW(fd, (Buffer)&buf);
      if ( Sferror(fd) )
	s = qlfLoadError(state);
      else
	s = globalWString(entriesBuffer(&buf, wchar_t),
			  baseBuffer(&buf, wchar_t));
      discardBuffer(&buf);

      return s;
    }
#endif
    default:
      return qlfLoadError(state);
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
  uint32_t c = qlfGetUInt32(fd);

  if ( c == XV_VAR )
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
  } else if ( c == XV_TERM )
  { functor_t f;
    term_t c2;

    if ( (f = loadFunctorRef(state)) &&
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

    if ( (w=loadValue(state, c)) )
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

  DEBUG(MSG_QLF_TERM, Sdprintf("Loading from %" PRId64 " ...", qlfOffset(state)));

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
	Sdprintf(" to %" PRId64 "\n", qlfOffset(state)));
  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Load intermediate code state from the  specified stream. rcpath contains
the ZIP file name.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static wic_state *
newLoadState(IOSTREAM *fd)
{ wic_state *state = allocHeapOrHalt(sizeof(*state));

  memset(state, 0, sizeof(*state));
  state->file = state->wicFd = fd;
  state->references = 1;
  state->verify = GD->qlf.verify;
  initBuffer(&state->volatile_ids);
  initBuffer(&state->blocks);
#ifdef O_PLMT
  recursiveMutexInit(&state->lock);
#endif

  return state;
}

static void
releaseLoadState(wic_state *state)
{ if ( ATOMIC_DEC(&state->references) == 0 )
  { closeSections(state);
    if ( state->map )
      releaseMap(state->map);
    discardBuffer(&state->volatile_ids);
    discardBuffer(&state->blocks);
    if ( state->wicFile )
      remove_string(state->wicFile);
#ifdef O_PLMT
    recursiveMutexDelete(&state->lock);
#endif
    freeHeap(state, sizeof(*state));
  }
}

static void
lockLoadState(wic_state *state)
{
#ifdef O_PLMT
  recursiveMutexLock(&state->lock);
#endif
}

static void
unlockLoadState(wic_state *state)
{
#ifdef O_PLMT
  recursiveMutexUnlock(&state->lock);
#endif
}

/* A pending body may be needed while the file is still being loaded, either
   by a directive or by another thread.  Therefore we read it using our own
   state that has its own streams and error status.  It shares the values
   for symbols with `state`, which are set atomically.  We do not hold a
   lock while loading the file because this may call Prolog.

   The caller must hold state->lock.  This keeps the load_state, which
   we need for the path of source files: see finishLoadState(). */

static void
openReader(wic_state *reader, wic_state *state)
{ qlf_section *from = &state->section[QS_SYMBOLS];
  qlf_section *sec  = &reader->section[QS_SYMBOLS];

  memset(reader, 0, sizeof(*reader));
  reader->wicFile    = state->wicFile;
  reader->load_state = state->load_state;
  reader->detached   = true;
  reader->XR	     = state->XR;
  reader->XR.max     = state->XR.count;
  sec->data	     = from->data;
  sec->size	     = from->size;
  sec->fd	     = Sopen_string(&sec->input, sec->data, sec->size, "r");
  reader->bodies.fd  = Sopen_string(&reader->bodies.input, "", 0, "r");
  initBuffer(&reader->volatile_ids);
}

static void
closeReader(wic_state *reader)
{ resetVolatileSymbols(reader);
  discardBuffer(&reader->volatile_ids);
  Sclearerr(reader->section[QS_SYMBOLS].fd);
  Sclearerr(reader->bodies.fd);
}

/* Forget the modules and procedures, such that they can be reclaimed.
   They are resolved again if the next body needs them. */

static void
resetVolatileSymbols(wic_state *state)
{ uint32_t *ids = baseBuffer(&state->volatile_ids, uint32_t);
  size_t count  = entriesBuffer(&state->volatile_ids, uint32_t);

  for(size_t i=0; i<count; i++)
    state->XR.values[ids[i]] = 0;
  emptyBuffer(&state->volatile_ids, 4096);
}

/* Called when the file is loaded.  If there are pending bodies, `state`
   remains without the stream and path translation.  Therefore we must
   resolve the source files now. */

static bool
detachLoadState(wic_state *state)
{ GET_LD
  bool rc = true;

  if ( state->references > 1 )
  { const char *symbols = state->section[QS_SYMBOLS].data;

    for(uint32_t id=1; id<=state->XR.count; id++)
    { switch(symbols[state->XR.offsets[id]])
      { case XR_FILE:
	  if ( !loadSymbol(state, id) )
	    rc = false;
	  break;
	case XR_PRED:
	case XR_MODULE:
	  state->XR.values[id] = 0;
	  break;
      }
    }
  }
  closeSection(&state->section[QS_SOURCES]); /* only needed for loading */
  closeSection(&state->section[QS_STATEMENTS]);
  closeSection(&state->section[QS_BLOCKS]);
  state->detached      = true;
  state->file	       = NULL;
  state->wicFd	       = NULL;
  state->currentSource = NULL;

  return rc;
}

/* Loading the file is complete.  Wait for readers that use the path
   translation. */

static bool
finishLoadState(wic_state *state)
{ bool rc;

  lockLoadState(state);
  rc = detachLoadState(state);
  popPathTranslation(state);
  unlockLoadState(state);

  return rc;
}

bool
loadWicFromStream(const char *rcpath, IOSTREAM *fd)
{ wic_state *state = newLoadState(fd);
  bool rval;

  state->wicFile = store_string(rcpath);
  rval = loadWicFd(state);
  releaseLoadState(state);

  return rval;
}


static bool
loadWicFd(wic_state *state)
{ GET_LD
  bool rc = true;

  if ( !qlfIsCompatible(state, saveMagic) )
    return false;
  if ( pushPathTranslation(state, systemDefaults.home, PATH_ISDIR) &&
       readSections(state, QS_BLOCKS) )
  { while( !atEndOfSection(state->wicFd) )
    { if ( !loadStatement(state, Qgetc(state->wicFd), false) &&
	   state->read_error )
      { rc = false;
	break;
      }
    }
  } else
  { rc = false;
  }
  if ( !finishLoadState(state) )
    rc = false;

  return rc;
}


static bool
loadStatement(DECL_LD wic_state *state, int c, int skip)
{ IOSTREAM *fd = state->wicFd;

  switch(c)
  { case 'P':
      return loadPredicate(state, skip);

    case 'O':
    { atom_t mname = loadAtomRef(state);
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
loadPredicateFlags(Definition def, unsigned int flags)
{ GET_LD
  uint64_t lflags = 0;

  if ( flags & PRED_SYSTEM )	   lflags |= P_LOCKED;
  if ( flags & PRED_HIDE_CHILDS )  lflags |= HIDE_CHILDS;
  if ( flags & PRED_DET )	   lflags |= P_DET;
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

/* Resolved labels may remain in the buffer */

static void
reset_rlabels(vm_rlabel_state *state)
{ emptyBuffer(&state->buf, 1024*1024);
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
loadClauseFlags(wic_state *state, Clause cl)
{ unsigned int flags = qlfGetUInt32(state->wicFd);
  unsigned int lflags = 0;

  if ( (flags&CLAUSE_UNIT_CLAUSE) )  lflags |= UNIT_CLAUSE;
  if ( (flags&CLAUSE_SSU_COMMIT) )   lflags |= SSU_COMMIT_CLAUSE;
  if ( (flags&CLAUSE_SSU_CHOICE) )   lflags |= SSU_CHOICE_CLAUSE;
  if ( (flags&CLAUSE_HEAD_TERMS) )   lflags |= CL_HEAD_TERMS;
  if ( (flags&CLAUSE_SHARED_SLOTS) ) lflags |= CL_SHARED_SLOTS;
  lflags |= (flags&CLAUSE_ARGS_REUSED); /* mask of reused arguments */

  cl->flags = lflags;
  if ( (flags&CLAUSE_SHARED_SLOTS) )
    cl->shared_base = qlfGetUInt32(state->wicFd);
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
loadClauses() loads the clauses of `body` from the current input, which
must be this body.  If `clauses` is given, the clauses are added to this
buffer instead of to the predicate.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define loadClauses(state, proc, body, clauses) \
	LDFUNC(loadClauses, state, proc, body, clauses)

static bool
loadClauses(DECL_LD wic_state *state, Procedure proc, const qlf_body *body,
	    Buffer clauses)
{ IOSTREAM *fd = state->wicFd;
  Definition def = proc->definition;
  SourceFile csf = body->owner;
  srcindex_t owner_no  = csf ? csf->index : 0;
  srcindex_t source_no = csf ? body->source->index : 0;
  int64_t line = 0;
  Clause clause;
  tmp_buffer buf;
  vm_rlabel_state lstate;

  initBuffer(&buf);
  init_rlabels(&lstate);
  if ( csf && !clauses )
    addProcedureSourceFile(body->source, proc);

  for(uint32_t count = body->count; count > 0; count--)
  { int has_dicts = 0;
    Module ctx = def->module;
    uint64_t ln;

    DEBUG(MSG_QLF_PREDICATE, Sdprintf("."));
    if ( (ln=qlfGetUInt64(fd)) == 0 )	/* change source */
    { SourceFile of = word2ptr(SourceFile, loadPointerRef(state, XR_FILE));
      if ( state->read_error )
	goto bad_clause;
      SourceFile sf = word2ptr(SourceFile, loadPointerRef(state, XR_FILE));
      if ( state->read_error || (!!sf != !!of) )
	goto bad_clause;
      owner_no  = (of ? of->index : 0);
      source_no = (sf ? sf->index : 0);
      if ( of && of != csf )
      { if ( !clauses )
	  addProcedureSourceFile(sf, proc);
	csf = of;
      }
      ln = qlfGetUInt64(fd);
    }
    if ( ln == 0 || Sferror(fd) )
      goto bad_clause;
    line += zigzag_decode(ln-1);

    emptyBuffer(&buf, 1024*1024);
    reset_rlabels(&lstate);
    clause = (Clause)allocFromBuffer(&buf, sizeofClause(0));
    clause->references   = 0;
    clause->tr_erased_no = 0;
    clause->shared_base  = 0;
    clause->line_no	 = (unsigned int)line;
    clause->owner_no     = owner_no;
    clause->source_no    = source_no;
    clause->prolog_vars  = (clsize_t) qlfGetUInt32(fd);
    clause->variables    = (clsize_t) qlfGetUInt32(fd);
    loadClauseFlags(state, clause);
    clause->predicate    = def;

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
	    Sdprintf("\t%s from %ld\n", codeTable[op].name, (long)qlfOffset(state)));
      if ( op == I_CONTEXT )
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
	  { functor_t f = loadFunctorRef(state);
	    if ( !f || arityFunctor(f) > MAXARITY )
	      goto bad_clause;
	    Procedure proc = isCurrentProcedure(f, MODULE_system);

	    if ( !proc || isoff(proc->definition, P_ISO) )
	      proc = lookupProcedure(f, ctx);
	    if ( !proc )
	      goto bad_clause;
	    addCode(ptr2code(proc));
	    break;
	  }
	  case CA1_PROC:
	  { word w = loadPointerRef(state, XR_PRED);
	    if ( !w )
	      goto bad_clause;
	    addCode(w);
	    break;
	  }
	  case CA1_FUNC:
	  { functor_t w = loadFunctorRef(state);
	    if ( !w )
	      goto bad_clause;
	    FunctorDef fd = valueFunctor(w);
	    if ( fd->name == ATOM_dict )
	      has_dicts++;

	    addCode(w);
	    break;
	  }
	  case CA1_DATA:
	  { word w = loadValue(state, qlfGetUInt32(fd));
	    if ( !isAtom(w) && !isTaggedInt(w) )
	      goto bad_clause;
	    addCode(w);
	    break;
	  }
	  case CA1_AFUNC:
	  { functor_t f = loadFunctorRef(state);
	    if ( !f )
	      goto bad_clause;
	    int  i = indexArithFunction(f);
	    if ( i <= 0 )
	      goto bad_clause;
	    addCode(i);
	    break;
	  }
	  case CA1_MODULE:
	  { Module m = word2ptr(Module,
				loadPointerRef(state, XR_MODULE));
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
		 (c0 == 'W' && (uint64_t)len+1 >= max/sizeof(pl_wchar_t)) )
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
	    { size_t hdr = sizeOfBuffer(&buf);

	      addWord(0);		/* The header; set below */
	      addBuffer(&buf, 0, pl_wchar_t);
	      *(baseBuffer(&buf, char)+hdr+sizeof(word)) = 'W';
	      if ( !qlfGetWChars(fd, l, (Buffer)&buf) )
		goto bad_clause;

	      /* Surrogate pairs may make this longer than `l` */
	      size_t bs = sizeOfBuffer(&buf) - hdr - sizeof(word);
	      size_t lw = (bs+sizeof(word))/sizeof(word);
	      size_t pad = (lw*sizeof(word) - bs);
	      word   m = mkBlobHdr(lw, pad, TAG_STRING);

	      if ( bs >= max )
		goto bad_clause;
	      DEBUG(MSG_QLF_VMI,
		    Sdprintf("Wide string of %zd chars; lw=%zd; pad=%zd\n",
			     l, lw, pad));
	      memcpy(baseBuffer(&buf, char)+hdr, &m, sizeof(m));
	      for(size_t i=0; i<pad; i++)
		addBuffer(&buf, 0, char);
	    }
	    break;
	  }
#ifdef O_BIGNUM
	  case CA1_MPZ:
	    DEBUG(MSG_QLF_VMI, Sdprintf("Loading MPZ from %" PRId64 "\n", qlfOffset(state)));
	    if ( !qlf_mpz_load(state, (Buffer)&buf) )
	      goto bad_clause;

	    DEBUG(MSG_QLF_VMI, Sdprintf("Loaded MPZ to %" PRId64 "\n", qlfOffset(state)));
	    break;
	  case CA1_MPQ:
	    DEBUG(MSG_QLF_VMI, Sdprintf("Loading MPQ from %" PRId64 "\n", qlfOffset(state)));
	    if ( !qlf_mpq_load(state, (Buffer)&buf) )
	      goto bad_clause;
	    DEBUG(MSG_QLF_VMI, Sdprintf("Loaded MPQ to %" PRId64 "\n", qlfOffset(state)));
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
    { size_t csize  = sizeOfBuffer(&buf);
      size_t ncodes = (csize-sizeofClause(0))/sizeof(code);
      Clause bcl    = baseBuffer(&buf, struct clause);

      if ( ncodes > UINT32_MAX )
	goto bad_clause;
      bcl->code_size = (clsize_t)ncodes;
      clause = (Clause)PL_malloc_atomic(csize);
      memcpy(clause, bcl, csize);
      register_clause_symbols(clause, false);
      ATOMIC_ADD(&def->module->code_size, csize + SIZEOF_CREF_CLAUSE);

      if ( has_dicts )
      { if ( !resortDictsInClause(clause) )
	{ outOfCore();
	  exit(1);
	}
      }
      /* Take source references only for a complete clause. */
      countNewClause(clause);
      if ( clauses )
      { addBuffer(clauses, clause, Clause);
      } else
      { if ( csf )
	  csf->current_procedure = proc;
	assertProcedureSource(csf, proc, clause);
      }
    }
  }

  exit_rlabels(&lstate);
  discardBuffer(&buf);
  if ( !atEndOfSection(fd) )
    return qlfLoadError(state);
  return true;

bad_clause:
  exit_rlabels(&lstate);
  discardBuffer(&buf);
  return qlfError(state, "Invalid or truncated QLF clause at %" PRId64,
		  qlfOffset(state));
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Pending bodies

Most static predicates of a library or state are never called.  Instead
of loading their clauses, attachBody() records where they are and sets
P_QLF_PENDING.  This flag is part of PROC_DEFINED, so the predicate is
defined.  loadPendingClauses() loads the clauses.  It is called from
S_VIRGIN if the predicate is called and by ensureClauses(), which must be
used before inspecting or changing the clauses.

  - The state that loaded the file remains after loading the file, until
    all its bodies are loaded or dropped.  It only keeps references to
    atoms and source files.  It may not keep modules and procedures as
    this prevents these from being reclaimed, see resetVolatileSymbols().
  - The clauses get the generation at which we attached the body, so they
    look as if they have been there since.
  - A body may be loaded while another thread is still loading the file.
    See openReader().
  - Creating clauses may create modules and procedures.  Therefore we
    read the clauses holding state->lock and add them all at once holding
    the lock on the definition.  The caller may not hold a lock on a
    definition or module.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
canAttachBody(wic_state *state, Definition def, unsigned int flags,
	      uint32_t count)
{ return ( count > 0 &&
	   !(flags&(PRED_DYNAMIC|PRED_MULTIFILE|PRED_MULTI_OWNER|
		    PRED_BLOBS)) &&
	   isoff(def, PROC_DEFINED|P_THREAD_LOCAL) &&
	   !def->impl.any.defined &&
	   def != PROCEDURE_catch3->definition && /* see I_CALLCATCH */
	   !(state->currentSource && state->currentSource->reload) );
}

/* Add the table as a clause to a dynamic predicate.  We do not do so if
   somebody needs to know about the individual clauses, and only if the
   predicate has no clauses. */

#define canAddSegment(state, def, flags) \
	LDFUNC(canAddSegment, state, def, flags)
#define addSegment(proc, body, ft) LDFUNC(addSegment, proc, body, ft)

static bool
canAddSegment(DECL_LD const wic_state *state, Definition def,
	      unsigned int flags)
{ return ( (flags&PRED_DYNAMIC) && ison(def, P_DYNAMIC) &&
	   !(flags&(PRED_MULTIFILE|PRED_MULTI_OWNER|PRED_BLOBS)) &&
	   isoff(def, P_MULTIFILE|P_THREAD_LOCAL) &&
	   !def->impl.any.defined &&
	   !def->events && !def->tabling &&
	   !LD->transaction.generation &&
	   !(state->currentSource && state->currentSource->reload) );
}

static bool
addSegment(DECL_LD Procedure proc, const qlf_body *body, FactTable ft)
{ Clause clause = newSegmentClause(ft);

  ATOMIC_ADD(&proc->definition->module->code_size, clauseMemory(clause));
  if ( body->owner )
  { addProcedureSourceFile(body->source, proc);
    body->owner->current_procedure = proc;
    body->owner->number_of_clauses += body->count-1;
  }

  return assertProcedureSource(body->owner, proc, clause) != NULL;
}

#define attachBody(state, proc, body) LDFUNC(attachBody, state, proc, body)

static bool
attachBody(DECL_LD wic_state *state, Procedure proc, const qlf_body *from)
{ Definition def = proc->definition;
  qlf_body *body;

  if ( from->owner )
  { addProcedureSourceFile(from->source, proc);
    from->owner->current_procedure = proc;
    from->owner->number_of_clauses += from->count;
  }

  body = allocHeapOrHalt(sizeof(*body));
  *body = *from;
  ATOMIC_INC(&state->references);

  LOCKDEF(def);
  body->generation = next_generation(NULL);
  def->pending = body;
  MEMORY_RELEASE();
  set(def, P_QLF_PENDING);
  freeCodesDefinition(def, true);
  UNLOCKDEF(def);
  MCALL_CACHE_INVALIDATE();
  setLastModifiedPredicate(def, body->generation, TWF_ASSERT);

  return true;
}

/* Number of clauses that are not yet loaded */

size_t
pendingClauses(Definition def)
{ size_t count = 0;

  if ( ison(def, P_QLF_PENDING) )
  { LOCKDEF(def);
    if ( def->pending )
      count = def->pending->count;
    UNLOCKDEF(def);
  }

  return count;
}

/* True if the pending clauses are a fact table that can be called.  The
   declarations that demand for clauses may follow the facts. */

bool
pendingFacts(Definition def)
{ bool rc = false;

  if ( ison(def, P_QLF_PENDING) )
  { LOCKDEF(def);
    rc = ( def->pending && def->pending->is_facts &&
	   !needsSupervisorPrefix(def) );
    UNLOCKDEF(def);
  }

  return rc;
}

/* Property `key` for a predicate for which pendingFacts() is true and that
   needs clauses for a normal predicate.  This avoids creating clauses from
   the table. */

bool
factsProperty(Definition def, atom_t key, term_t value)
{ GET_LD
  int64_t i = -1;
  atom_t file = 0;

  if ( key == ATOM_number_of_rules )
    return PL_unify_integer(value, 0);
  if ( !openPendingFacts(def) )
    return false;

  LOCKDEF(def);
  if ( def->pending && def->pending->facts )
  { qlf_body *body = def->pending;

    if ( key == ATOM_size )
      i = sizeof(*def) + factTableSize(body->facts);
    else if ( key == ATOM_line_count && body->owner )
      i = factTableLine(body->facts, 0);
    else if ( key == ATOM_file && body->owner )
      file = body->source->name;
  }
  UNLOCKDEF(def);

  return file ? PL_unify_atom(value, file) :
	i > 0 ? PL_unify_int64(value, i) : false;
}

/* True if the predicate has a fact table that may be in use.  The caller
   holds the lock on def. */

bool
openedFacts(Definition def)
{ return def->pending && def->pending->facts;
}

/* Forget the pending clauses, returning how many there were.  The caller
   holds the lock on def if it can be accessed by others. */

size_t
dropPendingClauses(Definition def)
{ qlf_body *body = def->pending;
  size_t count = 0;

  if ( body )
  { count = body->count;
    def->pending = NULL;
    clear(def, P_QLF_PENDING);
    if ( body->facts )			/* may be running */
    { freeCodesDefinition(def, true);
      dropFactTable(def, body->facts);
    }
    releaseLoadState(body->state);
    freeHeap(body, sizeof(*body));
  }

  return count;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Fact tables.  takeFactTable() gets the table from its block.  The table uses
the data of the block, unless it is mapped and we must change the byte
order.  Returns NULL on errors.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static FactTable
takeFactTable(wic_state *state, wic_state *reader, Definition def,
	      const qlf_body *body)
{ IOSTREAM *fd = reader->wicFd;
  qlf_block *b;
  FactTable ft;
  char *data;
  void (*release)(void*);
  void *closure;
  size_t size = (size_t)body->size;
  bool swapped;

  if ( !openBody(state, reader, body) )
    return NULL;
  reader->wicFd = fd;
  lockLoadState(state);
  b = &fetchBuffer(&state->blocks, body->block, qlf_block);
  data = b->content.data+body->offset;
  swapped = isSwappedFactImage(data, size);
  if ( b->content.mapped && (uintptr_t)data%sizeof(int64_t) == 0 && !swapped )
  { ATOMIC_INC(&state->map->references);
    release = releaseMap;
    closure = state->map;
  } else
  { if ( b->bodies == 1 && body->offset == 0 && !b->content.mapped )
    { b->content.data = NULL;		/* take the data of the block */
    } else
    { char *copy;

      if ( !(copy = malloc(size+1)) )
      { unlockLoadState(state);
	PL_no_memory();
	return NULL;
      }
      data = memcpy(copy, data, size);
    }
    release = free;
    closure = data;
  }
  unlockLoadState(state);
  if ( (swapped && !swapFactImage(data, size)) ||
       !(ft=openFactTable(def, data, size, false, release, closure)) )
  { (*release)(closure);
    ft = NULL;
  } else if ( factTableRows(ft) != body->count )
  { freeFactTable(ft);
    ft = NULL;
  }
  if ( !ft )
  { qlfError(reader, "Invalid fact table");
    return NULL;
  }
  discardBody(state, body->block);
  setFactTableSource(ft, body->generation,
		     body->owner ? body->owner->index : 0,
		     body->owner ? body->source->index : 0);

  return ft;
}

/* Create clauses from a table.  See loadClauses() for `clauses`. */

#define factsToClauses(ft, proc, body, clauses) \
	LDFUNC(factsToClauses, ft, proc, body, clauses)

static bool
factsToClauses(DECL_LD FactTable ft, Procedure proc, const qlf_body *body,
	       Buffer clauses)
{ Definition def = proc->definition;
  size_t rows = factTableRows(ft);
  bool rc = true;

  if ( body->owner && !clauses )
    addProcedureSourceFile(body->source, proc);

  for(size_t row=0; row<rows; row++)
  { Clause clause;

    if ( !(clause=convertFact(ft, row)) )
    { rc = false;
      if ( !exception_term )
	PL_warning("Invalid fact table for %s", predicateName(def));
      break;
    }
    ATOMIC_ADD(&def->module->code_size,
	       sizeofClause(clause->code_size) + SIZEOF_CREF_CLAUSE);
    if ( clauses )
    { addBuffer(clauses, clause, Clause);
    } else
    { if ( body->owner )
	body->owner->current_procedure = proc;
      assertProcedureSource(body->owner, proc, clause);
    }
  }

  return rc;
}

/* Get the table for a predicate or NULL if we must use its clauses.  The
   caller must use pushPredicateAccess() to avoid GC of the table. */

FactTable
accessFacts(Definition def)
{ FactTable ft = NULL;

  if ( ison(def, P_QLF_PENDING) && openPendingFacts(def) )
  { LOCKDEF(def);
    if ( def->pending )
      ft = def->pending->facts;
    UNLOCKDEF(def);
  }

  return ft;
}

/* Called from S_VIRGIN for a predicate with pending clauses.  If this is a
   fact table, prepare it and return true.  Otherwise return false. */

bool
openPendingFacts(Definition def)
{ qlf_body body;
  wic_state *state;
  FactTable ft = NULL;
  bool done = false;

  LOCKDEF(def);
  if ( !def->pending || !def->pending->is_facts ||
       needsSupervisorPrefix(def) )
  { UNLOCKDEF(def);
    return false;
  }
  body = *def->pending;
  state = body.state;
  ATOMIC_INC(&state->references);
  UNLOCKDEF(def);

  lockLoadState(state);
  LOCKDEF(def);
  bool current = ( def->pending &&
		   def->pending->generation == body.generation );
  bool open = current && !def->pending->facts;
  UNLOCKDEF(def);
  if ( open )
  { wic_state reader;

    openReader(&reader, state);
    if ( !(ft = takeFactTable(state, &reader, def, &body)) )
      current = false;
    closeReader(&reader);
  }
  if ( current )
  { LOCKDEF(def);
    if ( def->pending && def->pending->generation == body.generation )
    { if ( ft )
      { def->pending->facts = ft;
	ft = NULL;
      }
      if ( def->codes == SUPERVISOR(virgin) )
      { Code codes = factSupervisor(def->pending->facts);

	MEMORY_RELEASE();
	def->codes = codes;
      }
      done = true;
    }
    UNLOCKDEF(def);
  }
  unlockLoadState(state);
  if ( ft )				/* predicate changed while opening */
    freeFactTable(ft);
  releaseLoadState(state);

  return done;
}


bool
loadPendingClauses(Definition def)
{ GET_LD
  qlf_body body;
  tmp_buffer clauses;
  bool rc = true;

  LOCKDEF(def);
  if ( !def->pending )
  { UNLOCKDEF(def);
    return true;
  }
  body = *def->pending;
  ATOMIC_INC(&body.state->references);
  UNLOCKDEF(def);
#ifdef O_PLMT				/* holdsLock() is true if any thread holds it */
  DEBUG(0, assert(GD->statistics.threads_created > 1 ||
		  !holdsLock(L_PREDICATE)));
#endif

  wic_state *state = body.state;
  initBuffer(&clauses);
  lockLoadState(state);
  if ( ison(def, P_QLF_PENDING) )	/* else another thread did the job */
  { Procedure proc = getDefinitionProc(def);
    wic_state reader;

    DEBUG(MSG_QLF_PREDICATE,
	  Sdprintf("Loading pending %s\n", predicateName(def)));
    openReader(&reader, state);
    FactTable ft = NULL, taken = NULL;

    if ( body.is_facts )
    {
      if ( !pushPredicateAccessObj(def) ) /* avoid GC of the table */
	outOfCore();
      LOCKDEF(def);
      ft = def->pending ? def->pending->facts : NULL;
      UNLOCKDEF(def);
      if ( !ft )
	ft = taken = takeFactTable(state, &reader, def, &body);
      else
	beginFactConversion(ft);
      rc = ft && factsToClauses(ft, proc, &body, (Buffer)&clauses);
    } else
    { rc = ( openBody(state, &reader, &body) &&
	     loadClauses(&reader, proc, &body, (Buffer)&clauses) );
    }
    closeReader(&reader);

    size_t count = entriesBuffer(&clauses, Clause);
    Clause *base = baseBuffer(&clauses, Clause);
    bool installed = false;
    if ( rc )
    { LOCKDEF(def);
      if ( def->pending && def->pending->generation == body.generation )
      { installClauses(def, base, count, body.generation);
	if ( ft )
	  endFactConversion(ft, true);
	dropPendingClauses(def);
	if ( ft && !taken )
	  registerDroppedFacts(def);
	installed = true;
      }
      UNLOCKDEF(def);
    }
    if ( body.is_facts )
    { if ( ft && !installed )
	endFactConversion(ft, false);
      popPredicateAccess(def);
      if ( taken )
	freeFactTable(taken);
    } else if ( rc )			/* state->lock protects the data */
    { discardBody(state, body.block);
    }
    if ( !installed )
    { for(size_t i=0; i<count; i++)
      { ATOMIC_SUB(&def->module->code_size,
		   sizeofClause(base[i]->code_size) + SIZEOF_CREF_CLAUSE);
	discardClause(base[i]);
      }
    }
  }
  unlockLoadState(state);
  discardBuffer(&clauses);
  releaseLoadState(state);

  return rc;
}


static bool
loadPredicate(DECL_LD wic_state *state, int skip)
{ IOSTREAM *fd = state->wicFd;
  Procedure proc;
  functor_t f	  = loadFunctorRef(state);
  unsigned flags  = qlfGetUInt32(fd);
  qlf_body body   = { .state = state };
  uint32_t owner  = 0;
  uint32_t source = 0;
  bool rc;

  if ( (body.count = qlfGetUInt32(fd)) )
  { owner  = qlfGetUInt32(fd);
    source = qlfGetUInt32(fd);
  }
  body.block  = qlfGetUInt64(fd);
  body.offset = qlfGetUInt64(fd);
  body.size   = qlfGetUInt64(fd);
  body.is_facts = (flags&PRED_FACTS) != 0;

  if ( !f || Sferror(fd) || arityFunctor(f) > MAXARITY )
    return qlfLoadError(state);
  if ( skip )
    return true;

  if ( !(proc = lookupProcedureToDefine(f, LD->modules.source)) )
    return false;
  DEBUG(MSG_QLF_PREDICATE, Sdprintf("Loading %s", procedureName(proc)));
  if ( !ensureClauses(proc->definition) )
    return false;

  if ( state->currentSource )
  { if ( proc->definition->impl.any.defined )
    { if ( !redefineProcedure(proc, state->currentSource, DISCONTIGUOUS_STYLE) )
      { bool rc = printMessage(ATOM_error, exception_term);
	(void)rc;
	PL_clear_exception();
	return true;
      }
    }
    addProcedureSourceFile(state->currentSource, proc);
  }
  loadPredicateFlags(proc->definition, flags);

  if ( !owner != !source )
    return qlfLoadError(state);
  if ( owner &&
       (!(body.owner  = word2ptr(SourceFile,
				 loadPointer(state, owner, XR_FILE))) ||
	!(body.source = word2ptr(SourceFile,
				 loadPointer(state, source, XR_FILE)))) )
    return false;

  if ( canAttachBody(state, proc->definition, flags, body.count) )
    return attachBody(state, proc, &body);

  if ( body.count == 0 )
    return true;
  if ( body.is_facts )
  { FactTable ft = takeFactTable(state, state, proc->definition, &body);

    if ( ft && canAddSegment(state, proc->definition, flags) )
      return addSegment(proc, &body, ft);

    rc = ft && factsToClauses(ft, proc, &body, NULL);
    if ( ft )
      freeFactTable(ft);

    return rc;
  }
  if ( !openBody(state, state, &body) )
    return false;
  rc = loadClauses(state, proc, &body, NULL);
  state->wicFd = fd;
  if ( rc )
    discardBody(state, body.block);
  DEBUG(MSG_QLF_PREDICATE, if ( rc ) Sdprintf("ok\n"));

  return rc;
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
{ Procedure proc = word2ptr(Procedure, loadPointerRef(state, XR_PRED));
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

static uint64_t
hashStreamContent(IOSTREAM *s)
{ uint64_t hash = FNV1A_64_OFFSET;
  char buf[4096];
  size_t n;

  while( (n=Sfread(buf, 1, sizeof(buf), s)) > 0 )
  { for(size_t i=0; i<n; i++)
    { hash ^= (uint64_t)(unsigned char)buf[i];
      hash *= FNV1A_64_PRIME;
    }
  }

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
qlfSaveFileHash(atom_t name, IOSTREAM *fd)
{ qlfPutInt64((int64_t)atomFileContentHash(name), fd);
}


static uint64_t
qlfLoadFileHash(wic_state *state)
{ return (uint64_t)qlfGetInt64(state->wicFd);
}


/* Read from offset `offset` of the sources section.  The offset is read
   from the current stream.  Returns the current stream, which must be
   restored by the caller. */

static IOSTREAM *
enterSource(wic_state *state)
{ IOSTREAM *fd = state->wicFd;
  uint64_t offset = qlfGetUInt64(fd);
  uint64_t size = state->section[QS_SOURCES].size;

  if ( Sferror(fd) || offset > size )
  { qlfLoadError(state);
    return NULL;
  }
  if ( !seekSection(state, QS_SOURCES, offset, size-offset) )
    return NULL;
  state->wicFd = state->section[QS_SOURCES].fd;

  return fd;
}


static bool
qlfLoadSource(wic_state *state, SourceFile sf)
{ IOSTREAM *ofd = enterSource(state);

  if ( !ofd )
    return false;

  IOSTREAM *fd = state->wicFd;
  atom_t fname = Qgetc(fd) == 'F' ? loadFileName(state)
				  : (atom_t)qlfLoadError(state);
  (void)qlfLoadFileHash(state);
  double time = qlfGetDouble(fd);
  int ftype = Qgetc(fd);
  state->wicFd = ofd;

  if ( !fname )
    return false;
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
qlfActivateSource(wic_state *state)
{ struct sourceFile sf;

  if ( !qlfLoadSource(state, &sf) )
    return false;

  state->currentSource = lookupSourceFile(sf.name, true);
  PL_unregister_atom(sf.name);		/* locked with sourceFile */
  state->currentSource->mtime  = sf.mtime;
  state->currentSource->system = sf.system;
  state->currentSource->isfile = sf.isfile;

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
      { atom_t cname = loadAtomRef(state);

	if ( !cname )
	  return false;
	if ( !skip )
	  m->class = cname;

	continue;
      }
      case 'S':
      { atom_t sname = loadAtomRef(state);
	if ( !sname )
	  return false;
	Module s = lookupModule(sname);

	if ( !skip )
	  addSuperModule(m, s, 'Z');

	continue;
      }
      case 'E':
      { functor_t f = loadFunctorRef(state);

	if ( !f || arityFunctor(f) > MAXARITY )
	  return qlfError(state, "Invalid QLF export");
	if ( !skip )
	{ Procedure proc = lookupProcedure(f, LD->modules.source);

	  addNewHTableWP(LD->modules.source->public, f, proc);
	  if ( state->currentSource )
	    exportProcedureSource(state->currentSource, m, proc);
	} else if ( !lookupHTableWP(m->public, f) )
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
    { atom_t mname = loadAtomRef(state);
      int c = Qgetc(fd);

      if ( !mname )
	return false;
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
	{ Module m;
	  int line;

	  if ( !qlfActivateSource(state) )
	    return false;
	  line = qlfGetInt32(fd);
	  if ( Sferror(fd) )
	  { qlfLoadError(state);
	    goto out;
	  }
	  DEBUG(MSG_QLF_SECTION,
		Sdprintf("\tSource = %s:%d\n",
			 PL_atom_chars(state->currentSource->name), line));

	  m = lookupModule(mname);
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
    { if ( !qlfActivateSource(state) )
	return false;

      if ( module )
	*module = NULL;

      break;
    }
    default:
      return qlfLoadError(state);
  }

  int c;
  while ( (c=Qgetc(fd)) != 'X' )
  { if ( !loadStatement(state, c, skip) && (state->read_error || Sferror(fd)) )
      goto out;
  }
  rc = true;
out:
  if ( !GD->bootsession )
  { if ( rc )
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
  atom_t mname = loadAtomRef(state);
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
	     (state->read_error || Sferror(fd)) )
	{ LD->modules.source = om;
	  return false;
	}
    }
  }
}


static bool
loadInclude(DECL_LD wic_state *state, int skip)
{ IOSTREAM *ofd = enterSource(state);

  if ( !ofd )
    return false;

  IOSTREAM *fd = state->wicFd;
  atom_t owner=0, pn=0, fn=0;
  int line;
  double time;
  fid_t fid = PL_open_foreign_frame();
  term_t t = PL_new_term_ref();
  sourceloc loc;

  DEBUG(MSG_QLF_INCLUDE, Sdprintf("Loading include from %" PRId64 " ",
				  qlfOffset(state)));

  if ( Qgetc(fd) == 'L' && (fn=loadFileName(state)) )
  { (void)qlfLoadFileHash(state);
    owner = loadFileName(state);
    pn    = loadFileName(state);
  }
  line  = qlfGetInt32(fd);
  time  = qlfGetDouble(fd);
  state->wicFd = ofd;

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
Write wide character text as UTF-8.   Lengths in the .qlf file are always
in code points, which differs from the number of wchar_t objects if these
are 16 bits and the text contains surrogate pairs.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static size_t
wcharsCodePoints(const pl_wchar_t *s, size_t len)
{
#if SIZEOF_WCHAR_T == 2
  const pl_wchar_t *e = &s[len];
  size_t count = 0;

  while(s<e)
  { int c;

    s = get_wchar(s, &c);
    count++;
  }

  return count;
#else
  (void)s;
  return len;
#endif
}

static void
qlfPutWChars(const pl_wchar_t *s, size_t len, IOSTREAM *fd)
{ const pl_wchar_t *e = &s[len];
  IOENC oenc = fd->encoding;

  fd->encoding = ENC_UTF8;
  while(s<e)
  { int c;

    s = get_wchar(s, &c);
    if ( IS_UTF16_SURROGATE(c) )	/* lone: cannot be written */
      c = UTF8_MALFORMED_REPLACEMENT;
    Sputcode(c, fd);
  }
  fd->encoding = oenc;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
qlfPutStringW() writes the  length in code points,  followed by an
UTF-8 encoding of the text.  This is read by qlfGetStringW().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
qlfPutStringW(const pl_wchar_t *s, size_t len, IOSTREAM *fd)
{ if ( len == STR_NOLEN )
    len = wcslen(s);

  qlfPutInt64(wcharsCodePoints(s, len), fd);
  qlfPutWChars(s, len, fd);
}

static void
qlfPutUInt64(uint64_t i, IOSTREAM *fd)
{ do
  { int b = i&0x7f;

    i >>= 7;
    if ( !i )
      b |= 0x80;
    Sputc(b, fd);
  } while ( i );
}


static void
qlfPutInt64(int64_t n, IOSTREAM *fd)
{ qlfPutUInt64(zigzag_encode(n), fd);
}


static void
qlfPutUInt32(unsigned int i, IOSTREAM *fd)
{ do
  { int b = i&0x7f;

    i >>= 7;
    if ( !i )
      b |= 0x80;
    Sputc(b, fd);
  } while ( i );
}

void
qlfPutDouble(double f, IOSTREAM *fd)
{ unsigned char *cl = (unsigned char *)&f;
  unsigned int i;

  DEBUG(MSG_QLF_FLOAT, Sdprintf("qlfPutDouble(%f)\n", f));

  for(i=0; i<BYTES_PER_DOUBLE; i++)
    Sputc(cl[double_byte_order[i]], fd);
}


static inline void
put_le32(char *data, uint32_t v)
{ for(int i=0; i<4; i++, v >>= 8)
    data[i] = (char)(v&0xff);
}

static inline void
put_le64(char *data, uint64_t v)
{ put_le32(data, (uint32_t)v);
  put_le32(data+4, (uint32_t)(v>>32));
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


/* Create memory streams for the sections.  The symbol section only holds
   the definitions.  The number of symbols and their sizes are added by
   writeSections(). */

static bool
openOutputSection(qlf_section *sec)
{ if ( !(sec->fd = Sopenmem(&sec->data, &sec->size, "wb")) )
    return PL_no_memory();
  sec->fd->position = NULL;
  sec->fd->encoding = ENC_OCTET;

  return true;
}

static void
closeOutputSection(qlf_section *sec)
{ if ( sec->fd )
  { Sclose(sec->fd);
    sec->fd = NULL;
  }
  Sfree(sec->data);
  sec->data = NULL;
}

static bool
initSections(wic_state *state)
{ for(int i=0; i<QS_COUNT; i++)
  { if ( !openOutputSection(&state->section[i]) )
      return false;
  }
  if ( !openOutputSection(&state->bodies) )
    return false;
  state->wicFd			  = state->section[QS_STATEMENTS].fd;
  state->pred.def		  = NULL;
  state->currentSource		  = NULL;
  state->savedXRTable		  = newHTable(256);
  state->savedXRTable->free_symbol = freeXRSymbol;
  initBuffer(&state->savedXROffsets);
  initBuffer(&state->blocks);
  state->block_start		  = 0;

  return true;
}


static void
destroySections(wic_state *state)
{ if ( state->savedXRTable )
  { destroyHTable(state->savedXRTable);
    state->savedXRTable = NULL;
    discardBuffer(&state->savedXROffsets);
    discardBuffer(&state->blocks);
  }
  if ( state->pred.facts )
  { freeFactBuilder(state->pred.facts);
    state->pred.facts = NULL;
  }
  if ( state->idMap )
  { destroyHTable(state->idMap);
    state->idMap = NULL;
  }
  for(int i=0; i<QS_COUNT; i++)
    closeOutputSection(&state->section[i]);
  closeOutputSection(&state->bodies);
  state->wicFd = NULL;
}


/* Return the head of the symbol section in `sec`. */

static bool
symbolTable(wic_state *state, qlf_section *sec)
{ size_t *start = baseBuffer(&state->savedXROffsets, size_t);
  size_t count  = entriesBuffer(&state->savedXROffsets, size_t);
  size_t size   = state->section[QS_SYMBOLS].size;

  if ( count >= UINT32_MAX )
    return PL_representation_error("qlf_symbol_table");
  if ( !(sec->fd = Sopenmem(&sec->data, &sec->size, "wb")) )
    return PL_no_memory();
  sec->fd->position = NULL;
  qlfPutUInt32((uint32_t)count, sec->fd);
  for(size_t i=0; i<count; i++)
  { size_t end = i+1 == count ? size : start[i+1];

    if ( end-start[i] > UINT32_MAX )
      return PL_representation_error("qlf_symbol_size");
    qlfPutUInt32((uint32_t)(end-start[i]), sec->fd);
  }
  if ( Sfwrite(state->section[QS_SYMBOLS].data, 1, size, sec->fd) != size ||
       Sflush(sec->fd) < 0 )
    return PL_no_memory();
  if ( sec->size > UINT32_MAX )
    return PL_representation_error("qlf_symbol_table");

  return true;
}


/* Complete the current block.  While writing, all blocks are consecutive
   in state->bodies. */

static void
closeBlockAt(wic_state *state, size_t end)
{ if ( end > state->block_start )
  { qlf_block *b = &fetchBuffer(&state->blocks,
				entriesBuffer(&state->blocks, qlf_block)-1,
				qlf_block);

    b->content.size = end - state->block_start;
    state->block_start = end;
  }
}

static void
closeBlock(wic_state *state)
{ closeBlockAt(state, (size_t)Stell64(state->bodies.fd));
}

/* Add the body of `size` bytes that was just written to a block.  Returns
   the index of this block. */

static size_t
addBodyToBlock(wic_state *state, size_t offset, size_t size)
{ size_t count;

  if ( size >= QLF_BLOCK_SIZE )
    closeBlockAt(state, offset);
  if ( offset == state->block_start )	/* first of a new block */
  { qlf_block block = {0};

    addBuffer(&state->blocks, block, qlf_block);
  }
  count = entriesBuffer(&state->blocks, qlf_block);
  fetchBuffer(&state->blocks, count-1, qlf_block).bodies++;

  return count-1;
}

/* Get the data as we store it.  Must be freed if this is not `data`. */

static qlf_data
storedData(wic_state *state, char *data, size_t size)
{ qlf_data d = { .data = data, .size = size, .stored = size };

  if ( state->compress && size > 0 && size < 1024*1024*1024 )
  { uLongf len = compressBound((uLong)size);
    Bytef *buf;

    if ( (buf = malloc(len)) )
    { if ( compress2(buf, &len, (const Bytef*)data, (uLong)size, 6) == Z_OK &&
	   len < size )
      { d.data   = (char*)buf;
	d.stored = len;
      } else
      { free(buf);
      }
    }
  }

  return d;
}

/* Location in the file of the first block.  The sizes of the sections are
   known if we do not compress.  Returns 0 if we do not need to align. */

static int64_t
locationOfBlocks(wic_state *state, const qlf_section *symbols)
{ int64_t here;

  if ( state->compress || (here=Stell64(state->file)) < 0 )
    return 0;
  here += QLF_HEADER_SIZE;
  here += state->section[QS_SOURCES].size;
  here += symbols->size;
  here += state->section[QS_STATEMENTS].size;
  here += entriesBuffer(&state->blocks, qlf_block)*QLF_BLOCK_DESC_SIZE;

  return here;
}

static void
describeData(char *desc, const qlf_data *d)
{ put_le64(desc,    d->size);
  put_le64(desc+8,  d->stored);
  put_le64(desc+16, qlfChecksum(d->data, d->stored));
}

/* Turn the content of the blocks into what we must store and describe them
   in QS_BLOCKS. */

static bool
storeBlocks(wic_state *state, const qlf_section *symbols)
{ qlf_block *blocks = baseBuffer(&state->blocks, qlf_block);
  size_t count = entriesBuffer(&state->blocks, qlf_block);
  char *data = state->bodies.data;
  IOSTREAM *fd = state->section[QS_BLOCKS].fd;
  int64_t here = locationOfBlocks(state, symbols);

  for(size_t i=0; i<count; i++)
  { char desc[QLF_BLOCK_DESC_SIZE];
    size_t size = blocks[i].content.size;

    blocks[i].content = storedData(state, data, size);
    data += size;
    describeData(desc, &blocks[i].content);
    if ( here && size >= QLF_BLOCK_SIZE )
      blocks[i].padding = (uint32_t)(-(uint64_t)here%QLF_ALIGN);
    here += here ? blocks[i].padding+size : 0;
    put_le64(&desc[QLF_DESC_SIZE], blocks[i].bodies);
    put_le64(&desc[QLF_DESC_SIZE+8], blocks[i].padding);
    Sfwrite(desc, 1, sizeof(desc), fd);
  }

  return Sflush(fd) == 0 || PL_no_memory();
}

static void
writeData(IOSTREAM *fd, qlf_data *d, const char *data)
{ Sfwrite(d->data, 1, d->stored, fd);
  if ( d->data != data )
    free(d->data);
  d->data = NULL;
}

/* Write the section table, the sections and the blocks to the file. */

static bool
writeSections(wic_state *state)
{ IOSTREAM *fd = state->file;
  qlf_section symbols = {0};
  bool rc = false;

  closeBlock(state);
  if ( Sflush(state->bodies.fd) < 0 || Sferror(state->bodies.fd) )
    return PL_no_memory();
  for(int i=0; i<QS_COUNT; i++)
  { if ( Sflush(state->section[i].fd) < 0 || Sferror(state->section[i].fd) )
      return PL_no_memory();
  }

  if ( symbolTable(state, &symbols) && storeBlocks(state, &symbols) )
  { const size_t table = QS_COUNT*QLF_DESC_SIZE;
    char header[QLF_HEADER_SIZE];
    qlf_data stored[QS_COUNT];
    qlf_block *blocks = baseBuffer(&state->blocks, qlf_block);
    size_t count = entriesBuffer(&state->blocks, qlf_block);
    const char *data = state->bodies.data;

#define OUTPUT_SECTION(i) ((i) == QS_SYMBOLS ? &symbols : &state->section[i])
    for(int i=0; i<QS_COUNT; i++)
    { const qlf_section *sec = OUTPUT_SECTION(i);

      stored[i] = storedData(state, sec->data, sec->size);
      describeData(&header[i*QLF_DESC_SIZE], &stored[i]);
    }
    put_le64(&header[table], qlfChecksum(header, table));
    Sfwrite(header, 1, sizeof(header), fd);

    for(int i=0; i<QS_COUNT; i++)
      writeData(fd, &stored[i], OUTPUT_SECTION(i)->data);
#undef OUTPUT_SECTION
    for(size_t i=0; i<count; i++)
    { static const char padding[QLF_ALIGN] = {0};

      Sfwrite(padding, 1, blocks[i].padding, fd);
      writeData(fd, &blocks[i].content, data);
      data += blocks[i].content.size;
    }
    rc = !Sferror(fd);
  }

  if ( symbols.fd )
    Sclose(symbols.fd);
  Sfree(symbols.data);

  return rc;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
XR (External Reference) table handling.  The table contains atoms, functors
and various types of pointers (Module, Procedure, SourceFile and blob
type) and maps these to the number of the symbol.  The functions
<type>Symbol() return the number for an object, adding its definition to
the symbols section if this is a new object.  The symbols to which a
definition refers must be added first because definitions are written as a
whole and may only refer to older symbols.

For this to work, atom_t and functor_t may not conflict with pointers.  We
assume -as in many other places in the code- that pointers are 4-byte
aligned.  The key for an atom or functor is or-ed with 0x1 to avoid
conflict with pointers.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define constant2key(w) ((table_key_t)((word)(w)|0x1))

static inline uint32_t
savedSymbol(wic_state *state, table_key_t key)
{ GET_LD

  return (uint32_t)lookupHTable(state->savedXRTable, key);
}


/* Start the definition of a new symbol.  Its data must be written to the
   returned stream immediately after this. */

static IOSTREAM *
addSymbol(wic_state *state, table_key_t key, int type, uint32_t *idp)
{ GET_LD
  IOSTREAM *fd = state->section[QS_SYMBOLS].fd;
  size_t offset = (size_t)Stell64(fd);

  addBuffer(&state->savedXROffsets, offset, size_t);
  *idp = (uint32_t)entriesBuffer(&state->savedXROffsets, size_t);
  addNewHTable(state->savedXRTable, key, *idp);
  Sputc(type, fd);

  return fd;
}


static uint32_t
blobTypeSymbol(wic_state *state, PL_blob_t *type)
{ uint32_t id;

  if ( !(id = savedSymbol(state, ptr2key(type))) )
  { IOSTREAM *fd = addSymbol(state, ptr2key(type), XR_BLOB_TYPE, &id);

    Sfputs(type->name, fd);
  }

  return id;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Save the content of a blob.  As the `save` function may save atoms using
PL_qlf_put_atom() we must write to a temporary stream.

(*) If the blob type defines a `save` function that returns an error, we
currently have no way to propagate this. As a quick fix we set the error
on the stream. That will eventually   re-raise  the exception, currently
when the stream is closed.  Future   versions  should  propagate errors.
Unfortunalely the Prolog code using this (qsave_program/2 and especially
qcompile/2) do not implement proper exception handling and recovery.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static bool
saveBlob(wic_state *state, Atom a, char **data, size_t *size)
{ IOSTREAM *fd = state->wicFd;
  IOSTREAM *tmp = Sopenmem(data, size, "wb");
  term_t ex;
  bool rc;

  if ( !tmp )
  { Sseterr(state->file, SIO_FERR, "No memory to save blob");
    return false;
  }
  tmp->position = NULL;
  tmp->encoding = ENC_OCTET;
  state->wicFd = tmp;
  rc = (*a->type->save)(a->atom, tmp);
  state->wicFd = fd;

  if ( !rc )
  { if ( (ex=PL_exception(0)) )		/* see (*) */
    { Sset_exception(state->file, ex);
      PL_clear_exception();
    } else
    { Sdprintf("Blob save hook for type %s failed\n",  a->type->name);
      Sseterr(state->file, SIO_FERR, "Failed to save blob");
    }
  }
  Sclose(tmp);

  return rc;
}


static uint32_t
atomSymbol(wic_state *state, atom_t w)
{ GET_LD
  table_key_t key = constant2key(w);
  uint32_t id;
  atom_t mapped;
  Atom a = atomValue(w);
  static PL_blob_t *text_blob;

  if ( a->type->load && state->pred.def )
    state->pred.flags |= PRED_BLOBS;
  if ( (id = savedSymbol(state, key)) )
    return id;

  DEBUG(MSG_QLF_XR, Sdprintf("REG: %s\n", stringAtom(w)));
  PL_register_atom(w);			/* see freeXRSymbol() */
  if ( w == ATOM_nil )
  { addSymbol(state, key, XR_NIL, &id);
    return id;
  }
  if ( w == ATOM_dot )
  { addSymbol(state, key, XR_CONS, &id);
    return id;
  }

  if ( state->idMap &&
       (mapped = (atom_t)lookupHTable(state->idMap, (table_key_t)w)) )
  { assert(isAtom(mapped));
    w = mapped;
  }

  if ( !text_blob )
    text_blob = PL_find_blob_type("text");

  a = atomValue(w);
  if ( a->type != text_blob )
  { uint32_t type = blobTypeSymbol(state, a->type);
    char *data = NULL;
    size_t size = 0;

    if ( a->type->save )
      saveBlob(state, a, &data, &size);

    IOSTREAM *fd = addSymbol(state, key, XR_BLOB, &id);
    qlfPutUInt32(type, fd);
    if ( a->type->save )
    { Sfwrite(data, 1, size, fd);
      Sfree(data);
    } else
    { Sfwrite(a->name, 1, a->length, fd);
    }
  } else
  { Sfwrite(a->name, 1, a->length, addSymbol(state, key, XR_ATOM, &id));
  }

  return id;
}


static uint32_t
functorSymbol(wic_state *state, functor_t f)
{ GET_LD
  table_key_t key = constant2key(f);
  uint32_t id;

  if ( !(id = savedSymbol(state, key)) )
  { functor_t mapped;

    if ( state->idMap &&
	 (mapped = (functor_t)lookupHTable(state->idMap, (table_key_t)f)) )
      f = mapped;

    FunctorDef fdef = valueFunctor(f);
    uint32_t name = atomSymbol(state, fdef->name);
    IOSTREAM *fd  = addSymbol(state, key, XR_FUNCTOR, &id);

    qlfPutUInt32(name, fd);
    qlfPutInt64(fdef->arity, fd);
  }

  return id;
}


static uint32_t
moduleSymbol(wic_state *state, Module m)
{ uint32_t id;

  if ( !m )
    return 0;

  if ( !(id = savedSymbol(state, ptr2key(m))) )
  { uint32_t name = atomSymbol(state, m->name);

    qlfPutUInt32(name, addSymbol(state, ptr2key(m), XR_MODULE, &id));
  }

  return id;
}


static uint32_t
procSymbol(wic_state *state, Procedure p)
{ uint32_t id;

  if ( !(id = savedSymbol(state, ptr2key(p))) )
  { uint32_t functor = functorSymbol(state, p->definition->functor->functor);
    uint32_t module  = moduleSymbol(state, p->definition->module);
    IOSTREAM *fd     = addSymbol(state, ptr2key(p), XR_PRED, &id);

    qlfPutUInt32(functor, fd);
    qlfPutUInt32(module, fd);
  }

  return id;
}


/* Save a reference to an object to the current stream */

static inline void
saveAtomRef(wic_state *state, atom_t a)
{ qlfPutUInt32(atomSymbol(state, a), state->wicFd);
}

static inline void
saveFunctorRef(wic_state *state, functor_t f)
{ qlfPutUInt32(functorSymbol(state, f), state->wicFd);
}


/* Save an atomic value */

#define saveValue(state, w) LDFUNC(saveValue, state, w)
static void
saveValue(DECL_LD wic_state *state, word w)
{ IOSTREAM *fd = state->wicFd;

  if ( isTaggedInt(w) )			/* TBD: switch */
  { Sputc(0x80|XV_INT, fd);
    qlfPutInt64(valInt(w), fd);
  } else if ( isFloat(w) )
  { Sputc(0x80|XV_FLOAT, fd);
    qlfPutDouble(valFloat(w), fd);
#if O_STRING
  } else if ( isString(w) )
  { char *s;
    pl_wchar_t *ws;
    size_t len;

    if ( (s = getCharsString(w, &len)) )
    { Sputc(0x80|XV_STRING, fd);
      qlfPutString(s, len, fd);
    } else if ( (ws=getCharsWString(w, &len)) )
    { Sputc(0x80|XV_STRING_UTF8, fd);
      qlfPutStringW(ws, len, fd);
    }
#endif /* O_STRING */
  } else if ( w == ATOM_nil )
  { Sputc(0x80|XV_NIL, fd);
  } else if ( w == ATOM_dot )
  { Sputc(0x80|XV_CONS, fd);
  } else
  { assert(isAtom(w));
    qlfPutUInt32(XV_SYMBOL+atomSymbol(state, word2atom(w)), fd);
  }
}


static inline int
src_file_status(const SourceFile f)
{ if ( f->isfile )
    return f->system ? 's' : 'u';
  else
    return f->system ? 'S' : 'U';
}

static uint32_t
sourceFileSymbol(wic_state *state, SourceFile f)
{ uint32_t id;

  if ( !f )
    return 0;

  if ( !(id = savedSymbol(state, ptr2key(f))) )
  { uint32_t name = atomSymbol(state, f->name);
    IOSTREAM *fd  = addSymbol(state, ptr2key(f), XR_FILE, &id);

    Sputc(src_file_status(f), fd);
    qlfPutUInt32(name, fd);
    qlfPutDouble(f->mtime, fd);
  }

  return id;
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

      Sputc(0x80|XV_VAR, fd);
      qlfPutInt64(id, fd);
    } else
    { Word q = argTermP(*t, 0);
      size_t n, arity = arityFunctor(f);

      Sputc(0x80|XV_TERM, fd);
      saveFunctorRef(state, f);
      for(n=0; n < arity; n++, q++)
	do_save_qlf_term(state, q);
    }
  } else
  { assert(isAtomic(*t));
    saveValue(state, *t);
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
	Sdprintf(" from %ld ... ", (long)Stell64(fd)));

  options.functor = FUNCTOR_dvard1;
  options.on_attvar = AV_SKIP;
  options.singletons = false;		/* TBD: true may be better! */
  options.numbered_check = true;	/* otherwise may be wrong */

  if ( (nvars = numberVars(t, &options, 0)) != NV_ERROR )
  { qlfPutInt64(nvars, fd);
    do_save_qlf_term(state, valTermRef(t));	/* TBD */
    DEBUG(MSG_QLF_TERM, Sdprintf("to %d\n", (long)Stell64(fd)));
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

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
writeWicClause() writes  a  clause  to  the  .qlf  file.   For  predicate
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
writeWicClause(wic_state *state, Clause clause)
{ GET_LD
  IOSTREAM *fd = state->bodies.fd;
  IOSTREAM *ofd = state->wicFd;
  uint32_t owner  = 0;
  uint32_t source = 0;
  int64_t line    = 0;
  Code bp, ep;
  vm_wlabel_state lstate;

  if ( !state->obfuscate )
  { owner  = sourceFileSymbol(state, indexToSourceFile(clause->owner_no));
    source = sourceFileSymbol(state, indexToSourceFile(clause->source_no));
    line   = clause->line_no;
  }

  state->wicFd = fd;
  if ( state->pred.clauses++ == 0 )
  { state->pred.owner  = state->pred.first_owner  = owner;
    state->pred.source = state->pred.first_source = source;
  }
  if ( owner != state->pred.owner || source != state->pred.source )
  { qlfPutUInt64(0, fd);
    qlfPutUInt32(owner, fd);
    qlfPutUInt32(source, fd);
    if ( owner != state->pred.owner )
      state->pred.flags |= PRED_MULTI_OWNER;
    state->pred.owner  = owner;
    state->pred.source = source;
  }
  qlfPutUInt64(zigzag_encode(line-state->pred.line)+1, fd);
  state->pred.line = line;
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

    DEBUG(MSG_QLF_VMI, Sdprintf("\t%s at %ld\n", codeTable[op].name, (long)Stell64(fd)));
    for(n=0; ats[n]; n++)
    { switch(ats[n])
      { case CA1_PROC:
	{ Procedure p = code2ptr(Procedure, *bp++);
	  qlfPutUInt32(procSymbol(state, p), fd);
	  break;
	}
	case CA1_LPROC:
	{ Procedure p = code2ptr(Procedure, *bp++);
	  saveFunctorRef(state, p->definition->functor->functor);
	  break;
	}
	case CA1_MODULE:
	{ Module m = code2ptr(Module, *bp++);	/* can be NULL, see I_CALLATMV */
	  qlfPutUInt32(moduleSymbol(state, m), fd);
	  break;
	}
	case CA1_FUNC:
	{ functor_t f = (functor_t) *bp++;
	  saveFunctorRef(state, f);
	  break;
	}
	case CA1_AFUNC:
	{ functor_t f = functorArithFunction((unsigned int)*bp++);
	  saveFunctorRef(state, f);
	  break;
	}
	case CA1_DATA:
	{ word xr = code2word(*bp++);
	  saveValue(state, xr);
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

	    assert(*s == 'W');

	    qlfPutInt64(wcharsCodePoints(w, l), fd);
	    Sputc('W', fd);
	    qlfPutWChars(w, l, fd);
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

	  DEBUG(MSG_QLF_VMI, Sdprintf("Saved MPZ to %ld\n", (long)Stell64(fd)));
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

	  DEBUG(MSG_QLF_VMI, Sdprintf("Saved MPQ to %ld\n", (long)Stell64(fd)));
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
  state->wicFd = ofd;
}


		/********************************
		*         COMPILATION           *
		*********************************/

/* Predicates whose clauses are facts that fit in a table are collected in
   state->pred.facts.  If we get a clause that does not fit or there are not
   enough facts, writeFactsAsClauses() writes them as normal clauses. */

static void
openFactsWic(wic_state *state, Definition def)
{ if ( !state->obfuscate &&
       isoff(def, P_MULTIFILE|P_THREAD_LOCAL) &&
       !needsSupervisorPrefix(def) )
    state->pred.facts = newFactBuilder(def->functor->arity, false);
}

static void
writeFactsAsClauses(wic_state *state)
{ FactBuilder fb = state->pred.facts;
  size_t rows = factBuilderRows(fb);

  state->pred.facts = NULL;
  if ( rows > 0 )
  { tmp_buffer image, buf;
    char *data;
    size_t size;
    FactTable ft;

    initBuffer(&image);
    initBuffer(&buf);
    factImage(fb, (Buffer)&image);
    size = entriesBuffer(&image, char);
    if ( !(data = malloc(size)) )
      outOfCore();
    memcpy(data, baseBuffer(&image, char), size);
    discardBuffer(&image);
    if ( !(ft=openFactTable(state->pred.def, data, size, false, free, data)) )
      outOfCore();			/* we just created it */
    for(size_t row=0; row<rows; row++)
    { if ( !factClause(ft, row, (Buffer)&buf) )
	outOfCore();
      Clause clause = baseBuffer(&buf, struct clause);

      clause->owner_no  = state->pred.owner_no;
      clause->source_no = state->pred.source_no;
      writeWicClause(state, clause);
    }
    discardBuffer(&buf);
    freeFactTable(ft);
  }
  freeFactBuilder(fb);
}

static void
saveWicClause(wic_state *state, Clause clause)
{ FactBuilder fb;

  if ( (fb=state->pred.facts) )
  { if ( factBuilderRows(fb) == 0 )
    { state->pred.owner_no  = clause->owner_no;
      state->pred.source_no = clause->source_no;
    }
    if ( clause->owner_no == state->pred.owner_no &&
	 clause->source_no == state->pred.source_no &&
	 addFact(fb, clause) )
      return;
    writeFactsAsClauses(state);
  }
  writeWicClause(state, clause);
}

/* Write the fact table as the body of the predicate */

static void
writeFacts(wic_state *state)
{ FactBuilder fb = state->pred.facts;
  size_t threshold = ison(state->pred.def, P_DYNAMIC)
			? GD->facts.dynamic_threshold : GD->facts.threshold;

  if ( factBuilderRows(fb) == 0 || factBuilderRows(fb) <= threshold )
  { writeFactsAsClauses(state);
  } else
  { tmp_buffer image;

    initBuffer(&image);
    factImage(fb, (Buffer)&image);
    if ( !state->compress )		/* indexes compress badly */
      addFactIndex(state->pred.def, (Buffer)&image);
    Sfwrite(baseBuffer(&image, char), 1, entriesBuffer(&image, char),
	    state->bodies.fd);
    discardBuffer(&image);
    state->pred.flags  |= PRED_FACTS;
    state->pred.clauses = (uint32_t)factBuilderRows(fb);
    state->pred.first_owner =
      sourceFileSymbol(state, indexToSourceFile(state->pred.owner_no));
    state->pred.first_source =
      sourceFileSymbol(state, indexToSourceFile(state->pred.source_no));
    state->pred.facts = NULL;
    freeFactBuilder(fb);
  }
}

/* Clauses are written to state->bodies.  The statement that refers to them is
   written when the predicate is complete. */

static void
closePredicateWic(wic_state *state)
{ if ( state->pred.def )
  { if ( state->pred.facts )
      writeFacts(state);

    IOSTREAM *fd = state->section[QS_STATEMENTS].fd;
    size_t offset = (size_t)state->pred.offset;
    size_t end = (size_t)Stell64(state->bodies.fd);
    size_t size = end-offset;
    size_t block = 0;

    if ( size > 0 )
    { block = addBodyToBlock(state, offset, size);
      offset -= state->block_start;
      if ( end-state->block_start >= QLF_BLOCK_SIZE )
	closeBlock(state);
    } else
    { offset = 0;
    }

    if ( state->pred.module )
    { Sputc('O', fd);
      qlfPutUInt32(state->pred.module, fd);
    } else
    { Sputc('P', fd);
    }
    qlfPutUInt32(state->pred.functor, fd);
    qlfPutUInt32(state->pred.flags, fd);
    qlfPutUInt32(state->pred.clauses, fd);
    if ( state->pred.clauses )
    { qlfPutUInt32(state->pred.first_owner, fd);
      qlfPutUInt32(state->pred.first_source, fd);
    }
    qlfPutUInt64(block, fd);
    qlfPutUInt64(offset, fd);
    qlfPutUInt64(size, fd);

    state->pred.def = NULL;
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
free_part_modules(wic_state *state)
{ while(state->part_module)
    pop_part_module(state);
}

#define openPredicateWic(state, def, sclass) \
	LDFUNC(openPredicateWic, state, def, sclass)

static void
openPredicateWic(DECL_LD wic_state *state, Definition def, atom_t sclass)
{ if ( def != state->pred.def )
  { closePredicateWic(state);
    memset(&state->pred, 0, sizeof(state->pred));
    state->pred.def     = def;
    state->pred.module  = wic_load_module(state, def)
				? 0 : atomSymbol(state, def->module->name);
    state->pred.functor = functorSymbol(state, def->functor->functor);
    state->pred.flags   = predicateFlags(def, sclass);
    state->pred.offset  = Stell64(state->bodies.fd);
    openFactsWic(state, def);
  }
}


static bool
putMagic(const char *s, IOSTREAM *fd)
{ for(; *s; s++)
    Sputc(*s, fd);
  Sputc(EOS, fd);

  succeed;
}


/* The part of the header that is the same for all versions */

static void
writeHeader(wic_state *state, const char *magic, const char *path)
{ IOSTREAM *fd = state->file;

  putMagic(magic, fd);
  qlfPutInt64(PL_QLF_VERSION, fd);
  qlfPutInt64(VM_SIGNATURE, fd);
  qlfPutString(path, STR_NOLEN, fd);
}


static bool
writeWicHeader(wic_state *state)
{ state->compress = true;		/* state file is stored in the zip */
  writeHeader(state, saveMagic,
	      systemDefaults.home ? systemDefaults.home : "<no home>");

  return initSections(state);
}


static bool
writeWicTrailer(wic_state *state)
{ bool rc;

  closePredicateWic(state);
  rc = writeSections(state);
  destroySections(state);
  state->file = NULL;
  if ( state->wicFile )
  { remove_string(state->wicFile);
    state->wicFile = NULL;
  }

  return rc;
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

  DEBUG(MSG_QLF_IMPORT, Sdprintf("Save %s import %s from %ld\n",
				 PL_atom_chars(strength), procedureName(proc),
				 (long)Stell64(state->wicFd)));
  Sputc('I', state->wicFd);
  qlfPutUInt32(procSymbol(state, proc), state->wicFd);
  qlfPutInt64(flags, state->wicFd);

  succeed;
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
  if ( !file && state->file )
    name = fileNameStream(state->file);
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


/* Add the source from the current location to `list`. */

#define qlfSourceInfo(state, list) LDFUNC(qlfSourceInfo, state, list)

static bool
qlfSourceInfo(DECL_LD wic_state *state, term_t list)
{ IOSTREAM *s = state->wicFd;
  term_t head = PL_new_term_ref();
  term_t tmp  = PL_new_term_ref();
  atom_t fname;
  functor_t type;
  int c;

  switch((c=Sgetc(s)))
  { case 'F': type = FUNCTOR_source2;     break;
    case 'L': type = FUNCTOR_include2;    break;
    case 'D': type = FUNCTOR_dependency2; break;
    default:
      return qlfLoadError(state);
  }
  fname = loadFileName(state);		/* the hash follows the name in */
  uint64_t hash = qlfLoadFileHash(state); /* every one of the three */
  if ( c == 'F' )
  { (void)qlfGetDouble(s);		/* time */
    (void)Qgetc(s);			/* system */
  } else if ( c == 'L' )
  { (void)qlfGetString(s, NULL);	/* owner */
    (void)qlfGetString(s, NULL);	/* parent */
    (void)qlfGetInt64(s);		/* line */
    (void)qlfGetDouble(s);		/* time */
  }
  if ( !fname || Sferror(s) )
    return qlfError(state, "Invalid QLF source");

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
    { atom_t mname = loadAtomRef(state);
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
	  { atom_t class = loadAtomRef(state);
	    if ( !class || !PL_unify_atom(av+1, class) )
	      return false;
	    continue;
	  }
	  case 'S':		/* super */
	  { if ( !loadAtomRef(state) )
	      return false;
	    continue;
	  }
	  case 'E':
	  { functor_t f = loadFunctorRef(state);

	    if ( f && PL_unify_list(extail, head, extail) &&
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
  bool rval = false;
  wic_state state;

  memset(&state, 0, sizeof(state));
  initBuffer(&state.blocks);
  state.wicFile = (char*)file;

  if ( !open_qlf_file(file, &s) )
    return false;
  state.file = state.wicFd = s;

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
  { if ( !pushPathTranslation(&state, file, 0) ||
	 !readSections(&state, minfo ? QS_STATEMENTS : QS_SOURCES) )
      goto out;
  }

  if ( minfo && !qlfModuleInfo(&state, minfo) )
    goto out;

  if ( files0 )
  { term_t files = PL_copy_term_ref(files0);

    state.wicFd = state.section[QS_SOURCES].fd;
    while( !atEndOfSection(state.wicFd) )
    { if ( !qlfSourceInfo(&state, files) )
	goto out;
    }

    rval = PL_unify_nil(files);
  } else
    rval = true;

out:
  if ( minfo || files0 )
    popPathTranslation(&state);
  closeSections(&state);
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

/** '$qlf_verify'(+File) is det.
 *
 * Verify all checksums of a .qlf file.  Raises an exception if the file
 * is damaged or not compatible with the current version.
 */

static
PRED_IMPL("$qlf_verify", 1, qlf_verify, 0)
{ char *name;
  IOSTREAM *s;
  wic_state *state;

  if ( !PL_get_file_name(A1, &name, PL_FILE_ABSOLUTE) ||
       !open_qlf_file(name, &s) )
    return false;

  state = newLoadState(s);
  state->wicFile = store_string(name);
  state->verify  = QLF_VERIFY_LOAD;
  mapLoadFile(state);
  bool rc = ( qlfIsCompatible(state, qlfMagic) &&
	      qlfGetString(state->wicFd, NULL) != NULL && /* path */
	      readSections(state, QS_BLOCKS) );
  releaseLoadState(state);
  Sclose(s);

  return rc;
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
qlfOpen(term_t file)
{ char *name;
  char *absname;
  char tmp[PATH_MAX];
  IOSTREAM *out;
  wic_state *state;

  if ( !PL_get_file_name(file, &name, 0) ||
       !(absname = AbsoluteFile(name, tmp, sizeof(tmp))) )
    return NULL;

  if ( !(out = Sopen_file(name, "wbr")) )
  { PL_error(NULL, 0, NULL, ERR_PERMISSION, ATOM_write, ATOM_file, file);
    return NULL;
  }

  state = allocHeapOrHalt(sizeof(*state));
  memset(state, 0, sizeof(*state));
  state->wicFile = store_string(name);
  state->mkWicFile = store_string(name);
  state->file = out;
  writeHeader(state, qlfMagic, absname);
  if ( !initSections(state) )
  { destroySections(state);
    Sclose(out);
    remove_string(state->wicFile);
    remove_string(state->mkWicFile);
    freeHeap(state, sizeof(*state));
    return NULL;
  }

  return state;
}


#define qlfClose(state) LDFUNC(qlfClose, state)
static bool
qlfClose(DECL_LD wic_state *state)
{ int rc;

  closePredicateWic(state);
  bool written = writeSections(state);
  if ( !written && Sferror(state->file) && !PL_exception(0) )
    reportStreamError(state->file);
  rc = Sclose(state->file);
  state->file = NULL;
  destroySections(state);
  if ( (!written || rc != 0) && !PL_exception(0) )
    qlfError(state, "Cannot write QLF file");
  if ( state->wicFile )
  { remove_string(state->wicFile);
    state->wicFile = NULL;
  }
  if ( state->mkWicFile )
  { remove_string(state->mkWicFile);
    state->mkWicFile = NULL;
  }

  LD->qlf.write_state = state->parent;
  free_part_modules(state);
  freeHeap(state, sizeof(*state));

  return written && rc == 0;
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

  mapLoadFile(state);
  if ( !qlfIsCompatible(state, qlfMagic) )
    return false;

  if ( !pushPathTranslation(state, absloadname, 0) )
  { popPathTranslation(state);
    return false;
  }

  rval = ( readSections(state, QS_BLOCKS) &&
	   qlfLoadIncludes(state, false) &&
	   loadPart(state, module, false) );
  if ( !finishLoadState(state) )
    rval = false;

  return rval;
}


static bool
qlfSaveFileName(atom_t name, IOSTREAM *fd)
{ GET_LD
  PL_chars_t text;

  PL_STRINGS_MARK();
  get_atom_text(name, &text);
  PL_mb_text(&text, REP_UTF8);
  qlfPutString(text.text.t, text.length, fd);
  PL_STRINGS_RELEASE();

  return true;
}


/* Start a record of type `type` for file `name` in the sources.  If
   `ref` is true, write a reference to it to the statements. */

static IOSTREAM *
qlfAddSource(wic_state *state, int type, atom_t name, bool ref)
{ IOSTREAM *fd = state->section[QS_SOURCES].fd;

  if ( ref )
  { Sputc(type, state->wicFd);
    qlfPutUInt64(Stell64(fd), state->wicFd);
  }
  Sputc(type, fd);
  qlfSaveFileName(name, fd);
  qlfSaveFileHash(name, fd);

  return fd;
}


static bool
qlfSaveSource(wic_state *state, SourceFile f)
{ IOSTREAM *fd = qlfAddSource(state, 'F', f->name, true);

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
  push_part_module(state, m);
  Sputc('Q', fd);
  Sputc('M', fd);
  saveAtomRef(state, m->name);

  if ( m->file )
  { qlfSaveSource(state, m->file);
    qlfPutInt64(m->line_no, fd);
  } else
  { Sputc('-', fd);
  }

  Sputc('C', fd);
  saveAtomRef(state, m->class);
  for(c=m->supers; c; c=c->next)
  { Module s = c->value;

    Sputc('S', fd);
    saveAtomRef(state, s->name);
  }

  DEBUG(MSG_QLF_SECTION, Sdprintf("MODULE %s\n", stringAtom(m->name)));
  FOR_TABLE(m->public, name, value)
  { functor_t f = (functor_t)name;

    DEBUG(MSG_QLF_EXPORT,
	  Sdprintf("Exported %s/%d\n",
		   stringAtom(nameFunctor(f)),
		   arityFunctor(f)));
    Sputc('E', fd);
    saveFunctorRef(state, f);
  }

  Sputc('X', fd);

  succeed;
}


#define qlfStartSubModule(state, m) LDFUNC(qlfStartSubModule, state, m)
static bool
qlfStartSubModule(DECL_LD wic_state *state, Module m)
{ IOSTREAM *fd = state->wicFd;

  closePredicateWic(state);
  push_part_module(state, m);
  Sputc('M', fd);
  saveAtomRef(state, m->name);

  succeed;
}


static bool
qlfStartFile(wic_state *state, SourceFile f)
{ GET_LD
  IOSTREAM *fd = state->wicFd;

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
  { IOSTREAM *fd = qlfAddSource(state, 'L', fn, true);

    DEBUG(MSG_QLF_INCLUDE, Sdprintf("Saving include of %s\n",
				    PL_atom_chars(fn)));
    qlfSaveFileName(owner, fd);
    qlfSaveFileName(pn, fd);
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
  { qlfAddSource(state, 'D', file, false);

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
PRED_IMPL("$qlf_open", 1, qlf_open, 0)
{ PRED_LD
  wic_state *state = qlfOpen(A1);

  if ( state )
  { state->parent = LD->qlf.write_state;
    LD->qlf.write_state = state;

    return true;
  }

  return false;
}


static
PRED_IMPL("$qlf_close", 0, qlf_close, 0)
{ PRED_LD
  wic_state *state;

  if ( (state=LD->qlf.write_state) )
    return qlfClose(state);

  succeed;
}


/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
$qlf_load(:Stream, -ModuleOut)

Load QLF data from Stream.

@param	ModuleOut is unified to an atom holding the name of the
	loaded module or the integer 0 if the loaded object is
	not a module.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

static
PRED_IMPL("$qlf_load", 2, qlf_load, PL_FA_TRANSPARENT)
{ GET_LD
  term_t qstream = A1;
  term_t module = A2;
  Module m, oldsrc = LD->modules.source;
  bool rval;
  term_t stream = PL_new_term_ref();
  IOSTREAM *fd;
  IOENC saved_enc;
  wic_state *state;

  m = oldsrc;
  if ( !PL_strip_module(qstream, &m, stream) )
    return false;
  if ( !PL_get_stream_handle(stream, &fd) )
    return false;

  state = newLoadState(fd);
  saved_enc = fd->encoding;
  fd->encoding = ENC_OCTET;
  LD->modules.source = m;
  rval = qlfLoad(state, &m);
  LD->modules.source = oldsrc;
  fd->encoding = saved_enc;

  releaseLoadState(state);
  if ( PL_exception(0) )
  { PL_release_stream_noerror(fd);
    return false;
  }

  if ( PL_release_stream(fd) && rval )
  { if ( m )
      return PL_unify_atom(module, m->name);

    return PL_unify_integer(module, 0);
  }

  return false;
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
    state->file = fd;
    if ( !writeWicHeader(state) )
    { destroySections(state);
      freeHeap(state, sizeof(*state));
      return false;
    }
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
  { bool rc = writeWicTrailer(state);

    LD->qlf.write_state = state->parent;
    free_part_modules(state);
    freeHeap(state, sizeof(*state));

    return rc;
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
PRED_IMPL("$add_directive_wic", 1, add_directive_wic, PL_FA_TRANSPARENT)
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
  state->file = fd;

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
  free_part_modules(state);
  freeHeap(state, sizeof(*state));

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
    destroySections(state);

    LD->qlf.write_state = state->parent;
    free_part_modules(state);
    freeHeap(state, sizeof(*state));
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

  saveAtomRef(LD->qlf.write_state, a);
  return true;
}


int
PL_qlf_get_atom(IOSTREAM *s, atom_t *a)
{ GET_LD

  if ( !LD->qlf.read_state || s != LD->qlf.read_state->wicFd )
  { fatalError("PL_qlf_get_atom() can only be used "
	       "from a blob load function");
    return false;
  }

  return (*a = loadAtomRef(LD->qlf.read_state)) != 0;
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
  PRED_DEF("$qlf_verify",	    1, qlf_verify,	     0)
  PRED_DEF("$qlf_is_compatible",    1, qlf_is_compatible,    0)
  PRED_DEF("$qlf_sources",	    2, qlf_sources,	     0)
  PRED_DEF("$file_hash",	    2, file_hash,	     0)
  PRED_DEF("$qlf_module",	    2, qlf_module,	     0)
  PRED_DEF("$qlf_load",		    2, qlf_load,	     PL_FA_TRANSPARENT)
  PRED_DEF("$add_directive_wic",    1, add_directive_wic,    PL_FA_TRANSPARENT)
  PRED_DEF("$qlf_start_module",	    1, qlf_start_module,     0)
  PRED_DEF("$qlf_start_sub_module", 1, qlf_start_sub_module, 0)
  PRED_DEF("$qlf_start_file",	    1, qlf_start_file,	     0)
  PRED_DEF("$qlf_current_source",   1, qlf_current_source,   0)
  PRED_DEF("$qlf_include",          5, qlf_include,          0)
  PRED_DEF("$qlf_dependency",       1, $qlf_dependency,      0)
  PRED_DEF("$qlf_end_part",	    0, qlf_end_part,	     0)
  PRED_DEF("$qlf_open",		    1, qlf_open,	     0)
  PRED_DEF("$qlf_close",	    0, qlf_close,	     0)
  PRED_DEF("$qlf_assert_clause",    2, qlf_assert_clause,    0)
  PRED_DEF("$open_wic",		    2, open_wic,	     0)
  PRED_DEF("$close_wic",	    0, close_wic,	     0)
  PRED_DEF("$map_id",               2, map_id,		     0)
  PRED_DEF("$unmap_id",             1, unmap_id,             0)
  PRED_DEF("$import_wic",	    3, import_wic,	     0)
EndPredDefs
