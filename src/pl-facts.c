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

#include "pl-facts.h"
#include "pl-comp.h"
#include "pl-proc.h"
#include "pl-fli.h"
#include "pl-hash.h"
#include "pl-supervisor.h"
#include "pl-prims.h"
#include "pl-attvar.h"
#include "pl-dbref.h"
#include "pl-qlf.h"
#include "os/pl-text.h"
#include "os/pl-utf8.h"
#if defined(HAVE_MMAP) && !defined(__WINDOWS__) && !defined(__EMSCRIPTEN__)
#include <sys/mman.h>
#if !defined(MAP_ANONYMOUS) && defined(MAP_ANON)
#define MAP_ANONYMOUS MAP_ANON
#endif
#ifdef MAP_ANONYMOUS
#define O_MAP_SCRATCH 1
#endif
#endif

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Fact tables: static predicates with only facts that have atomic arguments
of the same type in each column.  See doc/lazy-qlf.md, "Fact tables".

A table is created by the .qlf writer from the clauses (addFact(),
factImage()).  This produces an *image*: a block of memory that is used as
is when loading the file (openFactTable()).  The image is

	header		FH_* fields, 8 bytes each
	columns		FC_* fields, 8 bytes each, for each column
	data		arrays, aligned at 64 bytes

Numbers use the byte order of the machine that created the image.  If this
is not ours, FH_MAGIC is swapped and the image must be converted before we
can use it: see swapFactImage().  All offsets are relative to the start of
the image.  The arrays are:

  - For each column the cells, signed integers of 1, 2, 4 or 8 bytes or
    doubles.  Atoms and strings are an index in the dictionary.
  - For columns with NULL a bitmap.  As in Apache Arrow, 1 means the cell
    has a value.  A NULL is a variable (FN_VAR) or one specific constant
    (FN_CONST), such as `null` in a column with integers.
  - The line numbers, unless these are first+row*step.
  - The dictionary: 32 bit offsets and UTF-8 text.
  - Possibly one or more indexes: see fact_index.

The predicate remains P_QLF_PENDING.  Thus, anything that needs the clauses
creates these from the table using ensureClauses().  Only calling the
predicate uses the table.  The supervisor S_FACTS changes the predicate of
the frame to FactTable.predicate, which is a non-deterministic foreign
predicate with the same name.  So, all code that deals with frames and
choice points handles this as a foreign predicate.

Tables that clause GC creates by merging clauses are never saved.  They use
`handles`: the cells for atoms hold the index of the atom (indexAtom())
instead of an index in the dictionary.  Such a table has a reference to the
atom for each cell.  This avoids creating the text, finding the atom for it
and finding the cell value for an atom.  See registerCellAtoms().

The context for backtracking is the next row that matches.  As rows are
always returned in order, this is independent from the index we use.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

#define FACTS_MAGIC	0x32305354434146LL	/* "FACTS02" */
#define FACTS_MAX_ROWS	(INT32_MAX-1)		/* see fact_index */
#define FACTS_MAX_ARITY 64			/* columns are in a 64 bit mask */
#define FACTS_MIN_INDEX 8			/* do not index smaller tables */
#ifndef FACTS_STORE_INDEX			/* set to 0 for testing */
#define FACTS_STORE_INDEX 100000		/* #rows for index in the file */
#endif

enum
{ FH_MAGIC = 0,
  FH_ROWS,				/* number of rows */
  FH_COLUMNS,				/* arity */
  FH_DICT_COUNT,			/* number of texts */
  FH_DICT_OFFSETS,			/* offset of (count+1) 32 bit offsets */
  FH_DICT_TEXT,				/* offset of the UTF-8 text */
  FH_LINE_FIRST,			/* line of the first row */
  FH_LINE_STEP,				/* if FH_LINE_WIDTH is 0 */
  FH_LINE_WIDTH,			/* bytes for a line number */
  FH_LINES,				/* offset of the line numbers */
  FH_INDEX_COUNT,			/* number of indexes */
  FH_INDEXES,				/* offset of their FI_* fields */
  FH_SIZE
};

enum
{ FC_TYPE = 0,				/* FV_* */
  FC_WIDTH,				/* bytes per cell */
  FC_DATA,				/* offset of the cells */
  FC_VALID,				/* offset of the bitmap or 0 */
  FC_NULL,				/* FN_* */
  FC_NULL_TYPE,				/* FN_CONST: FV_* of the constant */
  FC_NULL_VALUE,			/* FN_CONST: the constant */
  FC_SIZE
};

enum
{ FI_MASK = 0,				/* columns */
  FI_BUCKETS,				/* size of FI_HEADS: a power of 2 */
  FI_HEADS,				/* offset of 32 bit links */
  FI_NEXT,				/* offset of a 32 bit link per row */
  FI_KEYS,				/* number of distinct keys */
  FI_SIZE
};

typedef enum
{ FV_NONE = 0,				/* column only has NULL */
  FV_INT,
  FV_FLOAT,
  FV_ATOM,
  FV_STRING,
  FV_NIL				/* [] (only as constant) */
} fact_type;

typedef enum
{ FN_NONE = 0,				/* column has no NULL */
  FN_VAR,				/* NULL is a variable */
  FN_CONST				/* NULL is a specific constant */
} fact_null;

typedef struct fact_value
{ fact_type type;
  int64_t   value;			/* integer, bits of double or text */
} fact_value;


		 /*******************************
		 *	       TEXT		*
		 *******************************/

/* Add the text as UTF-8 to `b`.  The text is ISO Latin 1 if `w` is NULL. */

static void
addUTF8(Buffer b, const char *s, const pl_wchar_t *w, size_t len)
{ if ( w )
  { const pl_wchar_t *e = w+len;

    while( w < e )
    { char tmp[8];
      int c;

      w = get_wchar(w, &c);
      addMultipleBuffer(b, tmp, utf8_put_char(tmp, c)-tmp, char);
    }
  } else
  { const char *e = s+len;
    const char *q = s;

    while(q < e && !(*q&0x80))
      q++;
    addMultipleBuffer(b, s, q-s, char);
    for(; q < e; q++)
    { char tmp[8];

      addMultipleBuffer(b, tmp, utf8_put_char(tmp, *q&0xff)-tmp, char);
    }
  }
}

static bool
atomUTF8(atom_t a, Buffer b)
{ PL_chars_t text;

  if ( !isTextAtom(a) || !get_atom_text(a, &text) )
    return false;
  if ( text.encoding == ENC_ISO_LATIN_1 )
    addUTF8(b, text.text.t, NULL, text.length);
  else if ( text.encoding == ENC_WCHAR )
    addUTF8(b, NULL, text.text.w, text.length);
  else
    return false;

  return true;
}

/* `data` is the content of a string: 'B' followed by ISO Latin 1 text or
   'W', padded to the size of a wide character, followed by wide text. */

static void
stringUTF8(word hdr, Word data, Buffer b)
{ const char *s = (const char*)data;
  size_t len = wsizeofInd(hdr)*sizeof(word) - padHdr(hdr);

  if ( *s == 'B' )
    addUTF8(b, s+1, NULL, len-1);
  else
    addUTF8(b, NULL, (const pl_wchar_t*)s + 1, len/sizeof(pl_wchar_t) - 1);
}

static inline unsigned int
hashText(const char *s, size_t len)
{ return MurmurHashAligned2(s, len, MURMUR_SEED);
}


		 /*******************************
		 *	      CREATE		*
		 *******************************/

typedef struct build_column
{ fact_type  type;
  fact_null  null;
  fact_value constant;			/* FN_CONST */
  int64_t    first;			/* value of the first cell */
  bool	     same;			/* all cells so far have this value */
  bool	     has_cells;			/* there are cells that are not NULL */
  tmp_buffer cells;			/* int64_t */
  tmp_buffer valid;			/* char */
} build_column;

#define BUILDER_ATOMS 1024		/* power of 2 */

struct fact_builder
{ size_t       arity;
  size_t       rows;
  bool	       handles;			/* atoms are handles */
  tmp_buffer   lines;			/* int64_t */
  tmp_buffer   text;			/* dictionary text */
  tmp_buffer   offsets;			/* uint32_t: start of the texts */
  uint32_t    *hash;			/* hash table for the dictionary */
  size_t       buckets;
  struct
  { atom_t     atom;
    int64_t    text;
  } atoms[BUILDER_ATOMS];		/* cache: index for recent atoms */
  build_column columns[];
};

FactBuilder
newFactBuilder(size_t arity, bool handles)
{ FactBuilder fb;

  if ( arity == 0 || arity > FACTS_MAX_ARITY ||
       !(fb = calloc(1, sizeof(*fb)+arity*sizeof(build_column))) )
    return NULL;
  fb->arity = arity;
  fb->handles = handles;
  initBuffer(&fb->lines);
  initBuffer(&fb->text);
  initBuffer(&fb->offsets);
  for(size_t i=0; i<arity; i++)
  { initBuffer(&fb->columns[i].cells);
    initBuffer(&fb->columns[i].valid);
    fb->columns[i].same = true;
  }

  return fb;
}

void
freeFactBuilder(FactBuilder fb)
{ for(size_t i=0; i<fb->arity; i++)
  { discardBuffer(&fb->columns[i].cells);
    discardBuffer(&fb->columns[i].valid);
  }
  discardBuffer(&fb->lines);
  discardBuffer(&fb->text);
  discardBuffer(&fb->offsets);
  free(fb->hash);
  free(fb);
}

size_t
factBuilderRows(const FactBuilder fb)
{ return fb->rows;
}

static inline size_t
builderTextEnd(const FactBuilder fb, size_t i)
{ return i+1 < entriesBuffer(&fb->offsets, uint32_t)
		? fetchBuffer(&fb->offsets, i+1, uint32_t)
		: entriesBuffer(&fb->text, char);
}

/* Get the index for a text in the dictionary, adding it if needed.
   Returns -1 if this is not possible. */

static int64_t
builderText(FactBuilder fb, const char *s, size_t len)
{ size_t count = entriesBuffer(&fb->offsets, uint32_t);
  size_t start = entriesBuffer(&fb->text, char);

  if ( count*2 >= fb->buckets )
  { size_t buckets = fb->buckets ? fb->buckets*2 : 64;
    uint32_t *hash = calloc(buckets, sizeof(*hash));

    if ( !hash )
      return -1;
    for(size_t i=0; i<count; i++)
    { size_t o = fetchBuffer(&fb->offsets, i, uint32_t);
      const char *t = baseBuffer(&fb->text, char)+o;
      size_t k = hashText(t, builderTextEnd(fb, i)-o) & (buckets-1);

      while(hash[k])
	k = (k+1)&(buckets-1);
      hash[k] = (uint32_t)i+1;
    }
    free(fb->hash);
    fb->hash = hash;
    fb->buckets = buckets;
  }

  size_t k = hashText(s, len) & (fb->buckets-1);
  for(; fb->hash[k]; k = (k+1)&(fb->buckets-1))
  { size_t i = fb->hash[k]-1;
    size_t o = fetchBuffer(&fb->offsets, i, uint32_t);

    if ( builderTextEnd(fb, i)-o == len &&
	 memcmp(baseBuffer(&fb->text, char)+o, s, len) == 0 )
      return (int64_t)i;
  }

  if ( start+len >= UINT32_MAX || count >= INT32_MAX )
    return -1;
  fb->hash[k] = (uint32_t)count+1;
  addBuffer(&fb->offsets, (uint32_t)start, uint32_t);
  addMultipleBuffer(&fb->text, s, len, char);

  return (int64_t)count;
}

/* Get the value of an argument from the code of a fact.  Returns a pointer
   to the next instruction or NULL if we cannot handle the argument.  The
   type is FV_NONE for a variable. */

static Code
factArgument(FactBuilder fb, Code PC, fact_value *v)
{ tmp_buffer text;

  switch(decode(*PC++))
  { case H_NIL:
      v->type = FV_NIL;
      v->value = 0;
      return PC;
    case H_SMALLINT:
      v->type = FV_INT;
      v->value = (scode)*PC++;
      return PC;
    case H_SMALLINTW:
    { word w;

      PC = code_get_word(PC, &w);
      v->type = FV_INT;
      v->value = (sword)w;
      return PC;
    }
    case H_FLOAT:
      v->type = FV_FLOAT;
      memcpy(&v->value, PC, sizeof(double));
      return PC+CODES_PER_DOUBLE;
    case H_ATOM:
    { atom_t a = code2word(*PC++);
      atom_t a2 = 0;

      size_t k = indexAtom(a)&(BUILDER_ATOMS-1);

      v->type = FV_ATOM;
      if ( fb->handles )
      { v->value = (int64_t)indexAtom(a);
	return PC;
      }
      if ( fb->atoms[k].atom == a )
      { v->value = fb->atoms[k].text;
	return PC;
      }
      initBuffer(&text);
      v->value = -1;
      if ( atomUTF8(a, (Buffer)&text) )
      { size_t len = entriesBuffer(&text, char);

	/* Check that the text identifies the atom */
	a2 = PL_new_atom_mbchars(REP_UTF8, len, baseBuffer(&text, char));
	if ( a2 == a )
	  v->value = builderText(fb, baseBuffer(&text, char), len);
	if ( a2 )
	  PL_unregister_atom(a2);
      }
      discardBuffer(&text);
      if ( v->value < 0 )
	return NULL;
      fb->atoms[k].atom = a;
      fb->atoms[k].text = v->value;
      return PC;
    }
    case H_STRING:
    { word m;
      Word data;

      PC = code_get_indirect(PC, &m, &data);
      initBuffer(&text);
      stringUTF8(m, data, (Buffer)&text);
      v->type  = FV_STRING;
      v->value = builderText(fb, baseBuffer(&text, char),
			     entriesBuffer(&text, char));
      discardBuffer(&text);
      return v->value >= 0 ? PC : NULL;
    }
    default:
      return NULL;
  }
}

static inline bool
sameValue(const fact_value *v1, const fact_value *v2)
{ return v1->type == v2->type && v1->value == v2->value;
}

/* True if `c` only has one value besides the constant and `v` has the type
   of this constant.  E.g., 1, null, null, 2.  See swapNull(). */

static inline bool
canSwapNull(const build_column *c, const fact_value *v)
{ return ( c->null == FN_CONST && c->has_cells && c->same &&
	   v->type == c->constant.type && v->type != FV_NIL );
}

/* Can we add `v` to column `c`? */

static bool
fitsColumn(const build_column *c, const fact_value *v)
{ if ( v->type == FV_NONE )
    return c->null != FN_CONST;		/* variable */
  if ( v->type == c->type )
    return true;
  if ( c->null == FN_CONST && sameValue(v, &c->constant) )
    return true;
  if ( c->type == FV_NONE && v->type != FV_NIL )
    return true;			/* first value */

  return c->null == FN_NONE || canSwapNull(c, v);
}

static void
addCell(build_column *c, const fact_value *v)
{ int64_t value = 0;
  char valid = false;

  if ( v->type == FV_NONE )
  { c->null = FN_VAR;
  } else if ( c->null == FN_CONST && sameValue(v, &c->constant) )
  { /* NULL */
  } else if ( v->type == c->type || (c->type == FV_NONE && v->type != FV_NIL) )
  { if ( !c->has_cells )
      c->first = v->value;
    else if ( c->first != v->value )
      c->same = false;
    c->type = v->type;
    c->has_cells = true;
    value = v->value;
    valid = true;
  } else				/* see fitsColumn() */
  { c->null = FN_CONST;
    c->constant = *v;
  }

  addBuffer(&c->cells, value, int64_t);
  addBuffer(&c->valid, valid, char);
}

/* All cells have the same value and we now get a value of another type.
   Make the current value the NULL. */

static void
cellsToNull(build_column *c)
{ size_t count = entriesBuffer(&c->cells, int64_t);

  c->constant.type  = c->type;
  c->constant.value = fetchBuffer(&c->cells, 0, int64_t);
  c->null = FN_CONST;
  c->type = FV_NONE;
  c->has_cells = false;
  memset(baseBuffer(&c->cells, char), 0, count*sizeof(int64_t));
  memset(baseBuffer(&c->valid, char), 0, count);
}

/* Exchange the constant for NULL and the (only) value of the cells */

static void
swapNull(build_column *c)
{ size_t count   = entriesBuffer(&c->cells, int64_t);
  int64_t *cells = baseBuffer(&c->cells, int64_t);
  char *valid    = baseBuffer(&c->valid, char);
  fact_value constant = { .type = c->type, .value = c->first };

  for(size_t i=0; i<count; i++)
  { valid[i] = !valid[i];
    cells[i] = valid[i] ? c->constant.value : 0;
  }
  c->type     = c->constant.type;
  c->first    = c->constant.value;
  c->constant = constant;
}

static bool
addRowValues(FactBuilder fb, const fact_value *row, int64_t line)
{ if ( fb->rows >= FACTS_MAX_ROWS )
    return false;

  for(size_t i=0; i<fb->arity; i++)
  { if ( !fitsColumn(&fb->columns[i], &row[i]) )
      return false;
  }
  for(size_t i=0; i<fb->arity; i++)
  { build_column *c = &fb->columns[i];

    if ( c->same && c->has_cells && c->null == FN_NONE &&
	 row[i].type != FV_NONE && row[i].type != FV_NIL &&
	 row[i].type != c->type )
      cellsToNull(c);
    else if ( row[i].type != c->type &&
	      !sameValue(&row[i], &c->constant) && canSwapNull(c, &row[i]) )
      swapNull(c);
    addCell(c, &row[i]);
  }
  addBuffer(&fb->lines, line, int64_t);
  fb->rows++;

  return true;
}

/* Add a clause to the table.  Returns false without changes to the rows if
   this clause does not fit. */

bool
addFact(FactBuilder fb, Clause clause)
{ fact_value row[FACTS_MAX_ARITY];
  Code PC = clause->codes;

  if ( isoff(clause, UNIT_CLAUSE) ||
       ison(clause, SSU_COMMIT_CLAUSE|SSU_CHOICE_CLAUSE|CL_HEAD_TERMS|
		    CL_SHARED_SLOTS) ||
       clause->prolog_vars != fb->arity || clause->variables != fb->arity )
    return false;

  for(size_t i=0; i<fb->arity; )
  { size_t voids = 0;

    switch(decode(*PC))
    { case H_VOID:
	voids = 1;
	PC++;
	break;
      case H_VOID_N:
	voids = (size_t)PC[1];
	PC += 2;
	break;
      case I_EXITFACT:			/* trailing voids are not in the code */
	voids = fb->arity-i;
	break;
      default:
	if ( !(PC=factArgument(fb, PC, &row[i])) )
	  return false;
	i++;
	continue;
    }
    for(; voids > 0 && i < fb->arity; voids--, i++)
    { row[i].type  = FV_NONE;
      row[i].value = 0;
    }
  }
  if ( decode(*PC) != I_EXITFACT )
    return false;

  return addRowValues(fb, row, clause->line_no);
}

static int
widthFor(const int64_t *v, size_t count)
{ int64_t min = 0, max = 0;

  for(size_t i=0; i<count; i++)
  { if ( v[i] < min ) min = v[i];
    if ( v[i] > max ) max = v[i];
  }

  return ( min >= INT8_MIN  && max <= INT8_MAX  ? 1 :
	   min >= INT16_MIN && max <= INT16_MAX ? 2 :
	   min >= INT32_MIN && max <= INT32_MAX ? 4 : 8 );
}

static size_t
alignImage(Buffer b)
{ while( entriesBuffer(b, char)%64 )
    addBuffer(b, 0, char);

  return entriesBuffer(b, char);
}

static size_t
addCells(Buffer b, const int64_t *v, size_t count, int width)
{ size_t offset = alignImage(b);

  for(size_t i=0; i<count; i++)
  { const char *cell = (const char*)&v[i];

#ifdef WORDS_BIGENDIAN
    cell += sizeof(v[i])-width;		/* the low bytes */
#endif
    addMultipleBuffer(b, cell, width, char);
  }

  return offset;
}

/* Create the image in `b`. */

void
factImage(FactBuilder fb, Buffer b)
{ uint64_t header[FH_SIZE] = {0};
  uint64_t columns[FACTS_MAX_ARITY][FC_SIZE] = {0};
  const int64_t *lines = baseBuffer(&fb->lines, int64_t);
  int64_t step = fb->rows > 1 ? lines[1]-lines[0] : 1;
  uint32_t end = (uint32_t)entriesBuffer(&fb->text, char);

  assert(entriesBuffer(b, char) == 0);
  for(size_t i=0; i < sizeof(header)+fb->arity*sizeof(columns[0]); i++)
    addBuffer(b, 0, char);		/* set below */

  for(size_t i=0; i<fb->arity; i++)
  { build_column *c = &fb->columns[i];
    const int64_t *cells = baseBuffer(&c->cells, int64_t);

    columns[i][FC_TYPE]  = c->type;
    columns[i][FC_WIDTH] = c->type == FV_NONE  ? 0 :
			   c->type == FV_FLOAT ? 8 : widthFor(cells, fb->rows);
    columns[i][FC_DATA]  = addCells(b, cells, fb->rows, columns[i][FC_WIDTH]);
    columns[i][FC_NULL]  = c->null;
    columns[i][FC_NULL_TYPE]  = c->constant.type;
    columns[i][FC_NULL_VALUE] = c->constant.value;
    if ( c->null != FN_NONE )
    { const char *valid = baseBuffer(&c->valid, char);

      columns[i][FC_VALID] = alignImage(b);
      for(size_t r=0; r<fb->rows; r += 8)
      { unsigned char bits = 0;

	for(size_t j=0; j<8 && r+j < fb->rows; j++)
	  bits |= valid[r+j]<<j;
	addBuffer(b, bits, char);
      }
    }
  }

  header[FH_MAGIC]	= FACTS_MAGIC;
  header[FH_ROWS]	= fb->rows;
  header[FH_COLUMNS]	= fb->arity;
  header[FH_LINE_FIRST]	= fb->rows ? lines[0] : 0;
  header[FH_LINE_STEP]	= step;
  for(size_t i=1; i<fb->rows; i++)
  { if ( lines[i]-lines[i-1] != step )
    { header[FH_LINE_WIDTH] = widthFor(lines, fb->rows);
      header[FH_LINES] = addCells(b, lines, fb->rows, header[FH_LINE_WIDTH]);
      break;
    }
  }
  header[FH_DICT_COUNT]   = entriesBuffer(&fb->offsets, uint32_t);
  header[FH_DICT_OFFSETS] = alignImage(b);
  addMultipleBuffer(b, baseBuffer(&fb->offsets, char),
		    header[FH_DICT_COUNT]*sizeof(uint32_t), char);
  addMultipleBuffer(b, (const char*)&end, sizeof(end), char);
  header[FH_DICT_TEXT]	  = alignImage(b);
  addMultipleBuffer(b, baseBuffer(&fb->text, char), end, char);

  memcpy(baseBuffer(b, char), header, sizeof(header));
  memcpy(baseBuffer(b, char)+sizeof(header), columns,
	 fb->arity*sizeof(columns[0]));
}


		 /*******************************
		 *	       TABLE		*
		 *******************************/

/* An index is a hash table.  A link is a row+1 or 0, with a flag in the top
   bit that avoids access to memory we do not need:

     - heads[hash] is the first row.  IX_SINGLE means it is the only one.
     - next[row] is the next row with this hash.  IX_SAME_KEY means it has
       the same key.  Rows with the same key follow each other. */

#define IX_SINGLE   ((uint32_t)1<<31)	/* only row with this hash */
#define IX_SAME_KEY ((uint32_t)1<<31)	/* next row has the same key */
#define IX_ROW      (~((uint32_t)1<<31))

typedef struct fact_index
{ uint64_t  mask;			/* columns in this index */
  size_t    buckets;			/* size of `heads`: a power of 2 */
  double    rows_per_key;
  uint32_t *heads;
  uint32_t *next;
  bool	    stored;			/* heads and next are in the image */
  struct fact_index *older;		/* list of indexes for the table */
} fact_index;

/* How to call the table if the columns in `mask` are instantiated.  The
   plans are created on demand, one for each instantiation pattern. */

typedef struct fact_plan
{ uint64_t	    mask;
  const fact_index *index;		/* NULL: scan the table */
  struct fact_plan *older;
  unsigned int	    bound;		/* # instantiated columns */
  unsigned int	    unbound;		/* # other columns */
  uint8_t	    first_key;		/* indexed column: index in columns */
  unsigned int	    cells;		/* global stack cells to return a row */
  bool		    direct;		/* can use startFacts() */
  bool		    simple;		/* output is only int and atom */
  bool		    quick;		/* can use quickFacts() */
  uint8_t	    columns[];		/* `bound` columns, `unbound` columns */
} fact_plan;

#define MAX_DIRECT 8			/* max #output for startFacts() */
#define MAX_QUICK  4			/* max #output for quickFacts() */
#define PLAN_SLOTS 8			/* slots for finding a plan fast */
#define planSlot(mask) (((mask)^((mask)>>3))&(PLAN_SLOTS-1))

typedef struct fact_column
{ fact_type	 type;
  int		 width;
  fact_null	 null;
  const char	*data;
  const unsigned char *valid;		/* NULL if all cells have a value */
  fact_value	 constant;		/* FN_CONST */
} fact_column;

/* A clause that is created from a row to create a reference */

typedef struct fact_row
{ FactTable	   table;
  size_t	   row;
  Clause	   clause;
  struct fact_row *next;		/* see dropFactRows() */
} fact_row;

typedef enum
{ FTS_ACTIVE = 0,
  FTS_MERGING,				/* Not yet in the clause list */
  FTS_CONVERTED,			/* The predicate has clauses */
  FTS_DROPPED				/* The predicate lost the facts */
} fact_table_state;

struct fact_table
{ struct definition predicate;		/* must be first */
  Definition	 owner;			/* the real predicate */
  const char	*data;			/* the image */
  void	       (*release)(void*);	/* release the image */
  void		*closure;		/* argument for release() */
  size_t	 size;			/* size of the image */
  size_t	 rows;
  size_t	 arity;
  bool		 handles;		/* atom cells are handles */
  size_t	 texts;			/* size of the dictionary */
  const uint32_t *offsets;		/* of the texts */
  const char	*text;
  atom_t	*atoms;			/* atoms for the texts (or 0) */
  uint32_t	*text_hash;		/* find text: index+1 or 0 */
  size_t	 text_buckets;
  int64_t	 line_first;
  int64_t	 line_step;
  int		 line_width;
  const char	*lines;
  fact_index	*indexes;
  gen_t		 generation;		/* of the clauses for the rows */
  size_t	 dropped_size;		/* see dropFactTable() */
  srcindex_t	 owner_no;
  srcindex_t	 source_no;
  fact_table_state state;
  TablePP	 row_clauses;		/* row+1 --> fact_row */
  Clause	 segment;		/* clause that represents the table */
  uint32_t	*touched;		/* rows that may be erased */
  size_t	 erased_rows;		/* erased, not yet cleaned */
  Clause	*clauses;		/* converted rows */
  Clause	*merged;		/* clauses this was created from */
  FactTable	 next_merged;		/* GD->facts.merged */
  size_t	 dead_rows;		/* rows that no goal can see */
  size_t	 first_row;		/* all rows before this one are dead */
  FactTable	 moved;			/* rows were moved to this table */
  size_t	 moved_base;		/* row of our first row in `moved` */
  uint32_t	*moved_rows;		/* idem, for each row if some are dead */
  fact_plan	*plans;
  const fact_plan *plan[PLAN_SLOTS];	/* by planSlot(), set once */
  uint32_t	*atom_hash;		/* find atom: index+1 or 0 */
#ifdef O_PLMT
  simpleMutex	 lock;			/* create indexes, etc. */
#endif
  code		 codes[7];		/* code for `predicate` */
  fact_column	 columns[];
};

static foreign_t callFacts(term_t t0, size_t arity, control_t ctx);

static inline int64_t
getCell(const char *data, int width, size_t row)
{ switch(width)
  { case 1: return ((const int8_t *)data)[row];
    case 2: return ((const int16_t*)data)[row];
    case 4: return ((const int32_t*)data)[row];
    case 8: return ((const int64_t*)data)[row];
    default: return 0;
  }
}

static inline bool
isNullCell(const fact_column *c, size_t row)
{ return c->valid && !(c->valid[row/8] & (1<<(row%8)));
}

static inline uint32_t
swap32(uint32_t v)
{ return ( v>>24 | (v>>8 & 0xff00) | (v<<8 & 0xff0000) | v<<24 );
}

static inline uint64_t
swap64(uint64_t v)
{ return (uint64_t)swap32((uint32_t)v)<<32 | swap32((uint32_t)(v>>32));
}

/* True if the image has `count` items of `width` bytes at `offset` */

static bool
inImage(size_t size, uint64_t offset, uint64_t count, uint64_t width)
{ return ( offset <= size && offset%64 == 0 &&
	   (count == 0 || width <= (size-offset)/count) );
}

static bool
validText(const FactTable ft, fact_type type, int64_t value)
{ return ( (type != FV_ATOM && type != FV_STRING) ||
	   (type == FV_ATOM && ft->handles) ||
	   (value >= 0 && (size_t)value < ft->texts) );
}

static void
freeFactIndex(fact_index *ix)
{ if ( !ix->stored )
  { free(ix->heads);
    free(ix->next);
  }
  free(ix);
}

static void
freeFactIndexes(FactTable ft)
{ for(fact_index *ix=ft->indexes, *older; ix; ix = older)
  { older = ix->older;
    freeFactIndex(ix);
  }
  ft->indexes = NULL;
}

/* Use the indexes that are in the image */

static bool
openFactIndexes(FactTable ft, char *data, size_t size)
{ const uint64_t *h = (const uint64_t*)data;
  uint64_t count = h[FH_INDEX_COUNT];

  if ( !inImage(size, h[FH_INDEXES], count, FI_SIZE*sizeof(uint64_t)) )
    return false;
  for(uint64_t i=0; i<count; i++)
  { const uint64_t *d = (const uint64_t*)(data+h[FH_INDEXES]) + i*FI_SIZE;
    uint64_t buckets = d[FI_BUCKETS];
    fact_index *ix;

    if ( buckets == 0 || (buckets&(buckets-1)) || d[FI_KEYS] == 0 ||
	 !inImage(size, d[FI_HEADS], buckets, sizeof(uint32_t)) ||
	 !inImage(size, d[FI_NEXT], ft->rows, sizeof(uint32_t)) ||
	 !(ix=calloc(1, sizeof(*ix))) )
      return false;
    ix->mask	     = d[FI_MASK];
    ix->buckets	     = (size_t)buckets;
    ix->rows_per_key = (double)ft->rows/d[FI_KEYS];
    ix->heads	     = (uint32_t*)(data+d[FI_HEADS]);
    ix->next	     = (uint32_t*)(data+d[FI_NEXT]);
    ix->stored	     = true;
    ix->older	     = ft->indexes;
    ft->indexes	     = ix;
  }

  return true;
}

/* Images from a machine with the other byte order */

bool
isSwappedFactImage(const char *data, size_t size)
{ uint64_t magic;

  if ( size < sizeof(magic) )
    return false;
  memcpy(&magic, data, sizeof(magic));

  return magic == swap64(FACTS_MAGIC);
}

/* Swap the bytes of an array.  Returns false if it is not in the image. */

static bool
swapArray(char *data, size_t size, uint64_t offset, uint64_t count,
	  uint64_t width)
{ if ( !inImage(size, offset, count, width) )
    return false;

  switch(width)
  { case 0:
    case 1:
      return true;
    case 2:
    { uint16_t *p = (uint16_t*)(data+offset);
      for(uint64_t i=0; i<count; i++)
	p[i] = (uint16_t)((p[i]<<8)|(p[i]>>8));
      return true;
    }
    case 4:
    { uint32_t *p = (uint32_t*)(data+offset);
      for(uint64_t i=0; i<count; i++)
	p[i] = swap32(p[i]);
      return true;
    }
    case 8:
    { uint64_t *p = (uint64_t*)(data+offset);
      for(uint64_t i=0; i<count; i++)
	p[i] = swap64(p[i]);
      return true;
    }
    default:
      return false;
  }
}

/* Convert an image for which isSwappedFactImage() is true.  `data` must be
   aligned and is modified.  Returns false if the image is invalid.  This
   only verifies what we need to do our work: openFactTable() must verify
   the result. */

bool
swapFactImage(char *data, size_t size)
{ uint64_t h[FH_SIZE];
  uint64_t columns;

  if ( size < sizeof(h) )
    return false;
  swapArray(data, size, 0, FH_SIZE, sizeof(uint64_t));
  memcpy(h, data, sizeof(h));
  columns = h[FH_COLUMNS];
  if ( columns > FACTS_MAX_ARITY || h[FH_ROWS] > FACTS_MAX_ROWS ||
       h[FH_DICT_COUNT] > INT32_MAX ||
       size < (FH_SIZE+columns*FC_SIZE)*sizeof(uint64_t) )
    return false;

  for(uint64_t i=0; i<columns; i++)
  { uint64_t *f = (uint64_t*)data + FH_SIZE + i*FC_SIZE;
    uint64_t d[FC_SIZE];

    for(int j=0; j<FC_SIZE; j++)
      d[j] = f[j] = swap64(f[j]);
    if ( !swapArray(data, size, d[FC_DATA], h[FH_ROWS], d[FC_WIDTH]) )
      return false;
  }
  if ( !swapArray(data, size, h[FH_LINES], h[FH_ROWS], h[FH_LINE_WIDTH]) ||
       !swapArray(data, size, h[FH_DICT_OFFSETS], h[FH_DICT_COUNT]+1,
		  sizeof(uint32_t)) ||
       !inImage(size, h[FH_INDEXES], h[FH_INDEX_COUNT],
		FI_SIZE*sizeof(uint64_t)) )
    return false;
  for(uint64_t i=0; i<h[FH_INDEX_COUNT]; i++)
  { uint64_t *f = (uint64_t*)(data+h[FH_INDEXES]) + i*FI_SIZE;
    uint64_t d[FI_SIZE];

    for(int j=0; j<FI_SIZE; j++)
      d[j] = f[j] = swap64(f[j]);
    if ( !swapArray(data, size, d[FI_HEADS], d[FI_BUCKETS],
		    sizeof(uint32_t)) ||
	 !swapArray(data, size, d[FI_NEXT], h[FH_ROWS], sizeof(uint32_t)) )
      return false;
  }

  return true;
}

/* Create a table for `def` from its image.  If successful, the table
   becomes the owner of `data`: it calls `release` on `closure` if it no
   longer needs the data.  Returns NULL if the image is invalid.  `handles`
   must be that of the builder that created the image. */

FactTable
openFactTable(Definition def, char *data, size_t size, bool handles,
	      void (*release)(void*), void *closure)
{ const uint64_t *h = (const uint64_t*)data;
  size_t arity = def->functor->arity;
  FactTable ft;

  if ( size < (FH_SIZE+arity*FC_SIZE)*sizeof(uint64_t) ||
       h[FH_MAGIC] != FACTS_MAGIC || h[FH_COLUMNS] != arity ||
       h[FH_ROWS] > FACTS_MAX_ROWS || h[FH_DICT_COUNT] > INT32_MAX ||
       !inImage(size, h[FH_DICT_OFFSETS], h[FH_DICT_COUNT]+1, 4) ||
       !inImage(size, h[FH_DICT_TEXT], 0, 1) ||
       !inImage(size, h[FH_LINES], h[FH_ROWS], h[FH_LINE_WIDTH]) )
    return NULL;
  if ( !(ft = calloc(1, sizeof(*ft)+arity*sizeof(fact_column))) )
    return NULL;

  ft->rows	 = (size_t)h[FH_ROWS];
  ft->arity	 = arity;
  ft->handles	 = handles;
  ft->texts	 = (size_t)h[FH_DICT_COUNT];
  ft->offsets	 = (const uint32_t*)(data+h[FH_DICT_OFFSETS]);
  ft->text	 = data+h[FH_DICT_TEXT];
  ft->line_first = (int64_t)h[FH_LINE_FIRST];
  ft->line_step	 = (int64_t)h[FH_LINE_STEP];
  ft->line_width = (int)h[FH_LINE_WIDTH];
  ft->lines	 = data+h[FH_LINES];

  if ( ft->offsets[ft->texts] > size-h[FH_DICT_TEXT] )
    goto invalid;
  for(size_t i=0; i<arity; i++)
  { const uint64_t *d = h+FH_SIZE+i*FC_SIZE;
    fact_column *c = &ft->columns[i];

    if ( d[FC_TYPE] > FV_STRING || d[FC_NULL] > FN_CONST ||
	 d[FC_NULL_TYPE] > FV_NIL || d[FC_WIDTH] > 8 ||
	 !inImage(size, d[FC_DATA], ft->rows, d[FC_WIDTH]) ||
	 !inImage(size, d[FC_VALID], (ft->rows+7)/8, 1) )
      goto invalid;
    c->type	      = (fact_type)d[FC_TYPE];
    c->width	      = (int)d[FC_WIDTH];
    c->null	      = (fact_null)d[FC_NULL];
    c->data	      = data+d[FC_DATA];
    c->valid	      = c->null == FN_NONE
				? NULL : (const unsigned char*)data+d[FC_VALID];
    c->constant.type  = (fact_type)d[FC_NULL_TYPE];
    c->constant.value = (int64_t)d[FC_NULL_VALUE];
    if ( c->null == FN_CONST &&
	 !validText(ft, c->constant.type, c->constant.value) )
      goto invalid;
  }
  if ( !openFactIndexes(ft, data, size) ||
       (ft->texts && !(ft->atoms = calloc(ft->texts, sizeof(atom_t)))) )
    goto invalid;

  ft->data  = data;
  ft->release = release;
  ft->closure = closure;
  ft->size  = size;
  ft->owner = def;
  ft->predicate.functor = def->functor;
  ft->predicate.module	= def->module;
  ft->predicate.shared	= 1;
  ft->predicate.clause_refs = 1;
  ft->predicate.flags	= P_FOREIGN|P_VARARG|P_NONDET|P_NO_CLAUSES|P_FACTS;
  ft->predicate.impl.foreign.function = (Func)callFacts;
  ft->codes[0] = 0;			/* static: see freeSupervisor() */
  ft->codes[1] = encode(I_FOPENNDET);
  ft->codes[2] = encode(I_FCALLNDETVA);
  ft->codes[3] = ptr2code(callFacts);
  ft->codes[4] = encode(I_FEXITNDET);
  ft->codes[5] = encode(I_FREDO);
  ft->codes[6] = encode(S_FACTS_REDO);
  ft->predicate.codes = &ft->codes[1];
  simpleMutexInit(&ft->lock);
  addNewHTablePP(GD->facts.tables, &ft->predicate, def);

  return ft;

invalid:
  freeFactIndexes(ft);
  free(ft);
  return NULL;
}

void
initFacts(void)
{ GD->facts.tables = newHTablePP(16);
  GD->facts.rows   = newHTablePP(16);
}

void
cleanupFacts(void)
{ if ( GD->facts.tables )
  { destroyHTablePP(GD->facts.tables);
    GD->facts.tables = NULL;
  }
  if ( GD->facts.rows )
  { destroyHTablePP(GD->facts.rows);
    GD->facts.rows = NULL;
  }
}

/* Forget a table that may be in use.  Clause GC frees it if no goal uses it
   anymore.  As there are no erased clauses, clause GC must be told to look
   at `def`.  The caller holds the lock on def. */

static void
freeDroppedFactTable(void *ptr)
{ FactTable ft = ptr;

  ATOMIC_SUB(&GD->clauses.erased_size, ft->dropped_size);
  freeFactTable(ft);
}

void
dropFactTable(Definition def, FactTable ft)
{ dropFactRows(ft);
  ft->dropped_size = factTableSize(ft);
  ATOMIC_ADD(&GD->clauses.erased_size, ft->dropped_size);
  linger_always(&def->lingering, freeDroppedFactTable, ft);
}

static void	freeRetiredClauses(void *ptr);
static void	freeFactRow(void *ptr);

bool
hasDroppedFactTable(Definition def)
{ for(linger_list *l=def->lingering; l; l=l->next)
  { if ( l->unalloc == freeDroppedFactTable ||
	 l->unalloc == freeRetiredClauses ||
	 l->unalloc == freeFactRow )
      return true;
  }

  return false;
}

/* Add or remove the references from the cells of a table with handles.  We
   use one reference for subsequent rows with the same atom. */

static void
referenceCellAtoms(FactTable ft, void (*action)(atom_t a))
{ for(size_t i=0; i<ft->arity; i++)
  { const fact_column *c = &ft->columns[i];

    if ( c->null == FN_CONST && c->constant.type == FV_ATOM )
      (*action)(MK_ATOM(c->constant.value));
    if ( c->type == FV_ATOM )
    { int64_t last = -1;

      for(size_t row=0; row<ft->rows; row++)
      { int64_t v;

	if ( !isNullCell(c, row) &&
	     (v=getCell(c->data, c->width, row)) != last )
	{ (*action)(MK_ATOM(v));
	  last = v;
	}
      }
    }
  }
}

static void
registerCellAtoms(FactTable ft)
{ referenceCellAtoms(ft, PL_register_atom);
}

static void
unregisterCellAtoms(FactTable ft)
{ referenceCellAtoms(ft, PL_unregister_atom);
}

void
freeFactTable(void *ptr)
{ FactTable ft = ptr;

  dropFactRows(ft);
  if ( ft->handles )
    unregisterCellAtoms(ft);
  if ( ft->row_clauses )
    destroyHTablePP(ft->row_clauses);
  free(ft->clauses);
  free(ft->touched);
  free(ft->moved_rows);
  if ( GD->facts.tables )
    deleteHTablePP(GD->facts.tables, &ft->predicate);
  for(size_t i=0; i<ft->texts; i++)
  { if ( ft->atoms[i] )
      PL_unregister_atom(ft->atoms[i]);
  }
  freeFactIndexes(ft);
  for(fact_plan *a=ft->plans, *older; a; a = older)
  { older = a->older;
    free(a);
  }
  simpleMutexDelete(&ft->lock);
  free(ft->text_hash);
  free(ft->atom_hash);
  free(ft->atoms);
  if ( ft->release )
    (*ft->release)(ft->closure);
  free(ft);
}

Definition
factTableOwner(Definition facts)
{ return ((FactTable)facts)->owner;
}

size_t
factTableRows(const FactTable ft)
{ return ft->rows;
}

int64_t
factTableLine(const FactTable ft, size_t row)
{ return ft->line_width ? getCell(ft->lines, ft->line_width, row)
			: ft->line_first + (int64_t)row*ft->line_step;
}

/* Memory used by the table, including indexes */

size_t
factTableSize(FactTable ft)
{ size_t size = ( sizeof(*ft) + ft->arity*sizeof(fact_column) +
		  ft->size + ft->texts*sizeof(atom_t) );

  simpleMutexLock(&ft->lock);
  size += ft->text_hash ? ft->text_buckets*sizeof(*ft->text_hash) : 0;
  size += ft->atom_hash ? ft->text_buckets*sizeof(*ft->atom_hash) : 0;
  for(fact_index *ix=ft->indexes; ix; ix=ix->older)
    size += sizeof(*ix) + ( ix->stored ? 0 :
			    ix->buckets*sizeof(*ix->heads) +
			    ft->rows*sizeof(*ix->next) );
  simpleMutexUnlock(&ft->lock);

  return size;
}

/* Get the atom for a cell.  The table keeps a reference to this atom */

static atom_t
factAtom(FactTable ft, int64_t i)
{ atom_t a;

  if ( ft->handles )
    return MK_ATOM(i);
  if ( (size_t)i >= ft->texts )
    return 0;
  if ( !(a = LOAD_SEQ_CST(ft->atoms[i])) )
  { uint32_t o = ft->offsets[i];

    a = PL_new_atom_mbchars(REP_UTF8, ft->offsets[i+1]-o, ft->text+o);
    if ( a && !COMPARE_AND_SWAP_WORD(&ft->atoms[i], 0, a) )
      PL_unregister_atom(a);		/* another thread created it */
  }

  return a;
}

static bool
createTextHash(FactTable ft)
{ size_t buckets = 16;
  uint32_t *hash;

  while(buckets < ft->texts*2)
    buckets *= 2;
  if ( !(hash = calloc(buckets, sizeof(*hash))) )
    return PL_no_memory();
  for(size_t i=0; i<ft->texts; i++)
  { uint32_t o = ft->offsets[i];
    size_t k = hashText(ft->text+o, ft->offsets[i+1]-o) & (buckets-1);

    while(hash[k])
      k = (k+1)&(buckets-1);
    hash[k] = (uint32_t)i+1;
  }
  ft->text_buckets = buckets;
  ft->atom_hash = calloc(buckets, sizeof(*ft->atom_hash)); /* may be NULL */
  STORE_RELEASE(ft->text_hash, hash);

  return true;
}

/* Find a text in the dictionary.  Returns the index, -1 if the text is not
   in the dictionary or -2 on errors. */

static int64_t
findText(FactTable ft, const char *s, size_t len)
{ const uint32_t *hash;

  if ( !(hash = LOAD_SEQ_CST(ft->text_hash)) )
  { bool rc = true;

    simpleMutexLock(&ft->lock);
    if ( !ft->text_hash )
      rc = createTextHash(ft);
    hash = ft->text_hash;
    simpleMutexUnlock(&ft->lock);
    if ( !rc )
      return -2;
  }

  size_t k = hashText(s, len) & (ft->text_buckets-1);
  for(; hash[k]; k = (k+1)&(ft->text_buckets-1))
  { uint32_t i = hash[k]-1;
    uint32_t o = ft->offsets[i];

    if ( ft->offsets[i+1]-o == len && memcmp(ft->text+o, s, len) == 0 )
      return i;
  }

  return -1;
}


/* Find the index for an atom using its handle.  We add atoms after finding
   them by text.  This is safe because the table keeps a reference to the
   atoms it found.  Returns -1 if we must use the text. */

static inline size_t
hashAtom(const FactTable ft, atom_t a)
{ return (size_t)(((uint64_t)a*0x9E3779B97F4A7C15ULL)>>32) &
	 (ft->text_buckets-1);
}

static inline int64_t
findAtom(const FactTable ft, atom_t a)
{ const uint32_t *hash;

  if ( ft->handles )
    return (int64_t)indexAtom(a);
  if ( LOAD_SEQ_CST(ft->text_hash) && (hash=ft->atom_hash) )
  { uint32_t i;

    for(size_t k=hashAtom(ft, a); (i=hash[k]); k = (k+1)&(ft->text_buckets-1))
    { if ( ft->atoms[i-1] == a )
	return i-1;
    }
  }

  return -1;
}

static void
addAtom(FactTable ft, atom_t a, int64_t i)
{ uint32_t *hash = ft->atom_hash;
  uint32_t id = (uint32_t)i+1;

  if ( hash )
  { for(size_t k=hashAtom(ft, a); ; k = (k+1)&(ft->text_buckets-1))
    { uint32_t old = hash[k];

      if ( old == id )
	return;
      if ( !old )
      { if ( COMPARE_AND_SWAP_UINT(&hash[k], 0, id) )
	  return;
	k = (k-1)&(ft->text_buckets-1);	/* retry this one */
      }
    }
  }
}


		 /*******************************
		 *	      CLAUSES		*
		 *******************************/

static void
addVoids(Buffer b, size_t count)
{ if ( count == 1 )
  { addBuffer(b, encode(H_VOID), code);
  } else if ( count > 1 )
  { addBuffer(b, encode(H_VOID_N), code);
    addBuffer(b, (code)count, code);
  }
}

static bool
addStringCode(Buffer b, const char *s, size_t len)
{ GET_LD
  term_t t = PL_new_term_ref();
  Word p;

  if ( !t || !PL_unify_chars(t, PL_STRING|REP_UTF8, len, s) )
    return false;
  p = valTermRef(t);
  deRef(p);
  p = addressIndirect(*p);
  addBuffer(b, encode(H_STRING), code);
  addMultipleBuffer(b, p, wsizeofInd(*p)+1, word);
  PL_reset_term_refs(t);

  return true;
}

/* Create the clause for a row in `b`.  This must be the same as what the
   compiler creates from the source.  References to atoms are not counted:
   the atoms live as long as the table. */

bool
factClause(FactTable ft, size_t row, Buffer b)
{ size_t voids = 0;
  Clause clause;

  emptyBuffer(b, 1024*1024);
  clause = (Clause)allocFromBuffer(b, sizeofClause(0));
  memset(clause, 0, sizeofClause(0));
  clause->flags	      = UNIT_CLAUSE;
  clause->predicate   = ft->owner;
  clause->prolog_vars = (clsize_t)ft->arity;
  clause->variables   = (clsize_t)ft->arity;
  clause->line_no     = (unsigned int)factTableLine(ft, row);

  for(size_t i=0; i<ft->arity; i++)
  { const fact_column *c = &ft->columns[i];
    fact_value v;

    if ( isNullCell(c, row) )
    { if ( c->null == FN_VAR )
      { voids++;
	continue;
      }
      v = c->constant;
    } else
    { v.type  = c->type;
      v.value = getCell(c->data, c->width, row);
    }

    addVoids(b, voids);
    voids = 0;
    switch(v.type)
    { case FV_NIL:
	addBuffer(b, encode(H_NIL), code);
	break;
      case FV_INT:
	if ( (scode)v.value == v.value )
	{ addBuffer(b, encode(H_SMALLINT), code);
	  addBuffer(b, (code)(scode)v.value, code);
	} else
	{
#if CODES_PER_WORD > 1
	  addBuffer(b, encode(H_SMALLINTW), code);
	  addMultipleBuffer(b, (Code)&v.value, CODES_PER_WORD, code);
#endif
	}
	break;
      case FV_FLOAT:
	addBuffer(b, encode(H_FLOAT), code);
	addMultipleBuffer(b, (const char*)&v.value, sizeof(double), char);
	break;
      case FV_ATOM:
      { atom_t a;

	if ( !(a=factAtom(ft, v.value)) )
	  return false;
	addBuffer(b, encode(H_ATOM), code);
	addBuffer(b, word2code(a), code);
	break;
      }
      case FV_STRING:
      { uint32_t o;

	if ( !validText(ft, v.type, v.value) )
	  return false;
	o = ft->offsets[v.value];
	if ( !addStringCode(b, ft->text+o, ft->offsets[v.value+1]-o) )
	  return false;
	break;
      }
      case FV_NONE:
	return false;
    }
  }
  addBuffer(b, encode(I_EXITFACT), code);

  clause = baseBuffer(b, struct clause);
  clause->code_size = (clsize_t)((sizeOfBuffer(b)-sizeofClause(0))/
				 sizeof(code));
  return true;
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
References.  The reference for a row is a normal clause reference.  We
create the clause for the row if we need a reference.  This clause is not
in the clause list of the predicate.  If the table is converted, the
clause list uses these clauses, such that existing references remain valid
and equal to new references.  If the reference is garbage collected before
this happens, releaseFactRow() discards the clause.

L_FACTS protects `row_clauses`, `clauses` and `state` of all tables and
GD->facts.rows.  The release hook of clause references only tries to get
this lock.  Thus, we may create references while holding the lock.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

void
setFactTableSource(FactTable ft, gen_t generation,
		   srcindex_t owner_no, srcindex_t source_no)
{ ft->generation = generation;
  ft->owner_no	 = owner_no;
  ft->source_no	 = source_no;
}

/* Create a clause from a row.  The caller must add this to the code size of
   the module if the clause is added to the predicate. */

static Clause
newRowClause(FactTable ft, size_t row)
{ tmp_buffer buf;
  Clause clause = NULL;

  initBuffer(&buf);
  if ( factClause(ft, row, (Buffer)&buf) )
  { size_t size = sizeOfBuffer(&buf);

    clause = (Clause)PL_malloc_atomic(size);
    memcpy(clause, baseBuffer(&buf, char), size);
    clause->owner_no  = ft->owner_no;
    clause->source_no = ft->source_no;
    clause->generation.created = ( ft->segment
				   ? ft->segment->generation.created
				   : ft->generation );
    clause->generation.erased  = GEN_MAX;
    register_clause_symbols(clause, false);
    countNewClause(clause);
  }
  discardBuffer(&buf);

  return clause;
}

static inline void *
rowKey(size_t row)
{ return (void*)(uintptr_t)(row+1);
}

static void	forgetMergedClauses(FactTable ft);

/* The functions below must be called holding L_FACTS */

static fact_row *
findRow(FactTable ft, size_t row)
{ return ft->row_clauses ? lookupHTablePP(ft->row_clauses, rowKey(row)) : NULL;
}

static void
addRow(FactTable ft, size_t row, Clause clause)
{ fact_row *r = allocHeapOrHalt(sizeof(*r));

  r->table  = ft;
  r->row    = row;
  r->clause = clause;
  r->next   = NULL;
  if ( !ft->row_clauses )
    ft->row_clauses = newHTablePP(4);
  acquire_clause(clause);
  set(clause, CL_ROW);
  addNewHTablePP(GD->facts.rows, clause, r);
  addNewHTablePP(ft->row_clauses, rowKey(row), r);
}

static void
deleteRow(fact_row *r)
{ deleteHTablePP(r->table->row_clauses, rowKey(r->row));
  deleteHTablePP(GD->facts.rows, r->clause);
}

/* Clauses without a clause list must keep their definition alive.  See
   releaseDefinition(). */

static void
referenceDefinition(Clause clause)
{ ATOMIC_INC(&clause->predicate->clause_refs);
  set(clause, CL_DEF_REF);
}

void
accountErasedRow(Clause clause)
{ ATOMIC_ADD(&GD->clauses.erased_size, clauseMemory(clause));
  ATOMIC_INC(&GD->clauses.erased);
}

/* Discard a clause that is not in a clause list, but may be referenced */

void
discardClause(Clause clause)
{ clause->generation.erased = global_generation();
  set(clause, CL_ERASED);
  if ( ison(clause, DBREF_CLAUSE) )
    ATOMIC_INC(&GD->clauses.db_erased_refs);
  freeClause(clause);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Updating rows of a segment

A row of a segment is retracted by retracting its clause.  This clause has
CL_ROW as long as it is not in the clause list.  It has the generations
that tell who can see the row and may be used by transactions.  As most
rows do not change, `touched` has a bit for each row that tells we must
look at the clause.

  - The bit is set before the clause is erased (updateFactRow(),
    touchFactRow()) and never cleared.  If it is set, releaseFactRow()
    does not discard the clause.
  - If no goal can see an erased row, clause GC removes its clause.  So, a
    row that is touched and has no clause is dead.
  - Calls look for the clause without locking.  Therefore clause GC
    releases the clause if all goals that may be looking are done.
  - ft->erased_rows and def->impl.clauses.erased_rows count the erased
    rows that clause GC must handle.  These and CL_ROW are changed holding
    the lock of the definition.
  - If the segment is replaced by clauses, the clauses of the rows are
    added to the clause list.  `row_clauses` and `clauses` keep a reference
    to the clauses for goals that are still using the segment.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* A new clause for a row of a segment that has been erased is erased */

static void
eraseNewRow(FactTable ft, Clause clause)
{ if ( ft->segment && ison(ft->segment, CL_ERASED) )
  { clause->generation.erased = ft->segment->generation.erased;
    set(clause, CL_ERASED);
    accountErasedRow(clause);
    ft->erased_rows++;			/* see eraseFactRows() */
    ft->owner->impl.clauses.erased_rows++;
  }
}

/* The clause was merged into a table, but old goals may still use it.  If
   the clause is needed to represent the row, we add it to the table.  See
   "Merging clauses" below.  The caller holds L_FACTS. */

static void
addMergedRow(Clause clause)
{ if ( ison(clause, CL_MERGED) )
  { FactTable ft;
    size_t row = clause->merged_row;

    for(ft=GD->facts.merged; ft; ft = ft->next_merged)
    { if ( ft->owner == clause->predicate &&
	   row < ft->rows && ft->merged[row] == clause )
	break;
    }
    assert(ft);
    if ( isoff(clause, CL_DEF_REF) )
      referenceDefinition(clause);
    if ( isoff(clause, CL_ERASED) )
      eraseNewRow(ft, clause);
    addRow(ft, row, clause);
    clear(clause, CL_MERGED);		/* after setting CL_ROW */
  }
}

#define rowWord(row) ((row)/32)
#define rowBit(row)  ((uint32_t)1<<((row)%32))

/* If the table was merged into another one, get the current table and row */

static void
movedRow(FactTable *ftp, size_t *rowp)
{ FactTable ft = *ftp;

  while( unlikely(ft->moved != NULL) )
  { *rowp = ft->moved_rows ? ft->moved_rows[*rowp] : ft->moved_base + *rowp;
    ft = ft->moved;
  }
  *ftp = ft;
}

/* Find the clause for a row, creating it using `new` if this is not NULL.
   In that case `new` is set to NULL.  The caller holds L_FACTS. */

static Clause
findRowClause(FactTable ft, size_t row, Clause *new)
{ fact_row *r;
  Clause clause;

  if ( (r=findRow(ft, row)) )
    return r->clause;
  if ( ft->clauses && ft->clauses[row] )
    return ft->clauses[row];
  if ( ft->merged && ft->merged[row] && ison(ft->merged[row], CL_MERGED) )
  { clause = ft->merged[row];
    addMergedRow(clause);
    return clause;
  }
  if ( (clause=*new) )
  { *new = NULL;
    referenceDefinition(clause);
    if ( ft->state != FTS_DROPPED )
    { eraseNewRow(ft, clause);
      addRow(ft, row, clause);
    }
  }

  return clause;
}

static void
touchRow(FactTable ft, size_t row)
{ if ( !ft->touched )
  { uint32_t *touched = calloc(rowWord(ft->rows)+1, sizeof(*touched));

    if ( !touched )
      outOfCore();
    touched[rowWord(row)] |= rowBit(row);
    STORE_RELEASE(ft->touched, touched);
  } else
  { STORE_RELEASE(ft->touched[rowWord(row)],
		  ft->touched[rowWord(row)]|rowBit(row));
  }
}

/* Get the clause for a visible row to erase it. */

Clause
updateFactRow(FactTable ft, size_t row)
{ Clause clause, new = NULL;

  for(;;)
  { PL_LOCK(L_FACTS);
    movedRow(&ft, &row);
    if ( (clause=findRowClause(ft, row, &new)) && findRow(ft, row) )
      touchRow(ft, row);		/* else in the clause list */
    PL_UNLOCK(L_FACTS);
    if ( clause )
      break;
    if ( !(new=newRowClause(ft, row)) )
      return NULL;
  }
  if ( new )				/* another thread created it */
    freeClause(new);

  return clause;
}

/* Called before erasing a clause that has CL_ROW or CL_MERGED */

void
touchFactRow(Clause clause)
{ fact_row *r;

  PL_LOCK(L_FACTS);
  addMergedRow(clause);
  if ( (r=lookupHTablePP(GD->facts.rows, clause)) )
    touchRow(r->table, r->row);
  PL_UNLOCK(L_FACTS);
}

#define checkRow(ft, row, gen) LDFUNC(checkRow, ft, row, gen)
static bool
checkRow(DECL_LD const FactTable ft, size_t row, gen_t gen)
{ fact_row *r = findRow(ft, row);

  if ( !r )				/* dead */
    return false;
  if ( visibleClause(r->clause, gen) )
    return true;
  LD->clauses.erased_skipped++;		/* see considerClauseGC() */
  return false;
}

static inline bool
isTouched(const uint32_t *touched, size_t row)
{ return (touched[rowWord(row)] & rowBit(row)) != 0;
}

/* True if no goal can see a row that is touched.  Once dead, a row remains
   dead. */

static bool
isDeadRow(FactTable ft, size_t row)
{ bool dead;

  PL_LOCK(L_FACTS);
  dead = !findRow(ft, row);
  PL_UNLOCK(L_FACTS);

  return dead;
}

#define visibleRow(ft, row, gen) LDFUNC(visibleRow, ft, row, gen)
static inline bool
visibleRow(DECL_LD const FactTable ft, size_t row, gen_t gen)
{ const uint32_t *touched = ft->touched;

  return ( likely(!touched) || !isTouched(touched, row) ||
	   checkRow(ft, row, gen) );
}

/* Number of visible rows before row `upto` */

size_t
visibleFacts(DECL_LD FactTable ft, size_t upto, gen_t gen)
{ const uint32_t *touched = ft->touched;
  size_t count = upto;

  if ( touched )
  { for(size_t w=0; w*32 < upto; w++)
    { uint32_t bits = touched[w];

      for(size_t row=w*32; bits && row < upto; row++, bits >>= 1)
      { if ( (bits&1) && !checkRow(ft, row, gen) )
	  count--;
      }
    }
  }

  return count;
}

/* Find the nth (0-based) visible row, starting at row `from` */

size_t
nthVisibleFact(DECL_LD FactTable ft, size_t from, size_t n, gen_t gen)
{ if ( !ft->touched )
    return from < ft->rows && n < ft->rows-from ? from+n : NO_ROW;

  for(size_t row=from; row<ft->rows; row++)
  { if ( visibleRow(ft, row, gen) && n-- == 0 )
      return row;
  }

  return NO_ROW;
}

Clause
factTableSegment(FactTable ft)
{ return ft->segment;
}

/* True if the segment was replaced by clauses or merged into another
   segment.  Caller holds the lock on the definition. */

bool
segmentReplaced(FactTable ft)
{ return ft->state == FTS_CONVERTED || ft->moved;
}

/* `clause` has been erased.  The caller holds the lock on def and has done
   the accounting for the erased clause.  Returns false if the clause is
   still in the clause list, see startMergeFacts(). */

bool
erasedFactRow(Definition def, Clause clause)
{ fact_row *r;
  bool row;

  PL_LOCK(L_FACTS);
  r = lookupHTablePP(GD->facts.rows, clause);
  assert(r);				/* as clause has CL_ROW */
  if ( (row=(r->table->state != FTS_MERGING)) )
  { r->table->erased_rows++;
    def->impl.clauses.erased_rows++;
    def->impl.clauses.rows_retracted++;
  }
  PL_UNLOCK(L_FACTS);

  return row;
}

/* The segment has been erased at `gen`.  Do the same for the rows that
   have a clause.  The caller holds the lock on def. */

void
eraseFactRows(Definition def, FactTable ft, gen_t gen)
{ PL_LOCK(L_FACTS);
  if ( ft->row_clauses )
  { FOR_TABLE(ft->row_clauses, n, v)
    { fact_row *r = val2ptr(v);
      Clause clause = r->clause;

      if ( isoff(clause, CL_ERASED) )
      { if ( clause->generation.erased > gen )
	  clause->generation.erased = gen;
	set(clause, CL_ERASED);
	if ( ison(clause, DBREF_CLAUSE) )
	  ATOMIC_INC(&GD->clauses.db_erased_refs);
	accountErasedRow(clause);
	ft->erased_rows++;
	def->impl.clauses.erased_rows++;
      }
    }
  }
  PL_UNLOCK(L_FACTS);
}

/* The segment is removed from the clause list.  The caller holds the lock
   on def. */

void
unlinkFactRows(Definition def, FactTable ft)
{ PL_LOCK(L_FACTS);
  def->impl.clauses.erased_rows -= ft->erased_rows;
  ft->erased_rows = 0;
  PL_UNLOCK(L_FACTS);
}

static void
freeFactRow(void *ptr)
{ fact_row *r = ptr;

  release_clause(r->clause);
  freeHeap(r, sizeof(*r));
}

/* Clause GC: remove the clauses for rows that no goal can see. */

size_t
cleanFactRows(Definition def, FactTable ft,
	      bool (*garbage)(Clause clause, void *closure), void *closure,
	      bool *rcp)
{ tmp_buffer rows;
  size_t removed = 0;

  initBuffer(&rows);
  PL_LOCK(L_FACTS);
  if ( ft->row_clauses && ft->erased_rows )
  { FOR_TABLE(ft->row_clauses, n, v)
    { fact_row *r = val2ptr(v);

      if ( ison(r->clause, CL_ERASED) && (*garbage)(r->clause, closure) )
	addBuffer(&rows, r, fact_row*);
    }
  }
  PL_UNLOCK(L_FACTS);

  for(size_t i=0; i<entriesBuffer(&rows, fact_row*); i++)
  { fact_row *r = fetchBuffer(&rows, i, fact_row*);

    if ( !announceErasedClause(r->clause) )
      *rcp = false;
    LOCKDEF(def);
    if ( ison(r->clause, CL_ROW) )	/* not added to the clause list */
    { PL_LOCK(L_FACTS);
      deleteRow(r);
      ft->dead_rows++;
      ft->erased_rows--;
      def->impl.clauses.erased_rows--;
      PL_UNLOCK(L_FACTS);
      linger_always(&def->lingering, freeFactRow, r);
      removed++;
    }
    UNLOCKDEF(def);
  }
  discardBuffer(&rows);

  if ( removed && ft->touched )	/* queues: avoid skipping dead rows */
  { size_t row = ft->first_row;

    PL_LOCK(L_FACTS);			/* see isDeadRow() */
    while( row < ft->rows && isTouched(ft->touched, row) && !findRow(ft, row) )
      row++;
    PL_UNLOCK(L_FACTS);
    ft->first_row = row;
  }

  return removed;
}

/* Replacing a segment by clauses.  `clauses` has a new clause for each row
   and `crefs` the references for the clause list.  adoptFactRows() replaces
   the clauses for the rows that have one and sets `crefs` to NULL for dead
   rows.  Clauses we do not need are added to `discard`.  After this, the
   table owns `clauses`.

   From here until finishFactRows() we hold L_FACTS: rows can only be erased
   using the new clauses after these are in the clause list.  Otherwise goals
   that start in between use the segment and do not see that the row was
   erased.  The caller holds the lock on def. */

void
adoptFactRows(Definition def, FactTable ft, Clause *clauses, ClauseRef *crefs,
	      Buffer discard, adopted_rows *stats)
{ bool seg_erased = ison(ft->segment, CL_ERASED);

  memset(stats, 0, sizeof(*stats));
  PL_LOCK(L_FACTS);
  if ( ft->merged )			/* use the original clauses */
  { for(size_t row=0; row<ft->rows; row++)
    { if ( ft->merged[row] )
	addMergedRow(ft->merged[row]);
    }
    forgetMergedClauses(ft);
  }
  if ( ft->row_clauses )
  { FOR_TABLE(ft->row_clauses, n, v)
    { fact_row *r = val2ptr(v);
      Clause clause = clauses[r->row];

      if ( !seg_erased && ison(r->clause, CL_ERASED) )
      { stats->erased++;
	stats->memory += clauseMemory(clause);
      }
      addBuffer(discard, clause, Clause);
      acquire_clause(r->clause);	/* for `clauses` and `crefs` */
      acquire_clause(r->clause);
      clauses[r->row] = r->clause;
      crefs[r->row]->value.clause = r->clause;
    }
  }
  if ( ft->touched )
  { for(size_t w=0; w<=rowWord(ft->rows); w++)
    { uint32_t bits = ft->touched[w];

      for(size_t row=w*32; bits; row++, bits >>= 1)
      { if ( (bits&1) && !findRow(ft, row) )
	{ stats->dead++;
	  if ( !seg_erased )
	    stats->memory += clauseMemory(clauses[row]);
	  addBuffer(discard, clauses[row], Clause);
	  clauses[row] = NULL;
	  freeHeap(crefs[row], SIZEOF_CREF_CLAUSE);
	  crefs[row] = NULL;
	}
      }
    }
  }
  free(ft->clauses);
  ft->clauses = clauses;
  def->impl.clauses.erased_rows -= ft->erased_rows;
  ft->erased_rows = 0;
}

void
finishFactRows(FactTable ft)
{ if ( ft->row_clauses )
  { FOR_TABLE(ft->row_clauses, n, v)
    { fact_row *r = val2ptr(v);

      deleteHTablePP(GD->facts.rows, r->clause);
      clear(r->clause, CL_ROW);
    }
  }
  ft->state = FTS_CONVERTED;
  PL_UNLOCK(L_FACTS);
}

/* Discard a clause that was replaced by adoptFactRows() */

void
discardRowClause(Clause clause)
{ if ( ison(clause, CL_ERASED) )	/* see accountErasedRow() */
  { ATOMIC_SUB(&GD->clauses.erased_size, clauseMemory(clause));
    ATOMIC_DEC(&GD->clauses.erased);
  }
  freeClause(clause);
}

/* Get the reference for a row.  The caller must unregister the atom and have
   access to the predicate, such that the clauses of a converted table are
   not garbage collected.  Returns 0 if we cannot create the clause. */

static atom_t
factRowRef(FactTable ft, size_t row)
{ Clause clause, new = NULL;
  bool dropped;
  atom_t a;

  for(;;)
  { PL_LOCK(L_FACTS);
    movedRow(&ft, &row);
    dropped = new && ft->state == FTS_DROPPED;
    if ( (clause=findRowClause(ft, row, &new)) )
      break;
    PL_UNLOCK(L_FACTS);
    if ( !(new = newRowClause(ft, row)) )
      return 0;
  }
  a = lookup_clref(clause);
  PL_UNLOCK(L_FACTS);

  if ( new )				/* another thread created it */
    freeClause(new);
  else if ( dropped )
    discardClause(clause);

  return a;
}

bool
unifyFactRef(DECL_LD FactTable ft, size_t row, term_t t)
{ atom_t a = factRowRef(ft, row);
  bool rc;

  if ( !a )
    return false;
  rc = PL_unify_atomic(t, a);
  PL_unregister_atom(a);

  return rc;
}

/* Called if the reference to `clause` is garbage.  Returns 0 if this is not
   a clause for a row, 1 if it is and we discarded the clause and -1 if we
   must try again later. */

int
releaseFactRow(Clause clause)
{ fact_row *r;
  bool merged = false;

  if ( !GD->facts.rows || !lookupHTablePP(GD->facts.rows, clause) )
    return 0;
  if ( !PL_TRYLOCK(L_FACTS) )
    return -1;
  if ( (r=lookupHTablePP(GD->facts.rows, clause)) )
  { if ( ison(clause, CL_ERASED) ||
	 (r->table->touched && isTouched(r->table->touched, r->row)) )
    { r = NULL;				/* need it for the generations */
    } else
    { FactTable ft = r->table;

      deleteRow(r);
      if ( ft->merged && ft->merged[r->row] == clause )
      { clear(clause, DBREF_CLAUSE);	/* an old goal may use it */
	set(clause, CL_MERGED);
	clear(clause, CL_ROW);
	release_clause(clause);		/* see addRow() */
	merged = true;
      }
    }
  }
  PL_UNLOCK(L_FACTS);
  if ( !r )				/* converted, dropped or updated */
    return 0;
  freeHeap(r, sizeof(*r));
  if ( !merged )
  { clear(clause, DBREF_CLAUSE);
    accountErasedRow(clause);		/* undone by release_clause() */
    release_clause(clause);		/* see moveFactRows() */
  }

  return 1;
}

/* Find the table and row if `clause` represents a row that is not in the
   clause list */

FactTable
factClauseRow(Clause clause, size_t *row)
{ FactTable ft = NULL;
  fact_row *r;

  PL_LOCK(L_FACTS);
  if ( (r=lookupHTablePP(GD->facts.rows, clause)) &&
       r->table->state != FTS_MERGING )
  { *row = r->row;
    ft = r->table;
  }
  PL_UNLOCK(L_FACTS);

  return ft;
}

/* Converting the table to clauses.  If the table may be used by others, we
   call beginFactConversion(), convertFact() for each row and then
   endFactConversion().  From the first, new references use the new clauses.
   If the table is not yet used we only need convertFact(). */

void
beginFactConversion(FactTable ft)
{ Clause *clauses = calloc(ft->rows, sizeof(*clauses));

  if ( !clauses )
    outOfCore();
  PL_LOCK(L_FACTS);
  free(ft->clauses);
  ft->clauses = clauses;
  PL_UNLOCK(L_FACTS);
}

void
endFactConversion(FactTable ft, bool installed)
{ PL_LOCK(L_FACTS);
  if ( installed )
  { ft->state = FTS_CONVERTED;
  } else
  { free(ft->clauses);
    ft->clauses = NULL;
  }
  PL_UNLOCK(L_FACTS);
}

Clause
convertFact(FactTable ft, size_t row)
{ Clause clause = NULL, new = NULL;

  if ( ft->segment || !ft->clauses )
    return newRowClause(ft, row);

  for(;;)
  { fact_row *r;

    PL_LOCK(L_FACTS);
    if ( (r=findRow(ft, row)) )
    { clause = r->clause;
      deleteRow(r);
      freeHeap(r, sizeof(*r));
      clear(clause, CL_ROW);
      ATOMIC_DEC(&clause->references);	/* see addRow() */
    } else if ( new )
    { clause = new;
      new = NULL;
    }
    if ( clause )
      ft->clauses[row] = clause;
    PL_UNLOCK(L_FACTS);

    if ( clause )
    { if ( new )
	freeClause(new);
      return clause;
    }
    if ( !(new = newRowClause(ft, row)) )
      return NULL;
  }
}

/* The facts are removed from the predicate.  References to clauses that are
   not in the clause list now refer to an erased clause. */

void
dropFactRows(FactTable ft)
{ fact_row *rows = NULL;
  Clause *clauses = NULL;

  PL_LOCK(L_FACTS);
  if ( ft->state == FTS_ACTIVE )
    ft->state = FTS_DROPPED;
  if ( ft->row_clauses )
  { FOR_TABLE(ft->row_clauses, n, v)
    { fact_row *r = val2ptr(v);

      deleteHTablePP(ft->row_clauses, rowKey(r->row));
      if ( ison(r->clause, CL_ROW) &&	/* else see adoptFactRows() */
	   !ft->moved )
	deleteHTablePP(GD->facts.rows, r->clause);
      r->next = rows;
      rows = r;
    }
  }
  if ( ft->segment )
  { clauses = ft->clauses;
    ft->clauses = NULL;
  }
  PL_UNLOCK(L_FACTS);

  for(fact_row *r=rows, *next; r; r = next)
  { Clause clause = r->clause;

    next = r->next;
    if ( ison(clause, CL_ROW) && !ft->moved )
    { clear(clause, CL_ROW);
      if ( isoff(clause, CL_ERASED) )
      { clause->generation.erased = global_generation();
	set(clause, CL_ERASED);
	if ( ison(clause, DBREF_CLAUSE) )
	  ATOMIC_INC(&GD->clauses.db_erased_refs);
	accountErasedRow(clause);
      }
    }
    freeFactRow(r);
  }
  if ( clauses )
  { for(size_t row=0; row<ft->rows; row++)
    { if ( clauses[row] )
	release_clause(clauses[row]);
    }
    free(clauses);
  }
}


		 /*******************************
		 *	      INDEXES		*
		 *******************************/

/* An instantiated argument.  A variable in the table matches anything. */

typedef struct fact_key
{ const fact_column *column;
  int64_t value;			/* value to find */
  bool	  match_value;			/* cells with value match */
  bool	  match_null;			/* NULL matches */
} fact_key;

static inline bool
matchKey(const fact_key *k, size_t row)
{ const fact_column *c = k->column;

  if ( isNullCell(c, row) )
    return k->match_null;
  return k->match_value && getCell(c->data, c->width, row) == k->value;
}

static inline bool
matchRow(const fact_key *keys, size_t count, size_t row)
{ for(size_t i=0; i<count; i++)
  { if ( !matchKey(&keys[i], row) )
      return false;
  }

  return true;
}

#define NULL_HASH 0x5bd1e995

static inline uint64_t
addHash(uint64_t h, uint64_t v)
{ h = (h^v)*0x9E3779B97F4A7C15ULL;
  return h^(h>>32);
}

/* A variable matches any key, so we cannot use a hash table */

static inline bool
canIndexColumn(const fact_column *c)
{ return c->null != FN_VAR;
}

static uint64_t
hashRow(const FactTable ft, uint64_t mask, size_t row)
{ uint64_t h = 0;

  for(size_t i=0; i<ft->arity; i++)
  { if ( mask & ((uint64_t)1<<i) )
    { const fact_column *c = &ft->columns[i];

      h = addHash(h, isNullCell(c, row) ? NULL_HASH
					: getCell(c->data, c->width, row));
    }
  }

  return h;
}

static bool
sameKey(const FactTable ft, uint64_t mask, size_t r1, size_t r2)
{ for(size_t i=0; i<ft->arity; i++)
  { if ( mask & ((uint64_t)1<<i) )
    { const fact_column *c = &ft->columns[i];
      bool null = isNullCell(c, r1);

      if ( null != isNullCell(c, r2) )
	return false;
      if ( !null && getCell(c->data, c->width, r1) !=
		    getCell(c->data, c->width, r2) )
	return false;
    }
  }

  return true;
}

/* Create an index for the columns in `mask`.  See fact_index for the links.

Large tables do not fit in the cache.  Therefore we first distribute the
rows over parts that hold PART_BUCKETS consecutive buckets and then handle
each part, which only accesses `heads` and the temporary data for this part.
Only storing the result in `next` is random.

We add the rows of a part starting with the last, such that rows with the
same key are in order.  `tail` maps the first row of each key to its last
row.  Here, links refer to the index of the row in the part. */

typedef struct ix_row
{ uint64_t hash;
  uint32_t row;
} ix_row;

#define PART_BITS    14
#define PART_BUCKETS ((size_t)1<<PART_BITS)

/* Memory for creating an index.  This is large and short lived, while
   malloc() often does not return memory to the system. */

static void *
allocScratch(size_t size)
{
#ifdef O_MAP_SCRATCH
  void *p = mmap(NULL, size, PROT_READ|PROT_WRITE,
		 MAP_PRIVATE|MAP_ANONYMOUS, -1, 0);

  return p == MAP_FAILED ? NULL : p;
#else
  return malloc(size);
#endif
}

static void
freeScratch(void *p, size_t size)
{ if ( p )
  {
#ifdef O_MAP_SCRATCH
    munmap(p, size);
#else
    (void)size;
    free(p);
#endif
  }
}

/* True if rows with the same hash have the same key.  This holds for one
   column as addHash(0,v) is a bijection, unless there are NULL cells: the
   column may also hold the value NULL_HASH. */

static bool
uniqueHash(const FactTable ft, uint64_t mask)
{ if ( mask&(mask-1) )
    return false;
  for(size_t i=0; i<ft->arity; i++)
  { if ( mask == (uint64_t)1<<i )
      return ft->columns[i].null == FN_NONE;
  }

  return false;
}

/* Create the chains for the `count` rows of a part in `heads` and `next`.
   Returns the number of distinct keys. */

static size_t
linkIndexPart(const FactTable ft, uint64_t mask, size_t buckets,
	      const ix_row *rows, size_t count,
	      uint32_t *heads, uint32_t *next, uint32_t *tail)
{ bool unique = uniqueHash(ft, mask);
  size_t keys = 0;

  for(size_t i=count; i-- > 0; )
  { uint32_t *head = &heads[rows[i].hash&(buckets-1)];
    uint32_t *from = head;		/* refers to the first row of a key */
    uint32_t link = (uint32_t)i+1;
    uint32_t r;

    while( (r=*from&IX_ROW) &&
	   !(rows[r-1].hash == rows[i].hash &&
	     (unique || sameKey(ft, mask, rows[r-1].row, rows[i].row))) )
      from = &next[tail[r-1]];
    if ( r )
    { next[i] = r|IX_SAME_KEY;
      tail[i] = tail[r-1];
      *from = link;
    } else
    { next[i] = *head&IX_ROW;
      tail[i] = (uint32_t)i;
      *head = *head ? link : link|IX_SINGLE;
      keys++;
    }
  }

  return keys;
}

/* Translate a link in a part to a link in the table */

static inline uint32_t
tableLink(const ix_row *rows, uint32_t link)
{ return link ? (rows[(link&IX_ROW)-1].row+1)|(link&~IX_ROW) : 0;
}

static fact_index *
createFactIndex(FactTable ft, uint64_t mask)
{ fact_index *ix = calloc(1, sizeof(*ix));
  size_t *starts = NULL;
  ix_row *rows = NULL;
  uint32_t *links = NULL;
  size_t parts, largest = 0, keys = 0;
  size_t rows_size = ft->rows*sizeof(*rows);
  size_t links_size = 0;

  if ( !ix )
    return NULL;
  ix->mask = mask;
  ix->buckets = 16;
  while(ix->buckets < ft->rows)
    ix->buckets *= 2;
  parts = ix->buckets > PART_BUCKETS ? ix->buckets/PART_BUCKETS : 1;
  ix->heads = calloc(ix->buckets, sizeof(*ix->heads));
  ix->next  = malloc(ft->rows*sizeof(*ix->next));
  rows	    = allocScratch(rows_size);
  starts    = calloc(parts+1, sizeof(*starts));
  if ( !ix->heads || !ix->next || !rows || !starts )
    goto nomem;

#define rowPart(hash) (((hash)&(ix->buckets-1))>>PART_BITS)
  for(size_t row=0; row<ft->rows; row++)
    starts[rowPart(hashRow(ft, mask, row))]++;
  for(size_t part=0, start=0; part<=parts; part++)
  { size_t count = starts[part];

    if ( count > largest )
      largest = count;
    starts[part] = start;
    start += count;
  }
  for(size_t row=0; row<ft->rows; row++)
  { uint64_t hash = hashRow(ft, mask, row);
    ix_row *r = &rows[starts[rowPart(hash)]++];

    r->hash = hash;
    r->row  = (uint32_t)row;
  }
#undef rowPart

  links_size = 2*largest*sizeof(*links);
  if ( !(links = allocScratch(links_size)) )
    goto nomem;
  for(size_t part=0, start=0; part<parts; part++)
  { const ix_row *r = &rows[start];	/* starts[part] is now the end */
    size_t count = starts[part]-start;
    size_t first = part*PART_BUCKETS;

    keys += linkIndexPart(ft, mask, ix->buckets, r, count,
			  ix->heads, links, links+largest);
    for(size_t i=0; i<count; i++)
      ix->next[r[i].row] = tableLink(r, links[i]);
    for(size_t h=first; h<first+PART_BUCKETS && h<ix->buckets; h++)
      ix->heads[h] = tableLink(r, ix->heads[h]);
    start = starts[part];
  }
  ix->rows_per_key = (double)ft->rows/keys;

out:
  freeScratch(links, links_size);
  freeScratch(rows, rows_size);
  free(starts);
  return ix;

nomem:
  freeFactIndex(ix);
  ix = NULL;
  goto out;
}

/* Get the index for exactly the columns in mask.  Caller holds the lock */

static fact_index *
getFactIndex(FactTable ft, uint64_t mask)
{ fact_index *ix;

  for(ix=ft->indexes; ix; ix=ix->older)
  { if ( ix->mask == mask )
      return ix;
  }
  if ( (ix=createFactIndex(ft, mask)) )
  { ix->older = ft->indexes;
    ft->indexes = ix;
  }

  return ix;
}

#define GOOD_ROWS_PER_KEY 2.0		/* do not look further */
#define POOR_ROWS_PER_KEY 8.0		/* consider multiple columns */

/* Find the best index if the columns in `mask` are instantiated.  Returns
   NULL if we must scan the table.  Without memory, we also scan.  */

static const fact_index *
findFactIndex(FactTable ft, uint64_t mask)
{ fact_index *best = NULL;
  uint64_t all = 0;

  for(size_t i=0; i<ft->arity; i++)
  { uint64_t m = (uint64_t)1<<i;

    if ( (mask&m) && canIndexColumn(&ft->columns[i]) )
    { fact_index *ix = getFactIndex(ft, m);

      all |= m;
      if ( ix && (!best || ix->rows_per_key < best->rows_per_key) )
	best = ix;
      if ( best && best->rows_per_key <= GOOD_ROWS_PER_KEY )
	return best;
    }
  }
  if ( best && best->mask != all && best->rows_per_key > POOR_ROWS_PER_KEY )
  { fact_index *ix = getFactIndex(ft, all);

    if ( ix && ix->rows_per_key < best->rows_per_key/2 )
      best = ix;
  }
  if ( best && best->rows_per_key*2 > ft->rows )
    return NULL;

  return best;
}

/* Add an index for the first suitable column to an image that will be stored
   in a file.  Creating an index for a small table is faster than reading
   it. */

void
addFactIndex(Definition def, Buffer b)
{ FactTable ft;
  const fact_index *ix = NULL;
  uint64_t d[FI_SIZE];
  uint64_t count = 1;

  if ( ((uint64_t*)baseBuffer(b, char))[FH_ROWS] < FACTS_STORE_INDEX ||
       !(ft=openFactTable(def, baseBuffer(b, char), entriesBuffer(b, char),
			  false, NULL, NULL)) )
    return;
  for(size_t i=0; i<ft->arity && !ix; i++)
    ix = findFactIndex(ft, (uint64_t)1<<i);
  if ( ix )				/* the image may move */
  { size_t rows = ft->rows;
    uint64_t indexes;

    d[FI_MASK]	  = ix->mask;
    d[FI_BUCKETS] = ix->buckets;
    d[FI_KEYS]	  = (uint64_t)(rows/ix->rows_per_key + 0.5);
    d[FI_HEADS]	  = alignImage(b);
    addMultipleBuffer(b, (const char*)ix->heads,
		      ix->buckets*sizeof(*ix->heads), char);
    d[FI_NEXT]	  = alignImage(b);
    addMultipleBuffer(b, (const char*)ix->next, rows*sizeof(*ix->next), char);
    indexes	  = alignImage(b);
    addMultipleBuffer(b, (const char*)d, sizeof(d), char);

    uint64_t *h = (uint64_t*)baseBuffer(b, char);
    h[FH_INDEX_COUNT] = count;
    h[FH_INDEXES]     = indexes;
  }
  freeFactTable(ft);
}

static bool
directType(fact_type type)
{ return type != FV_STRING;
}

/* No NULL and integers or atoms */

static bool
simpleColumn(const fact_column *c)
{ return !c->valid && (c->type == FV_INT || c->type == FV_ATOM);
}

/* Caller holds the lock */

static fact_plan *
createFactPlan(FactTable ft, uint64_t mask)
{ fact_plan *a = calloc(1, sizeof(*a)+ft->arity);
  unsigned int n = 0;

  if ( !a )
    return NULL;
  a->mask   = mask;
  a->direct = true;
  a->simple = true;
  if ( ft->rows >= FACTS_MIN_INDEX )
    a->index = findFactIndex(ft, mask);
  for(size_t i=0; i<ft->arity; i++)
  { if ( mask & ((uint64_t)1<<i) )
    { a->columns[n++] = (uint8_t)i;
      a->bound++;
    }
  }
  for(size_t i=0; i<ft->arity; i++)
  { if ( !(mask & ((uint64_t)1<<i)) )
    { const fact_column *c = &ft->columns[i];

      a->columns[n++] = (uint8_t)i;
      a->unbound++;
      if ( !simpleColumn(c) )
	a->simple = false;
      if ( !directType(c->type) ||
	   (c->null == FN_CONST && !directType(c->constant.type)) )
	a->direct = false;
      if ( c->type == FV_FLOAT ||
	   (c->null == FN_CONST && c->constant.type == FV_FLOAT) )
	a->cells += 2+WORDS_PER_DOUBLE;
    }
  }
  if ( a->unbound > MAX_DIRECT )
    a->direct = false;
  a->quick = ( a->simple && a->unbound <= MAX_QUICK &&
	       a->bound > 0 && a->bound <= MAX_QUICK );
  for(size_t i=0; i<a->bound; i++)
  { if ( !simpleColumn(&ft->columns[a->columns[i]]) )
      a->quick = false;
    if ( a->index && a->index->mask == (uint64_t)1<<a->columns[i] )
      a->first_key = (uint8_t)i;
  }
  if ( a->index && a->index->mask != (uint64_t)1<<a->columns[a->first_key] )
    a->quick = false;			/* multi-column index */

  return a;
}

static const fact_plan *
findFactPlan(FactTable ft, uint64_t mask)
{ fact_plan *a;

  for(a=LOAD_SEQ_CST(ft->plans); a; a=a->older)
  { if ( a->mask == mask )
      break;
  }

  if ( !a )
  { simpleMutexLock(&ft->lock);
    for(a=ft->plans; a; a=a->older)
    { if ( a->mask == mask )
	break;
    }
    if ( !a && (a=createFactPlan(ft, mask)) )
    { a->older = ft->plans;
      STORE_RELEASE(ft->plans, a);
    }
    simpleMutexUnlock(&ft->lock);
  }
  if ( a && !ft->plan[planSlot(mask)] )
    STORE_RELEASE(ft->plan[planSlot(mask)], a);

  return a;
}

/* Get the plan for an instantiation pattern.  Returns NULL if there is no
   memory. */

static inline const fact_plan *
factPlan(FactTable ft, uint64_t mask)
{ const fact_plan *plan = ft->plan[planSlot(mask)];

  if ( likely(plan && plan->mask == mask) )
    return plan;

  return findFactPlan(ft, mask);
}


		 /*******************************
		 *		CALL		*
		 *******************************/


/* Fill `k` for the value of an instantiated argument.  Returns false if
   there can be no matching rows or there is an exception */

#define factKey(ft, c, w, k) LDFUNC(factKey, ft, c, w, k)
static bool
factKey(DECL_LD FactTable ft, const fact_column *c, word w, fact_key *k)
{ fact_value v = { .type = FV_NONE };

  switch(tag(w))
  { case TAG_ATOM:
      if ( w == ATOM_nil )
      { v.type = FV_NIL;
      } else if ( c->type == FV_ATOM ||
		  (c->null == FN_CONST && c->constant.type == FV_ATOM) )
      { tmp_buffer b;
	PL_chars_t text;

	if ( (v.value=findAtom(ft, w)) >= 0 )
	{ v.type = FV_ATOM;
	  break;
	}
	if ( !isTextAtom(w) || !get_atom_text(w, &text) )
	  break;
	if ( text.encoding == ENC_ISO_LATIN_1 )
	{ const char *s = text.text.t;
	  const char *e = s+text.length;

	  while(s < e && !(*s&0x80))
	    s++;
	  if ( s == e )
	  { v.value = findText(ft, text.text.t, text.length);
	    goto found;
	  }
	}
	initBuffer(&b);
	atomUTF8(w, (Buffer)&b);
	v.value = findText(ft, baseBuffer(&b, char), entriesBuffer(&b, char));
	discardBuffer(&b);
      found:
	if ( v.value >= 0 && factAtom(ft, v.value) == w )
	{ v.type = FV_ATOM;
	  addAtom(ft, w, v.value);
	}
      }
      break;
    case TAG_INTEGER:
      if ( isTaggedInt(w) && !isPtrInt(w) )
      { v.type  = FV_INT;
	v.value = valInt(w);
      }
      break;
    case TAG_FLOAT:
    { double f = valFloat(w);

      v.type = FV_FLOAT;
      memcpy(&v.value, &f, sizeof(f));
      break;
    }
    case TAG_STRING:
      if ( c->type == FV_STRING ||
	   (c->null == FN_CONST && c->constant.type == FV_STRING) )
      { tmp_buffer b;
	Word p = addressIndirect(w);

	initBuffer(&b);
	stringUTF8(*p, p+1, (Buffer)&b);
	v.value = findText(ft, baseBuffer(&b, char), entriesBuffer(&b, char));
	discardBuffer(&b);
	if ( v.value >= 0 )
	  v.type = FV_STRING;
      }
      break;
  }

  k->column	 = c;
  k->value	 = v.value;
  k->match_value = v.type != FV_NONE && v.type == c->type;
  k->match_null  = ( c->null == FN_VAR ||
		     (c->null == FN_CONST && sameValue(&v, &c->constant)) );

  return k->match_value || k->match_null;
}

/* Find the first matching row, starting with `from`. */

static size_t
nextRow(const FactTable ft, const fact_key *keys, size_t count,
	const fact_index *ix, uint32_t from)
{ if ( ix )
  { for(; from; from = ix->next[from-1]&IX_ROW)
    { if ( matchRow(keys, count, from-1) )
	return from-1;
    }
  } else
  { for(size_t row=from; row < ft->rows; row++)
    { if ( matchRow(keys, count, row) )
	return row;
    }
  }

  return NO_ROW;
}

/* Find the next matching row after `row`, which matches.  If we use an
   index, the rows with the same key are together. */

static inline size_t
nextRowAfter(const FactTable ft, const fact_key *keys, size_t count,
	     const fact_index *ix, size_t row)
{ if ( ix )
  { uint32_t link;

    while( (link=ix->next[row]) & IX_SAME_KEY )
    { row = (link&IX_ROW)-1;
      if ( count == 1 || matchRow(keys, count, row) )
	return row;
    }
    return NO_ROW;
  }

  return nextRow(ft, keys, count, NULL, (uint32_t)row+1);
}

static size_t
firstRow(const FactTable ft, const fact_key *keys, size_t count,
	 const fact_index *ix)
{ uint32_t from = (uint32_t)ft->first_row;

  if ( ix )
  { uint64_t h = 0;

    for(size_t i=0; i<count; i++)
    { const fact_key *k = &keys[i];

      if ( ix->mask & ((uint64_t)1<<(k->column-ft->columns)) )
	h = addHash(h, k->match_value ? k->value : NULL_HASH);
    }
    if ( !(from = ix->heads[h&(ix->buckets-1)]&IX_ROW) )
      return NO_ROW;
  }

  return nextRow(ft, keys, count, ix, from);
}

#define unifyFactCell(ft, t, c, row) LDFUNC(unifyFactCell, ft, t, c, row)
static bool
unifyFactCell(DECL_LD FactTable ft, term_t t, const fact_column *c, size_t row)
{ fact_value v;

  if ( isNullCell(c, row) )
  { if ( c->null == FN_VAR )
      return true;
    v = c->constant;
  } else
  { v.type  = c->type;
    v.value = getCell(c->data, c->width, row);
  }

  switch(v.type)
  { case FV_NIL:
      return PL_unify_atomic(t, ATOM_nil);
    case FV_INT:
      return PL_unify_atomic(t, consInt(v.value));
    case FV_FLOAT:
    { double f;

      memcpy(&f, &v.value, sizeof(f));
      return PL_unify_float(t, f);
    }
    case FV_ATOM:
    { atom_t a = factAtom(ft, v.value);

      return a && PL_unify_atomic(t, a);
    }
    case FV_STRING:
      if ( validText(ft, v.type, v.value) )
      { uint32_t o = ft->offsets[v.value];

	PL_chars_t text = { .text.t    = (char*)ft->text+o,
			    .encoding  = ENC_UTF8,
			    .length    = ft->offsets[v.value+1]-o,
			    .storage   = PL_CHARS_HEAP,
			    .canonical = false
			  };
	bool rc;

	/* `t` may be an argument of a frame.  See solveSegment() */
	rc = PL_unify_text(t, 0, &text, PL_STRING);
	PL_free_text(&text);

	return rc;
      }
      return false;
    case FV_NONE:
      break;
  }

  return false;
}

/* The arguments of a call */

typedef struct fact_call
{ fact_key	     keys[FACTS_MAX_ARITY];
  const fact_column *free_columns[FACTS_MAX_ARITY];
  size_t	     bound;		/* # keys */
  size_t	     unbound;		/* # free_columns */
  const fact_index  *index;		/* index to use or NULL */
} fact_call;

/* Prepare a call.  Returns false if there is no solution or there is an
   exception. */

#define prepareFactCall(ft, argv, call) \
	LDFUNC(prepareFactCall, ft, argv, call)

static bool
prepareFactCall(DECL_LD FactTable ft, Word argv, fact_call *call)
{ uint64_t mask = 0;
  const fact_plan *plan;

  call->bound = call->unbound = 0;
  call->index = NULL;
  for(size_t i=0; i<ft->arity; i++)
  { const fact_column *c = &ft->columns[i];
    Word p = argv+i;

    deRef(p);
    if ( canBind(*p) )
    { call->free_columns[call->unbound++] = c;
    } else
    { if ( !factKey(ft, c, *p, &call->keys[call->bound]) )
	return false;
      call->bound++;
      mask |= (uint64_t)1<<i;
    }
  }

  if ( (plan=factPlan(ft, mask)) )
    call->index = plan->index;

  return true;
}

/* Find the next match after the matching row `row` */

static inline size_t
rowAfter(const FactTable ft, const fact_call *call, size_t row)
{ return nextRowAfter(ft, call->keys, call->bound, call->index, row);
}

#define skipInvisible(ft, call, row, gen) \
	LDFUNC(skipInvisible, ft, call, row, gen)
static inline size_t
skipInvisible(DECL_LD const FactTable ft, const fact_call *call, size_t row,
	      gen_t gen)
{ while( row != NO_ROW && !visibleRow(ft, row, gen) )
    row = rowAfter(ft, call, row);

  return row;
}

#define firstVisibleRow(ft, call, gen) \
	skipInvisible(ft, call, \
		      firstRow(ft, (call)->keys, (call)->bound, \
			       (call)->index), \
		      gen)
#define visibleRowAfter(ft, call, row, gen) \
	skipInvisible(ft, call, rowAfter(ft, call, row), gen)

/* Find the first visible row that matches the arguments after `after` or
   the first if `after` is FACTS_FIRST. */

size_t
findFactRow(DECL_LD FactTable ft, Word argv, size_t after, gen_t gen)
{ fact_call call;

  if ( !prepareFactCall(ft, argv, &call) )
    return NO_ROW;
  if ( after == FACTS_FIRST )
    return firstVisibleRow(ft, &call, gen);

  return visibleRowAfter(ft, &call, after, gen);
}

/* Find the next solution.  `t0` is an array with the arguments.  If `out`
   is not 0 we only use `t0` to select rows and unify `out` with the cells.
   If `ref` is not 0 it is unified with the reference for the row.  `row` is
   FACTS_FIRST or the value for `next` of the previous call.  Returns true
   and sets `next` to the next row that matches the arguments or NO_ROW. */

bool
solveFacts(DECL_LD FactTable ft, term_t t0, term_t out,
	   term_t ref, size_t *rowp, size_t *next,
	   gen_t gen)
{ fact_call call;
  size_t row = *rowp;
  fid_t fid = 0;

  if ( !prepareFactCall(ft, valTermRef(t0), &call) )
    return false;
  if ( row == FACTS_FIRST )
    row = firstVisibleRow(ft, &call, gen);

  for(; row != NO_ROW; row = *next)
  { bool rc = true;

    *next = visibleRowAfter(ft, &call, row, gen);

    /* This can only fail if variables are shared, e.g., p(X,X) */
    if ( (call.unbound > 1 || out || ref) && *next != NO_ROW && !fid &&
	 !(fid=PL_open_foreign_frame()) )
      return false;
    if ( out )
    { for(size_t i=0; i<ft->arity && rc; i++)
	rc = unifyFactCell(ft, out+i, &ft->columns[i], row);
    } else
    { for(size_t i=0; i<call.unbound && rc; i++)
      { const fact_column *c = call.free_columns[i];

	rc = unifyFactCell(ft, t0+(c-ft->columns), c, row);
      }
    }
    if ( rc && ref )
      rc = unifyFactRef(ft, row, ref);
    if ( rc )
    { if ( fid )
	PL_close_foreign_frame(fid);
      *rowp = row;
      return true;
    }
    if ( exception_term )
      break;
    if ( fid )
      PL_rewind_foreign_frame(fid);
  }
  if ( fid )
    PL_close_foreign_frame(fid);

  return false;
}

static foreign_t
callFacts(term_t t0, size_t arity, control_t ctx)
{ if ( ctx->control == FRG_CUTTED )
    return true;

  PL_local_data_t *__PL_ld = ctx->engine;
  size_t row = ctx->control == FRG_FIRST_CALL ? FACTS_FIRST
					      : (size_t)ctx->context;
  size_t next;

  (void)arity;
  if ( !solveFacts((FactTable)ctx->predicate, t0, 0, 0, &row, &next,
		    GEN_MAX) )
    return false;
  if ( next == NO_ROW )
    return true;
  ForeignRedoInt(next);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Direct calls.  S_FACTS and S_FACTS_REDO run the table without going through
the foreign language interface if

  - we are not debugging, profiling, etc.,
  - the output arguments are distinct plain variables and
  - there is enough space and there are no strings in the output columns

S_FACTS first uses quickFacts(), which handles calls with instantiated
arguments on columns that only hold integers and atoms.  If there is at most
one matching row this completes the call.

Otherwise it uses startFacts() to find the first row and the next.  If there is
a next row, the fact_state is placed after the arguments, followed by a
choice point that continues at S_FACTS_REDO.  After that, returnFact()
binds the output arguments.

If they return FACTS_CALL, we must continue as the non-deterministic
foreign predicate callFacts().  No variables are bound in this case.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

struct fact_state
{ const fact_plan *plan;
  size_t	   next;		/* next row */
  size_t	 row;			/* see segmentRowRef() */
  fact_key	   keys[];		/* plan->bound keys */
};

/* Space from lTop for the state and choice point of any call */

#define stateSize(plan) \
	(sizeof(struct fact_state) + (plan)->bound*sizeof(fact_key))

void *
factsChoice(fact_state *state)
{ return addPointer(state, stateSize(state->plan));
}

size_t
nextFactRow(const fact_state *state)
{ return state->next;
}

Code
factsRedoCode(Definition facts)
{ return &((FactTable)facts)->codes[6];
}

/* Code for callFacts() to continue using the frame context */

Code
factsForeignRedoCode(Definition facts)
{ return &((FactTable)facts)->codes[5];
}

static inline size_t
stateRowAfter(const FactTable ft, const fact_state *state, size_t row)
{ const fact_plan *plan = state->plan;

  return nextRowAfter(ft, state->keys, plan->bound, plan->index, row);
}

/* Find the first visible row from the matching row `row` */

#define stateVisibleRow(ft, state, row, gen) \
	LDFUNC(stateVisibleRow, ft, state, row, gen)
static inline size_t
stateVisibleRow(DECL_LD const FactTable ft, const fact_state *state,
		size_t row, gen_t gen)
{ while( row != NO_ROW && !visibleRow(ft, row, gen) )
    row = stateRowAfter(ft, state, row);

  return row;
}

#define spaceForRow(plan) LDFUNC(spaceForRow, plan)
static inline bool
spaceForRow(DECL_LD const fact_plan *plan)
{ return hasStackSpace(plan->cells, plan->unbound);
}

/* Value for a simpleColumn().  Returns 0 if we cannot create an atom */

static inline word
simpleCell(FactTable ft, size_t col, size_t row)
{ const fact_column *c = &ft->columns[col];
  int64_t v = getCell(c->data, c->width, row);

  if ( c->type == FV_INT )
    return consInt(v);
  else
    return factAtom(ft, v);
}

/* Returns

     - FACTS_TRUE: one solution.  Arguments are bound.
     - FACTS_FALSE: no solution
     - FACTS_MORE: there is a next row.  `row` is the first row and the
       state is filled.
     - FACTS_CALL: must use startFacts()

   This does not modify the stacks unless it returns FACTS_TRUE or
   FACTS_MORE and does not raise exceptions. */

static inline bool
isPlainInt(word w)
{ return isTaggedInt(w) && !isPtrInt(w);
}

/* A row of simple columns matches if `k0` and the other keys match */

static inline bool
matchSimple(const fact_key *k0, const fact_key *keys, size_t bound, size_t row)
{ const fact_column *c = k0->column;

  if ( getCell(c->data, c->width, row) != k0->value )
    return false;
  if ( bound > 1 )
  { for(size_t i=0; i<bound; i++)
    { c = keys[i].column;
      if ( getCell(c->data, c->width, row) != keys[i].value )
	return false;
    }
  }

  return true;
}

facts_rc
quickFacts(DECL_LD Definition facts, Word argv, size_t *rowp)
{ FactTable ft = (FactTable)facts;
  const fact_plan *plan;
  const fact_index *ix;
  const fact_key *k0;
  Word out[MAX_QUICK];
  word values[MAX_QUICK];
  fact_key keys[MAX_QUICK];
  size_t unbound = 0;
  size_t bound = 0;
  size_t arity = ft->arity;
  uint64_t mask = 0;
  size_t row, next;

  if ( unlikely(ft->touched != NULL) )	/* must check visibility */
    return FACTS_CALL;

  for(size_t i=0; i<arity; i++)
  { Word p = argv+i;
    word w;

    deRef(p);
    w = *p;
    if ( isVar(w) )
    { if ( unbound == MAX_QUICK )
	return FACTS_CALL;
      for(size_t j=0; j<unbound; j++)
      { if ( out[j] == p )
	  return FACTS_CALL;
      }
      out[unbound++] = p;
    } else
    { const fact_column *c = &ft->columns[i];
      fact_key *k = &keys[bound];

      if ( bound == MAX_QUICK )
	return FACTS_CALL;
      if ( c->type == FV_INT && isPlainInt(w) )
      { k->value = valInt(w);
      } else if ( c->type == FV_ATOM && isAtom(w) )
      { if ( (k->value=findAtom(ft, w)) < 0 )
	  return FACTS_CALL;		/* not yet known: use the text */
      } else
      { return FACTS_CALL;
      }
      k->column      = c;
      k->match_value = true;
      k->match_null  = false;
      mask |= (uint64_t)1<<i;
      bound++;
    }
  }
  if ( !(plan=factPlan(ft, mask)) || !plan->quick )
    return FACTS_CALL;

  k0 = &keys[plan->first_key];
  if ( (ix=plan->index) )
  { uint32_t head = ix->heads[addHash(0, k0->value)&(ix->buckets-1)];
    uint32_t r = head&IX_ROW;

    next = NO_ROW;
    if ( head & IX_SINGLE )
    { if ( !matchSimple(k0, keys, bound, r-1) )
	return FACTS_FALSE;
      row = r-1;
    } else
    { while( r && !matchSimple(k0, keys, bound, r-1) )
	r = ix->next[r-1]&IX_ROW;
      if ( !r )
	return FACTS_FALSE;
      row = r-1;
      while( (r=ix->next[r-1]) & IX_SAME_KEY )
      { r &= IX_ROW;
	if ( matchSimple(k0, keys, bound, r-1) )
	{ next = r-1;
	  break;
	}
      }
    }
  } else
  { size_t rows = ft->rows;

    for(row=0; row<rows && !matchSimple(k0, keys, bound, row); row++)
      ;
    if ( row == rows )
      return FACTS_FALSE;
    for(next=row+1; next<rows && !matchSimple(k0, keys, bound, next); next++)
      ;
    if ( next == rows )
      next = NO_ROW;
  }

  if ( !spaceForRow(plan) )
    return FACTS_CALL;

  if ( next != NO_ROW )
  { fact_state *state = (fact_state*)(argv+arity);

    if ( (char*)lMax - (char*)state <
	 (ssize_t)(stateSize(plan)+sizeof(struct choice)+LOCAL_MARGIN) )
      return FACTS_CALL;
    state->plan = plan;
    state->next = next;
    memcpy(state->keys, keys, bound*sizeof(*keys));
    *rowp = row;
    return FACTS_MORE;
  }

  for(size_t i=0; i<unbound; i++)
  { if ( !(values[i]=simpleCell(ft, plan->columns[bound+i], row)) )
      return FACTS_CALL;
  }
  for(size_t i=0; i<unbound; i++)
    bindConstVM(out[i], values[i]);

  return FACTS_TRUE;
}

/* Retry.  The choice point has just been removed and lTop points at it.  If
   there are more rows we put it back: nothing but the mark changed.  Returns
   FACTS_TRUE or FACTS_MORE if we succeeded and FACTS_CALL, doing nothing, if
   we must use redoFacts(). */

facts_rc
quickRedoFacts(DECL_LD Definition facts, fact_state *state, Word argv,
	       gen_t gen)
{ FactTable ft = (FactTable)facts;
  const fact_plan *plan = state->plan;
  const uint8_t *columns;
  word values[MAX_DIRECT];
  size_t row = state->next;
  size_t next;

  if ( !plan || !plan->simple || !spaceForRow(plan) )
    return FACTS_CALL;
  columns = plan->columns+plan->bound;
  for(size_t i=0; i<plan->unbound; i++)
  { if ( !(values[i]=simpleCell(ft, columns[i], row)) )
      return FACTS_CALL;
  }

  if ( plan->bound == 0 )
    next = row+1 < ft->rows ? row+1 : NO_ROW;
  else
    next = stateRowAfter(ft, state, row);
  if ( unlikely(ft->touched != NULL) )
    next = stateVisibleRow(ft, state, next, gen);

  if ( next != NO_ROW )
  { Choice ch = (Choice)lTop;

    state->next = next;
    Mark(ch->mark);
    LD->choicepoints = ch;
    lTop = (LocalFrame)(ch+1);
  }
  for(size_t i=0; i<plan->unbound; i++)
  { Word p = argv+columns[i];

    deRef(p);
    bindConstVM(p, values[i]);
  }

  return next == NO_ROW ? FACTS_TRUE : FACTS_MORE;
}

/* Start a call.  `state` is lTop.  If `row` is not NO_ROW on FACTS_CALL,
   this is the first matching row. */

facts_rc
startFacts(DECL_LD Definition facts, Word argv, fact_state *state, size_t *row,
	   gen_t gen)
{ FactTable ft = (FactTable)facts;
  const fact_plan *plan;
  Word out[MAX_DIRECT];
  uint64_t mask = 0;
  size_t unbound = 0;

  *row = NO_ROW;
  for(size_t i=0; i<ft->arity; i++)
  { Word p = argv+i;

    deRef(p);
    if ( isVar(*p) )
    { if ( unbound == MAX_DIRECT )
	return FACTS_CALL;
      for(size_t j=0; j<unbound; j++)
      { if ( out[j] == p )		/* shared variable */
	  return FACTS_CALL;
      }
      out[unbound++] = p;
    } else if ( isAttVar(*p) )
    { return FACTS_CALL;
    } else
    { mask |= (uint64_t)1<<i;
    }
  }

  if ( !(plan=factPlan(ft, mask)) || !plan->direct ||
       !hasLocalSpace(stateSize(plan)+sizeof(struct choice)+LOCAL_MARGIN) )
    return FACTS_CALL;

  state->plan = plan;
  for(unsigned int i=0; i<plan->bound; i++)
  { size_t col = plan->columns[i];
    Word p = argv+col;

    deRef(p);
    if ( !factKey(ft, &ft->columns[col], *p, &state->keys[i]) )
      return FACTS_FALSE;
  }

  *row = firstRow(ft, state->keys, plan->bound, plan->index);
  *row = stateVisibleRow(ft, state, *row, gen);
  if ( *row == NO_ROW )
    return FACTS_FALSE;
  if ( !spaceForRow(plan) )
    return FACTS_CALL;
  state->next = stateVisibleRow(ft, state, stateRowAfter(ft, state, *row),
				gen);

  return FACTS_TRUE;
}

/* Set `row` to the row to return and advance to the next */

facts_rc
redoFacts(DECL_LD Definition facts, fact_state *state, size_t *row, gen_t gen)
{ FactTable ft = (FactTable)facts;

  *row = state->next;
  if ( !state->plan || !spaceForRow(state->plan) )
    return FACTS_CALL;
  state->next = stateVisibleRow(ft, state, stateRowAfter(ft, state, *row),
				gen);

  return FACTS_TRUE;
}

/* Bind the output arguments.  Returns false on exceptions */

bool
returnFact(DECL_LD Definition facts, const fact_state *state, size_t row,
	   Word argv)
{ FactTable ft = (FactTable)facts;
  const fact_plan *plan = state->plan;
  const uint8_t *columns = plan->columns+plan->bound;

  if ( plan->simple )
  { for(unsigned int i=0; i<plan->unbound; i++)
    { Word p = argv+columns[i];
      word w;

      if ( !(w=simpleCell(ft, columns[i], row)) )
	return false;
      deRef(p);
      bindConstVM(p, w);
    }

    return true;
  }

  for(unsigned int i=0; i<plan->unbound; i++)
  { const fact_column *c = &ft->columns[columns[i]];
    Word p = argv+columns[i];
    fact_value v;
    word w;

    if ( isNullCell(c, row) )
    { if ( c->null == FN_VAR )
	continue;
      v = c->constant;
    } else
    { v.type  = c->type;
      v.value = getCell(c->data, c->width, row);
    }
    switch(v.type)
    { case FV_NIL:
	w = ATOM_nil;
	break;
      case FV_INT:
	w = consInt(v.value);
	break;
      case FV_ATOM:
	if ( !(w=factAtom(ft, v.value)) )
	  return false;
	break;
      case FV_FLOAT:
      { Word g = gTop;
	word m = mkIndHdr(WORDS_PER_DOUBLE, TAG_FLOAT);

	gTop += 2+WORDS_PER_DOUBLE;
	w = consPtr(g, TAG_FLOAT|STG_GLOBAL);
	*g++ = m;
	memcpy(g, &v.value, sizeof(double));
	g += WORDS_PER_DOUBLE;
	*g = m;
	break;
      }
      default:
	assert(0);
	return false;
    }
    deRef(p);
    bindConstVM(p, w);
  }

  return true;
}

/* Debugging and system flags are changed on the real predicate */

#define FACTS_SHARED_FLAGS (SPY_ME|TRACE_ME|HIDE_CHILDS|P_LOCKED|P_NOPROFILE)

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Segments: fact tables for dynamic predicates.

A segment is a clause (CL_SEGMENT) in the clause list of a dynamic
predicate that represents all rows of a table.  Its code is

	I_FACTS <table>
	I_FACTS_REDO
	I_EXITFACT

I_FACTS runs in the frame of the predicate.  The state for finding the
next row (fact_state) is in the frame after the arguments.  This space is
part of clause->variables, but not of clause->prolog_vars and thus ignored
by GC.  If there is a next row it leaves a CHP_JUMP choice point that runs
I_FACTS_REDO.  This choice point is newer than the one that tries the next
clause.

If the fast functions that are shared with S_FACTS cannot do the job, or we
are debugging, we use solveSegment().  In this case fact_state.plan is NULL.

Code that needs the clauses must call ensureClauses(), which replaces the
segment by clauses.  See expandSegments().  clause/2, nth_clause/3,
retract/1 and retractall/1 use the rows, see updateFactRow().
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

size_t
factImageSize(const FactTable ft)
{ return ft->size;
}

Clause
newSegmentClause(FactTable ft)
{ const size_t ncodes = 4;
  size_t state = sizeof(fact_state)+ft->arity*sizeof(fact_key);
  Clause clause = PL_malloc_atomic(sizeofClause(ncodes));

  memset(clause, 0, sizeofClause(0));
  clause->flags	      = UNIT_CLAUSE|CL_SEGMENT;
  clause->predicate   = ft->owner;
  clause->prolog_vars = (clsize_t)ft->arity;
  clause->variables   = (clsize_t)(ft->arity +
				   (state+sizeof(word)-1)/sizeof(word));
  clause->line_no     = (unsigned int)factTableLine(ft, 0);
  clause->owner_no    = ft->owner_no;
  clause->source_no   = ft->source_no;
  clause->code_size   = (clsize_t)ncodes;
  clause->codes[0]	      = encode(I_FACTS);
  clause->codes[1]	      = ptr2code(ft);
  clause->codes[SEGMENT_REDO] = encode(I_FACTS_REDO);
  clause->codes[SEGMENT_EXIT] = encode(I_EXITFACT);
  ft->segment = clause;
  countNewClause(clause);

  return clause;
}

/* Solve a call on a segment for what is not handled by startFacts() and
   friends.  The caller created a choice point. */

bool
solveSegment(DECL_LD FactTable ft, term_t t0, size_t *row, size_t *next,
	     gen_t gen)
{ if ( *row == NO_ROW )
    *row = FACTS_FIRST;

  return solveFacts(ft, t0, 0, 0, row, next, gen);
}

void
setSegmentRow(fact_state *state, size_t row, size_t next)
{ state->plan = NULL;
  state->row  = row;
  state->next = next;
}

/* Get the clause reference for the row that matched in `fr`, which runs a
   segment.  Only valid after solveSegment(), i.e., if LD->alerted, and
   before calling anything else in the frame.  The caller must unregister
   the atom.  Returns 0 if the reference cannot be created. */

atom_t
segmentRowRef(LocalFrame fr)
{ fact_state *state;

  state = (fact_state *)argFrameP(fr, fr->predicate->functor->arity);

  return factRowRef(segmentTable(fr->clause->value.clause), state->row);
}

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Clause references that have been replaced in the clause list may be in use
by goals that started before this.  Such a goal finds the remaining clauses
because `last->next` still refers to the clause list.  As `last` is not in
the clause list anymore, clause GC must call relinkRetiredClauses() if it
removes this next clause.

The caller holds the lock on def and must call registerDroppedFacts() after
releasing it.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

typedef struct retired_clauses
{ struct retired_clauses *next;		/* see definition.retired */
  Definition def;
  ClauseRef  first;
  ClauseRef  last;
  Clause     segment;			/* clauses were merged into this */
  Clause    *clauses;			/* FactTable.merged */
} retired_clauses;

/* The clauses of `r` were merged into r->segment.  Those that represent a
   row of the table remain.  Undo finishMergeFacts() for these. */

static void
freeMergedClauses(retired_clauses *r)
{ PL_LOCK(L_FACTS);
  forgetMergedClauses(segmentTable(r->segment));
  PL_UNLOCK(L_FACTS);

  for(ClauseRef cref=r->first, next; cref; cref = next)
  { Clause clause = cref->value.clause;

    next = cref == r->last ? NULL : cref->next;
    if ( ison(clause, CL_SEGMENT) )
    { set(clause, CL_ERASED);
    } else if ( ison(clause, CL_MERGED) )
    { clear(clause, CL_MERGED);
    } else
    { ATOMIC_SUB(&GD->clauses.erased_size, clauseMemory(clause));
      ATOMIC_DEC(&GD->clauses.erased);
    }
    freeClauseRef(cref);
  }
  free(r->clauses);
  release_clause(r->segment);
}

static void
freeRetiredClauses(void *ptr)
{ retired_clauses *r = ptr;

  LOCKDEF(r->def);
  for(retired_clauses **p = &r->def->retired; *p; p = &(*p)->next)
  { if ( *p == r )
    { *p = r->next;
      break;
    }
  }
  UNLOCKDEF(r->def);

  if ( r->segment )
  { freeMergedClauses(r);
  } else
  { set(r->first->value.clause, CL_ERASED);
    freeClauseRef(r->first);
  }
  freeHeap(r, sizeof(*r));
}

static void
retireClauses(Definition def, ClauseRef first, ClauseRef last,
	      Clause segment, Clause *clauses)
{ retired_clauses *r = allocHeapOrHalt(sizeof(*r));

  r->def       = def;
  r->first     = first;
  r->last      = last;
  r->segment   = segment;
  r->clauses   = clauses;
  r->next      = def->retired;
  def->retired = r;
  linger_always(&def->lingering, freeRetiredClauses, r);
}

/* `cref` is removed from the clause list.  The caller holds the lock on
   def. */

void
relinkRetiredClauses(Definition def, ClauseRef cref)
{ for(retired_clauses *r = def->retired; r; r = r->next)
  { if ( r->last->next == cref )
      r->last->next = cref->next;
  }
}

void
linger_segment(Definition def, ClauseRef cref)
{ if ( isoff(cref->value.clause, CL_ERASED) )
    accountErasedRow(cref->value.clause);
  retireClauses(def, cref, cref, NULL, NULL);
}


		 /*******************************
		 *	      MERGE		*
		 *******************************/

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
Merging clauses

Clause GC replaces runs of clauses by a segment, see mergeClauses() in
pl-proc.c.  This is not an update.  Goals that started before may still use
the old clauses and, e.g., retract them.  Such a change must also apply to
the row of the table.  Therefore the old clauses have CL_MERGED and
`merged_row`.  Anyone that erases or references such a clause first makes
it the clause that represents the row, see addMergedRow().

This must also work for a thread that is erasing a clause while we are
merging, i.e., one that finds that the clause does not have CL_MERGED.

  - startMergeFacts() sets CL_MERGED and then adds the clauses that have
    been erased or are referenced as rows.
  - retract_clause() sets generation.erased and checks CL_MERGED holding
    L_GENERATION.  We acquire this lock in between.
  - transaction_retract_clause() increments `tr_erased_no` before checking
    CL_MERGED.  Likewise, lookup_clref() first sets DBREF_CLAUSE.

Until finishMergeFacts(), which is called holding the lock on the
definition, the state is FTS_MERGING and the clauses are accounted for as
members of the clause list.

A run may include segments.  The clauses for the rows of such a segment are
moved to the new table.  Goals that use the old segment have the old row.
If they need the clause, movedRow() finds the new table and row.

If no goal can use the old clauses, freeRetiredClauses() discards them.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

/* Add the rows of a segment to a builder that uses handles.  Dead rows are not added, which sets
   moved_rows.  Returns false if the rows do not fit.  In that case some rows
   may have been added. */

bool
addSegmentRows(FactBuilder fb, Clause segment)
{ FactTable ft = segmentTable(segment);
  const uint32_t *touched = ft->touched;
  int64_t *texts = NULL;
  uint32_t *moved_rows = NULL;
  bool rc = false;

  assert(fb->handles);
  if ( (ft->texts && !(texts=malloc(ft->texts*sizeof(*texts)))) ||
       (ft->dead_rows && !(moved_rows=calloc(ft->rows, sizeof(*moved_rows)))) )
    goto out;
  for(size_t i=0; i<ft->texts; i++)
    texts[i] = -1;

  ft->moved_base = fb->rows;
  for(size_t row=0; row<ft->rows; row++)
  { fact_value values[FACTS_MAX_ARITY];

    if ( moved_rows )
    { if ( isTouched(touched, row) && isDeadRow(ft, row) )
	continue;
      moved_rows[row] = (uint32_t)fb->rows;
    }
    for(size_t i=0; i<ft->arity; i++)
    { const fact_column *c = &ft->columns[i];
      fact_value *v = &values[i];

      if ( !isNullCell(c, row) )
      { v->type  = c->type;
	v->value = getCell(c->data, c->width, row);
      } else if ( c->null == FN_CONST )
      { *v = c->constant;
      } else
      { v->type  = FV_NONE;
	v->value = 0;
      }
      if ( v->type == FV_ATOM )
      { if ( !ft->handles )
	{ atom_t a = factAtom(ft, v->value);

	  if ( !a )
	    goto out;
	  v->value = (int64_t)indexAtom(a);
	}
      } else if ( v->type == FV_STRING )
      { int64_t *t = &texts[v->value];

	if ( *t < 0 )
	{ uint32_t o = ft->offsets[v->value];

	  *t = builderText(fb, ft->text+o, ft->offsets[v->value+1]-o);
	  if ( *t < 0 )
	    goto out;
	}
	v->value = *t;
      }
    }
    if ( !addRowValues(fb, values, factTableLine(ft, row)) )
      goto out;
  }
  free(ft->moved_rows);
  ft->moved_rows = moved_rows;
  moved_rows = NULL;
  rc = true;

out:
  free(texts);
  free(moved_rows);

  return rc;
}

size_t
factTableDeadRows(const FactTable ft)
{ return ft->dead_rows;
}

/* Create a segment for the clauses and segments that have been added to
   `fb`.  The clauses have set `merged_row`.  Returns NULL if there is not
   enough memory. */

Clause
startMergeFacts(Definition def, FactBuilder fb, Clause *clauses, size_t count,
		gen_t created)
{ tmp_buffer image;
  size_t size;
  char *data;
  FactTable ft;
  Clause segment;
  Clause *merged;

  initBuffer(&image);
  factImage(fb, (Buffer)&image);
  size = entriesBuffer(&image, char);
  if ( (data = malloc(size)) )
    memcpy(data, baseBuffer(&image, char), size);
  discardBuffer(&image);
  if ( !data || !(merged = calloc(factBuilderRows(fb), sizeof(*merged))) )
  { free(data);
    return NULL;
  }
  if ( !(ft=openFactTable(def, data, size, fb->handles, free, data)) )
  { free(merged);
    free(data);
    return NULL;
  }
  if ( ft->handles )
    registerCellAtoms(ft);		/* the old clauses are still there */
  setFactTableSource(ft, created, clauses[0]->owner_no, clauses[0]->source_no);
  segment = newSegmentClause(ft);
  segment->generation.created = created;
  segment->generation.erased  = GEN_MAX;
  ft->state = FTS_MERGING;
  for(size_t i=0; i<count; i++)
  { if ( isoff(clauses[i], CL_SEGMENT) )
      merged[clauses[i]->merged_row] = clauses[i];
  }

  PL_LOCK(L_FACTS);
  ft->merged = merged;
  ft->next_merged = GD->facts.merged;
  GD->facts.merged = ft;
  PL_UNLOCK(L_FACTS);

  for(size_t i=0; i<count; i++)
  { if ( isoff(clauses[i], CL_SEGMENT) )
      set(clauses[i], CL_MERGED);
  }
  PL_LOCK(L_GENERATION);		/* see above */
  PL_UNLOCK(L_GENERATION);
  MEMORY_BARRIER();

  for(size_t i=0; i<count; i++)
  { Clause clause = clauses[i];

    if ( ison(clause, CL_SEGMENT) )
      continue;
    if ( clause->generation.erased != GEN_MAX || clause->tr_erased_no > 0 )
    { touchFactRow(clause);
    } else if ( ison(clause, DBREF_CLAUSE) )
    { referenceFactRow(clause);
    }
  }

  return segment;
}

/* A reference is created for a clause that has CL_MERGED */

void
referenceFactRow(Clause clause)
{ PL_LOCK(L_FACTS);
  addMergedRow(clause);
  PL_UNLOCK(L_FACTS);
}

/* No goal uses the clauses from which the table was created or they are
   used to represent the rows.  The caller holds L_FACTS. */

static void
forgetMergedClauses(FactTable ft)
{ if ( ft->merged )
  { ft->merged = NULL;
    for(FactTable *p = &GD->facts.merged; *p; p = &(*p)->next_merged)
    { if ( *p == ft )
      { *p = ft->next_merged;
	break;
      }
    }
  }
}

/* Move the clauses for the rows of `from` to `ft`.  Old goals on `from` use
   its `touched` and `row_clauses` to find what is visible.  They cannot see
   later updates, which use `ft`.  The caller holds L_FACTS. */

static void
moveFactRows(FactTable from, FactTable ft)
{ from->moved = ft;
  if ( from->row_clauses )
  { FOR_TABLE(from->row_clauses, n, v)
    { fact_row *r = val2ptr(v);
      FactTable to = from;
      size_t row = r->row;

      movedRow(&to, &row);
      deleteHTablePP(GD->facts.rows, r->clause);
      addRow(ft, row, r->clause);
      if ( from->touched && isTouched(from->touched, r->row) )
	touchRow(ft, row);
    }
  }
  ft->erased_rows += from->erased_rows;
  from->erased_rows = 0;
}

/* Replace `first`..`last` in the clause list of `def` by `cref`, which
   refers to a segment from startMergeFacts().  Link must replace the clauses
   and delete the indexes.  As for adoptFactRows(), no thread may erase a row
   of the old segments in between.  The caller holds the lock on def.
   `memory` is the size of the old clauses.  Returns the number of clauses
   that have been erased and sets `erased_memory` to their size. */

size_t
finishMergeFacts(Definition def, ClauseRef cref,
		 ClauseRef first, ClauseRef last,
		 void (*link)(Definition def, ClauseRef cref,
			      ClauseRef first, ClauseRef last),
		 size_t memory, size_t *erased_memory)
{ Clause segment = cref->value.clause;
  FactTable ft = segmentTable(segment);
  size_t erased = 0;
  size_t count = 0;

  *erased_memory = 0;
  PL_LOCK(L_FACTS);
  if ( ft->row_clauses )
  { FOR_TABLE(ft->row_clauses, n, v)
    { fact_row *r = val2ptr(v);

      if ( ison(r->clause, CL_ERASED) )
      { erased++;
	*erased_memory += clauseMemory(r->clause);
      }
    }
  }
  ft->erased_rows = erased;
  def->impl.clauses.erased_rows += erased;
  for(ClauseRef c=first; ; c = c->next)
  { if ( ison(c->value.clause, CL_SEGMENT) )
      moveFactRows(segmentTable(c->value.clause), ft);
    count++;
    if ( c == last )
      break;
  }
  ft->state = FTS_ACTIVE;
  (*link)(def, cref, first, last);
  PL_UNLOCK(L_FACTS);

  ATOMIC_ADD(&GD->clauses.erased_size, memory); /* freeMergedClauses() */
  ATOMIC_ADD(&GD->clauses.erased, count);
  acquire_clause(segment);
  retireClauses(def, first, last, segment, ft->merged);

  return erased;
}

/* The clauses remain in the clause list.  The caller holds the lock on the
   definition. */

void
cancelMergeFacts(Clause segment)
{ FactTable ft = segmentTable(segment);
  Clause *merged = ft->merged;

  PL_LOCK(L_FACTS);
  for(size_t row=0; row<ft->rows; row++)
  { Clause clause = merged[row];
    fact_row *r;

    if ( !clause )
      continue;
    if ( ison(clause, CL_MERGED) )
    { clear(clause, CL_MERGED);
    } else if ( (r=findRow(ft, row)) )
    { deleteRow(r);
      clear(clause, CL_ROW);
      release_clause(clause);
      freeHeap(r, sizeof(*r));
    }
  }
  forgetMergedClauses(ft);
  PL_UNLOCK(L_FACTS);
  free(merged);
  freeClause(segment);
}

/* Stop clause GC from merging clauses, for code that needs the real clauses
   and has called or will call ensureClauses().  A merge that is in progress
   is cancelled. */

void
disableMergeFacts(Definition def)
{ (void)def;				/* global: not used often */
  ATOMIC_INC(&GD->facts.merge_disabled);
  ATOMIC_INC(&GD->facts.merge_epoch);
  LOCKDEF(def);
  UNLOCKDEF(def);
}

void
enableMergeFacts(void)
{ ATOMIC_DEC(&GD->facts.merge_disabled);
}

Code
factSupervisor(FactTable ft)
{ Code codes = allocCodes(2);

  codes[0] = encode(S_FACTS);
  codes[1] = ptr2code(&ft->predicate);

  return codes;
}

/* Called by S_FACTS */

Definition
enterFacts(Definition facts)
{ Definition owner = factTableOwner(facts);
  uint64_t flags = owner->flags & FACTS_SHARED_FLAGS;

  if ( (facts->flags & FACTS_SHARED_FLAGS) != flags )
  { ATOMIC_AND(&facts->flags, ~(uint64_t)FACTS_SHARED_FLAGS);
    ATOMIC_OR(&facts->flags, flags);
  }

  return facts;
}
