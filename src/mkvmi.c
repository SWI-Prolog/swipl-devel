/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2008-2026, University of Amsterdam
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

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <ctype.h>
#include <stdbool.h>
#ifdef __WINDOWS__
#include <direct.h>
#else
#include <unistd.h>
#endif
#include <config.h>

#ifdef _MSC_VER
#pragma warning(disable : 4996)	/* deprecate open() etc */
#endif

#ifndef PATH_MAX
#define PATH_MAX 1024
#endif

#define NO_SWIPL 1
#include "pl-hash.c"

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This program creates vmi-metadata.h from pl-vmi.c.

It also creates vmi-fused.ih, the fused instructions.  A line
FUSE(Level, A, B, ...) in pl-vmi.c defines the instruction F_A__B__...
that executes A, B, ... without dispatching between them.  The fused
code keeps the opcode words of B, ...: F_A__B__... replaces only A's
opcode.  Each exit of A that reaches the next instruction normally, at
B's opcode, continues in B's body, and so on.  All other exits (jumps,
VMI_GOTO, helpers) dispatch on what follows as before, which is still
the plain next instruction.  The fused instructions are not part of the
VM signature: saved code holds A (see decode()).  `-f N` only creates
the fused instructions whose Level is at most N; -f 0 creates none.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

const char *program;
int verbose = 0;
const char *vmi_file    = "pl-vmi.c";
const char *vmi_hdr	= "vmi-metadata.h";
const char *vmi_fused	= "vmi-fused.ih";

#define MAX_VMI 1000
#define MAX_CHAIN 8			/* Max instructions in a FUSE() */

typedef struct				/* VMI( */
{ char *name;				/* Name */
  char *flags;				/* Flags (VIF_*) */
  char *argc;				/* Argument length (or VM_DYNARGC) */
  char *args;				/* Argument types (max 3) */
  char *argn;				/* VMH ONLY: Argument names */
  int is_vmh;				/* 0 for VMI, 1 for VMH */
  int line;				/* Line of VMI( */
  char *body;				/* Text up to END_VMI */
  int nfused;				/* Fused: length of the chain, else 0 */
  int fused[MAX_CHAIN];			/* Fused: index of A, B, ... */
} vmi;					/* ) */

vmi vmi_list[MAX_VMI];
int vmi_count = 0;
int vmh_count = 0;

#define MAX_FUSED 200

typedef struct
{ char *names[MAX_CHAIN];
  int count;
  int level;
  int line;
} fuse_decl;

fuse_decl fuse_list[MAX_FUSED];
int fuse_count = 0;
int fuse_level = 1000;			/* -f N */

char *synopsis;
size_t syn_size = 0;
size_t syn_allocated = 0;

static void
add_synopsis(const char *s, size_t len)
{ if ( syn_size+len+1 > syn_allocated )
  { if ( syn_allocated == 0 )
    { syn_allocated = 1024;
      synopsis = malloc(syn_allocated);
      syn_size = 0;
    } else
    { syn_allocated *= 2;
      synopsis = realloc(synopsis, syn_allocated);
    }
  }

  strncpy(&synopsis[syn_size], s, len);
  syn_size+=len;
  synopsis[syn_size++]='&';
}


static char *
skip_ws(const char *s)
{ if ( s )
  { for (; *s; s++)
    { if ( *s != ' ' && *s != '\t' )
	return (char*)s;
    }
  }

  return NULL;
}


static char *
skip_id(const char *s, int allow_lower)
{ if ( s )
  { for (; *s; s++)
    { if ( *s == '_' ||
	   (*s >= 'A' && *s <= 'Z') ||
	   (*s >= 'a' && *s <= 'z' && allow_lower) ||
	   (*s >= '0' && *s <= '9') )
	continue;

      return (char*)s;
    }
  }

  return NULL;
}


static char *
skip_flags(const char *s)
{ if ( s )
  { for (; *s; s++)
    { if ( *s == '_' || *s == '|' || *s == '+' ||
	   (*s >= 'A' && *s <= 'Z') ||
	   (*s >= '0' && *s <= '9') )
	continue;

      return (char*)s;
    }
  }

  return NULL;
}


static char *
skip_over(const char *s, int c)
{ if ( s )
  { for (; *s; s++)
    { if ( *s == c )
	return (char*)(s+1);
    }
  }

  return NULL;
}


static char *				/* not always around */
my_strndup(const char *in, size_t len)
{ char *s = malloc(len+1);

  if( len )				/* avoid -Wstringop-truncation */
    strncpy(s, in, len);
  s[len] = '\0';

  return s;
}


static int
load_vmis(const char *file)
{ FILE *fd = fopen(file, "r");

  if ( fd )
  { char buf[1024];
    int line = 0;

    vmi *current = NULL;
    char *body = NULL;
    size_t body_len = 0;

    while(fgets(buf, sizeof(buf), fd))
    { line++;

      if ( current )
      { if ( strncmp(buf, "END_VMI", 7) == 0 || strncmp(buf, "END_VMH", 7) == 0 )
	{ current->body = body;
	  current = NULL;
	  body = NULL;
	  body_len = 0;
	} else
	{ size_t len = strlen(buf);
	  body = realloc(body, body_len+len+1);
	  memcpy(body+body_len, buf, len+1);
	  body_len += len;
	}
	continue;
      }

      if ( strncmp(buf, "FUSE(", 5) == 0 )
      { fuse_decl *f = &fuse_list[fuse_count];
	char *e;
	const char *s = skip_ws(buf+5);

	if ( fuse_count >= MAX_FUSED )
	{ fprintf(stderr, "%s:%d: too many FUSE()\n", file, line);
	  exit(1);
	}
	f->level = (int)strtol(s, &e, 10);
	f->count = 0;
	f->line  = line;
	s = (e > s ? skip_ws(e) : NULL);
	while( s && *s == ',' && f->count < MAX_CHAIN )
	{ const char *s1 = skip_ws(s+1);
	  const char *e1 = skip_id(s1, 0);

	  if ( !e1 || e1 == s1 )
	  { s = NULL;
	    break;
	  }
	  f->names[f->count++] = my_strndup(s1, e1-s1);
	  s = skip_ws(e1);
	}
	if ( !s || *s != ')' || f->count < 2 )
	{ fprintf(stderr, "Syntax error at %s:%d\n", file, line);
	  exit(1);
	}
	if ( f->level <= fuse_level )
	  fuse_count++;
	continue;
      }

      if ( strncmp(buf, "VMI(", 4) == 0 || strncmp(buf, "VMH(", 4) == 0 )
      { const int is_vmh = buf[2] == 'H';
        const char *s1 = skip_ws(buf+4);
	const char *e1 = skip_id(s1, is_vmh);
	const char *s2 = is_vmh ? NULL : skip_ws(skip_over(e1, ','));
	const char *e2 = is_vmh ? NULL : skip_flags(s2);
	const char *s3 = skip_ws(skip_over(is_vmh ? e1 : e2, ','));
	const char *e3 = skip_flags(s3);
	const char *s4 = skip_over(skip_ws(skip_over(e3, ',')), '(');
	const char *e4 = skip_over(s4, ')');
	const char *s5 = is_vmh ? skip_over(skip_ws(skip_over(e4, ',')), '(') : NULL;
	const char *e5 = is_vmh ? skip_over(s5, ')') : NULL;

	if ( !e4 || (is_vmh && !e5) )
	{ fprintf(stderr, "Syntax error at %s:%d\n", file, line);
	  exit(1);
	} else
	{ e4--;				/* backspace over ) */
	  if ( e5 )
	    e5 -= is_vmh;
	}

	vmi_list[vmi_count].name  = my_strndup(s1, e1-s1);
	vmi_list[vmi_count].flags = is_vmh ? NULL : my_strndup(s2, e2-s2);
	vmi_list[vmi_count].argc  = my_strndup(s3, e3-s3);
	vmi_list[vmi_count].args  = my_strndup(s4, e4-s4);
	vmi_list[vmi_count].argn  = is_vmh ? my_strndup(s5, e5-s5) : NULL;
	vmi_list[vmi_count].is_vmh = is_vmh;
	vmi_list[vmi_count].line = line;
	vmi_list[vmi_count].body = NULL;
	vmi_list[vmi_count].nfused = 0;
	current = &vmi_list[vmi_count];

	if (!is_vmh)			/* VMH pseudo-instructions aren't part of signature */
	{ add_synopsis(s1, e1-s1);	/* flags (s2) isn't needed for VM signature */
	  add_synopsis(s3, e3-s3);
	  add_synopsis(s4, e4-s4);
	}

	vmi_count++;
	vmh_count += is_vmh;
      }
    }

    fclose(fd);
    return 0;
  }

  return -1;
}


static int
cmp_file(const char *from, const char *to)
{ FILE *f1 = fopen(from, "r");
  FILE *f2 = fopen(to, "r");
  int rc = -1;

  if ( f1 && f2 )
  { char l1[1024];
    char l2[1024];

    while ( fgets(l1, sizeof(l1), f1) )
    { if ( fgets(l2, sizeof(l2), f2) )
      { if ( strcmp(l1, l2) == 0 )
	  continue;
      }
      goto out;
    }
    if ( !fgets(l2, sizeof(l2), f2) )
      rc = 0;
  }

out:
  if ( f1 ) fclose(f1);
  if ( f2 ) fclose(f2);
  return rc;
}


static int
update_file(const char *from, const char *to)
{ if ( cmp_file(from, to) == 0 )
  { if ( verbose )
      fprintf(stderr, "\t%s: no change\n", to);
    return remove(from);
  } else
  { remove(to);
    if ( verbose )
      fprintf(stderr, "\t%s: updated\n", to);
    return rename(from, to);
  }
}


static char *
mystrlwr(char *to, const char *from)	/* my*: Windows name conflict */
{ char *s;

  for(s=to; *from; from++)
  { *s++ = (char) tolower(*from);
  }
  *s = '\0';

  return to;
}

static int
find_vmi(const char *name)
{ for(int i=0; i<vmi_count; i++)
  { if ( !vmi_list[i].is_vmh && strcmp(vmi_list[i].name, name) == 0 )
      return i;
  }

  return -1;
}


static int
has_token(const char *text, const char *token)
{ size_t len = strlen(token);

  for(const char *s = text; (s=strstr(s, token)); s += len)
  { if ( (s == text || !(isalnum((unsigned char)s[-1]) || s[-1] == '_')) &&
	 !(isalnum((unsigned char)s[len]) || s[len] == '_') )
      return 1;
  }

  return 0;
}


/* Add the fused instructions to vmi_list.  They are not added to the
   synopsis, so they do not change the VM signature.
*/

static void
add_fused(const char *file)
{ int nvmi = vmi_count;

  for(int i=0; i<fuse_count; i++)
  { fuse_decl *f = &fuse_list[i];
    char name[256];
    int idx[MAX_CHAIN];

    strcpy(name, "F");
    for(int j=0; j<f->count; j++)
    { int k = find_vmi(f->names[j]);

      if ( k < 0 || k >= nvmi || vmi_list[k].is_vmh )
      { fprintf(stderr, "%s:%d: FUSE(): no such instruction: %s\n",
		file, f->line, f->names[j]);
	exit(1);
      }
      if ( j < f->count-1 )
      { if ( strcmp(vmi_list[k].argc, "VM_DYNARGC") == 0 )
	{ fprintf(stderr, "%s:%d: FUSE(): %s has a variable argument count\n",
		  file, f->line, f->names[j]);
	  exit(1);
	}
	if ( !vmi_list[k].body ||
	     !has_token(vmi_list[k].body, "NEXT_INSTRUCTION") )
	{ fprintf(stderr, "%s:%d: FUSE(): %s never continues with the next instruction\n",
		  file, f->line, f->names[j]);
	  exit(1);
	}
      } else if ( !vmi_list[k].body )
      { fprintf(stderr, "%s:%d: FUSE(): %s has no body\n",
		file, f->line, f->names[j]);
	exit(1);
      }
      idx[j] = k;
      strcat(name, j == 0 ? "_" : "__");
      strcat(name, f->names[j]);
    }
    if ( find_vmi(name) >= 0 )
    { fprintf(stderr, "%s:%d: %s is declared twice\n", file, f->line, name);
      exit(1);
    }
    if ( vmi_count >= MAX_VMI )
    { fprintf(stderr, "Too many VMIs\n");
      exit(1);
    }

    vmi *v = &vmi_list[vmi_count++];
    *v = vmi_list[idx[0]];
    v->name = strdup(name);
    v->body = NULL;
    v->nfused = f->count;
    memcpy(v->fused, idx, sizeof(idx[0])*f->count);
  }
}


/* Emit a body of a fused instruction.  Replace NEXT_INSTRUCTION by
   FUSED_NEXT(at, next) if `next` is not NULL and rename the labels of the
   body by appending `suffix`: the body is a copy and its labels would
   clash with the original if the VM is a single function (switch) or
   with those of the other body.  A label is an identifier at the start
   of a line followed by a single `:`.  Only labels and `goto label` are
   renamed.
*/

#define MAX_LABELS 32

static bool
is_id_char(int c)
{ return isalnum(c) || c == '_';
}

static const char *
skip_blanks(const char *s)
{ while(*s == ' ' || *s == '\t')
    s++;
  return s;
}

static bool
is_label_def(const char *text, const char *t, size_t len)
{ const char *s = t;

  while(s > text && (s[-1] == ' ' || s[-1] == '\t'))
    s--;
  if ( s > text && s[-1] != '\n' )
    return false;
  s = skip_blanks(t+len);
  return s[0] == ':' && s[1] != ':';
}

static bool
is_goto_target(const char *text, const char *t)
{ const char *s = t;

  while(s > text && (s[-1] == ' ' || s[-1] == '\t'))
    s--;
  return ( s-text >= 4 && strncmp(s-4, "goto", 4) == 0 &&
	   (s-text == 4 || !is_id_char((unsigned char)s[-5])) );
}

static void
emit_fused_body(FILE *out, const char *text, const char *name,
		const char *suffix, const char *next)
{ char *labels[MAX_LABELS];
  int nlabels = 0;

  for(const char *s = text; *s; )		/* collect the labels */
  { if ( is_id_char((unsigned char)*s) && (s == text || !is_id_char((unsigned char)s[-1])) )
    { const char *e = s;

      while(is_id_char((unsigned char)*e))
	e++;
      if ( is_label_def(text, s, e-s) &&
	   !(e-s == 7 && strncmp(s, "default", 7) == 0) )
      { if ( nlabels == MAX_LABELS )
	{ fprintf(stderr, "%s: too many labels\n", name);
	  exit(1);
	}
	labels[nlabels++] = my_strndup(s, e-s);
      }
      s = e;
    } else
      s++;
  }

  for(const char *s = text; *s; )
  { if ( is_id_char((unsigned char)*s) && (s == text || !is_id_char((unsigned char)s[-1])) )
    { const char *e = s;
      size_t len;
      bool done = false;

      while(is_id_char((unsigned char)*e))
	e++;
      len = e-s;
      if ( next && len == 16 && strncmp(s, "NEXT_INSTRUCTION", len) == 0 )
      { fprintf(out, "FUSED_NEXT(__fused_at_%s, %s)", name, next);
	done = true;
      } else
      { for(int i=0; i<nlabels; i++)
	{ if ( strlen(labels[i]) == len && strncmp(labels[i], s, len) == 0 &&
	       (is_label_def(text, s, len) || is_goto_target(text, s)) )
	  { fprintf(out, "%s__%s", labels[i], suffix);
	    done = true;
	    break;
	  }
	}
      }
      if ( !done )
	fwrite(s, 1, len, out);
      s = e;
    } else
    { putc(*s, out);
      s++;
    }
  }

  for(int i=0; i<nlabels; i++)
    free(labels[i]);
}


static int
emit_fused(const char *to)
{ const char *tmp = "vmi-fused.tmp";
  FILE *out = fopen(tmp, "w");

  fprintf(out, "/*  File: %s\n\n", to);
  fprintf(out, "    The fused instructions declared using FUSE() in %s.\n", vmi_file);
  fprintf(out, "    See mkvmi.c.\n\n");
  fprintf(out, "    Note: this file is generated by %s from %s.  DO NOT EDIT\n", program, vmi_file);
  fprintf(out, "*/\n\n");

  for(int i=0; i<vmi_count; i++)
  { vmi *v = &vmi_list[i];

    if ( v->nfused > 0 )
    { char suffix[300];
      char label[300];

      fprintf(out, "VMI(%s, %s, %s, (%s))\n", v->name, v->flags, v->argc, v->args);
      fprintf(out, "{ Code __fused_at_%s;\n", v->name);
      for(int j=0; j<v->nfused; j++)
      { vmi *c = &vmi_list[v->fused[j]];
	bool last = (j == v->nfused-1);

	if ( j > 0 )
	{ fprintf(out, "__fused_%d_%s:\n", j, v->name);
	  fprintf(out, "  PC++;\n");
	}
	if ( !last )
	  fprintf(out, "  __fused_at_%s = PC + %s;\n", v->name, c->argc);
	snprintf(suffix, sizeof(suffix), "%s_%d", v->name, j+1);
	snprintf(label, sizeof(label), "__fused_%d_%s", j+1, v->name);
	fprintf(out, "#line %d \"%s\"\n", c->line+1, vmi_file);
	emit_fused_body(out, c->body, v->name, suffix, last ? NULL : label);
      }
      fprintf(out, "}\nEND_VMI\n\n");
    }
  }

  fclose(out);

  return update_file(tmp, to);
}


static int
emit_vmi_hdr(const char *to)
{ const char *tmp = "vmi.tmp";
  FILE *out = fopen(tmp, "w");
  int i;

  fprintf(out, "/*  File: %s\n\n", to);
  fprintf(out, "    This file provides a set of defines describing the virtual machine\n");
  fprintf(out, "    instructions and their arguments. These are used by other source files\n");
  fprintf(out, "    to define various attributes and structures. See pl-vmi.h for more details.\n");
  fprintf(out, "\n");
  fprintf(out, "    Note: this file is generated by %s from %s.  DO NOT EDIT", program, vmi_file);
  fprintf(out, "\n");
  fprintf(out, "*/\n\n");

  fprintf(out, "#ifndef _IN_PL_VMI_H\n");
  fprintf(out, "#error \"Do not include <%s> directly! Include \\\"pl-vmi.h\\\"\"\n", to);
  fprintf(out, "#endif\n\n");

  fprintf(out, "#define VM_SIGNATURE 0x%x\n", MurmurHashAligned2(synopsis, syn_size, 0x12345678));
#define PRINT_LIST(macro, condition) do \
  { int written = 0; \
    fprintf(out, "#define " #macro "(sep,f,...)"); \
    for(i=0; i<vmi_count; i++) \
    { if (condition) \
        fprintf(out, "%s f(%s, ## __VA_ARGS__)", written++ > 0 ? " sep()" : "", vmi_list[i].name); \
    } \
    fprintf(out, "\n"); \
  } while(0)
  PRINT_LIST(FOREACH_VMI_CALL, !vmi_list[i].is_vmh);
  PRINT_LIST(FOREACH_VMH_CALL, vmi_list[i].is_vmh);

  fprintf(out, "#define VMI_FUSED_COUNT %d\n", fuse_count);
  fprintf(out, "#define FUSED_MAX_CHAIN %d\n", MAX_CHAIN);
  fprintf(out, "#define FOREACH_FUSED_CALL(f)");	/* f(F, Count, A, B, ...) */
  for(i=0; i<vmi_count; i++)
  { if ( vmi_list[i].nfused > 0 )
    { fprintf(out, " f(%s, %d", vmi_list[i].name, vmi_list[i].nfused);
      for(int j=0; j<vmi_list[i].nfused; j++)
	fprintf(out, ", %s", vmi_list[vmi_list[i].fused[j]].name);
      fprintf(out, ")");
    }
  }
  fprintf(out, "\n");

  fprintf(out, "/* Instruction data */\n\n");

  for(i=0; i<vmi_count; i++)
  { char name[100];
    vmi *Vmi = vmi_list + i;
    fprintf(out, "#define VMLCASE_%s     %s\n", Vmi->name, mystrlwr(name, Vmi->name));

    if (Vmi->is_vmh)
    { fprintf(out, "#define VMHDECL_%s     %s, %s, (%s), (%s)\n", Vmi->name, Vmi->name, Vmi->argc, Vmi->args, Vmi->argn);
      fprintf(out, "#define VMHARGNAMES_%s %s\n", Vmi->name, Vmi->argn);
    }
    else
    { fprintf(out, "#define VMIDECL_%s     %s, %s, %s, (%s)\n", Vmi->name, Vmi->name, Vmi->flags, Vmi->argc, Vmi->args);
      fprintf(out, "#define VMIFLAGS_%s    %s\n", Vmi->name, Vmi->flags);
    }

    fprintf(out, "#define VM%cARGCOUNT_%s %s\n", Vmi->is_vmh ? 'H' : 'I', Vmi->name, Vmi->argc);
    fprintf(out, "#define VM%cARGTYPES_%s %s\n\n", Vmi->is_vmh ? 'H' : 'I', Vmi->name, Vmi->args);
  }

  fclose(out);

  return update_file(tmp, to);
}

int
main(int argc, char **argv)
{ program = argv[0];
  char buf[PATH_MAX];

  argc--;
  argv++;

  for(;;)
  { if ( argc >= 1 && strcmp(argv[0], "-v") == 0 )
    { argc--;
      argv++;
      verbose = 1;
    } else if ( argc >= 2 && strcmp(argv[0], "-f") == 0 )
    { fuse_level = atoi(argv[1]);
      argc -= 2;
      argv += 2;
    } else
      break;
  }

  if ( argc >= 1 )
    snprintf(buf, sizeof(buf), "%s/%s", argv[0], vmi_file);
  else
    snprintf(buf, sizeof(buf), "%s", vmi_file);


  load_vmis(buf);
  add_fused(buf);
  if ( verbose )
    fprintf(stderr, "Found %d VMs, %d helpers and %d fused\n",
	    vmi_count - vmh_count - fuse_count, vmh_count, fuse_count);

  if ( emit_vmi_hdr(vmi_hdr) == 0 && emit_fused(vmi_fused) == 0 )
    return 0;
  else
    return 1;
}
