/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1997-2025, University of Amsterdam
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

#ifndef PL_GLOBAL_H_INCLUDED
#define PL_GLOBAL_H_INCLUDED
#include "pl-allocpool.h"
#include "pl-mutex.h"
#include "pl-thread.h"
#include "pl-prof.h"
#include "pl-gmp.h"

#ifndef GLOBAL			/* global variables */
#define GLOBAL extern
#endif

#define TRIE_STRIPES 256		/* Write locks for concurrent tries */
#define TABLE_COMPILE_THRESHOLD 32	/* default for the Prolog flag */
#ifndef FACT_TABLE_THRESHOLD		/* set to 0 for testing */
#define FACT_TABLE_THRESHOLD 8		/* default for the Prolog flag */
#endif
#ifndef DYNAMIC_FACT_TABLE_THRESHOLD	/* set to 0 for testing */
#define DYNAMIC_FACT_TABLE_THRESHOLD 1000 /* default for the Prolog flag */
#endif
#ifndef FACT_TABLE_MERGE_THRESHOLD	/* set to 0 for testing */
#define FACT_TABLE_MERGE_THRESHOLD 10000 /* default for the Prolog flag */
#endif
#ifndef QLF_MAP_THRESHOLD		/* set to 0 for testing */
#define QLF_MAP_THRESHOLD (1024*1024)	/* default for the Prolog flag */
#endif
#define MODULE_CACHE_SIZE 8		/* Per thread cache of lookupModule() */
#define FLAG_CACHE_SIZE 16		/* Per thread cache of lookupFlag() */
#define MCALL_CACHE_SIZE  4		/* Per thread cache of the meta-call */

/* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -
This module packs SWI-Prolog global data-structures into two structures.
The structure PL_global_data contains all global data that is related to
the state of the system as a  whole, and PL_local_data contains all data
that is related to a Prolog thread.
- - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - */

		 /*******************************
		 *	     CODE DATA		*
		 *******************************/

typedef struct
{
#if VMCODE_IS_ADDRESS
  unsigned short  *_dewam_table;	/* decoding table */
  intptr_t	  _dewam_table_offset;	/* offset of 1st */
  void  **_interpreter_jmp_table;	/* interpreters table */
					/* must be last! (why?) */
  code    _wam_table[I_HIGHEST];	/* code --> address */
#else
  int	  struct_may_not_be_empty;	/* empty structure is illegal */
#endif
  struct				/* see initSupervisors() */
  { code exit[3];			/* I_EXIT */
    code next_clause[3];		/* S_NEXTCLAUSE */
    code virgin[3];			/* S_VIRGIN */
    code undef[3];			/* S_UNDEF */
    code dynamic[3];			/* S_DYNAMIC */
    code incr_dynamic[3];		/* S_INCR_DYNAMIC */
    code thread_local_pred[3];		/* S_THREAD_LOCAL */
    code multifile[3];			/* S_MULTIFILE */
    code staticp[3];			/* S_STATIC */
    code wrapper[3];			/* S_WRAP */
    code trie_gen[3];			/* S_TRIE_GEN */
  } supervisors;
} PL_code_data_t;

typedef struct
{ atom_t	file;			/* current source file */
  IOPOS		position;		/* Line, line pos, char and byte */
} source_location;

		 /*******************************
		 *	    GLOBAL DATA		*
		 *******************************/

struct PL_global_data
{ pl_defaults_t	defaults;		/* system default settings */
  pl_options_t	options;		/* command-line options */
  State		stateList;		/* list of loaded states */
  int		initialised;		/* Heap is initialised */
  int		io_initialised;		/* I/O system has been initialised */
  unsigned int	bootsession;		/* -b boot compilation */
  int		debug_level;		/* Maintenance debugging: 0..9 */
  struct bit_vector *debug_topics;	/* debug topics enabled */

  struct				/* see pl-facts.c */
  { size_t	threshold;		/* flag fact_table_threshold */
    size_t	dynamic_threshold;	/* dynamic_fact_table_threshold */
    TablePP	tables;			/* hidden predicate --> predicate */
    TablePP	rows;			/* Clause --> fact_row */
    size_t	merge_threshold;	/* fact_table_merge_threshold */
    struct fact_table *merged;		/* tables whose clauses are in use */
    unsigned int merge_disabled;	/* see disableMergeFacts() */
    unsigned int merge_epoch;
  } facts;

  struct				/* see pl-qlf.c */
  { size_t	map_threshold;		/* flag qlf_map_threshold */
    qlf_verify_mode verify;		/* flag qlf_verify */
  } qlf;

  struct
  { void *	DB;			/* program resource database */
    atom_t	handle;			/* Symbol for DB */
  } resources;

  struct
  { sig_handler handlers[NUM_SIGNALS];	/* How Prolog receives signals */
#ifdef SIG_ALERT
    int		sig_alert;		/* our alert signal */
#endif
  } signals;

  volatile gen_t _generation;		/* generation of the database */

  struct
  { int		os_argc;		/* main(int argc, char **argv) */
    char **	os_argv;
    int		appl_argc;		/* Application options */
    int		appl_malloc;		/* Array is allocated */
    char **	appl_argv;
    int		notty;			/* -tty: do not use ioctl() */
    int		optimise;		/* -O: optimised compilation */
    int		packs;			/* --no-packs: no packs */
  } cmdline;

  struct
  { char *	CWDdir;
    size_t	CWDlen;
    char *	executable;		/* Running executable */
#ifdef __WINDOWS__
    char *	module;			/* argv[0] module passed */
#endif
  } paths;

  struct
  { size_t	atoms;			/* No. of atoms defined */
    size_t	atom_string_space;	/* # bytes used to store atoms */
    size_t	atom_string_space_freed;/* # bytes in freed atoms */
    size_t	stack_space;		/* # bytes on stacks */
    int		functors;		/* No. of functors defined */
    int		predicates;		/* No. of predicates defined */
    int		modules;		/* No. of modules in the system */
    size_t	clauses;		/* No. clauses */
    size_t	codes;			/* No. of VM codes generated */
    double	user_cputime;		/* User CPU time (whole process) */
    double	system_cputime;		/* Kernel CPU time (whole process) */
    struct
    { int	created;		/* # created hash tables */
      int	destroyed;		/* # destroyed hash tables */
    } indexes;
#ifdef O_ENGINES
    uint64_t	engines_created;	/* # engines created */
    uint64_t	engines_finished;	/* # engines threads */
    uint64_t	threads_created;	/* # threads created */
    uint64_t	threads_finished;	/* # finished threads */
    double	thread_cputime;		/* Total CPU time of threads */
#endif
    int		errors;			/* Printed error messages */
    int		warnings;		/* Printed warning messages */
  } statistics;

#ifdef O_PROFILE
  struct
  { struct PL_local_data *thread;	/* Thread being profiled */
  } profile;
#endif

  struct
  { Module	user;			/* user module */
    Module	system;			/* system predicate module */
    unsigned int generation;		/* Incremented on destroying a module */
    struct
    { struct module_candidate *candidates; /* Unpinned modules */
      Module	free;			/* Collected, for reuse */
      Module	pending;		/* Collected, reuse after next GC */
#ifdef O_PLMT
      simpleMutex mutex;		/* Sync with lookups */
      simpleMutex free_mutex;		/* Guards `free` */
#endif
      size_t	created;		/* Volatile created since last GC */
      size_t	destroyed;		/* Temporary destroyed since last GC */
      int64_t	collected;		/* Total collected */
    } gc;				/* See module GC in pl-modul.c */
  } modules;

  struct
  { TableWP	modules;		/* atom --> module */
  } tables;

#if O_PLMT
  struct				/* Shared table data */
  { struct trie *variant_table;		/* Variant --> table */
    struct node_array *start_nodes;	/* Predicate start nodes in it */
    alloc_pool *node_pool;		/* Node allocation pool for tries */
    counting_mutex  mutex;		/* Sync completion */
    counting_mutex  queue_mutex;	/* Sync lazy monotonic queues */
#ifdef __WINDOWS__
    CONDITION_VARIABLE cvar;
#else
    pthread_cond_t cvar;
#endif
    struct trie_array *waiting;		/* thread --> trie we are waiting for */
    struct idg_registry *idg_registry;	/* IDG nodes of shared tables */
    struct				/* Updates of shared incremental */
    { struct tbl_update *entries;	/* dynamic predicates (ring buffer) */
      size_t   size;			/* Allocated entries */
      uint64_t head;			/* Sequence number of next entry */
      uint64_t tail;			/* Oldest entry still in the log */
      gen_t    complete_after;		/* All updates after this are logged */
      int      subscribers;		/* Threads with private tables */
    } update_log;
  } tabling;

  struct
  { simpleMutex	stripes[TRIE_STRIPES];	/* Write locks of concurrent tries */
  } tries;
#endif

  struct
  { struct trie_node_chunk *chunks;	/* All trie node chunks */
    struct trie_node_chunk *zombies;	/* Freed while atom-GC is active */
#ifdef O_PLMT
    simpleMutex	mutex;			/* Guards the lists */
#endif
  } trie_chunks;

  struct
  { TableWP	record_lists;		/* Key -> record list */
  } recorded_db;

  struct
  { ArithF     *functions;		/* index --> function */
    size_t	functions_allocated;	/* Size of above array */
  } arith;

  struct
  { size_t	highest;		/* Highest atom index */
    atom_array	array;
    AtomTable	table;			/* hash-table */
    int		lookups;		/* # atom lookups */
    int		cmps;			/* # string compares for lookup */
    int		initialised;		/* atoms have been initialised */
#ifdef O_ATOMGC
    int		gc;			/* # atom garbage collections */
    int		gc_active;		/* Atom-GC is in progress */
    int		rehashing;		/* Atom-rehash in progress */
    size_t	builtin;		/* Locked atoms (atom-gc) */
    size_t	no_hole_before;		/* You won't find a hole before here */
    size_t	margin;			/* # atoms to grow before collect */
    size_t	non_garbage;		/* # atoms for after last AGC */
    int64_t	collected;		/* # collected atoms */
    size_t	unregistered;		/* # candidate GC atoms */
    double	gc_time;		/* Time spent on atom-gc */
    PL_agc_hook_t gc_hook;		/* Current hook */
    local_chunk_array local_chunks;	/* See "Thread-local blobs" */
    struct
    { size_t *	chunks;			/* returned chunks, for reuse */
      size_t	count;			/* entries in chunks[] */
      size_t	size;			/* allocated entries of chunks[] */
    } local_pool;
    size_t	local_hole_scan;	/* holeLocalChunk() scans from here */
    size_t	local_unique;		/* # local atoms in the table */
#endif
    atom_t     *for_code[256];		/* code --> one-char-atom */
    PL_blob_t  *types;			/* registered atom types */
    int		text_rank;		/* next rank for text types */
    int		nontext_rank;		/* next rank for non-text types */
    PL_atom_normalize_t normalize_hook;	/* UTF-8 normaliser, NULL if none */
    bool	normalize_hook_load_attempted;	/* tried to install via boot pred */
  } atoms;

  struct
  { TablePP	breakpoints;		/* Code -> Breakpoint table */
  } comp;

  struct
  { ExtensionCell _ext_head;		/* head of registered extensions */
    ExtensionCell _ext_tail;		/* tail of this chain */

    InitialiseHandle initialise_head;	/* PL_initialise_hook() */
    InitialiseHandle initialise_tail;
    PL_dispatch_hook_t dispatch_events; /* PL_dispatch_hook() */

    unsigned int  signature;		/* Foreign predicate signature */
    int		  _loaded;		/* system extensions are loaded */
  } foreign;

#ifdef O_BIGNUM
  struct
  { int initialised;			/* is GMP initialised? */
    int keep_alloc_functions;		/* do not change allocation */
  } gmp;
#endif

  struct				/* pl-format.c */
  { TableWP	predicates;
  } format;

  struct
  { TableWP	table;			/* flag key --> flag */
  } flags;

  struct
  { TableWP	table;			/* global (read-only) features */
    unsigned int generation;		/* invalidate lookupFlag() caches */
    struct retired_flag *retired;	/* replaced global flags */
#ifdef O_PLMT
    simpleMutex	shared_mutex;		/* value of shared flags */
#endif
  } prolog_flag;

  struct
  { size_t	highest;		/* Next index to handout */
    size_t	builtin;		/* Builtin functors are below */
    functor_array array;		/* index --> functor */
    FunctorTable table;			/* hash-table */
    FunctorDef	free;			/* Free functors for reuse */
    size_t	collectable;		/* Collectable created since GC */
    int64_t	collected;		/* # collected functors */
  } functors;

  struct
  { Code	catch_exit_address;	/* See findCatchExit() */
  } exceptions;

  struct
  { struct
    { struct event_list *onabort;	/* Thread aborted */
      struct event_list *onerase;	/* erased clause or dbref */
      struct event_list *onbreak;	/* breakpoint change */
      struct event_list *onframefinish; /* Debugged frame finished */
#ifdef O_ENGINES
      struct event_list *onthreadstart;	/* thread start hook */
      struct event_list *onthreadexit;	/* thread exit hook */
#endif
      struct event_list *onuntable;	/* Untable after reload */
    } hook;
  } event;

  struct
  { Table		tmp_files;	/* Known temporary files */
    struct
    { CanonicalDir     *entries;
      unsigned		size;
    } dir_table;			/* Canonical OS dirs */
    char *		myhome;		/* expansion of ~ */
    char *		fred;		/* last expanded ~user */
    char *		fredshome;	/* home of fred */
    OnHalt		on_halt_list;	/* list of onhalt hooks */
    OnHalt		exit_hooks;	/* how to exit from PL_halt() */
    int			halting;	/* process is shutting down */
    int			gui_app;	/* Win32: Application is a gui app */
    IOFUNCTIONS		iofunctions;	/* initial IO functions */
    IOFUNCTIONS		org_terminal;	/* IO+Prolog terminal functions */
  } os;

  struct
  { Procedure	dgarbage_collect1;
    Procedure	catch3;
    Procedure	reset3;
    Procedure	dtbl_reset6;		/* $tbl_reset/6 */
    Procedure	dtbl_run9;		/* $tbl_run/9 */
    Procedure	dtbl_wkl_answer3;	/* $tbl_wkl_answer/3 */
    Procedure	call_continuation1;	/* call_continuation/1 */
    Procedure	dmeta_call1;		/* $meta_call/1 */
    Procedure	true0;
    Procedure	fail0;
    Procedure	equals2;		/* =/2 */
    Procedure	is2;			/* is/2 */
    Procedure	strict_equal2;		/* ==/2 */
    Procedure	not_strict_equal2;	/* \==/2 */
    Procedure   arg3;			/* arg/3 */
    Procedure   dmember4;		/* $member/4 */
    Procedure	exception_hook5;
    Procedure	print_message2;
    Procedure	foreign_registered2;	/* $foreign_registered/2 */
    Procedure	prolog_trace_interception4;
    Procedure	prolog_break_hook7;	/* prolog:break_hook/7 */
    Procedure	portray;		/* portray/1 */
    Procedure   dcall1;			/* $call/1 */
    Procedure   call1;			/* call/1 */
    Procedure   call3;			/* call/3 */
    Procedure	undefinterc4;		/* $undefined_procedure/4 */
    Procedure   dthread_init0;		/* $thread_init/0 */
    Procedure   dc_call_prolog0;	/* $c_call_prolog/0 */
    Procedure   dinit_goal3;		/* $init_goal/3 */
#ifdef O_ATTVAR
    Procedure	dwakeup1;		/* system:$wakeup/1 */
    Procedure	portray_attvar1;	/* $attvar:portray_attvar/1 */
#endif
    Procedure   comment_hook4;		/* prolog:comment_hook/4 */
    Procedure	tune_gc3;		/* prolog:tune_gc */
    Procedure	trie_gen_compiled2;
    Procedure	trie_gen_compiled3;
    Procedure	exception3;		/* user:exception/3 */
    Procedure	iri_hook4;		/* $iri:iri_hook/4 */
    Procedure	absolute_file_name3;	/* system:absolute_file_name/3 */
    Procedure	c_open_resource3;	/* $rc:c_open_resource/3 */
    Procedure	clear_source_admin1;	/* system:$clear_source_admin/1 */
    Procedure	answer_completion2;	/* $tabling:answer_completion/2 */
    Procedure	update7;		/* $tabling:update/7 */
    Procedure	answer_count_restraint0;/* $tabling:answer_count_restraint/0 */
    Procedure	radial_restraint0;	/* $tabling:radial_restraint/0 */
    Procedure	tripwire3;		/* $tabling:tripwire/3 */
#if O_ENGINES
    Procedure	signal_is_blocked1;	/* $syspreds:signal_is_blocked1/1 */
#endif
#if O_PLMT
    Procedure	dgc0;			/* system:$gc/0 */
#endif
    Procedure	drun_undo1;		/* $syspreds:$run_undo/1 */
    Procedure	drun_initialization2;	/* system:$run_initialization/2 */
    Procedure	dtranslated_source2;	/* system:$translated_source/2 */
    Procedure	findall_loop4;		/* $bags:findall_loop/4 */
    Procedure	heartbeat0;		/* prolog:heartbeat/0 */
#if O_VM_REENTER
    Procedure	vm_reenter0;		/* system:'$vm_reenter'/0 */
#endif

    int		static_dirty;		/* #static dirty procedures */
#ifdef O_CLAUSEGC
    TablePP	dirty;			/* Table of dirty procedures */
#endif
    struct
    { struct proc_candidate *candidates; /* PROC_VOLATILE procedures */
      Procedure free;			/* Collected, for reuse */
      Procedure pending;		/* Collected, reuse after next GC */
      TablePP	marking;		/* Definition -> Procedure */
#ifdef O_PLMT
      simpleMutex mutex;		/* Sync with lookups */
      simpleMutex free_mutex;		/* Guards `free` */
#endif
      size_t	created;		/* Volatile created since last GC */
      int64_t	collected;		/* Total collected */
      int	disabled;		/* Do not collect if > 0 (profiler) */
    } gc;				/* See procedure GC in pl-proc.c */
    unsigned int mcall_generation;	/* See resolveMetaCallProcedure() */
  } procedures;

  struct				/* see raiseInferenceLimitException() */
  { int		initialized;
    predicate_t	not_exceed_[6];
  } inference_limit;

  struct
  { ClauseRef	lingering;		/* Unlinked clause refs */
    size_t	lingering_count;	/* # Unlinked clause refs */
    int		cgc_active;		/* CGC is running */
    int		gc_level;		/* gc_code_level; flag gc_code */
    int64_t	cgc_count;		/* # clause GC calls */
    int64_t	cgc_reclaimed;		/* # clauses reclaimed */
    double	cgc_time;		/* Total time spent in CGC */
    size_t	dirty;			/* # dirty clauses */
    size_t	erased;			/* # erased pending clauses */
    size_t	erased_size;		/* memory used by them */
    size_t	erased_size_last;	/* memory used by them after last CGC */
    size_t	db_erased_refs;		/* Clause references on erased clauses */
    int		cgc_space_factor;	/* Max total/margin garbage */
    double	cgc_stack_factor;	/* Price to scan stack space */
    double	cgc_clause_factor;	/* Pce to scan clauses */
    Clause	top_clause;		/* See PL_open_query() */
    struct clause_ref top_cref;		/* Its reference */
  } clauses;

  struct
  { float	min_speedup;
    float	max_var_fraction;
    float	min_speedup_ratio;
    int		max_lookahead;
    int		min_clauses;
  } clause_index;

  struct
  { size_t	highest;		/* highest source file index */
    size_t	no_hole_before;		/* All filled before here */
    srcfile_array array;		/* index --> file */
    TableWP	table;			/* name  --> file */
  } files;

#ifdef HAVE_TGETENT
  struct
  { int    initialised;			/* initialisation status */
    char  *_string_area;		/* static area for tgetstr */
    char  *_string_area_end;		/* end of _string_area */
    char  *_buf_area;			/* static area for tgetent */
    TableWP _capabilities;		/* User-level capability table */
  } terminal;
#endif

#ifdef O_ENGINES
  struct
  { PL_thread_info_t   *free;		/* Free threads */
    int			highest_allocated; /* Highest with info struct */
    int			thread_max;	/* Size of threads array */
    int			highest_id;	/* Highest Id of life thread  */
    int			peak_id;	/* Highest Id of any thread  */
    PL_thread_info_t  **threads;	/* Pointers to thread-info */
#ifdef O_PLMT
#ifdef __WINDOWS__
    HINSTANCE		instance;	/* Win32 process instance */
#endif
    int			enabled;	/* threads are enabled */
    int			mutex_next_id;	/* next id for anonymous mutexes */
    TableWP		mutexTable;	/* Name --> mutex table */
    counting_mutex     *mutexes;	/* Registered mutexes */
    struct
    { pthread_mutex_t	mutex;
      pthread_cond_t	cond;
      unsigned int	requests;
      unsigned int	initialized;	/* mutex and condvar are initialized */
    } gc;
    struct
    { pthread_mutex_t	mutex;
      pthread_cond_t	cond;
    } index;
    linger_list	       *lingering;
    Table		debug_classes;	/* Class -> debug (bool) */
#endif
  } thread;
#endif /*O_ENGINES*/

  struct
  { functor_t dict_functors[CACHED_DICT_FUNCTORS];
  } dict;

#ifdef O_LOCALE
  struct
  { TableWP		localeTable;	/* Name --> locale table */
    PL_locale	       *default_locale;	/* System wide default */
  } locale;
#endif

  struct
  { int tz_initialized;			/* time zone is initialized */
  } date;

  struct stack		combined_stack; /* ID for combined stack */

  struct
  { cleanup_status cleaning;		/* Inside PL_cleanup() */
    int status;				/* code and flags */
    int cancelled;			/* Times halt was cancelled */
    int thread;				/* Initiating thread */
  } halt;
};


		 /*******************************
		 *	     LOCAL DATA		*
		 *******************************/

#define LD_MAGIC	0x3cfd82b4	/* Valid local-data structure */

struct PL_local_data
{ uintptr_t	magic;			/* LD_MAGIC */
  LocalFrame    environment;		/* Current local frame */
  Choice	choicepoints;		/* Choice-point chain */
  FliFrame      foreign_environment;	/* Current foreign context */
  Definition	light_call;		/* Running light foreign predicate */
  QueryFrame    query;			/* Currently open query */
  Word		mark_bar;		/* Mark globals > this one */
  Word		gen_bar;		/* Old generation is below this */
#ifdef O_GVAR
  Word		frozen_bar;		/* Frozen part of the global stack */
#endif
  Code		fast_condition;		/* Fast condition support */
  pl_stacks_t   stacks;			/* Prolog runtime stacks */
  int		alerted;		/* Special mode. See updateAlerted() */
  int		slow_unify;		/* do not use inline unification */
  int		critical;		/* heap is being modified */
  int		break_level;		/* current break level */
  Stack		outofstack;		/* thread is out of stack */
  int		trim_stack_requested;	/* perform a trim-stack */
  int		in_print_message;	/* Inside printMessage() */
  void *	glob_info;		/* pl-glob.c */
  IOENC		encoding;		/* default I/O encoding */
  Sunicode_atoms_t unicode_atoms;	/* default atom-content policy */
  struct PL_local_data *next_free;	/* see maybe_free_local_data() */

  struct
  { wsigmask_t	pending;		/* PL_raise() pending signals */
#if STDC_CV_ALERT /* use C11 condition variable/mutex for thread signalling */
    cnd_t	alert_cv;		/* notify when a signal is in pending */
    mtx_t	alert_mtx;		/* lock on this while waiting for _cv */
#endif
    int		current;		/* currently processing signal */
    int		is_sync;		/* current signal is synchronous */
#ifndef __unix__
    int		forced;			/* Forced signal */
#endif
#ifdef O_ALTSIGSTACK
    void       *alt_stack;		/* Stack to handle SIGSEGV on */
#endif
  } signal;

  struct
  { char       *getstr_buffer;		/* getString() buffer */
    size_t	getstr_buffer_size;	/* size of getstr_buffer */
    struct wic_state *write_state;	/* qlf-write state */
    struct wic_state *read_state;	/* qlf-read state */
  } qlf;

  struct
  { atom_t	current;		/* current global prompt */
    atom_t	first;			/* how to prompt first line */
    int		first_used;		/* did we do the first line? */
    int		next;			/* prompt on next read operation */
  } prompt;

  source_location read_source;		/* file, line, char of last term */

  struct
  { term_t	term;			/* exception term */
    term_t	bin;			/* temporary handle for exception */
    term_t	printed;		/* already printed exception */
    term_t	tmp;			/* tmp for errors */
    term_t	pending;		/* used by the debugger */
    term_t	fr_rewritten;		/* processed by exception_hook() */
    bool	in_hook;		/* inside exception_hook() */
    bool	processing;		/* processing an exception */
    exception_frame *throw_environment;	/* PL_throw() environments */
  } exception;

#ifdef O_ATTVAR
  struct
  { term_t	head;			/* Head of wakeup list */
    term_t	tail;			/* Tail of this list */
    term_t	gc_attvars;		/* place for attvars during GC */
    Word	attvars;		/* linked list of all attvars */
    int		call_residue_vars_count; /* # call_residue_vars/2 active */
  } attvar;
#endif

  struct
  { term_t	dummy;			/* see trimStacks() */
  } trim;

  struct
  { term_t	h[TMP_PTR_SIZE];	/* temporary handles. See unify_ptrs */
    int		top;			/* Top-of-stack index */
  } tmp;

#ifdef O_GVAR
  struct
  { Table	nb_vars;		/* atom --> value */
    int		grefs;			/* references to global stack */
  } gvar;
#endif

  struct
  { uint64_t	next_at;		/* inferences of next yield event */
    uint64_t	frequency;		/* heartbeat period (inferences) */
    uint64_t	heartbeat_at;		/* inferences of next heartbeat */
#if O_VM_REENTER
    uint64_t	reenter_at;		/* inferences of next VM re-entry */
    bool	reentering;		/* '$vm_reenter'/0 yields */
#endif
  } yield;

#ifdef __EMSCRIPTEN__
  struct
  { term_t yield_request;		/* See '$await'/2 in wasm/pl-wasm.c */
    term_t yield_result;
    bool   yield_unified;
  } wasm;
#endif

  struct
  { uint64_t	inferences;		/* inferences in this thread */
    uint64_t	last_cputime;		/* milliseconds last CPU time */
    uint64_t	last_systime;		/* milliseconds last SYSTEM time */
    uint64_t	last_real_time;		/* Last Real Time (seconds since Epoch) */
    double	start_time;		/* When Thread was started */
    double	last_walltime;		/* Last Wall time (m-secs since start) */
    double	user_cputime;		/* User saved CPU time */
    double	system_cputime;		/* Kernel saved CPU time */
    int		errors;			/* Printed error messages */
    int		warnings;		/* Printed warning messages */
  } statistics;

#ifdef O_BIGNUM
  struct
  { ar_context *context;		/* current allocation context */
    size_t	max_integer_size;	/* Max size of MPZ data */
  } gmp;
#endif

#ifdef O_PROFILE
  struct
  { int		accounting;		/* we are accounting */
    int		sum_ok;			/* siblings are counted */
    prof_status	active;			/* profiler is on */
    prof_status	mode;			/* mode that collected the data */
    bool	gc_disabled;		/* we disabled procedure GC */
    prof_control ports_control;		/* which port counts are generated? */
    unsigned int sample_period;		/* profile sample period (usecs.) */
    struct call_node *current;		/* `current' node */
    struct call_node *roots;		/* list of root-nodes */
    uint64_t	samples;		/* profile samples */
    uint64_t	ticks;			/* profile ticks total (nsec) */
    uint64_t	accounting_ticks;	/* Ticks in profCall() and friends */
    size_t	nodes;			/* #Recorded nodes */
    struct prof_index *index;		/* handle -> nodes, for summing */
    int64_t	time_at_last_tick;	/* nsec since time_at_start */
    double	time_at_start;		/* Time at last start */
    double	time;			/* recorded CPU time */
    struct				/* PROF_*_EXACT clock */
    { uint64_t	last;			/* prof_clock() at last switch */
      uint64_t	start;			/* prof_clock() at start */
      int64_t	start_ns;		/* monotonic nsec at start */
      uint64_t	raw;			/* unconverted ticks total */
      uint64_t	accounting;		/* unconverted accounting ticks */
					/* PROF_CPU_EXACT window */
      uint64_t	win_start;		/* prof_clock() at window start */
      uint64_t	win_length;		/* window length in prof_clock() units */
      uint64_t	long_interval;		/* close window after this interval */
      int64_t	win_cpu;		/* thread CPU nsec at window start */
      uint64_t	win_accounting;		/* accounting in this window */
      struct call_node *win_nodes;	/* nodes charged in this window */
    } clock;
    struct				/* global stack accounting */
    { uint64_t	last;			/* prof_mem_clock() at last switch */
      uint64_t	allocated;		/* total allocated (bytes) */
      uint64_t	discarded;		/* total discarded by backtracking */
      uint64_t	gc_reclaimed;		/* total reclaimed by GC */
      int64_t	gc_start;		/* GC gained at activation */
      uint64_t	gc_count;		/* # GCs while profiling */
      int64_t	gc_count_start;		/* # GCs at activation */
    } mem;
  } profile;
#endif /* O_PROFILE */

  struct
  { Module	typein;			/* module for type in goals */
    Module	source;			/* module we are reading clauses in */
    struct				/* See lookupModule() */
    { atom_t	name[MODULE_CACHE_SIZE];
      Module	module[MODULE_CACHE_SIZE];
      unsigned int generation;		/* GD->modules.generation */
    } cache;
    Module	hazard;			/* See resolveVolatileModule() */
  } modules;

  struct				/* See resolveMetaCallProcedure() */
  { struct
    { word	key;			/* atom or functor of the goal */
      Module	module;			/* context module */
      unsigned int extra;		/* extra arguments (call/N) */
      Procedure	procedure;		/* the cache holds a reference */
    } entry[MCALL_CACHE_SIZE];
    unsigned int generation;		/* GD->procedures.mcall_generation */
  } mcall_cache;

  struct
  { intptr_t	generator;		/* See PL_atom_generator() */
    atom_t	unregistering;		/* See PL_unregister_atom() */
    functor_t	volatile_functor;	/* See lookupVolatileFunctor() */
    Procedure	volatile_procedure;	/* See resolveVolatileProcedure() */
    unsigned int functor_hide;		/* See startHideFunctors() */
    int		gc_active;		/* Thread is running atom-gc */
    struct
    { unsigned	next;			/* first unused slot */
      unsigned	count;			/* slots in index[] */
      size_t	index[ATOM_RESERVE_BATCH]; /* reserved atom slots */
    } reserved;				/* See reserveAtom() */
    struct
    { size_t *	chunks;			/* numbers of the chunks we own */
      size_t	count;			/* entries in chunks[] */
      size_t	size;			/* allocated entries of chunks[] */
      size_t	cursor;			/* chunks before this are full */
      local_atom_chunk *current;	/* = chunks[cursor] or NULL */
      size_t	live;			/* # live local atoms */
      size_t	created;		/* # created since the last sweep */
      size_t	promoted;		/* # we promoted since the last shed */
      size_t	threshold;		/* sweep when live reaches this */
      size_t	units;			/* gc_margin units of live atoms */
      size_t	units_kept;		/* units after the last sweep */
      bool	units_due;		/* a gc_margin was reached */
      bool	sweeping;		/* releasing our local atoms */
      size_t	collected;		/* total reclaimed by the sweep */
      unsigned	sweeps;			/* # sweeps done */
    } local;				/* See "Thread-local blobs" */
  } atoms;

  struct
  { VarDef *	vardefs;		/* compiler variable analysis */
    size_t	nvardefs;
    size_t	filledVars;
  } comp;

  struct
  { Buffer	buffered;		/* Buffered events */
    int		delay_nesting;		/* How deeply is delay nested? */

#ifdef O_ENGINES
    struct
    { struct event_list *onthreadexit;	/* thread exit hook */
    } hook;
#endif
  } event;

  struct
  { struct
    { Number	base;
      Number	top;
      Number	max;
    } stack;
#ifdef O_BIGNUM
    struct
    { gmp_randstate_t state;
      int initialised;
    } random;
    struct
    { size_t max_rational_size;
      atom_t max_rational_size_action;
    } rat;
#endif
    struct
    { unsigned int flags;		/* FTL_* */
    } f;
  } arith;

#if O_CYCLIC
  struct
  { segstack lstack;			/* Stack for cycle-links */
    segstack vstack;			/* Stack for visited marks */
  } cycle;
#endif

  struct
  { struct tbl_component *component;    /* active component */
    struct tbl_status *saved_status;	/* Hidden components (break, ...) */
    size_t incomplete_tables;		/* # tables in created_worklists */
    size_t active_components;		/* # components with SCC_ACTIVE */
    struct trie *variant_table;		/* Variant --> table */
    struct node_array *start_nodes;	/* Predicate start nodes in it */
    alloc_pool *node_pool;		/* Node allocation pool for tries */
    struct idg_registry *idg_registry;	/* IDG nodes of private tables */
    size_t dyn_orphan_events;		/* Dynamic nodes that lost a dependent */
    size_t concurrent_idg_nodes;	/* Private IDG nodes with shared children */
    int	has_scheduling_component;	/* A leader was created */
    struct tbl_component *fresh_component; /* Created, leader not running */
    int in_answer_completion;		/* Running answer completion */
    int in_assert_propagation;		/* Running propagate_assert/1 */
    unsigned int flags;			/* Global flags (TF_*) */
    term_t delay_list;			/* Global delay list */
    term_t idg_current;			/* Current node in IDG (trie symbol) */
    term_t link_current;		/* Current link (index+1), see links */
    struct tbl_links *links;		/* Remember what answers depend on */
#ifdef O_PLMT
    struct				/* See GD->tabling.update_log */
    { uint64_t cursor;			/* Next entry to apply */
      gen_t    tx_limit;		/* Synced as far as visible in tx */
      gen_t    lost_from;		/* Lost updates are in */
      gen_t    lost_to;			/* lost_from..lost_to (0: none) */
      bool subscribed;			/* We are counted as subscriber */
      bool skip_sync;			/* Re-evaluating the top table */
    } update_log;
#endif
    struct
    { int walks;			/* Walks that may resume from an mdep */
      struct idg_mdep *dead;		/* Freed while walks > 0 */
    } mdeps;
    Buffer	mono_pending;		/* Deferred monotonic answers to add */
    struct
    { void *list[4];			/* Freed objects (TBL_FREE_*) */
      unsigned short count[4];		/* Length of list[] */
      bool closed;			/* Thread is terminating */
    } free_objects;
    struct				/* Prolog handles (see pl-tabling.c) */
    { struct tbl_handle_slot *slots;	/* Handle index --> object */
      size_t size;			/* Allocated slots */
      size_t top;			/* Slots in use or on the free list */
      size_t free;			/* First free slot + 1, or 0 */
      size_t live;			/* # slots in use */
      size_t serial;			/* Serial of the last handle */
    } handles;
    struct
    { atom_t max_table_subgoal_size_action;
      size_t max_table_subgoal_size;
      atom_t max_table_answer_size_action;
      size_t max_table_answer_size;
      atom_t max_answers_for_subgoal_action;
      size_t max_answers_for_subgoal;
      atom_t max_incomplete_subgoals_action;
      size_t max_incomplete_subgoals;
      atom_t max_scc_subgoals_action;
      size_t max_scc_subgoals;
    } restraint;
  } tabling;

  struct
  {
#ifdef __BEOS__
    status_t	dl_error;		/* dlopen() emulation in pl-beos.c */
#endif
    int		rand_initialised;	/* have we initialised random? */
#ifdef O_DDE
    unsigned	dde_instance;		/* Actually DWORD */
#endif
  } os;

  struct
  { TableWP	  table;		/* local Prolog flag table */
    struct				/* see lookupFlag() */
    { atom_t		   name[FLAG_CACHE_SIZE];
      struct _prolog_flag *flag[FLAG_CACHE_SIZE];
      unsigned int	   generation;
    } cache;
    pl_features_t mask;			/* Masked access to booleans */
    int		  write_attributes;	/* how to write attvars? */
    occurs_check_t occurs_check;	/* Unify and occurs check */
    bool	   incomparable_error;	/* Flag incomparable=error */
    bool	   ill_typed_fail;	/* Flag ill_typed=fail */
    access_level_t access_level;	/* Current access level */
    unsigned int   unknown_option;	/* OPT_UNKNOWN_* */
  } prolog_flag;

  struct
  { size_t	compile_threshold;	/* flag table_compile_threshold */
    size_t	drop_intermediate;	/* flag table_drop_intermediate */
  } table_flags;

  struct
  { FindData	find;			/* /<ports> <goal> in tracer */
    struct
    { char	resume_action;		/* Restart after yield */
      short	port;			/* Port on which we stopped */
      bool	nodebug;		/* continue in nodebug mode */
      struct
      { bool	is_jump;		/* Distinguish the two REDO ports */
	struct clause_choice chp;	/* Clause redo context */
      } redo;
      struct
      { term_t	catchfr_ref;		/* Catching frame reference */
	Stack	outofstack;		/* We are processing an out-of-stack */
	bool	start_tracer;		/* Start debugger asap */
      } exception;
    } yield;
  } trace;

  struct findall_state *bags;		/* findall/3 store  */

  struct
  { AbortHandle	_abort_head;		/* PL_abort_hook() */
    AbortHandle _abort_tail;

    buffer	_discardable_buffer;	/* PL_*() character buffers */
    string_stack string_buffers;	/* PL_*() string buffers */

    int		SP_state;		/* For SICStus interface */
  } fli;

  struct				/* Local IO stuff */
  { IOSTREAM *streams[6];		/* handles for standard streams */
    st_check stream_type_check;		/* Check bin/text streams? */
					/* do not copy from parent */
    struct input_context *input_stack;	/* maintain input stream info */
    struct output_context *output_stack; /* maintain output stream info */
    int	portray_nesting;		/* depth of portray nesting */
  } IO;

  struct
  { fid_t	numbervars_frame;	/* Numbervars choice-point */
  } var_names;

#ifdef O_LIMIT_DEPTH
  struct
  { size_t limit;
    size_t reached;
  } depth_info;
#endif

#ifdef O_INFERENCE_LIMIT
  struct
  { int64_t limit;			/* Raise at this count */
  } inference_limit;
#endif

  definition_refs predicate_references;	/* Referenced predicates */

  pl_shift_status_t shift_status;	/* Stack shifter status */
  pl_debugstatus_t _debugstatus;	/* status of the debugger */
  struct btrace *btrace_store;		/* C-backtraces */
#if O_DEBUG
  pl_internaldebugstatus_t internal_debug; /* status of C-level debug flags */
#endif

#ifdef O_ENGINES
  struct
  { struct _PL_thread_info_t *info;	/* info structure */
    uint64_t seq_id;			/* Sequence id (Unique) */
					/* Communication */
    message_queue messages;		/* Message queue */
    struct _thread_sig   *sig_head;	/* Head of signal queue */
    struct _thread_sig   *sig_tail;	/* Tail of signal queue */
    DefinitionChain local_definitions;	/* P_THREAD_LOCAL predicates */
    int magic;				/* PL_THREAD_MAGIC (checking) */
    int exit_requested;			/* Thread is asked to exit */
    struct _PL_thread_info_t *creator;	/* Thread that created me */
    uint64_t creator_seq_id;		/* Seq id of creater */
#ifdef O_PLMT
    simpleMutex scan_lock;		/* Hold for asynchronous scans */
    thread_wait_for *waiting_for;	/* thread_wait/2 info */
    alert_channel alert;		/* How to alert the thread */
    double child_cputime;		/* Time of completed children */
    uint64_t child_inferences;		/* Inferences in children */
#endif
  } thread;
#endif

  struct tr_state
  { gen_t	      gen_start;	/* Global start generation */
    gen_t	      gen_base;		/* Local  start generation */
    gen_t	      gen_max;		/* Transaction max gen */
    gen_t	      gen_nest;		/* Start of nested generation */
    gen_t	      generation;	/* Local current generation */
    TablePW	      clauses;		/* Affected clauses */
    TablePW	      predicates;	/* Pred --> last modified */
    struct tbl_trail *table_trail;	/* Affected tables */
    struct tr_source *sources;		/* Files that changed clauses */
    term_t	      id;		/* Default the goal */
    struct tr_stack  *stack;		/* Nested transaction stack */
    unsigned int      flags;		/*  */
    struct tr_state  *suspended;	/* Suspended for loading a file */
  } transaction;

#ifdef O_LOCALE
  struct
  { PL_locale *current;			/* Current locale */
  } locale;
#endif

  struct
  { size_t	erased_skipped;		/* # erased clauses skipped */
    int64_t	cgc_inferences;		/* Inferences at last cgc consider */
    struct
    { size_t	erased;			/* Erased in thread-local predicates */
      size_t	threshold;		/* Run local clause GC at erased */
      bool	active;			/* Local clause GC is running */
      ClauseRef	lingering;		/* Unlinked by local clause GC */
      size_t	collections;		/* # local clause GCs */
      size_t	reclaimed;		/* # clauses they reclaimed */
    } local;
  } clauses;

  struct				/* See pl-ddebug.c */
  { term_t	root;			/* State of the recorder */
    bool	active;			/* We are recording */
    unsigned	suspended;		/* >0: do not record calls */
    Code	undef_pc;		/* PC of call to undefined predicate */
    int64_t	session;		/* Current recording */
    int64_t	last_session;		/* Last recording started */
    int64_t	calls;			/* # calls recorded */
    uintptr_t	hazards;		/* PRF_HAZARDS of all calls */
    size_t	max_nodes;		/* Budget for the tree */
    size_t	shed_at;		/* Prune if we have more nodes */
    size_t	max_depth;		/* Do not record deeper calls */
    struct dd_search *search;		/* Also record all calls and answers */
    struct trie	*goals;			/* Only collect the goals called */
    term_t	tmp;			/* Term to be recorded */
    struct dd_clause_cache *clauses;	/* Clause --> clause reference */
  } ddebug;

#ifdef O_COVERAGE
  struct
  { struct coverage *data;		/* Data for the coverage collection */
    int		     active;		/* This thread is recording */
  } coverage;
#endif

  struct
  { gen_t	generation;		/* reload generation */
    int		nesting;		/* reload nesting */
    TablePP	pending;		/* transaction: hidden Clause -> SourceFile */
  } reload;

  struct
  { DefinitionChain nesting;		/* Nesting chain in the autoloader */
    Definition	loop;			/* We are looping on this def */
  } autoload;

  struct
  { term_t undo_list;			/* Stacked undo goals */
    Buffer scheduled;
    int    running;
  } undo;

  struct
  { size_t _total_marked;		/* # marked global cells */
    size_t _trailcells_deleted;		/* # garbage trailcells */
    size_t _relocation_chains;		/* # relocation chains (debugging) */
    size_t _relocation_cells;		/* # relocation cells */
    size_t _relocated_cells;		/* # relocated cells */
    size_t _needs_relocation;		/* # cells that need relocation */
    size_t _local_marked;		/* # marked local -> global ptrs */
    size_t _marks_swept;		/* # marks swept */
    size_t _marks_unswept;		/* # marks swept */
    size_t _alien_relocations;		/* # alien_into_relocation_chain() */
    size_t _local_frames;		/* frame count for debugging */
    size_t _choice_count;		/* choice-point count for debugging */
    int  *_start_map;			/* bitmap with legal global starts */
    sigset_t saved_sigmask;		/* Saved signal mask */
    int64_t inferences;			/* #inferences at last GC */
    pl_gc_status_t	status;		/* Garbage collection status */
#ifdef O_CALL_RESIDUE
    int			marked_attvars;	/* do not GC attvars */
#endif
    int active;				/* GC is running in this thread */
    gc_stats stats;			/* GC performance history */
    Word   young_base;			/* During GC: bottom of collected area */
    struct
    { Word  *addrs;			/* Old cells written without trail */
      size_t count;			/* #used */
      size_t size;			/* #allocated */
      bool   overflow;			/* Too many: next GC is major */
    } remembered;
    struct
    { Word  *addrs;			/* Old cells that act as roots */
      size_t count;			/* #used */
      size_t size;			/* #allocated */
    } gen_roots;
    size_t major_live;			/* Cells alive after last major GC */
    unsigned int minor_count;		/* #minor GCs since last major */
    bool   force_major;			/* Next GC must be a major one */
    gc_trace_queue trace;		/* Pending trace_gc messages */

					/* These must be at the end to be */
					/* able to define O_DEBUG in only */
					/* some modules */
#if defined(O_DEBUG) || defined(SECURE_GC)
    intptr_t _trailtops_marked;		/* # marked trailtops */
    Word *_mark_base;			/* Array of marked cells addresses */
    Word *_mark_top;			/* Top of this array */
    TablePW _check_table;		/* relocation address table */
    TablePW _local_table;		/* marked local variables */
    int  _relocated_check;		/* Verify relocated addresses? */
    unsigned int incr_seed;		/* Seed for random stack increments */
#endif
  } gc;

#if O_VMI_FUNCTIONS
  struct
  { int		return_code;		/* SOLUTION_RETURN() */
  } vm;
#endif
};

GLOBAL PL_global_data_t PL_global_data;
GLOBAL PL_code_data_t	PL_code_data;
GLOBAL PL_local_data_t  PL_local_data;
#if defined(O_ENGINES) && !defined(O_PLMT)
GLOBAL PL_local_data_t *PL_current_engine_ptr;
#endif

#define GD (&PL_global_data)
#define CD (&PL_code_data)

#define functor_array		(GD->functors.array)
#define systemDefaults		(GD->defaults)

#define environment_frame	(LD->environment)
#define fli_context		(LD->foreign_environment)
#define source_file_name	(LD->read_source.file)
#define source_line_no		(LD->read_source.position.lineno)
#define source_line_pos		(LD->read_source.position.linepos)
#define source_char_no		(LD->read_source.position.charno)
#define source_byte_no		(LD->read_source.position.byteno)
#define exception_term		(LD->exception.term)
#define exception_bin		(LD->exception.bin)
#define exception_printed	(LD->exception.printed)
#define gc_status		(LD->gc.status)
#define debugstatus		(LD->_debugstatus)
#define Suser_input		(LD->IO.streams[SNO_USER_INPUT])
#define Suser_output		(LD->IO.streams[SNO_USER_OUTPUT])
#define Suser_error		(LD->IO.streams[SNO_USER_ERROR])
#define Scurin			(LD->IO.streams[SNO_CURRENT_INPUT])
#define Scurout			(LD->IO.streams[SNO_CURRENT_OUTPUT])
#define Sprotocol		(LD->IO.streams[SNO_PROTOCOL])
#define Sdin			Suser_input		/* not used for now */
#define Sdout			Suser_error

#ifdef VMCODE_IS_ADDRESS
#define dewam_table		(CD->_dewam_table)
#define dewam_table_offset	(CD->_dewam_table_offset)
#define wam_table		(CD->_wam_table)
#define interpreter_jmp_table	(CD->_interpreter_jmp_table)
#endif /*VMCODE_IS_ADDRESS*/

#endif /*PL_GLOBAL_H_INCLUDED*/
