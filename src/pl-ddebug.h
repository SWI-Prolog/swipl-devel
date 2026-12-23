/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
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


#ifndef PL_DDEBUG_H_INCLUDED
#define PL_DDEBUG_H_INCLUDED

#ifdef O_PROFILE			/* shares frame field with profiler */

/* fr->proof_info holds the depth of the open call of the frame and
   whether this call is the one of the frame itself:

	(depth<<FRP_BITS) | flags
*/

#define FRP_RECORDED	0x1		/* The frame has its own open call */
#define FRP_QUIET	0x2		/* Ignore hazards of what we call */
#define FRP_BITS	2

/* Flag of a recorded call.  The others are private to pl-ddebug.c */
#define PRF_CUT		0x4		/* Children were not kept */

#define Recording(g) if ( unlikely(LD->ddebug.active) ) g

/* Call `goal' from the VM.  It may use GC and raise an exception */
#define RecordOrThrow(goal) \
	Recording( \
	{ bool _rc; \
	  SAVE_REGISTERS(QID); \
	  _rc = goal; \
	  LOAD_REGISTERS(QID); \
	  if ( !_rc ) \
	    THROW_EXCEPTION; \
	})

/* Do not record system callbacks that are called between these two.
   Restores the old value because a recording may be started in between.
*/
#define SUSPEND_RECORDING() \
	unsigned _old_suspended = LD->ddebug.suspended++
#define RESUME_RECORDING() \
	(void)(LD->ddebug.suspended = _old_suspended)

#if USE_LD_MACROS
#define	dd_call(pc)		LDFUNC(dd_call, pc)
#define	dd_clause(fr)		LDFUNC(dd_clause, fr)
#define	dd_exit(fr)		LDFUNC(dd_exit, fr)
#define	dd_open_query(top)	LDFUNC(dd_open_query, top)
#define	dd_redo(_)		LDFUNC(dd_redo, _)
#define	dd_raise(fr)		LDFUNC(dd_raise, fr)
#define	dd_hazard(flag)		LDFUNC(dd_hazard, flag)
#endif /*USE_LD_MACROS*/

#define LDFUNC_DECLARATIONS

COLD bool	dd_call(Code pc);
COLD void	dd_clause(LocalFrame fr);
COLD bool	dd_exit(LocalFrame fr);
COLD void	dd_open_query(LocalFrame top);
COLD void	dd_redo(void);
COLD void	dd_raise(LocalFrame fr);
COLD void	dd_hazard(uint64_t flag);

#undef LDFUNC_DECLARATIONS

#else /*O_PROFILE*/

#define Recording(g)			/* used without ; after a block */
#define RecordOrThrow(goal)
#define SUSPEND_RECORDING() (void)0
#define RESUME_RECORDING()  (void)0

#endif /*O_PROFILE*/
#endif /*PL_DDEBUG_H_INCLUDED*/
