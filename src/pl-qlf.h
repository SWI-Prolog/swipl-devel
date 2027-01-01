/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1985-2023, University of Amsterdam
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

#include "pl-incl.h"

#ifndef _PL_WIC_H
#define _PL_WIC_H

		 /*******************************
		 *    FUNCTION DECLARATIONS	*
		 *******************************/

bool		loadWicFromStream(const char *rcpath, IOSTREAM *fd);
bool		compileFileList(IOSTREAM *out, int argc, char **argv);
void		qlfCleanup(void);
bool		loadPendingClauses(Definition def);
bool		openPendingFacts(Definition def);
size_t		pendingClauses(Definition def);
bool		pendingFacts(Definition def);
struct fact_table *accessFacts(Definition def);
bool		factsProperty(Definition def, atom_t key, term_t value);
size_t		dropPendingClauses(Definition def);
bool		openedFacts(Definition def);

/* Must be called before inspecting or changing the clauses of def */

static inline bool
ensureClauses(Definition def)
{ return likely(isoff(def, P_QLF_PENDING)) || loadPendingClauses(def);
}

void		qlfPutStringW(const pl_wchar_t *w, size_t len, IOSTREAM *fd);
void		qlfGetStringW(IOSTREAM *fd, Buffer buf);

#endif /*_PL_WIC_H*/
