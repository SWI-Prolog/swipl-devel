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

:- module(test_gc_trace_fact,
          [ test_gc_trace_fact/0
          ]).
:- use_module(library(plunit)).

/** <module> Test GC while tracing the exit of a fact

If the last argument of a fact is a compound that is created by the head
unification, the VM's argument pointer points at the top of the global
stack when the fact exits.  GC started by the C code that calls the
tracer hook used this as a root and crashed.
*/

test_gc_trace_fact :-
    run_tests([ gc_trace_fact
              ]).

:- begin_tests(gc_trace_fact).

test(exit) :-
    setup_call_cleanup(
        asserta((user:prolog_trace_interception(_,_,_,continue)), Ref),
        forall(between(1, 200, Free), trace_fact(Free)),
        erase(Ref)).

:- end_tests(gc_trace_fact).

%   Call fact/2 in trace mode, starting with Free free cells on the
%   global stack.  As we do not know how many cells are used before the
%   exit port, the test tries a range.

trace_fact(Free) :-
    setup_call_cleanup(
        trace,
        ( fill_global(Free, Term),
          fact(have, _),
          arg(1, Term, _)               % keep Term alive
        ),
        nodebug).

fill_global(Free, Term) :-
    garbage_collect,
    trim_stacks,
    statistics(global, Size),
    statistics(globalused, Used),
    Arity is (Size-Used)//8 - Free,
    (   Arity > 0
    ->  functor(Term, f, Arity)
    ;   Term = f(_)
    ).

fact(have, aux+have).
