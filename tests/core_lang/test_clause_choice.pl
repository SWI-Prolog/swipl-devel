/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2026, University of Amsterdam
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

:- module(test_clause_choice,
          [ test_clause_choice/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(apply)).
:- use_module(library(yall)).

test_clause_choice :-
    run_tests([ clause_choice
              ]).

:- dynamic p/1.

:- begin_tests(clause_choice,
               [ condition(current_prolog_flag(threads, true))
               ]).

% Issue #1591.  Backtrack into a clause that needs a local stack shift.
% We use a new thread because that starts with a small local stack.  This
% crashed when compiled using clang -Os.

test(next_clause_needs_shift,
     [ setup(setup_clauses),
       cleanup(retractall(p(_)))
     ]) :-
    thread_create(p(a), Id),
    thread_join(Id, Status),
    assertion(Status == true).

:- end_tests(clause_choice).

setup_clauses :-
    retractall(p(_)),
    big_body(2000, Body),
    assertz((p(X) :- X == b)),
    assertz((p(_) :- Body)).

big_body(N, Body) :-
    length(Vs, N),
    foldl([V,G0,(q(V,V),G0)]>>true, Vs, true, Body).

q(_, _).
