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

:- module(test_gc_local_space,
          [ test_gc_local_space/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Test that GC reserves enough local stack for its roots

GC saves its roots as term references on the local stack, which cannot
be shifted during GC.  Reserving too little space only matters for a few
specific amounts of free local stack.  The tests thus try a range of
sizes, each in a new engine because that starts with small stacks.  See
issue #1693.
*/

test_gc_local_space :-
    run_tests([ gc_local_space
              ]).

:- begin_tests(gc_local_space,
               [ condition(current_predicate(engine_create/3))
               ]).

test(generational) :-
    forall(between(2000, 3000, N),
           in_engine(old_to_young(N))).
test(residue_vars) :-
    forall(between(3800, 3950, N),
           in_engine(residue_vars(N))).

:- end_tests(gc_local_space).

:- meta_predicate
    in_engine(0).

in_engine(Goal) :-
    setup_call_cleanup(
        engine_create(true, Goal, E),
        engine_next(E, true),
        engine_destroy(E)).

%!  old_to_young(+N)
%
%   Run a minor GC with N pointers from the old to the young generation.

old_to_young(N) :-
    functor(Old, old, N),
    garbage_collect,                    % Old is now in the old generation
    fill(N, Old),
    alloc(50 000),                      % triggers a minor GC
    arg(N, Old, X),
    X == f(N).

fill(0, _) :- !.
fill(I, T) :-
    arg(I, T, f(I)),
    I1 is I-1,
    fill(I1, T).

alloc(0) :- !.
alloc(N) :-
    atom_length(abc, L),
    _ = g(N, L, _),
    N1 is N-1,
    alloc(N1).

%!  residue_vars(+N)
%
%   Run GC with N attributed variables that must be protected.

residue_vars(N) :-
    call_residue_vars(
        ( length(L, N),
          put_attrs(L),
          garbage_collect
        ), Vars),
    length(Vars, N).

put_attrs([]).
put_attrs([V|T]) :-
    put_attr(V, test_gc_local_space, 1),
    put_attrs(T).
