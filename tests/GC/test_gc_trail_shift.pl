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

:- module(test_gc_trail_shift, [test_gc_trail_shift/0]).
:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Shift the stacks with trailed assignments to frames that are gone

Compiled tries trail assignments to  the  arguments   of  their  frame.  If
the stacks are resized after the frame is gone, undoing these assignments
must not leave old values that refer to terms that no longer exist.
*/

test_gc_trail_shift :-
    run_tests(gc_trail_shift).

:- begin_tests(gc_trail_shift, [cleanup(abolish_all_tables)]).

:- table ans/2.

ans(g(f(X),h(Y)), k(X,Y)) :-
    between(1, 6, X),
    between(1, 6, Y).

pick(X, Y, K) :-                        % leaves the trail entries
    ans(A, k(_,Z)),
    A = g(f(X),h(Y)),
    X+Y+Z =:= K,
    !.

collect(0, _, L) :-
    !,
    L = [].
collect(N, K, [X-Y-T|L]) :-
    pick(X, Y, K),
    length(T, 10),
    N1 is N-1,
    collect(N1, K, L).

%   Use a new thread because this starts with small stacks.

test(shift, [condition(current_prolog_flag(threads, true)), S == true]) :-
    thread_create(shift, Id),
    thread_join(Id, S).

shift :-
    forall(ans(_, k(_,_)), true),
    forall(ans(_, k(_,_)), true),       % compiles the trie
    forall(between(1, 40, I),
           ( N is 100*I,
             K is 4+I mod 12,
             \+ ( collect(N, K, L),
                  L == []
                ),
             Len is I*37,
             numlist(1, Len, L0),       % other data at the same place
             garbage_collect,
             atomics_to_string(L0, S),
             string(S),
             garbage_collect
           )).

:- end_tests(gc_trail_shift).
