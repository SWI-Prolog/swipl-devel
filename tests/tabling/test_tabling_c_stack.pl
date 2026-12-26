/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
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

:- module(test_tabling_c_stack, [test_tabling_c_stack/0]).
:- use_module(library(plunit)).
:- use_module(library(aggregate)).

/** <module> Tabling must not use C recursion on the size of the data

These tests crash on a C-stack overflow if walking an answer trie or
merging SCCs uses C recursion.  They run in a thread with a small C-stack
to need little data.
*/

test_tabling_c_stack :-
    run_tests([ tabling_c_stack
              ]).

:- meta_predicate small_c_stack(0).

small_c_stack(Goal) :-
    thread_self(Me),
    thread_create((Goal, thread_send_message(Me, small_c_stack(Goal))), Id,
                  [ c_stack(262144) ]),
    thread_join(Id, Status),
    assertion(Status == true),
    thread_get_message(Me, small_c_stack(Goal), [timeout(0)]).

:- begin_tests(tabling_c_stack, [condition(current_prolog_flag(threads, true))]).

% The trie has a choice at each level.  `up` has the deepest child last
% and `down` has it first.

:- table (up/2, down/2) as private.

up(N, X) :-
    between(1, N, I),
    nested(I, X).

down(N, X) :-
    between(1, N, J),
    I is N-J,
    nested(I, X).

nested(0, z) :- !.
nested(N, s(T)) :-
    N1 is N-1,
    nested(N1, T).

answers(Goal, Count) :-
    aggregate_all(count, Goal, _),      % create
    aggregate_all(count, Goal, Count),  % from the compiled trie
    abolish_private_tables,
    garbage_collect_atoms.

test(trie_up, Count == 8000) :-
    small_c_stack(answers(up(8000, _), Count)).
test(trie_down, Count == 8000) :-
    small_c_stack(answers(down(8000, _), Count)).
test(trie_destroy) :-
    small_c_stack(( trie_new(Trie),
                    forall(up(8000, X), trie_insert(Trie, X)),
                    trie_destroy(Trie)
                  )).

% Each win(I) creates a new component that depends on win(I+1).  The last
% depends on the first, which merges all of them.

:- table win/2 as private.

win(N, I) :-
    move(N, I, J),
    tnot(win(N, J)).

move(N, I, J) :-
    (   I < N
    ->  J is I+1
    ;   J = 0
    ).

test(merge_components, Undefined == true) :-    % 10,001 positions: odd loop
    small_c_stack(( call_delays(win(10_000, 0), Delays),
                    (   Delays == true
                    ->  Undefined = false
                    ;   Undefined = true
                    ),
                    abolish_private_tables
                  )).

:- end_tests(tabling_c_stack).
