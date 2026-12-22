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


:- module(test_light_call, [test_light_call/0]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(prolog_stack)).

/** <module> Test calling simple foreign predicates without a frame

Simple deterministic built-in predicates such as compare/3 are called by
the I_CALLLIGHT instruction, which does not create an environment frame.
These tests verify that such calls behave as normal calls: errors carry
the right context, GC and stack shifts during the call are safe, and
the call falls back to a normal call if the predicate is wrapped.
*/

test_light_call :-
    run_tests([ light_call
              ]).

:- begin_tests(light_call).

len_last(X, L) :- atom_length(X, L).
len_body(X, L) :- atom_length(X, L), true.

test(error_last_call, error(instantiation_error,
                            context(system:atom_length/2, _))) :-
    len_last(_, _).
test(error_body, error(instantiation_error,
                       context(system:atom_length/2, _))) :-
    len_body(_, _).
test(error_type, error(type_error(integer, a), _)) :-
    succ(_, a).
test(error_backtrace, Goals == [atom_length/2, len_body/2]) :-
    catch_with_backtrace(len_body(_, _), E, true),
    E = error(_, context(prolog_stack(Frames), _)),
    Frames = [F1,F2|_],
    maplist(frame_goal_pi, [F1,F2], Goals).

frame_goal_pi(frame(_Level, _Where, Goal), Name/Arity) :-
    strip_module(Goal, _, Plain),
    functor(Plain, Name, Arity).

% Light call in the last position that fails must backtrack into the
% choicepoint left by member/2.
succ_member(X) :- member(X, [1,2,3]), succ(X, 3).

test(retry, [nondet, X == 2]) :-
    succ_member(X).
test(retry_all, Xs == [2]) :-
    findall(X, succ_member(X), Xs).

% The light call allocates on the global stack.  Keeping half of the
% results forces GC and stack shifts during the light calls.

codes_loop(0, _, Acc, Acc) :- !.
codes_loop(N, Atom, Acc0, Acc) :-
    atom_codes(Atom, Codes),
    functor(T, f, 100),
    arg(1, T, N),
    (   N mod 2 =:= 0
    ->  Acc1 = [Codes-T|Acc0]
    ;   Acc1 = Acc0
    ),
    N1 is N-1,
    codes_loop(N1, Atom, Acc1, Acc).

test(gc) :-
    length(L, 1000),
    maplist(=(0'a), L),
    atom_codes(Atom, L),
    codes_loop(2000, Atom, [], Pairs),
    length(Pairs, 1000),
    forall(member(Codes-T, Pairs),
           ( Codes == L,
             functor(T, f, 100),
             arg(1, T, N),
             N mod 2 =:= 0
           )).

% A wrapped light predicate must call the wrapper.

:- dynamic wrapped/0.

call_succ(X, Y) :- succ(X, Y).

test(wrap, [Y == 2, Count == 1]) :-
    retractall(wrapped),
    setup_call_cleanup(
        wrap_predicate(system:succ(_,_), test_light_call, W,
                       (assertz(wrapped), W)),
        call_succ(1, Y),
        unwrap_predicate(system:succ/2, test_light_call)),
    aggregate_all(count, wrapped, Count).
test(unwrap, [Y == 2, Count == 0]) :-
    retractall(wrapped),
    call_succ(1, Y),
    aggregate_all(count, wrapped, Count).

% A non-ISO system predicate that is defined locally after the clause
% that calls it was compiled must call the local definition.

call_plus(X, Y, Z) :- plus(X, Y, Z).

plus(_, _, local).

test(local_definition, Z == local) :-
    call_plus(1, 2, Z).

% Standard order comparison

cmp_lt(X, Y) :- X @< Y.

test(std_order, [true(R == [true,false,false])]) :-
    findall(B, ( member(X-Y, [a-b, b-a, f(X0)-f(X0)]),
                 ( cmp_lt(X, Y) -> B = true ; B = false )), R).

% Decompilation of a light call

dc(X, Y, O) :- compare(O, X, Y).

test(decompile, Body == compare(O, X, Y)) :-
    clause(dc(X, Y, O), Body).

% Light VARARGS predicates use the S_LIGHT supervisor.

test(supervisor, I = s_light(_)) :-
    '$fetch_vm'(system:succ/2, 0, _, I).

:- end_tests(light_call).
