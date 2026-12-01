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

:- module(test_shift_barrier,
          [ test_shift_barrier/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(aggregate)).
:- use_module(library(lists)).

/** <module> Tabled goals cannot suspend through a shift barrier

A tabled goal that waits for an incomplete table captures its
continuation up to the tabled call that started the evaluation.  A
failure driven loop such as aggregate_all/3 takes the suspended goal for
a failed one and would produce a partial result.  C code that calls
Prolog cannot be captured.  Both raise an error.
*/

test_shift_barrier :-
    run_tests([ shift_barrier ]).

:- begin_tests(shift_barrier, [cleanup(abolish_all_tables)]).

edge(a,b). edge(b,c). edge(c,a). edge(c,d).

% count/2 and reach/2 are one SCC: the count would be taken from an
% incomplete table.
:- table count/2, reach/2.
count(X, N) :- edge(X, _), aggregate_all(count, reach(X, _), N).
reach(X, Y) :- edge(X, Y).
reach(X, Y) :- edge(X, Z), count(Z, _), reach(Z, Y).

% Recursion through C: with_output_to/2.
:- table out/2.
out(X, Y) :- edge(X, Y).
out(X, Y) :- edge(X, Z), with_output_to(string(_), out(Z, Y)).

% Recursion through findall/3.
:- table bag/2.
bag(X, Y) :- edge(X, Y).
bag(X, Y) :- edge(X, Z), findall(W, bag(Z, W), Ws), member(Y, Ws).

% Stratified: the counted table is complete before it is counted.
:- table path/2, npath/2.
path(X, Y) :- edge(X, Y).
path(X, Y) :- edge(X, Z), path(Z, Y).
npath(X, N) :- edge(X, _), aggregate_all(count, path(X, _), N).

test(aggregate_all, error(existence_error(reset, _), context(_, Msg))) :-
    abolish_all_tables,
    count(a, _),
    assertion(sub_atom(Msg, _, _, _, 'aggregate_all/3')).
test(foreign, error(existence_error(reset, _), context(_, Msg))) :-
    abolish_all_tables,
    out(a, _),
    assertion(sub_atom(Msg, _, _, _, 'foreign predicate with_output_to/2')).
test(findall, error(existence_error(reset, _), context(_, Msg))) :-
    abolish_all_tables,
    bag(a, _),
    assertion(sub_atom(Msg, _, _, _, 'findall/3')).
% with_output_to/2 and with_mutex/2 are C meta predicates, retract/1
% is a C meta predicate with only a module sensitive argument.
test(property, Barriers == [ aggregate_all/3, bagof/3, findall/3,
                             findall/4, findnsols/4, foldall/4, setof/3,
                             with_mutex/2, with_output_to/2 ]) :-
    findall(PI,
            ( member(PI, [ findall/3, findall/4, findnsols/4, bagof/3,
                           setof/3, aggregate_all/3, foldall/4,
                           with_output_to/2, with_mutex/2,
                           forall/2, member/2, atom_length/2, retract/1 ]),
              PI = Name/Arity,
              functor(Head, Name, Arity),
              predicate_property(Head, shift_barrier)
            ), Barriers0),
    msort(Barriers0, Barriers).
test(stratified, N == 4) :-
    abolish_all_tables,
    npath(a, N).

:- end_tests(shift_barrier).
