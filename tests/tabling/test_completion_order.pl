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

:- module(test_completion_order,
          [ test_completion_order/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(aggregate)).
:- use_module(library(lists)).
:- use_module(library(random)).
:- use_module(library(solution_sequences)).
:- if(exists_source(library(time))).
:- use_module(library(time), [call_with_time_limit/2]).
:- endif.

/** <module> Test passing answers to suspensions during completion

'$tbl_wkl_work'/7 combines a cluster of answers  with one of suspensions
either by answer or by suspension, using an index on the answers if call
subsumption is used, and copies answers itself if the tabled call is the
last call of the clause.  '$tbl_subsumed_table'/5   is the fast path for
calling an existing more general table. The  tests compare the result to
a computation that does not use tabling.
*/

test_completion_order :-
    run_tests([ completion_order
              ]).

:- begin_tests(completion_order, [cleanup(abolish_all_tables)]).

:- dynamic e/2, move/2.

:- table (last_v/2, inner_v/2) as variant.
:- table (last_s/2, inner_s/2, same/2, wrap/2, const/2) as subsumptive.
:- table win/1.
:- table (uses/2) as subsumptive.
:- table loop/2 as subsumptive.

last_v(X,Y) :- e(X,Y).                  % empty continuation
last_v(X,Y) :- e(X,Z), last_v(Z,Y).
inner_v(X,Y) :- e(X,Y).
inner_v(X,Y) :- inner_v(X,Z), e(Z,Y).

last_s(X,Y) :- e(X,Y).
last_s(X,Y) :- e(X,Z), last_s(Z,Y).
inner_s(X,Y) :- e(X,Y).
inner_s(X,Y) :- e(X,Z), inner_s(Z,Y), Y = Y.

same(X,Y) :- e(X,Y).                    % shares a variable
same(X,Y) :- e(X,Z), same(Z,Y).
same(X,loop) :- e(X,_), same(X,X).

wrap(X,f(Y)) :- e(X,Y).                 % answers are not flat
wrap(X,Y) :- e(X,Z), wrap(Z,Y).

const(X,Y) :- e(X,Y).                   % constant in the target
const(X,none) :- e(X,Z), const(Z,_).

win(X) :- move(X,Y), tnot(win(Y)).
uses(X,Y) :- move(X,Y), win(X).         % conditional answers
uses(X,Y) :- move(X,Z), uses(Z,Y).

loop(X,Y) :- e(X,Y).
loop(X,Y) :- e(X,Z), loop(Z,Y).

graph(Seed, N, E, Map) :-
    abolish_all_tables,
    retractall(e(_,_)),
    set_random(seed(Seed)),
    forall(between(1, E, _),
           ( random_between(1, N, X), call(Map, X, XT),
             random_between(1, N, Y), call(Map, Y, YT),
             assertz(e(XT,YT)))).

closure(Pairs) :-                       % transitive closure, no tabling
    findall(X, (e(X,_);e(_,X)), Xs0),
    sort(Xs0, Xs),
    findall(X-Y, (member(X, Xs), reach([X], [], Ys), member(Y, Ys)), Pairs0),
    sort(Pairs0, Pairs).

reach([], Seen, Seen).
reach([H|T], Seen, Ys) :-
    findall(Y, (e(H,Y), \+ memberchk(Y, Seen)), New0),
    sort(New0, New),
    append(New, Seen, Seen1),
    append(New, T, T1),
    reach(T1, Seen1, Ys).

answers(G, X-Y, Pairs) :-
    call(G, X, Y),
    !,
    findall(X1-Y1, call(G, X1, Y1), L),
    length(L, Len),
    sort(L, Pairs),
    length(Pairs, Len).                 % no duplicates
answers(_, _, []).

id(X, X).
indirect(X, Y) :-
    Kind is X mod 5,
    ind(Kind, X, Y).

ind(0, X, X).
ind(1, X, Y) :- Y is X+0.5.
ind(2, X, Y) :- Y is 1<<70 + X.
ind(3, X, Y) :- Y is 1<<33 + X.         % same low bits as X
ind(4, X, Y) :- number_string(X, Y).

closures(G) :-
    closure(C),
    answers(G, _, P),
    assertion(P == C).

test(last_call, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, id),
    closures(last_v),
    closures(last_s).
test(inner_call, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, id),
    closures(inner_v),
    closures(inner_s).
test(indirect, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, indirect),
    closures(last_v),
    closures(last_s),
    closures(inner_s).
test(bound, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, indirect),
    closure(C),
    forall(e(X,_),
           ( findall(X-Y, last_s(X,Y), L0), sort(L0, L),
             findall(X-Y, member(X-Y, C), R),
             assertion(L == R))),
    abolish_all_tables,
    closures(last_s),
    forall(member(X-Y, C), assertion(last_s(X,Y))).
test(shared_var, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, id),
    closure(C),
    findall(X-loop, (member(X-X, C), once(e(X,_))), Loop),
    findall(X-loop, (member(X-Y,C), memberchk(Y-loop, Loop)), Via),
    append([C,Loop,Via], All0),
    sort(All0, All),
    answers(same, _, P),
    assertion(P == All).
test(compound, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, indirect),
    closure(C),
    findall(X-f(Y), member(X-Y, C), CF0),
    sort(CF0, CF),
    answers(wrap, _, P),
    assertion(P == CF).
test(constant, forall(between(1, 10, Seed))) :-
    graph(Seed, 40, 80, id),
    findall(X-Y, e(X,Y), E),
    findall(X-none, (e(X,Z), once(e(Z,_))), None),
    append(E, None, All0),
    sort(All0, All),
    answers(const, _, P),
    assertion(P == All).

% Conditional answers must carry their condition when passed on

test(undefined, Vals == [a-c-undefined,b-c-undefined,a-d-undefined]) :-
    abolish_all_tables,
    retractall(move(_,_)),
    forall(member(X-Y, [a-b, b-a]), assertz(move(X,Y))),
    retractall(e(_,_)),
    findall(X-Y-V,
            ( member(X-Y, [a-c,b-c,a-d]),
              ( Y == d -> true ; true ),
              truth(uses(X,_), V)
            ), Vals).
test(true, V == true) :-
    abolish_all_tables,
    retractall(move(_,_)),
    forall(member(X-Y, [a-b, b-c, c-d, a-a]), assertz(move(X,Y))),
    truth(uses(c,d), V).

truth(G, V) :-
    call_delays(G, D),
    !,
    (   D == true
    ->  V = true
    ;   V = undefined
    ).
truth(_, false).

% Copying answers does not run Prolog, but must handle signals

:- if(current_predicate(call_with_time_limit/2)).
test(interrupt, [Ex == time_limit_exceeded, cleanup(abolish_all_tables)]) :-
    graph(1, 1000, 100 000, id),
    get_time(T0),
    catch(call_with_time_limit(0.5, forall(loop(_,_), true)), Ex, true),
    get_time(T1),
    assertion(T1-T0 < 5),
    graph(1, 40, 80, id),
    closures(loop).
:- endif.

% Many answers for one suspension share the copy of the continuation.

:- table (left/2, left_t/2, left_a/2, left_u/2, und/1) as variant.

left(X,Y) :- e(X,Y).
left(X,Y) :- left(X,Z), e(Z,Y).

left_t(X,Y) :- e(X,Y).                  % bindings, choice points, compounds
left_t(X,Y) :-
    T = f(_,A,[X,B]),
    left_t(X,Z),
    T = f(V,_,_), var(V), var(A), var(B),
    V = Z, A = Z, ( B = Z ; B = none ),
    e(Z,Y), T = f(Z,Z,[X,_]).

left_a(X,Y) :- e(X,Y).                  % attributed variable
left_a(X,Y) :- freeze(V, V == Z), left_a(X,Z), V = Z, e(Z,Y).

und(X) :- tnot(und(X)).
left_u(X,Y) :- e(X,Y), ( 0 =:= Y mod 3 -> und(1) ; true ).
left_u(X,Y) :- left_u(X,Z), e(Z,Y).

shared(P, Pairs) :-
    G =.. [P,X,Y],
    findall(X-Y, (between(1,30,X), G), Pairs0),
    sort(Pairs0, Pairs).

test(shared, [forall(between(1,5,Seed)), Pairs == Ref]) :-
    graph(Seed, 30, 60, =), closure(Ref),
    shared(left, Pairs).
test(shared_term, [forall(between(1,5,Seed)), Pairs == Ref]) :-
    graph(Seed, 30, 60, =), closure(Ref),
    shared(left_t, Pairs).
test(shared_attvar, [forall(between(1,5,Seed)), Pairs == Ref]) :-
    graph(Seed, 30, 60, =), closure(Ref),
    shared(left_a, Pairs).
test(shared_undefined, [forall(between(1,5,Seed)), Pairs == Ref]) :-
    graph(Seed, 30, 60, =), closure(Ref),
    shared(left_u, Pairs).
test(shared_undefined_value, [forall(between(1,5,Seed)), True == Ref]) :-
    graph(Seed, 30, 60, =),             % true: path without multiples of 3
    findall(X-Y, (e(X,Y), Y mod 3 =\= 0), Es),
    findall(X-Y, (between(1,30,X), call_delays(left_u(X,Y), true)), True0),
    sort(True0, True),
    findall(X-Y, (between(1,30,X), upath(Es, X, Y)), Ref0),
    sort(Ref0, Ref).
% The first edge decides: after it any edge may be used.
upath(Es, X, Y) :-
    findall(Z, member(X-Z, Es), Zs0), sort(Zs0, Zs),
    reach(Zs, Zs, Ys), member(Y, Ys).

:- end_tests(completion_order).
