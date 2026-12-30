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

:- module(test_tnot, [test_tnot/0]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(debug)).
:- use_module(library(random)).
:- use_module(library(wfs)).
:- use_module(library(aggregate)).

/** <module> Test tnot/1

Compare tnot/1, which handles the common case using '$tbl_tnot'/5, with
the general implementation on random graphs.  In addition, compare the
result with a simple computation of the well founded model.
*/

test_tnot :-
    run_tests([ tnot
              ]).

:- meta_predicate gtnot(0).
gtnot(Goal) :-
    '$tabling':tnot_general(Goal).

:- dynamic move/2.

:- table win/1, gwin/1, both/1, gboth/1.
:- table swin/1 as subsumptive.
:- table shwin/1 as shared.
:- table shpriv/1 as shared.
:- table p/2, p_atom/0, q_atom/0, r_atom/0, s_atom/0.

win(X)   :- move(X, Y), tnot(win(Y)).
gwin(X)  :- move(X, Y), gtnot(gwin(Y)).
swin(X)  :- move(X, Y), tnot(swin(Y)).
shwin(X) :- move(X, Y), tnot(shwin(Y)).

shpriv(X) :- tnot(win(X)).              % shared depends on private

both(X)  :- move(X, Y), tnot(both(Y)).  % mix positive and negative
both(X)  :- move(X, Y), Y > X, both(Y), tnot(win(Y)).
gboth(X) :- move(X, Y), gtnot(gboth(Y)).
gboth(X) :- move(X, Y), Y > X, gboth(Y), gtnot(gwin(Y)).

p(1, a).
p(1, b).
p(2, a).

p_atom :- tnot(q_atom).
q_atom :- fail.
r_atom :- tnot(s_atom).
s_atom :- tnot(r_atom).

not_tabled(1).

%!  truth(:Goal, -Truth) is det.

truth(Goal, Truth) :-
    (   call_delays(Goal, Delays)
    ->  (   Delays == true
        ->  Truth = true
        ;   Truth = undefined
        )
    ;   Truth = false
    ).

graph(Nodes, Edges) :-
    retractall(move(_,_)),
    forall(between(1, Edges, _),
           ( random_between(1, Nodes, X),
             random_between(1, Nodes, Y),
             assertz(move(X, Y))
           )).

set_graph(Edges) :-
    abolish_all_tables,
    retractall(move(_,_)),
    forall(member(X-Y, Edges), assertz(move(X, Y))).

%!  model(+Nodes, -Model)
%
%   Model is a list Node-Truth for win/1 by iterating won and lost
%   positions to a fixed point.  The remaining nodes are undefined.

model(Nodes, Model) :-
    numlist(1, Nodes, L),
    model(L, [], Known),
    maplist(node_truth(Known), L, Model).

node_truth(Known, X, X-T) :-
    (   memberchk(X-T0, Known)
    ->  T = T0
    ;   T = undefined
    ).

model(L, Known0, Known) :-
    findall(X-T,
            ( member(X, L),
              \+ memberchk(X-_, Known0),
              (   move(X, Y), memberchk(Y-false, Known0)
              ->  T = true
              ;   forall(move(X, Y), memberchk(Y-true, Known0))
              ->  T = false
              )
            ), New),
    (   New == []
    ->  Known = Known0
    ;   append(New, Known0, Known1),
        model(L, Known1, Known)
    ).

truths(Pred, Nodes, Truths) :-
    findall(X-T, ( between(1, Nodes, X),
                   Goal =.. [Pred,X],
                   truth(Goal, T)
                 ), Truths).

compare_graph(I) :-
    set_random(seed(I)),
    random_between(2, 15, Nodes),
    random_between(1, 30, Edges),
    graph(Nodes, Edges),
    abolish_all_tables,
    model(Nodes, Model),
    forall(member(Pred, [win, gwin, swin]),
           ( truths(Pred, Nodes, Truths),
             assertion(I/Pred/Truths == I/Pred/Model)
           )),
    truths(both, Nodes, Both),
    truths(gboth, Nodes, GBoth),
    assertion(I/Both == I/GBoth).

:- begin_tests(tnot, [cleanup(abolish_all_tables)]).

test(random) :-
    forall(between(1, 500, I), compare_graph(I)).
test(shared) :-                         % acyclic: no undefined answers
    set_random(seed(1)),
    findall(X-Y, ( between(1, 60, _),
                   random_between(1, 29, X),
                   Y0 is X+1,
                   random_between(Y0, 30, Y)
                 ), Edges),
    set_graph(Edges),
    model(30, Model),
    truths(shwin, 30, Truths),
    assertion(Truths == Model).
test(shared_undefined) :-               % abolish_all_tables/0 deadlocked
    set_graph([1-2,2-1]),
    truths(shwin, 2, Truths),
    assertion(Truths == [1-undefined,2-undefined]),
    set_graph([1-2]),
    truths(shwin, 2, Truths2),
    assertion(Truths2 == [1-true,2-false]).
test(private_from_shared) :-
    set_graph([1-2,2-1]),
    truth(shpriv(1), T1),
    truth(win(1), T2),
    assertion(T1-T2 == undefined-undefined),
    set_graph([1-2]),
    truth(shpriv(1), T3),
    assertion(T3 == false).
test(chain) :-                          % one big SCC
    N = 20 000,
    findall(X-Y, (between(1, N, X), Y is X+1), Edges),
    set_graph([N-1|Edges]),
    aggregate_all(count, win(_), Wins),
    truth(win(N), Last),
    truth(win(1), First),
    assertion(Wins-Last-First == 10 000-true-false).
test(atom) :-
    truth(p_atom, T1),
    truth(q_atom, T2),
    truth(r_atom, T3),
    truth(s_atom, T4),
    assertion([T1,T2,T3,T4] == [true,false,undefined,undefined]).
test(nonground, [X == 3]) :-
    abolish_all_tables,
    (   member(X, [1,2,3]),
        tnot(p(X, _))
    ->  true
    ).
test(nonground_complete, [X == 3]) :-
    forall(p(_, _), true),
    (   member(X, [1,2,3]),
        tnot(p(X, _))
    ->  true
    ).
test(repeat, [Xs == [2]]) :-            % table is complete
    set_graph([1-2]),
    findall(X, ( member(X, [1,2,1]), tnot(win(X)) ), Xs).
test(not_tabled, error(permission_error(tnot, non_tabled_procedure, _))) :-
    tnot(not_tabled(1)).
test(unbound, error(_)) :-
    tnot(_).
test(error, error(type_error(evaluable, _))) :-
    abolish_all_tables,
    tnot(err(1)).
test(after_error) :-
    catch(tnot(err(1)), _, true),
    compare_graph(1).

:- table err/1.
err(X) :- Expr = foo+X, Y is Expr, Y > 0. % library(arithmetic) rejects foo+X

:- end_tests(tnot).
