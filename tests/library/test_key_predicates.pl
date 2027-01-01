/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2027, SWI-Prolog Solutions b.v.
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

:- module(test_key_predicates,
          [ test_key_predicates/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(assoc)).
:- use_module(library(prolog_key_predicates)).
:- use_module(library(ugraph_dominators)).
:- use_module(library(ugraphs)).

/** <module> Test library(prolog_key_predicates) and library(ugraph_dominators)
*/

test_key_predicates :-
    run_tests([ key_predicates,
                ugraph_dominators
              ]).

:- begin_tests(key_predicates).

% t/0 is a program without exports.

t :- aux, neg, lp_in.
aux :- aux2, fact(_).
aux2 :- fact(_).
fact(1).

neg :- \+ ( aux, bad ), findall(x, \+ worse, _).
bad :- fact(_), fact(2).
worse :- bad2.
bad2 :- fact(2).

lp_in :- even(4).
even(0).
even(N) :- N > 0, N1 is N-1, odd(N1).
odd(N) :- N > 0, N1 is N-1, even(N1).

% both sides of the loop can be entered

u :- u1, u2.
u1 :- l1(3).
u2 :- l2(3).
l1(0).
l1(N) :- N > 0, N1 is N-1, l2(N1).
l2(N) :- N > 0, N1 is N-1, l1(N1), l3.
l3 :- fact(_), fact(1).

% loop through negation

:- table w/1, p/1.
w(X) :- mv(X, Y), not_won(Y).
not_won(Y) :- tnot(w(Y)).
mv(X, Y) :- fact(X), Y is X+1.

p(X) :- r(X).
p(1).
r(X) :- p(X).

test(negation, L == [aux/0, bad/0, t/0, worse/0]) :-
    keys(t, L).
test(conjunction, L == [aux/0, u/0]) :-
    keys((aux,u), L).
test(loop, L == [u1/0]) :-
    keys(u1, L).
test(loop_entered_twice, L == [l1/1, l2/1, u1/0, u2/0]) :-
    keys((u1,u2), L).
test(loop_tabled, L == [p/1, r/1]) :-
    keys((r(_)), L).
test(tnot, L == [w/1]) :-
    keys(w(_), L).
test(facts, L == []) :-
    keys(fact(_), L).
test(system, L == []) :-
    keys(atom_length(_,_), L).

keys(Goal, Keys) :-
    context_module(M),
    key_predicates(M:Goal, PIs),
    findall(PI, member(M:PI, PIs), Keys).

:- end_tests(key_predicates).

:- begin_tests(ugraph_dominators).

test(diamond, L == [a-'$root', b-a, c-a, d-a, e-d]) :-
    idom([a-b,a-c,b-d,c-d,d-e], [a], L).
test(two_entries, L == [a-'$root', b-'$root', c-'$root', d-c]) :-
    idom([a-c,b-c,c-d], [a,b], L).
test(loop, L == [a-'$root', b-a, c-b]) :-
    idom([a-b,b-c,c-b,c-a], [a], L).
test(unreachable, L == [a-'$root']) :-
    idom([b-a], [a], L).

idom(Edges, Entries, List) :-
    vertices_edges_to_ugraph([], Edges, Graph),
    ugraph_dominators(Graph, Entries, IDom),
    assoc_to_list(IDom, List).

:- end_tests(ugraph_dominators).
