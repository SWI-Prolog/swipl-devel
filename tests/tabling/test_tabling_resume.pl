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

:- module(test_tabling_resume, [test_tabling_resume/0]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(ordsets)).
:- use_module(library(apply)).
:- use_module(library(debug)).

/** <module> Test resuming a continuation for multiple answers

If a suspended goal gets multiple answers, its environments are pushed
once and the answers are enumerated from there (see I_RESET).  The
predicates below have work to do after the recursive call as well as
multiple suspensions and answers, such that this is used.
*/

test_tabling_resume :-
    run_tests([ tabling_resume
              ]).

edge(X, Y) :-
    between(1, 3, I),
    Y is (X*I+I) mod 40.

node(X) :-
    between(0, 39, X).

%!  reach(+X, -Set) is det.
%
%   Reference: compute the reachable nodes without tabling.

reach(X, Set) :-
    findall(Y, edge(X,Y), L0),
    sort(L0, L),
    reach(L, L, Set).

reach([], Set, Set).
reach([H|T], Seen, Set) :-
    findall(Y, (edge(H,Y), \+ memberchk(Y,Seen)), New0),
    sort(New0, New),
    append(T, New, Agenda),
    ord_union(Seen, New, Seen1),
    reach(Agenda, Seen1, Set).

:- table
    calc/2, gc/2, cond/2, two/2, nondet/2, true_if/1, true_if/2,
    nested/2, err/2, delayed/2, len/3.

calc(X, Y) :- edge(X, Y).
calc(X, Y) :- edge(X, Z), calc(Z, Y0), Y is Y0+0.

gc(X, Y) :- edge(X, Y).
gc(X, Y) :-                             % GC and shift with resumed frames
    edge(X, Z),
    T = t(X,Z,_),
    gc(Z, Y0),
    numlist(1, 20, L),
    garbage_collect,
    sum_list(L, 210),
    arg(3, T, Y0),
    trim_stacks,
    T = t(X,Z,Y1),
    Y is Y1+0.

cond(X, Y) :- edge(X, Y).
cond(X, Y) :-
    edge(X, Z),
    cond(Z, Y0),
    (   Y0 mod 2 =:= 0
    ->  Y = Y0
    ;   \+ Y0 = X, Y0 > 20
    ->  Y1 is Y0*2,
        Y is Y1//2
    ;   Y is Y0+0
    ).

two(X, Y) :- edge(X, Y).                % suspends again when resumed
two(X, Y) :- two(X, Z), two(Z, Y0), Y is Y0+0.

nondet(X, Y) :- edge(X, Y).
nondet(X, Y) :-
    edge(X, Z),
    nondet(Z, Y0),
    member(D, [0,40,80]),
    Y is (Y0+D) mod 40.

true_if(X) :-                           % first answer completes the table
    true_if(X, Y),
    Y >= 0.
true_if(X, Y) :- edge(X, Y).
true_if(X, Y) :-
    edge(X, Z),
    true_if(Z, Y0),
    true_if(Z),
    Y is Y0+0.

nested(X, Y) :- edge(X, Y).
nested(X, Y) :-                         % continuation holds a reset/3
    edge(X, Z),
    reset(nested_step(Z, Y0), ball, Cont),
    Cont == 0,
    Y is Y0+0.

nested_step(Z, Y) :-
    nested(Z, Y0),
    Y is Y0+0.

err(X, Y) :- edge(X, Y).
err(X, Y) :-
    edge(X, Z),
    err(Z, Y0),
    (   Y0 =:= 39
    ->  throw(found(Y0))
    ;   Y is Y0+0
    ).

delayed(X, Y) :- edge(X, Y).            % (un)conditional answers
delayed(X, Y) :-
    edge(X, Z),
    delayed(Z, Y0),
    (   Y0 mod 7 =:= 3
    ->  undefined
    ;   true
    ),
    Y is Y0+0.

len(X, Y, s(0)) :- edge(X, Y).          % compound answers
len(X, Y, s(L)) :-
    edge(X, Z),
    len(Z, Y, L),
    s_depth(L, D),
    D < 4.

s_depth(0, 0).
s_depth(s(X), D) :- s_depth(X, D0), D is D0+1.

path(1, X, Y) :- edge(X, Y).
path(N, X, Y) :- N > 1, N1 is N-1, edge(X, Z), path(N1, Z, Y).

same(P) :-
    abolish_all_tables,
    forall(node(X), same(P, X)).

same(P, X) :-
    findall(Y, call(P, X, Y), L),
    msort(L, Got),
    reach(X, Set),
    assertion(Got == Set).

:- begin_tests(tabling_resume,
               [ cleanup(abolish_all_tables)
               ]).

test(calc)    :- same(calc).
test(gc)      :- same(gc).
test(cond)    :- same(cond).
test(two)     :- same(two).
test(nondet)  :- same(nondet).
test(nested)  :- same(nested).
test(delayed) :- same(delayed).
test(complete) :-
    abolish_all_tables,
    forall(node(X), assertion(true_if(X))),
    forall(node(X), same(true_if, X)).
test(error) :-
    abolish_all_tables,
    catch(forall(err(1, _), true), E, true),
    assertion(E == found(39)),
    same(calc).
test(compound) :-
    abolish_all_tables,
    findall(Y-L, len(1,Y,L), As0),
    sort(As0, As),
    findall(Y-L, ( member(N-L, [ 1-s(0), 2-s(s(0)), 3-s(s(s(0))),
                                 4-s(s(s(s(0)))) ]),
                   path(N, 1, Y)
                 ), Bs0),
    sort(Bs0, Bs),
    assertion(As == Bs).

:- end_tests(tabling_resume).
