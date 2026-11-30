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

:- module(test_wfs_model,
          [ test_wfs_model/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(wfs)).
:- use_module(library(lists)).
:- use_module(library(apply)).

/** <module> Compare tabled WFS against the well-founded model

The programs below were found  by Forest Gregg, comparing random small
programs against the well-founded model computed by  the alternating
fixpoint, and reduced.  Each expected  answer  list is  that model's,
each answer with  its truth:  `t`  for  true  and  `u` for undefined.
*/

test_wfs_model :-
    run_tests([ wfs_model
              ]).

% d(X,[Y]): X has a move to Y, and Y is not r; r(X): X has some d.
:- dynamic e/2 as incremental.
:- table (r/1, d/2) as incremental.

d(X, [Y]) :- e(X,Y), tnot(r(Y)).
r(X) :- d(X, _).

% w(X): X has a move to a position that loses.
:- table w/1 as incremental.

w(X) :- e(X,Y), tnot(w(Y)).

% sd/2 and sr/1 are d/2 and r/1 using subsumptive tabling
:- table (sd/2, sr/1) as (subsumptive, incremental).

sd(X, [Y]) :- e(X,Y), tnot(sr(Y)).
sr(X) :- sd(X, _).

%!  truth(:Goal, +Template, -Answers) is det.
%
%   Answers is the sorted list of Template-T  for each answer of Goal,
%   where T is `t` if the answer is true and `u` if it is undefined.

truth(Goal, Template, Answers) :-
    findall(Template-T,
            ( call_delays(Goal, D),
              (   D == true
              ->  T = t
              ;   T = u
              )
            ), A0),
    msort(A0, Answers).

edges(Edges) :-
    abolish_all_tables,
    retractall(e(_,_)),
    forall(member(X-Y, Edges), assertz(e(X,Y))).

change(Del, Add) :-
    forall(member(X-Y, Del), retract(e(X,Y))),
    forall(member(X-Y, Add), assertz(e(X,Y))).

eval(Goal) :-
    forall(call_delays(Goal, _), true).

:- begin_tests(wfs_model, [cleanup((abolish_all_tables, retractall(e(_,_))))]).

% #1603: d(n8,[n3]) delays on tnot(r(n3)).  That delay used to be added
% after the answer r(n3) became unconditional and was never simplified.
test(negation_of_true,
     Ds == [(n3-n4)-u, (n3-n6)-t, (n3-n8)-t, (n4-n4)-u]) :-
    edges([n3-n8, n8-n3, n3-n6, n3-n4, n4-n4]),
    truth(d(X, [Y]), X-Y, Ds).

% #1602: an answer removed by simplification was pruned from the trie
% while delay sets of other answers still pointed at it.
test(removed_answer_pruned,
     Ws == [n0-t, n2-t, n5-u, n7-u, n8-u, n9-u]) :-
    edges([n5-n8, n7-n9, n4-n2, n9-n5, n2-n7, n2-n0, n2-n3, n8-n9, n0-n6,
           n6-n2]),
    truth(w(X), X, Ws).
% #1602: w(n4) loses its first derivation when w(n8) becomes true.  It
% was propagated as false, making w(n1) true, though w(n4) is derived
% again through tnot(w(n5)).
test(removed_answer_premature_false,
     Ws == [n0-u, n1-u, n2-u, n4-u, n5-u, n6-u, n8-t]) :-
    edges([n8-n2, n4-n8, n8-n5, n0-n1, n6-n0, n5-n6, n1-n4, n2-n2, n8-n7,
           n4-n5]),
    truth(w(X), X, Ws).
% #1607: an answer removed before completion in a component without
% negation was never propagated, leaving w(n10) undefined.
test(removed_answer_no_negation_in_component,
     Ws == [n2-t, n4-t, n6-u]) :-
    edges([n4-n6, n7-n4, n10-n2, n2-n7, n4-n2, n4-n5, n6-n6]),
    truth(w(X), X, Ws).

% #1604: answer completion read the condition r(n1) on an answer of the
% more general table r(_) as true if r(_) has any answer.
test(residual_instance,
     Ds == [(n1-n3)-t, (n1-n6)-u, (n4-n6)-u, (n6-n8)-u, (n7-n4)-u,
            (n8-n9)-u, (n9-n7)-u]) :-
    edges([n1-n8, n8-n1]),
    eval(r(_)),
    change([n1-n8, n8-n1],
           [n1-n3, n1-n6, n4-n6, n6-n8, n7-n4, n8-n9, n9-n1, n9-n7]),
    truth(d(X, [Y]), X-Y, Ds).
% #1605: answer completion asked the table of the bound call d(n5,[_])
% for a condition on an answer of d(_,[_]).
test(residual_table,
     Ds == [(n1-n9)-u, (n4-n5)-u, (n4-n6)-t, (n5-n1)-u, (n7-n8)-t,
            (n9-n5)-u]) :-
    edges([n5-n1, n4-n6, n4-n7, n8-n4, n9-n5, n7-n8, n4-n5, n1-n9, n1-n4]),
    eval(d(n5, [_])),
    truth(d(X, [Y]), X-Y, Ds).
test(residual_table_subsumptive,
     Ds == [(n1-n9)-u, (n4-n5)-u, (n4-n6)-t, (n5-n1)-u, (n7-n8)-t,
            (n9-n5)-u]) :-
    edges([n5-n1, n4-n6, n4-n7, n8-n4, n9-n5, n7-n8, n4-n5, n1-n9, n1-n4]),
    eval(sd(n5, [_])),
    truth(sd(X, [Y]), X-Y, Ds).
% #1605: answer completion asked the table d(n1,[_]) that a change made
% invalid, still holding the answer d(n1,[n2]) it had before the change.
test(stale_table,
     Ds == [(n0-n1)-u, (n1-n3)-u, (n1-n4)-u, (n2-n0)-u, (n2-n6)-t,
            (n3-n3)-u, (n4-n4)-u]) :-
    edges([n6-n6]),
    eval(d(_, [_])),
    change([n6-n6], [n1-n2, n1-n3, n2-n2]),
    eval(d(n1, [_])),
    change([n1-n2, n2-n2],
           [n0-n1, n1-n4, n2-n0, n2-n6, n3-n3, n4-n2, n4-n4]),
    truth(d(X, [Y]), X-Y, Ds).

:- end_tests(wfs_model).
