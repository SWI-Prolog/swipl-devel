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


:- module(test_subsumptive_lookup,
          [ test_subsumptive_lookup/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(aggregate)).

/** <module> Test finding a more general table for subsumptive tabling

Flat calls find a more general table by variant lookups of the patterns
of bound arguments the predicate has tables for.  Other calls, and
predicates with a table that repeats a variable, walk the variant trie.
*/

test_subsumptive_lookup :-
    run_tests([ subsumptive_lookup
              ]).

:- table p/3 as subsumptive.
:- dynamic f/3.

p(X,Y,Z) :- f(X,Y,Z).
p(X,Y,Z) :- f(X,Y,W), W \== Z, f(W,Y,Z).

ref(X,Y,Z) :- f(X,Y,Z).
ref(X,Y,Z) :- f(X,Y,W), W \== Z, f(W,Y,Z).

facts([ f(a,b,c), f(c,b,a), f(a,a,c), f(b,b,b), f(c,a,b), f(b,a,a) ]).

setup :-
    abolish_all_tables,
    retractall(f(_,_,_)),
    facts(Facts),
    maplist(assertz, Facts).

cleanup :-
    abolish_all_tables,
    retractall(f(_,_,_)).

%!  tables(+Calls, -Count)
%
%   Run Calls and count the tables of p/3.

tables(Calls, Count) :-
    abolish_all_tables,
    forall(member(G, Calls), forall(G, true)),
    aggregate_all(count, current_table(_:p(_,_,_), _), Count).

%!  all_calls(-Calls)
%
%   All calls to p/3 whose arguments are a, b, or one of two variables.

all_calls(Calls) :-
    findall(p(A,B,C),
            ( member(A, [a,b,X,Y]),
              member(B, [a,b,X,Y]),
              member(C, [a,b,X,Y])
            ),
            Calls).

wrong_answers(Calls, Wrong) :-
    abolish_all_tables,
    findall(G-S1-S2,
            ( member(G, Calls),
              G =.. [p|Args],
              R =.. [ref|Args],
              findall(G, G, L1), sort(L1, S1),
              findall(G, R, L2), sort(L2, S2),
              S1 \=@= S2
            ),
            Wrong).

%   Predicates wider than the bitmap: their patterns are a list, and past
%   SUB_MAX_PATTERNS of them calls walk the variant trie.

:- table w/10 as subsumptive.
:- table q/9 as subsumptive.

w(A,B,C,D,E,F,G,H,I,J) :- f(A,B,C), D=d, E=e, F=f, G=g, H=h, I=i, J=j.
q(A,B,C,D,E,x,x,x,x) :- f(A,B,C), f(C,D,E).
qref(A,B,C,D,E,x,x,x,x) :- f(A,B,C), f(C,D,E).

wtables(Calls, Count) :-
    abolish_all_tables,
    forall(member(G, Calls), forall(G, true)),
    aggregate_all(count, current_table(_:w(_,_,_,_,_,_,_,_,_,_), _), Count).

%   Every pattern of bound arguments among the first five of q/9 (the
%   last four always bound: 32 patterns), most bound first so that each
%   gets tables of its own, on each answer: the calls answered wrongly.

q_wrong(Wrong) :-
    abolish_all_tables,
    findall([A,B,C,D,E], qref(A,B,C,D,E,x,x,x,x), Rows),
    findall(K-M, ( between(0, 31, M),
                   aggregate_all(count, (between(0, 4, I), M /\ (1<<I) =\= 0), P),
                   K is -P ), KM),
    keysort(KM, KMs), pairs_values(KMs, Masks),
    findall(G-S1-S2,
            ( member(M, Masks), member(Row, Rows),
              bound(Row, M, 0, Args0),
              append(Args0, [x,x,x,x], Args),
              G =.. [q|Args], R =.. [qref|Args],
              findall(G, G, L1), sort(L1, S1),
              findall(G, R, L2), sort(L2, S2),
              S1 \=@= S2
            ),
            Wrong).

bound([], _, _, []).
bound([V|Vs], M, I, [A|As]) :-
    (   M /\ (1<<I) =\= 0 -> A = V ; true ),
    I1 is I+1,
    bound(Vs, M, I1, As).

:- begin_tests(subsumptive_lookup,
               [ setup(setup),
                 cleanup(cleanup)
               ]).

test(specialize_first, N == 1) :-
    tables([p(a,_,_), p(a,b,_), p(a,b,c)], N).
test(specialize_middle, N == 1) :-
    tables([p(_,b,_), p(a,b,_), p(a,b,c)], N).
test(not_more_general, N == 2) :-
    tables([p(_,_,c), p(a,b,_), p(a,_,c)], N).
test(repeated_variable_table, N == 1) :-
    tables([p(X,X,_), p(a,a,_)], N).
test(repeated_variable_call, N == 1) :-
    tables([p(_,_,_), p(Y,Y,_)], N).
test(abolished, N == 1) :-
    tables([p(a,_,_)], _),
    tables([p(a,b,_)], N).
test(answers, Wrong == []) :-
    all_calls(Calls),
    wrong_answers(Calls, Wrong).
test(answers_reversed, Wrong == []) :-
    all_calls(Calls0),
    reverse(Calls0, Calls),
    wrong_answers(Calls, Wrong).
test(wide_specialize, N == 1) :-
    wtables([w(a,_,_,d,e,f,g,h,i,j), w(a,b,_,d,e,f,g,h,i,j),
             w(a,b,c,d,e,f,g,h,i,j)], N).
test(wide_not_more_general, N == 2) :-
    wtables([w(_,_,c,d,e,f,g,h,i,j), w(a,b,_,d,e,f,g,h,i,j)], N).
test(past_pattern_list, Wrong == []) :-
    q_wrong(Wrong).

:- end_tests(subsumptive_lookup).
