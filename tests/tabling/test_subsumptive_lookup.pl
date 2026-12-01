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
of bound arguments the predicate has tables for.  Other calls and
predicates with a table that repeats a variable walk the variant trie.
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

%   Predicates wider than SUB_PATTERN_WORD_ARITY (6) keep their patterns
%   in a list.  A pattern of w70/70 takes two 64-bit words.

:- table w/10 as subsumptive.
:- table q/9 as subsumptive.
:- table s3/3 as subsumptive.		% p/3 gets sub_unknown
:- table s7/7 as subsumptive.
:- table s17/17 as subsumptive.
:- table w70/70 as subsumptive.
:- table r12/12 as subsumptive.		% gets sub_unknown

w(A,B,C,D,E,F,G,H,I,J) :- f(A,B,C), D=d, E=e, F=f, G=g, H=h, I=i, J=j.
q(A,B,C,D,E,x,x,x,x) :- f(A,B,C), f(C,D,E).
qref(A,B,C,D,E,x,x,x,x) :- f(A,B,C), f(C,D,E).
s3(A,B,C) :- f(A,B,C).
s7(A,B,C,x,x,x,x) :- f(A,B,C).
s17(A,B,C,x,x,x,x,x,x,x,x,x,x,x,x,x,x) :- f(A,B,C).
r12(A,B,C,_,_,_,_,_,_,_,_,_) :- f(A,B,C).
w70(A,B,C,D,E,F,G,H,I,J,K,L,M,N,O,P,Q,R,S,T,U,V,W,X,Y,Z,
    A1,B1,C1,D1,E1,F1,G1,H1,I1,J1,K1,L1,M1,N1,O1,P1,Q1,R1,S1,T1,U1,V1,W1,X1,
    Y1,Z1,A2,B2,C2,D2,E2,F2,G2,H2,I2,J2,K2,L2,M2,N2,O2,P2,Q2,R2) :-
    f(A,Q2,R2),
    maplist(=(x), [B,C,D,E,F,G,H,I,J,K,L,M,N,O,P,Q,R,S,T,U,V,W,X,Y,Z,
                   A1,B1,C1,D1,E1,F1,G1,H1,I1,J1,K1,L1,M1,N1,O1,P1,Q1,R1,S1,T1,
                   U1,V1,W1,X1,Y1,Z1,A2,B2,C2,D2,E2,F2,G2,H2,I2,J2,K2,L2,M2,N2,
                   O2,P2]).

%!  w70(+First, +Arg69, +Arg70, -Goal)
%
%   Goal is a call to w70/70 with the given first and last two
%   arguments and all others `x`.

w70(A, B, C, Goal) :-
    length(Xs, 66), maplist(=(x), Xs),
    append([[A], Xs, [Q2, B, C]], Args), Q2 = x,
    Goal =.. [w70|Args].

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

table_variant(Trie, Variant) :-
    current_table(test_subsumptive_lookup:Variant, Trie),
    !.

%!  more_general(+Table, +Call, -Count) is semidet.
%
%   Complete the table for Table and count the tables found for Call by
%   variant lookups.  Fails if Call must walk the variant trie.

more_general(Table, Call, Count) :-
    abolish_all_tables,
    forall(Table, true),
    '$tbl_more_general_tables'(test_subsumptive_lookup:Call, Tries),
    length(Tries, Count).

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
test(lookup_word, N == 1) :-
    more_general(s3(a,_,_), s3(a,b,_), N).
test(lookup_order, Variants =@= [s3(a,_,_), s3(_,_,_)]) :-
    abolish_all_tables,
    forall(s3(a,_,_), true),			% the specific table first
    forall(s3(_,_,_), true),
    '$tbl_more_general_tables'(test_subsumptive_lookup:s3(a,b,_), Tries),
    maplist(table_variant, Tries, Variants).
test(lookup_list_min, N == 1) :-
    more_general(s7(a,_,_,x,x,x,x), s7(a,b,_,x,x,x,x), N).
test(lookup_list, N == 1) :-
    more_general(w(a,_,_,d,e,f,g,h,i,j), w(a,b,_,d,e,f,g,h,i,j), N).
test(repeated_variable_wide, fail) :-	% sorts the variables
    abolish_all_tables,
    forall(r12(X,_,_,_,_,_,_,_,_,_,_,X), true),
    '$tbl_more_general_tables'(test_subsumptive_lookup:r12(a,_,_,_,_,_,_,_,_,_,_,a),
                               _).
test(lookup_17, N == 1) :-
    more_general(s17(a,_,_,x,x,x,x,x,x,x,x,x,x,x,x,x,x),
                 s17(a,b,_,x,x,x,x,x,x,x,x,x,x,x,x,x,x), N).
test(lookup_two_words, N == 1) :-		% binds argument 69
    w70(a, _, _, Table),
    w70(a, b, _, Call),
    more_general(Table, Call, N).
test(lookup_two_words_not_more_general, N == 0) :-
    w70(_, b, _, Table),
    w70(a, _, _, Call),
    more_general(Table, Call, N).
test(two_words_answers, Answers == [w70(a,a,c), w70(a,b,c)]) :-
    abolish_all_tables,
    w70(_, _, _, General), forall(General, true),
    w70(a, B, C, Call),
    findall(w70(a,B,C), Call, Answers0),
    sort(Answers0, Answers).
test(wide_specialize, N == 1) :-
    wtables([w(a,_,_,d,e,f,g,h,i,j), w(a,b,_,d,e,f,g,h,i,j),
             w(a,b,c,d,e,f,g,h,i,j)], N).
test(wide_not_more_general, N == 2) :-
    wtables([w(_,_,c,d,e,f,g,h,i,j), w(a,b,_,d,e,f,g,h,i,j)], N).
test(wide_many_patterns, Wrong == []) :-
    q_wrong(Wrong).
test(wide_many_patterns_lookup, Tries = [_]) :-
    q_wrong(_),
    '$tbl_more_general_tables'(test_subsumptive_lookup:q(_,_,_,_,_,x,x,x,x),
                               Tries).

:- end_tests(subsumptive_lookup).
