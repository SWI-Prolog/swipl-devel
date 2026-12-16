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


:- module(test_retry,
          [ test_retry/0
          ]).
:- use_module(library(plunit)).

/** <module> Test retrying clause choicepoints

Backtracking into a clause choicepoint keeps the choicepoint and moves
it if the next clause has a different number of variables.  This must
give the same answers as the slow path taken while an alert is pending
and in debug mode.
*/

test_retry :-
    run_tests([ retry
              ]).

% rv/2: the clauses have different numbers of variables, so the
% choicepoint moves when the next clause is tried.
rv(1, a).
rv(2, X) :- X = f(A,B,C,D,E), A = 1, B = 2, C = 3, D = 4, E = 5.
rv(3, b).
rv(4, g(_)).
rv(5, h(A,B,C,D,E,F,G)) :- A=1, B=2, C=3, D=4, E=5, F=6, G=7.

:- dynamic dv/2.
dv(1, a).
dv(2, X) :- X = f(A,B), A = 1, B = 2.
dv(3, b).

expected([ 1-a, 2-f(1,2,3,4,5), 3-b, 4-g(_), 5-h(1,2,3,4,5,6,7) ]).

% deep/2 backtracks into rv/2 after it exited and a GC ran
deep(P, L) :-
    findall(N-X, (call(P, N, X), garbage_collect), L).

% mark_bar/1: catch/3 raises LD->mark_bar.  Deep backtracking into the
% clause choicepoint of mb/1 must reset it.  If not, the choicepoint of
% (true;true) saves a mark bar that points into the string and GC
% crashes with "relocation_cells = N; relocated_cells = N-1".
mb(1).
mb(2).
mb(3).

mark_bar(Len) :-
    forall(( mb(N),
             (   N == 1
             ->  numlist(1, Len, _), catch(true, _, true), fail
             ;   format(string(S), "~`xt~4000|", []),
                 ( true ; true ),
                 garbage_collect,
                 string_length(S, 4000)
             )
           ), true).

:- begin_tests(retry).

test(deep, L =@= E) :-
    expected(E),
    deep(rv, L).
test(deep_alerted, L =@= E) :-		% inference limit: slow path
    expected(E),
    call_with_inference_limit(deep(rv, L), 1 000 000, _).
test(deep_debug, L =@= E) :-
    expected(E),
    setup_call_cleanup(debug, deep(rv, L), nodebug).
test(dynamic, L == [1-a, 2-f(1,2), 3-b]) :-
    deep(dv, L).
test(mark_bar) :-
    forall(between(1, 100, Len), mark_bar(Len)).
test(nested, L == [1-1, 1-3, 3-1, 3-3]) :-
    findall(N-M, ( rv(N, X), atom(X),
                   rv(M, Y), atom(Y)
                 ), L).

:- end_tests(retry).
