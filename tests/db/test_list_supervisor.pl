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


:- module(test_list_supervisor,
          [ test_list_supervisor/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Test the S_LIST supervisor

S_LIST runs predicates with a [] and a [_|_] clause.  If it switches on
the first argument, it performs the first head instruction of the
clause (H_NIL, H_LIST_FF, H_RLIST or H_LIST) itself.  S_LIST_FF is used
if this is H_NIL and H_LIST_FF.
*/

test_list_supervisor :-
    run_tests([ list_supervisor
              ]).

% H_NIL and H_LIST_FF
len_ff([], 0).
len_ff([H|T], N) :- len_ff(T, N0), N is N0+1, ignore(H=x).

% H_RLIST (last argument)
len_r(_, [], 0).
len_r(X, [_|T], N) :- len_r(X, T, N0), N is N0+1.

% H_LIST (followed by more arguments)
sum([], S, S).
sum([f(X)|T], S0, S) :- S1 is S0+X, sum(T, S1, S).

% switch on the second argument
app2(L, [], L).
app2(L, [H|T], [H|R]) :- app2(L, T, R).

% bind the first argument
mklist([], 0) :- !.
mklist([_|T], N) :- N1 is N-1, mklist(T, N1).

first_vmi(Head, Op) :-
    '$fetch_vm'(Head, 0, _, VMI),
    functor(VMI, Op, _).

:- begin_tests(list_supervisor).

test(len_ff, [N == 3, Op == s_list_ff]) :-
    len_ff([a,b,c], N),
    first_vmi(len_ff(_,_), Op).
test(len_r, [N == 3, Op == s_list]) :-
    len_r(x, [a,b,c], N),
    first_vmi(len_r(_,_,_), Op).
test(sum, [S == 6, Op == s_list]) :-
    sum([f(1),f(2),f(3)], 0, S),
    first_vmi(sum(_,_,_), Op).
test(sum_fail, fail) :-
    sum([f(1),g(2)], 0, _).
test(app2, [L == [a,b,c], Op == s_list]) :-
    app2([c], [a,b], L),
    first_vmi(app2(_,_,_), Op).
test(nil_unbound, Len == 2) :-
    mklist(L, 2),
    length(L, Len).
test(not_a_list, fail) :-
    len_ff(foo, _).
test(partial_list, [nondet, N == 2]) :-
    len_ff([a|T], N),
    T = [_].
% Growing the local stack in the supervisor may shift the stacks
test(shift, [condition(current_prolog_flag(threads, true)), N == 200000]) :-
    numlist(1, 200000, L),
    thread_create((len_ff(L, N0), thread_exit(N0)), Id, []),
    thread_join(Id, exited(N)).
test(shift_sum, [condition(current_prolog_flag(threads, true)),
                S == 20000100000]) :-
    findall(f(X), between(1, 200000, X), L),
    thread_create((sum(L, 0, S0), thread_exit(S0)), Id, []),
    thread_join(Id, exited(S)).

:- end_tests(list_supervisor).
