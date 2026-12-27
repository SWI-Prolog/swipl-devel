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

:- module(test_tabling_wakeup,
          [ test_tabling_wakeup/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Test wakeup when an answer binds an attributed variable

A single answer is returned by the leader that creates the table.
*/

test_tabling_wakeup :-
    run_tests([ tabling_wakeup
              ]).

:- table p/1.
:- table ip/1 as incremental.
:- dynamic([d/1], [incremental(true)]).

d(f(a,"str",[x,y])).

ip(X) :- d(X).
p(a).

nondet(_).
nondet(_).

%   leader(:Goal, +X, +Wakeup)
%
%   Call Goal, which creates the table and binds X, where X is frozen on
%   Wakeup and prune the choice points of Wakeup.

:- meta_predicate leader(0, ?, 0).

leader(Goal, X, Wakeup) :-
    abolish_all_tables,
    freeze(X, Wakeup),
    call(Goal),
    !.

det(Goal) :-
    call_cleanup(Goal, Det = true),
    (   Det == true
    ->  true
    ;   !, fail
    ).

:- begin_tests(tabling_wakeup).

% The wakeup runs while creating the table

test(leader_cut, X == a) :-
    leader(p(X), X, nondet(X)).
test(leader_cut_incremental, X == f(a,"str",[x,y])) :-
    leader(ip(X), X, nondet(X)).
test(leader_fail, fail) :-
    leader(p(X), X, fail).
test(leader_error, [L1,L2] == [caught,[a]]) :-
    catch(leader(p(X), X, throw(caught)), L1, true),
    findall(Y, p(Y), L2).
test(leader_solutions, L == [1,2]) :-
    abolish_all_tables,
    findall(Y, ( freeze(X, member(Y, [1,2])), p(X) ), L).
test(leader_det) :-
    abolish_all_tables,
    freeze(X, true),
    det(p(X)).
test(leader_det_incremental) :-
    abolish_all_tables,
    freeze(X, true),
    det(ip(X)).

:- end_tests(tabling_wakeup).
