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

:- module(test_clause_position, [test_clause_position/0]).
:- use_module(library(plunit)).
:- autoload(library(lists), [append/3, member/2, reverse/2]).
:- autoload(library(prolog_stack), [clause_goal_lines/4]).

/** <module> Test finding the subgoal from a program counter
*/

test_clause_position :-
    run_tests([ clause_position
              ]).

tail(X, [H|T], [H|R]) :- X > H, tail(X, T, R).
last(X, Y) :- X > Y, other(Y, a).
last_or(X, Y) :- ( X > Y ; other(Y, X) ).
other(_, _).
lines(X) :-
    other(X, a),
    other(X, b), other(X, c).

%   Positions of the break points of the only clause of Head.  A last call has two
%   versions of the code.

positions(Head, Ps) :-
    clause(Head, _, Ref),
    findall(P,
            ( '$break_pc'(Ref, _, PC),
              '$clause_term_position'(Ref, PC, P)
            ), Ps0),
    sort(Ps0, Ps).

:- begin_tests(clause_position).

test(tail, Ps == [exit,[1],[2,1],[2,2]]) :-
    positions(tail(_,_,_), Ps).
test(last, Ps == [exit,[1],[2,1],[2,2]]) :-
    positions(last(_,_), Ps).
test(last_or, Ps == [exit,[1],[2,1],[2,2]]) :-
    positions(last_or(_,_), Ps).
test(tail_call_pc, P == [2,2]) :-       % return address of I_TCALL
    clause(tail(_,_,_), _, Ref),
    lco_pc(Ref, 0, PC),
    '$clause_term_position'(Ref, PC, P).
test(last_call_pc, P == [2,2]) :-       % return address of I_LCALL
    clause(last(_,_), _, Ref),
    lco_pc(Ref, 0, PC),
    '$clause_term_position'(Ref, PC, P).

test(lines, Lines == [1,2,2]) :-        % PCs not in source order
    clause(lines(_), _, Ref),
    findall(PC, '$break_pc'(Ref, _, PC), PCs0),
    findall(PC, ( member(PC, PCs0),
                  '$clause_term_position'(Ref, PC, P),
                  P = [2|_]             % in the body
                ), PCs1),
    reverse(PCs1, PCs),
    clause_property(Ref, file(File)),
    clause_property(Ref, line_count(Line0)),
    clause_goal_lines(Ref, PCs, File, Pairs),
    findall(L, (member(_-Line, Pairs), L is Line-Line0), Lines).
test(no_lines, fail) :-
    clause(append(_,_,_), _, Ref),
    clause_goal_lines(Ref, [], _, _).

lco_pc(Ref, PC0, PC) :-
    '$fetch_vm'(Ref, PC0, PC1, Instr),
    (   lco(Instr)
    ->  PC = PC1
    ;   lco_pc(Ref, PC1, PC)
    ).

lco(i_tcall).
lco(i_lcall(_)).

:- end_tests(clause_position).
