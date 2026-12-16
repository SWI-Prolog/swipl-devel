/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2017-2020, University of Amsterdam
                              VU University Amsterdam
			      CWI, Amsterdam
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

:- module(test_answer_subsumption,
	  [ test_answer_subsumption/0
	  ]).
:- use_module(library(plunit)).
:- use_module(library(wfs)).

test_answer_subsumption :-
    run_tests([ answer_subsumption
	      ]).

:- begin_tests(answer_subsumption).

:- table p/2, pas(_,lattice(join(_X,_Y,_Z))).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% Mixed answer subsumption and normal tabling

p(X, Y) :-
    pas(X, Y).
p(_, 1).

pas(X, Z) :-
    p(X, Y),
    Y < 5,
    Z is Y+1.

join(A,B,C):-
    (   A > B
    ->  C = A
    ;   C = B
    ).

test(as_with_no_as, set(X == [1,2,3,4,5])) :-
    p(1,X).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% Test max aggregation

:- table test1(+,+,max).
test1(L,L2, Val) :-
        member(Val1,L),
        member(Val2,L2),
        Val is Val1+Val2.

test(max, Max == 206) :-
    L1 = [1,2,3,5,98,3,103,4,4,21],
    test1(L1, L1, Max).

%   Relaxation on a 5x5 grid: an interior cell is the average of its
%   neighbours.  Updating answers creates deleted answers, and pruning
%   these can leave an empty answer cluster.  Completion used to stop
%   there, leaving cells below the fixpoint.

:- table grid(_,_,max).
grid(I, J, X) :-
    ( I =:= 1 ; I =:= 5 ; J =:= 1 ; J =:= 5 ),
    !,
    X is (I+J)*100.
grid(I, J, X) :-
    grid_neighbours(I, J, A, B, C, D),
    X is (A+B+C+D)//4.
grid(_, _, 0).

grid_neighbours(I, J, A, B, C, D) :-
    I0 is I-1, I1 is I+1, J0 is J-1, J1 is J+1,
    grid(I0, J, A), grid(I1, J, B), grid(I, J0, C), grid(I, J1, D).

test(grid_fixpoint, Below == []) :-
    grid(2, 2, _),
    findall(I-J, ( between(2, 4, I), between(2, 4, J),
                   grid(I, J, X),
                   grid_neighbours(I, J, A, B, C, D),
                   (A+B+C+D)//4 > X
                 ), Below).

:- end_tests(answer_subsumption).
