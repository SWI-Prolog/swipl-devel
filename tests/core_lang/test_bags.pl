/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           www.swi-prolog.org
    Copyright (c)  2017, University of Amsterdam
                         VU University Amsterdam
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

:- module(test_bags,
	  [ test_bags/0
	  ]).
:- use_module(library(plunit)).

test_bags :-
	run_tests([ bags,
		    setof_bagof
		  ]).

/** <module> Test findall, bagof, etc.
*/

:- begin_tests(bags).

test(nsols, Lists == [ [1,2,3,4,5],
		       [6,7,8,9,10],
		       [11,12]
		     ]) :-
	findall(L, findnsols(5, I, between(1,12,I), L), Lists).
test(nsols_nested, Lists == [ [ [1,2,3,4,5],
				[6,7,8,9,10]
			      ],
			      [ [11,12]
			      ]
			    ]) :-
	findall(L1,
		findnsols(2, L,
			  findnsols(5, I, between(1,12,I), L),
			  L1),
		Lists).
test(nsols_commit, Lists == [ [ [1,2,3,4,5],
				[6,7,8,9,10]
			      ]
			    ]) :-
	findall(L1,
		( findnsols(2, L,
			    findnsols(5, I, between(1,12,I), L),
			    L1),
		  !
		),
		Lists).
test(agc, Xs == [ aaaa100001,aaaa100002,aaaa100003,aaaa100004,
		  aaaa100005,aaaa100006,aaaa100007,aaaa100008,
		  aaaa100009,aaaa100010
		]) :-
	offset(10 000, findnsols(10, X, gen_atom(X), Xs)),
	!.

test(bagof_qualified_var, R == [a-[1], b-[2]]) :-
	Goal = ( G = member(X-Y, [1-a,2-b]),
		 findall(Y-L, bagof(X, user:G, L), R)
	       ),
	call(Goal).

gen_atom(A) :-
	between(1, infinite, X),
	atom_concat(aaaa, X, A).

:- end_tests(bags).

:- begin_tests(setof_bagof).

foo(1, a).
foo(2, b).
foo(3, c).
foo(1, d).
foo(2, e).
foo(3, f).

type(atom).
type(S) :- atom_string(string, S).
type(42).
type(3.14).
type([a, list]).
type(compound(1)).
type(compound(A, A)).
type(compound(_A, _B)).

set(X, 1) :- type(X).
set(X, 2) :- type(X).

test(nested, Result == [ 1 - [a,d], 2 - [b,e], 3 - [c,f] ]) :-
	setof(A-Pairs, setof(B, foo(A,B), Pairs), Result0),
	keysort(Result0, Result).
test(types) :-
	setof(X-Ys, setof(Y, set(X,Y), Ys), R0),
	atom_string(string, S),
	keysort(R0, R),
	(   R =@= [3.14-[1, 2],
		   42-[1, 2],
		   S-[1, 2],
		   atom-[1, 2],
		   compound(1)-[1, 2],
		   [a, list]-[1, 2],
		   compound(_A0, _B0)-[1, 2], % order is not defined
		   compound(A, A)-[1, 2]]
	->  true
	;   R =@= [3.14-[1, 2],
		   42-[1, 2],
		   S-[1, 2],
		   atom-[1, 2],
		   compound(1)-[1, 2],
		   [a, list]-[1, 2],
		   compound(A, A)-[1, 2],
		   compound(_A1, _B1)-[1, 2]]
	->  true
	;   R =@= [3.14-[1, 2],
		   42-[1, 2],
		   S-[1, 2],
		   atom-[1, 2],
		   compound(1)-[1, 2],
		   compound(A, A)-[1, 2],
		   compound(_A1, _B1)-[1, 2],
		   [a, list]-[1, 2]]		% using `.`
	->  true
	;   R =@= [3.14-[1, 2],
		   42-[1, 2],
		   S-[1, 2],
		   atom-[1, 2],
		   compound(1)-[1, 2],
		   compound(_A1, _B1)-[1, 2],
		   compound(A, A)-[1, 2],
		   [a, list]-[1, 2]]
	).
test(free_variable_set, [G == m:hello(X,Y), V == v]) :-
	'$free_variable_set'(X^(m:Y^hello(X,Y)), G, V).
test(bagof_vars, Xs == List) :-
	List = [_,_,_],
	bagof(X, member(X, List), Xs).
test(bagof_goal, Xs == [member(1, [1,2]), member(2, [1,2])]) :-
	Goal = member(_, [1,2]),
	bagof(Goal, Goal, Xs).
test(setof_vars_unify) :-
	List = [_,_,_],
	setof(X, member(X, List), Xs),
	Xs = List.
test(setof_vars_sorted, Xs == LS) :-
	List = [_,_,_],
	setof(X, member(X, List), Xs),
	sort(List, LS).
test(setof_free_vars) :-
	findall(f(X,Y,Z), setof(t,(X=Y;Y=Z;Z=X),_), Fs),
	Fs = [_,_,_],
	Ms = [f(X,X,_),f(_,Y,Y),f(X,_,X)],
	\+ ( member(M, Ms), \+ ( member(F, Fs), F =@= M ) ).
test(bagof_demoen) :-			% Bart Demoen's example
	findall(f(X,Z,A,B,Out),
		( Given = [f(X,1),f(2,Z)],
		  bagof(A,member(f(A,B),Given),Out)
		), Fs),
	Fs = [_,_],
	Ms = [f(X, Z, A, Z, [2]), f(X, Z, A, 1, [X])],
	\+ ( member(M, Ms), \+ ( member(F, Fs), F =@= M ) ).

:- end_tests(setof_bagof).
