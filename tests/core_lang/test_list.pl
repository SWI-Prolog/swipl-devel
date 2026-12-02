/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           www.swi-prolog.org
    Copyright (c)  2011, University of Amsterdam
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

:- module(test_list,
	  [ test_list/0
	  ]).
:- use_module(library(plunit)).
:- use_module(library(terms)).
:- use_module(library(apply)).

test_list :-
	run_tests([ memberchk,
		    member,
		    ill_typed
		  ]).

:- begin_tests(memberchk, []).

test(memberchk, X == y) :-		% Verify unbinding after failing PL_unify()
	memberchk(f(X,a), [f(x,b), f(y,a)]).
test(skip, true) :-
	memberchk(f(_,b), [a, 1, 2.0, "s", g(x,b), f(a,a), f(a,b)]).
test(skip, true) :-
	memberchk(2.0, [2, 1.0, 2.0]).
test(skip, true) :-
	memberchk(100000000000000000000, [1, 100000000000000000001,
					  100000000000000000000]).
test(skip, true) :-
	memberchk("abc", [abc, "ab", "abc"]).
test(skip, fail) :-
	memberchk(a, [b, c, f(a), "a"]).
test(skip_args, X-Y == b-c) :-
	memberchk(f(X, 1.0, "s", 100000000000000000000, Y),
		  [ f(a, 2.0, "s", 100000000000000000000, a),
		    f(a, 1.0, "t", 100000000000000000000, a),
		    f(a, 1.0, "s", 100000000000000000001, a),
		    f(b, 1.0, "s", 100000000000000000000, c)
		  ]).
test(constraint, X == 2) :-
	freeze(X, X == 2),
	memberchk(X, [1, 2, 3]).
test(constraint, fail) :-
	freeze(X, X > 3),
	memberchk(X, [1, 2, 3]).
test(constraint, throws(oops)) :-
	freeze(X, throw(oops)),
	memberchk(X, [1, 2, 3]).
test(partial, L =@= [b,a|_]) :-
	L = [b|_],
	memberchk(a, L).
test(partial, H == L) :-
	memberchk(L, L),
	L = [H|_].
test(nil, fail) :-
	memberchk(a, []).
test(non_list, error(type_error(list, c))) :-
	memberchk(a, [b|c]).
test(non_list, error(type_error(list, foo))) :-
	memberchk(a, foo).
test(cyclic, error(type_error(list, _))) :-
	L = [a,b,c|L],
	memberchk(d, L).
test(cyclic, true) :-
	L = [a,b,c|L],
	memberchk(c, L).
test(occurs_check, X == a) :-
	setup_call_cleanup(
	    set_prolog_flag(occurs_check, true),
	    memberchk(f(X), [f(f(X)), f(a)]),
	    set_prolog_flag(occurs_check, false)).
test(occurs_check, error(occurs_check(_,_))) :-
	setup_call_cleanup(
	    set_prolog_flag(occurs_check, error),
	    memberchk(f(X), [g, f(f(X)), f(a)]),
	    set_prolog_flag(occurs_check, false)).
test(grow_stacks, L1 == L2) :-		% unification needs to grow the trail
	length(L1, 500000),
	length(L2, 500000),
	memberchk(f(L1), [g, f([]), f(L2)]).

:- end_tests(memberchk).

:- begin_tests(member, []).

test(all, Xs == [1-a, 2-b]) :-
	findall(X-Y, member(f(X,Y), [f(1,a), g, f(2,b), h(1), f(x)]), Xs).
test(all, Xs == [b, c]) :-
	freeze(X, X \== a),
	findall(X, member(X, [a, b, a, c]), Xs).
test(last_det, Det == true) :-
	call_cleanup(member(b, [a, b]), Det = true).
test(last_det, Det == true) :-
	call_cleanup(member(_, [a]), Det = true).
test(partial, Ls =@= [[a|_], [_,a|_], [_,_,a|_]]) :-
	findall(L, limit(3, member(a, L)), Ls).
test(partial, Ls =@= [[b,a|_], [b,_,a|_]]) :-
	findall(L, (L = [b|_], limit(2, member(a, L))), Ls).
test(nil, fail) :-
	member(_, []).
test(non_list, error(type_error(list, c))) :-
	member(a, [b|c]).
test(cyclic, error(type_error(list, _))) :-
	L = [a,b,c|L],
	member(d, L).
test(cyclic, Xs == [b, b]) :-
	L = [a,b,c|L],
	findall(X, limit(2, (member(X, L), X == b)), Xs).

:- end_tests(member).

:- begin_tests(ill_typed, [ setup(set_prolog_flag(ill_typed, fail)),
			    cleanup(set_prolog_flag(ill_typed, error))
			  ]).

test(member, fail) :-
	member(a, [b|c]).
test(member, fail) :-
	L = [a,b,c|L],
	member(d, L).
test(memberchk, fail) :-
	memberchk(a, foo).
test(memberchk, fail) :-
	L = [a,b,c|L],
	memberchk(d, L).
test(memberchk, true) :-
	memberchk(b, [a,b|c]).
test(thread, [ condition(current_prolog_flag(threads, true)),
	       Status == false
	     ]) :-
	thread_create(memberchk(a, [b|c]), Id),
	thread_join(Id, Status).
test(value, error(domain_error(ill_typed, warning))) :-
	set_prolog_flag(ill_typed, warning).

:- end_tests(ill_typed).
