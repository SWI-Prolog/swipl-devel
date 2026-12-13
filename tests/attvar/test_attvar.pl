/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2008-2021, University of Amsterdam
			      SWI-Prolog Solutions b.v.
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

:- module(test_attvar, [test_attvar/0]).
:- use_module(library(plunit)).

/** <module> Test Prolog attvaring

This module is a Unit test for Prolog unification oddities.  If basic
unification is wrong you won't get as far as running this test :-)

@author	Jan Wielemaker
*/

test_attvar :-
    run_tests([ attvar,
		freeze,
		attvar_with_occurs_check,
		attvar_basics
	      ]).

:- begin_tests(attvar).

test(s_list, L==Codes) :-		% Verify wakeup on S_LIST
    string_codes("hello", Codes),
    freeze(X, X=Codes),
    append(X, [], L).
test(true_ndet, error(existence_error(procedure,_))) :-
    freeze(X, wake(X)),
    between(-2, 2, X).

test(attv_unify_self, true) :-
    put_attr(X, test_attvar, 1),
    '$attv_unify'(X, X),
    attvar(X).
test(copy_invalid_attrs, A == htt(m,1,[])) :- % used to loop
    put_attrs(X, htt(m,1,[])),
    copy_term(X, Y),
    get_attrs(Y, A).

wake(2) :-
	i_am_undefined.

:- end_tests(attvar).

:- begin_tests(freeze).

test(freeze_and, true) :-
    freeze(X, true),
    freeze(Y, true),
    X=Y,
    freeze(X, true),
    X=a.
test(freeze_memberchk, L == [1,2,3]) :-
    freeze(L, L=[1,2,3]),
    memberchk(2, L).
test(freeze_memberchk, L == [1,2,3]) :-
    freeze(L, L=[1,2,3]),
    memberchk(2, [a,b|L]).
test(freeze_memberchk, E-L == 1-[1,2,3]) :-
    freeze(L, L=[1,2,3]),
    memberchk(E, L).
test(freeze_memberchk, E == 2) :-
    freeze(E, E = 2),
    memberchk(2, [1,E]).

:- end_tests(freeze).

:- begin_tests(attvar_with_occurs_check).

test(occurs_check, fail) :-
    freeze(A, writeln(A)),
    freeze(B, writeln(B)),
    Q=[[[A],[B]],x],
    P=[A|B],
    unify_with_occurs_check(P, Q).

:- end_tests(attvar_with_occurs_check).

:- begin_tests(attvar_basics).

:- dynamic
    woken/2,
    mark/1,
    avar_findall/1.

avar_test:attr_unify_hook(_Att, _Val).
avar_woken:attr_unify_hook(Att, Var) :-
    assert(woken(Att, Var)).

u_predarg(predarg).
u_termarg(f(termarg)).
u_nil([]).
u_list([a]).
u_args(X, X).

u(predarg, X) :-
    u_predarg(X).
u(termarg, X) :-
    u_termarg(f(X)).
u(nil, X) :-
    u_nil(X).
u(list, X) :-
    u_list(X).
u(unify, X) :-
    X = unify.
u(arith, X) :-
    X is 3.
u(args, X) :-
    u_args(X, args).
u(functor, X) :-
    functor(X, foo, 1).

test_wakeup(How) :-
    freeze(X, Y=ok),
    u(How, X),
    Y == ok.

test(access, H == hello) :-             % very basic access
    put_attr(X, avar_test, hello),
    get_attr(X, avar_test, H).
test(backtrack) :-                      % test backtracking
    retractall(mark(_)),
    put_attr(X, avar_test, hello),
    (   put_attr(X, avar_test, world),
        get_attr(X, avar_test, A),
        A == world,
        assert(mark(1)),                % point must be reached
        fail
    ;   get_attr(X, avar_test, A),
        A == hello
    ),
    retract(mark(1)).
test(record_shared, A == B) :-
    put_attr(X, avar_test, hello),
    recorda(x, x(X,X), Ref),
    recorded(_, x(A,B), Ref),
    erase(Ref).
test(record_attr, A == hello) :-
    put_attr(X, avar_test, hello),
    recorda(x, X, Ref),
    recorded(_, Y, Ref),
    erase(Ref),
    var(Y),
    get_attr(Y, avar_test, A).
test(wakeup_predarg) :-
    test_wakeup(predarg).
test(wakeup_termarg) :-
    test_wakeup(termarg).
test(wakeup_nil) :-
    test_wakeup(nil).
test(wakeup_unify) :-
    test_wakeup(unify).
test(wakeup_arith) :-
    test_wakeup(arith).
test(wakeup_args) :-
    test_wakeup(args).
test(wakeup_functor) :-
    test_wakeup(functor).
test(attvar) :-
    put_attr(X, avar_test, a),
    attvar(X).
test(var) :-
    put_attr(X, avar_test, a),
    var(X).
test(nonvar, fail) :-
    put_attr(X, avar_test, a),
    nonvar(X).
test(ground, fail) :-
    put_attr(X, avar_test, a),
    ground(X).
test(atomic, fail) :-
    put_attr(X, avar_test, a),
    atomic(X).
test(term_hash, true(var(H))) :-
    freeze(X, write(a)),
    term_hash(X, H).
test(findall, [L-X == [aap]-aap]) :-
    retractall(avar_findall(_)),
    findall(A, freeze(A, assert(avar_findall(A))), L),
    L=[aap],
    retract(avar_findall(X)).
test(bagof) :-
    CVars = [X1,X2],
    put_attr(X1, avar_test, x),
    put_attr(X2, avar_test, x),
    bagof(CVar, member(CVar,CVars), All),
    All = [C1, C2],
    get_attr(C1, avar_test, x),
    get_attr(C2, avar_test, x).
test(variant_1) :-
    freeze(X, write(x)), freeze(Y, write(x)), X =@= Y.
test(variant_2) :-
    freeze(X, write(x)), freeze(Y, write(y)), X \=@= Y.
test(variant_3) :-
    freeze(X, write(X)), freeze(Y, write(Y)), X =@= Y.
test(variant_4) :-
    freeze(X, write(X)), freeze(Y, write(_Z)), X \=@= Y.
test(throw_1, Ex =@= T) :-              % should be ==
    freeze(X, write(X)),
    T = x(X),
    catch(throw(T), Ex, true).
test(throw_2, Ex =@= T) :-
    freeze(X, write(X)),
    freeze(Y, write(Y)),
    T = x(X,_,Y),
    catch(throw(T), Ex, true).
test(nowake) :-
    retractall(woken(_,_)),
    put_attr(V, avar_woken, 10),
    \+ (V-a = 10-b),
    \+ woken(_,_).

:- end_tests(attvar_basics).
