/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2007-2016, University of Amsterdam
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

:- module(test_call, [test_call/0]).
:- use_module(library(plunit)).

/** <module> Test Prolog core meta-calling primitives

This module is  a  Unit  test  for   Prolog  built-ins  that  deal  with
meta-calling. Please define a test-set for each predicate.

@author	Jan Wielemaker
*/

test_call :-
	run_tests([ call1,
		    meta_call,
		    call_cleanup,
		    apply,
		    forall,
		    mcall_cache,
		    callN,
		    cross_module_call,
		    at2,
		    snip,
		    no_autoload,
		    setup_call_cleanup,
		    catch,
		    compiled_catch,
		    compile_meta_arguments
		  ]).

:- begin_tests(call1).

call1_a(X) :- X.			% These must be compiled the same.
call1_b(X) :- call(X).

test(call, X == 42) :-
	call1_a(X = 42).
test(clause, Body == call(X)) :-
	clause(call1_a(X), Body).
test(clause, Body == call(X)) :-
	clause(call1_b(X), Body).
test(big_clause, V==N) :-
	N = 100000,
	trim_stacks,			% ensure shifts are needed
        link_clause(N, 0, V, Body),
	call(Body).

link_clause(1, V0, V, succ(V0, V)) :- !.
link_clause(N, V0, V, (succ(V0, V1), G)) :-
        N2 is N - 1,
        link_clause(N2, V1, V, G).

:- end_tests(call1).

:- begin_tests(meta_call).

test_call_meta:hello(world).

ten(10).

test(call_1, X == 10) :-
	call(ten(X)).
test(call_2, fail) :-
	call(ten(20)).
test(call_3, fail) :-
	call((between(0,3,X), !, X = 2)).
test(call_4) :-
	length(X, 50000),
	call((is_list(X) -> true ; fail)).
test(call_5) :-
	call((X=a;X=b)),
	X = b.
test(call_6, X == world) :-
	call((test_call_meta:hello(X)->true)).
test(call_7, Y == x(a)) :-
	call((X=a,x(X)=Y)).
test(call_8) :-
	string_codes(S, `hello world`),
	call((string(S), true)).
test(call_9) :-
	call((test_call_meta:true, true)).
test(call_10) :-
	call((A=x, B=x, A==B)).		% avoid I_CALL_FVX for dynamic call
test(call_11, Count == 3) :-
	A = (   member(_,[1,2,3]),
		flag(a, F, F+1),
		(   F >= 999999
		->  fail
		;   true
		)
	    ),
	flag(a, Old, 0),
	forall(A, true),
	flag(a, Count, Old).
test(call_12, error(type_error(callable, _))) :-
	G = 1,				% avoid in-line expansion
	call(G).

:- end_tests(meta_call).

:- begin_tests(call_cleanup).

:- dynamic
	clean_rval/1.

cleanup_1.
cleanup_2(a).
cleanup_2(b).
cleanup_3 :-
	fail.

ex(error("Nice term")).

genex1(1) :- ex(Ex), throw(Ex).
genex1(2).

genex2(1).
genex2(2) :- ex(Ex), throw(Ex).
genex2(3).

genex3(1).
genex3(2).
genex3(3) :- ex(Ex), throw(Ex).

test(exit, R == exit) :-
	retractall(clean_rval(_)),
	call_cleanup(cleanup_1, R0, assert(clean_rval(R0))),
	retract(clean_rval(R)).
test(cut, R == !) :-
	retractall(clean_rval(_)),
	call_cleanup(cleanup_2(_), R0, assert(clean_rval(R0))),
	!,
	retract(clean_rval(R)).
test(fail, R == fail) :-
	retractall(clean_rval(_)),
	\+ call_cleanup(cleanup_3, R0, assert(clean_rval(R0))),
	retract(clean_rval(R)).
test(throw, throws(a)) :-
	call_cleanup(throw(a), true).
test(throw_in_cleanup, throws(a)) :-	% ISO Proposal
	call_cleanup(throw(a), throw(b)).
test(cleanup_throws_after_exit, throws(b)) :-
	call_cleanup(true, throw(b)).
test(cleanup_throws_after_fail, throws(b)) :-
	call_cleanup(fail, throw(b)).
test(notrace) :-			% check handling of CHP_TOP
	notrace(call_cleanup(true, true)). % notrace/1 does a call-back via C
test(bagof, R == exit) :-
	retractall(clean_rval(_)),
	call_cleanup(bagof(x, cleanup_1, _Xs), Reason,
		     assert(clean_rval(Reason))),
	retract(clean_rval(R)).
test(findall_1, throws(error("Nice term"))) :-
	findall(X, genex1(X), _).
test(findall_2, throws(error("Nice term"))) :-
	findall(X, genex2(X), _).
test(findall_3, throws(error("Nice term"))) :-
	findall(X, genex3(X), _).
test(gc) :-
	garbage_collect.

:- end_tests(call_cleanup).

:- begin_tests(apply).

test(error, error(type_error(callable, 1))) :-
	apply(1, [a,b]).
test(apply_1) :-
	apply(=, [a,a]).
test(apply_2) :-
	apply(=(a), [a]).
test(apply_3) :-
	apply(a=a, []).

:- end_tests(apply).

:- begin_tests(forall).

% forall/2 with a control structure as Action

test(conj) :-
	forall(member(X-Y, [1-1,2-2]), (Z = X, Z == Y)).
test(conj, fail) :-
	forall(member(X-Y, [1-1,2-3]), (Z = X, Z == Y)).
test(if_then_else) :-
	forall(member(X, [1,2]), (X == 1 -> true ; X == 2)).
test(disj, fail) :-
	forall(member(X, [1,2]), (X == 1 ; X == 3)).
test(not) :-
	forall(member(X, [1,2]), \+ X == 3).
test(cut) :-
	forall(member(X, [1,2,3]), (X > 0, !)).
test(var_goal) :-
	forall(member(G, [true,(true,true)]), (G, true)).
test(qualified) :-
	forall(member(X, [a]), lists:(append([X], [], [X]), true)).
test(side_effects, L == [1,2,3]) :-
	nb_setval(fa_l, []),
	forall(member(X, [1,2,3]),
	       ( nb_getval(fa_l, L0), append(L0, [X], L1), nb_setval(fa_l, L1) )),
	nb_getval(fa_l, L).
test(invalid_unreached) :-
	forall(fail, (true, 1)).
test(invalid, throws(error(type_error(callable, (true,1)),
			   context('$apply':forall/2, _)))) :-
	forall(true, (true, 1)).

:- end_tests(forall).

:- begin_tests(mcall_cache).

% The meta-call caches the procedures it resolves (see pl-proc.c).
% These tests change what a goal resolves to between two calls.

mc_call(M, X) :-
	G = succ(1, X),
	call(M:G).
mc_calln(M, X) :-
	call(M:succ, 1, X).

test(shadow, [X0,X1] == [2,local]) :-
	M = test_mcall_shadow,
	mc_call(M, X0),
	assertz(M:succ(_, local)),
	mc_call(M, X1).
test(shadow_calln, [X0,X1] == [2,local]) :-
	M = test_mcall_shadow_n,
	mc_calln(M, X0),
	assertz(M:succ(_, local)),
	mc_calln(M, X1).
test(abolish, [X0,X1] == [local,2]) :-
	M = test_mcall_abolish,
	assertz(M:succ(_, local)),
	mc_call(M, X0),
	abolish(M:succ/2),
	mc_call(M, X1).
test(import_module, [X0,X1] == [2,imported]) :-
	M = test_mcall_import,
	S = test_mcall_import_src,
	assertz(S:succ(_, imported)),
	mc_call(M, X0),
	add_import_module(M, S, start),
	mc_call(M, X1).

:- end_tests(mcall_cache).


:- begin_tests(callN).

test(error, error(type_error(callable, 1))) :-
	call(1, a, b).
test(if_then_else, all(X==[a])) :-		% Not that I like it ...
	call(;(true->X=a),
	     X=b).
test(disj, all(X==[a,b])) :-
	call(;(X=a),
	     X=b).
test(conj, all(X==[])) :-
	call(','(X=a),
	     X=b).
test(qn8, error(existence_error(procedure, call8:does_not_exist/8))) :-
	Goal = call(call8:does_not_exist, a, b, c, d, e, f, g, h),
	Goal.
test(an8, error(existence_error(procedure, _:does_not_exist/8))) :-
	Goal = call(does_not_exist, a, b, c, d, e, f, g, h),
	Goal.
test(qe8, true) :-
	Goal = call(call8:exists, a, b, c, d, e, f, g, h),
	Goal.
test(ae8, true) :-
	Goal = call(exists, a, b, c, d, e, f, g, h),
	Goal.
test(max_procedure_arity, error(representation_error(max_procedure_arity))) :-
	current_prolog_flag(max_procedure_arity, Max),
	Arity is Max*2,
	functor(F, f, Arity),
	call(F, 1, 2, 3).
test(max_procedure_arity, error(representation_error(max_procedure_arity))) :-
	current_prolog_flag(max_procedure_arity, Max),
	Arity is Max-2,
	functor(F, f, Arity),
	call(F, 1, 2, 3).

call8:exists(a, b, c, d, e, f, g, h).
exists(a, b, c, d, e, f, g, h).
exists(a,b).

:- end_tests(callN).

cm1(X) :- context_module(X).
cm2(X) :- context_module(X).
:- export((cm1/1, cm2/1)).
:- user:(import((cm1/1, cm2/1))).	% import to user to call from foo:

:- begin_tests(cross_module_call).

cmc1:ok(cmc1).
cmc2:ok(cmc2).

cmc1(X) :-
	cmc1:ok(X).			% I_DEPARTM
cmc2(X) :-
	cmc2:ok(X),			% I_CALLM
	atom(X).
cmc3(X) :-
	cmc3:context_module(X).
cmc4(X) :-
	cmc4:context_module(X),
	atom(X).
c_cm1(X) :-
	foo:cm1(X).
c_cm2(X) :-
	foo:cm2(X).

test(cmc1, X == cmc1) :-
	cmc1(X).
test(cmc1, Body == cmc1:ok(X)) :-
	clause(cmc1(X), Body).
test(cmc2, X == cmc2) :-
	cmc2(X).
test(cmc2, Body == (cmc2:ok(X),atom(X))) :-
	clause(cmc2(X), Body).
test(cmc3, X == cmc3) :-
	cmc3(X).
test(cmc4, X == cmc4) :-
	cmc4(X).
test(c_cm1, X == test_call) :-
	c_cm1(X),
	1 = 1.				% avoid last-call
test(c_cm2, X == test_call) :-
	c_cm2(X).

:- end_tests(cross_module_call).


:- begin_tests(at2).

:- op(900, xfx, @).

:- meta_predicate at2_m1:p1(:).
at2_m1:p1(M:M).

test(context, C == at_m2) :-
	at2_m1:p1(C)@at_m2.
test(var, error(instantiation_error)) :-
	call(_Goal@_Module).
test(var, error(instantiation_error)) :-
	call(at2_m1:p1(_C)@_Module).
test(var, C == at_m2) :-
	call(( M = at_m2,
	       at2_m1:p1(C)@M)).
test(var,  error(instantiation_error)) :-
	call(( M = at_m2,
	       _:p1(_C)@M)).
test(var, error(instantiation_error)) :-
	call(_Goal@at_m2).

:- end_tests(at2).

:- begin_tests(snip).

test(indent, [all(Gnosc == [scio])]) :-
	( true *-> Gnosc = scio, verum ; Gnosc = nescio ).

verum :-
	( false *-> true ; true ).

test(cut) :-
	( !, fail ; true ) *-> fail ; true.

test(cut2) :-
	no_cut_cond.

no_cut_cond :- (!, fail) *-> true.
no_cut_cond.

test(cut3) :-				% success handling (wrong C_SCUT decl)
	true *-> true.

test(lscut, Len == 3) :-
	findall(x, nested_softcut, Xs),
	length(Xs, Len).

:- dynamic a/1.

nested_softcut :-			% Thanks to Frank Schwidom
	retractall(a(_)),
	(   (   between(1, 5, _),
		(    between(1, 2, B),
		     \+ a(B),
		     assertz(a(B))
		*->  true
		;    !
		)
	    )
	*-> true
	;   false
	).

:- end_tests(snip).



:- begin_tests(no_autoload, [ setup(set_prolog_flag(autoload, false)),
			      cleanup(set_prolog_flag(autoload, true))
			    ]).

known(t) :-
	this_should_not_be_defined(V),
	call(V).

test(unknown, error(existence_error(procedure,
				    _:this_should_not_be_defined/1))) :-
	known(t).

:- end_tests(no_autoload).

:- begin_tests(setup_call_cleanup,
	       [ setup(retractall(v(_)))
	       ]).

:- dynamic
	v/1.

test(true, X == 42) :-
	setup_call_cleanup(A=42, true, assert(v(A))),
	retract(v(X)).

test(true_debug, [ true(X == 42),
		   setup(debug),
		   cleanup(nodebug)
		 ]) :-
	setup_call_cleanup(A=42, true, assert(v(A))),
	retract(v(X)).

test(cut, X == 42) :-
	setup_call_cleanup(A=42, (true;true), assert(v(A))), !,
	retract(v(X)).

test(cut_debug, [ true(X == 42),
		   setup(debug),
		   cleanup(nodebug)
		 ]) :-
	setup_call_cleanup(A=42, (true;true), assert(v(A))), !,
	retract(v(X)).

test(fail, X == 42) :-
	\+ setup_call_cleanup(A=42, fail, assert(v(A))),
	retract(v(X)).

test(fail2, X =@= [42,_]) :-
	\+ setup_call_cleanup(A=42, (B=2,fail), assert(v([A,B]))),
	retract(v(X)).

test(fail_debug, [ true(X == 42),
		   setup(debug),
		   cleanup(nodebug)
		 ]) :-
	\+ setup_call_cleanup(A=42, fail, assert(v(A))),
	retract(v(X)).

test(fail_debug2, [ true(X =@= [42,_]),
		    setup(debug),
		    cleanup(nodebug)
		  ]) :-
	\+ setup_call_cleanup(A=42, (B=2,fail), assert(v([A,B]))),
	retract(v(X)).

test(error, [X,E] == [42,error(x)]) :-
	catch(setup_call_cleanup(A=42, throw(error(x)), assert(v(A))),
	      E, true),
	retract(v(X)).

test(error_debug, [ true([X,E] == [42,error(x)]),
		    setup(debug),
		    cleanup(nodebug)
		 ]) :-
	catch(setup_call_cleanup(A=42, throw(error(x)), assert(v(A))),
	      E, true),
	retract(v(X)).

test(nondet, [Vs == [a,b,fail], cleanup(retractall(v(_)))]) :-
	(   setup_call_catcher_cleanup(true,
				       (ndet(X),
					assert(v(X))),
				       Exit,
				       assert(v(Exit))),
	    fail
	;   findall(V, retract(v(V)), Vs)
	).

ndet(a).
ndet(b).
ndet(_) :- 1 =:= 0.

test(cleanup, error(instantiation_error)) :-
	a(X),
	setup_call_cleanup(true, true, X).

test(cleanup, true) :-
	setup_call_cleanup(X=true, true, X).

test(error_choice, [throws(first)]) :-
	setup_call_cleanup(true, (G=1;G=2), throw(second)),
	throw(first).

test(error_choice, [throws(a(first))]) :-
	setup_call_cleanup(true, (G=1;G=2), throw(a(second))),
	throw(a(first)).

test(error_choice, [E+Xs =@= x+[x(1,_,_)]]) :-
	catch(test_error_choice, E, true),
	findall(X, retract(v(X)), Xs).

% this should undo the bindings of G and B before calling the
% cleanup handler.  I.e., S must be 1 and G and B must be var.

test_error_choice :-
	setup_call_cleanup(S=1,
			   (G=2;G=3),
			   assert(v(x(S,G,B)))),
	B = 4,
	throw(x).

a(_).

:- end_tests(setup_call_cleanup).

:- begin_tests(catch).

test(exit_nondet, fail) :-
	catch((true;throw(homer_simpson(38))),_E,true),
	fail.
test(partial_unification, X == 1) :-
	t1(X).
test(attvar, R==true) :-
	freeze(E, fail),
	catch(catch(throw(a), E, R=false),
	      a, R=true).
test(nested, E2==b) :-
	freeze(E, throw(b)),
	catch(catch(throw(a), E, true), E2, true).
test(urgent, error(instantiation_error)) :-
	freeze(E, throw(b)),
	catch(atom_concat(_,_,_), E, true).

t1(X) :- catch(t2(X), f(1,2), X = 1).
t2(X) :- catch(t3, f(2,1), X = 2).
t3 :- throw(f(_,2)).

:- end_tests(catch).

:- begin_tests(compiled_catch).

% A compiled catch/3 whose goal is a known predicate calls the goal
% directly (I_CALLCATCH).  The goal and recover handler are not module
% qualified; they run in the context module of the caller.  The clauses
% are added to fresh modules, so the recover handlers are not visible
% from this module.

cc_module(M) :-
	gensym(test_compiled_catch_, M),
	assertz(M:(t(X) :- catch(g, E, r(E, X)))),
	assertz(M:(g :- throw(oops))),
	assertz(M:r(E, rec(E))),
	assertz(M:(nd(L) :- findall(X, catch(between(1, 3, X), _, true), L))),
	assertz(M:(ctx(C) :- catch(context_module(C), _, true))),
	assertz(M:(undef(PI) :-
		       catch(undefined_cc(_),
			     error(existence_error(procedure, PI), _),
			     true))),
	assertz(M:(det :- catch(true, _, true))),
	assertz(M:(exit :- catch(thread_exit(done), _, r))),
	assertz(M:(r :- assertz(ran))).

test(recover, X == rec(oops)) :-
	cc_module(M),
	call(M:t(X)).
test(nondet, L == [1,2,3]) :-
	cc_module(M),
	call(M:nd(L)).
test(transparent, C == M) :-
	cc_module(M),
	call(M:ctx(C)).
test(det, Catcher == exit) :-
	cc_module(M),
	setup_call_catcher_cleanup(true, M:det, Catcher, true).
test(undefined, PI == M:undefined_cc/1) :-
	cc_module(M),
	call(M:undef(PI)).
test(decompile, Body =@= catch(g, E, r(E, X))) :-
	cc_module(M),
	clause(M:t(X), Body).
test(unwind, [ condition(current_prolog_flag(threads, true)),
	       Status == exited(done)
	     ]) :-
	cc_module(M),
	thread_create(M:exit, Id),
	thread_join(Id, Status),
	once(M:ran).

:- end_tests(compiled_catch).

:- begin_tests(compile_meta_arguments,
	       [ setup(current_prolog_flag(compile_meta_arguments, Old)),
		 cleanup(set_prolog_flag(compile_meta_arguments, Old))
	       ]).

% With the flag compile_meta_arguments set to optimise (default), a
% control structure passed as meta-argument is compiled to an aux
% predicate if the code is compiled with optimise enabled.

cma_load(Flag, Optimise, Goal) :-
	set_prolog_flag(compile_meta_arguments, Flag),
	gensym(test_cma_, M),
	format(string(Text),
	       ":- module(~q, []).~n\c
		t(L) :- findall(X, (member(X, [1,2,3]), X > 1), L).~n",
	       [M]),
	setup_call_cleanup(
	    open_string(Text, In),
	    load_files(M, [stream(In), optimise(Optimise), silent(true)]),
	    close(In)),
	M:t(L),
	assertion(L == [2,3]),
	clause(M:t(_), Body),
	arg(2, Body, Goal).

aux(Goal) :-
	callable(Goal),
	functor(Goal, Name, _),
	sub_atom(Name, 0, _, _, '__aux_meta_call_').

test(optimised, true(aux(Goal))) :-
	cma_load(optimise, true, Goal).
test(not_optimised, Goal = (_,_)) :-
	cma_load(optimise, false, Goal).
test(false_optimised, Goal = (_,_)) :-
	cma_load(false, true, Goal).
test(control, true(aux(Goal))) :-
	cma_load(control, false, Goal).

:- end_tests(compile_meta_arguments).
