/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2009-2020, University of Amsterdam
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

:- module(test_db, [test_db/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(gensym)).
:- use_module(library(lists)).

/** <module> Test Prolog core database functions

@author	Jan Wielemaker
*/

test_db :-
	run_tests([ assert,
		    retract,
		    retractall,
		    dynamic,
		    protect,
		    res_compiler,
		    copy_predicate_clauses,
		    vm_assert,
		    db_misc,
		    clause,
		    assert_types,
		    update_view,
		    flag
		  ]).

:- begin_tests(assert).

:- dynamic
	term/0,
	f/1, f/2, f/0.

test(right_cyclic_head, [ sto(rational_trees),
			  error(representation_error(cyclic_term))
			]) :-
	X = f(X),
	assert(X).
test(cyclic_head, [ sto(rational_trees),
			  error(representation_error(cyclic_term))
			]) :-
	X = f(X, 1),
	assert(X).
test(cyclic_body, [ sto(rational_trees),
		    error(representation_error(cyclic_term))
		  ]) :-
	X = f(X),
	assert((f(a) :- X)).
test(max_procedure_arity, [ sto(rational_trees),
			    error(representation_error(max_procedure_arity))
		  ]) :-
	current_prolog_flag(max_procedure_arity, Max),
	Arity is Max*2,
	functor(F, f, Arity),
	assert(F).
test(max_procedure_arity, [ sto(rational_trees),
			    error(representation_error(max_procedure_arity))
		  ]) :-
	current_prolog_flag(max_procedure_arity, Max),
	Arity is Max*2,
	functor(F, f, Arity),
	assert((p :- F)).

test(cut_cond, Body = (! -> fail)) :-
	assert(f :- (! -> fail)),
	clause(f, Body),
	retractall(f).
test(last_arg_compound, Clauses =@= Expected) :-
	Expected = [ (lac(a, f(g(X), [X|_])) :- true),
		     (lac(b, f(_, _)) :- true),
		     (lac(c, [Y|T]) :- lac(Y, T)),
		     (lac(d, s(Z)) :- Z = d)
		   ],
	forall(member(C, Expected), assertz(C)),
	findall((lac(A,B):-Body), clause(lac(A,B), Body), Clauses),
	retractall(lac(_,_)).

:- end_tests(assert).

:- begin_tests(retract).

:- dynamic foo/1, insect/1, icopy/1.

test(fact, [X == 1, cleanup(retractall(foo(_)))]) :-
	assert(foo(1)),
	retract(foo(X)).
test(rule, [X == 1, cleanup(retractall(foo(_)))]) :-
	assert(foo(1)),
	retract((foo(X):-true)).
test(theorist, [cleanup(retractall(foo(_)))]) :-
	(   assert((foo(A) :- bar(A))),
	    retract(foo(1) :- B)
	->  B == bar(1)
	).
test(theorist, [cleanup(retractall(foo(_)))]) :-
	assert((foo(A) :- bar(A))),
	\+ retract(foo(1) :- bar(2)).
test(qhead, [X-A == 1-a, cleanup(retractall(foo(_)))]) :-
	assert((foo(1) :- bar(a))),
	context_module(M),
	retract((M:foo(X) :- bar(A))).
test(ssu_commit, [B-N == (X=1)-0, cleanup(retractall(foo(_)))]) :-
	assertz((foo(X) => X = 1)),
	retract((foo(X) => B)),
	predicate_property(foo(_), number_of_clauses(N)).
test(ssu_true, [X == 1, cleanup(retractall(foo(_)))]) :-
	assertz((foo(1) => true)),
	retract((foo(X) => true)).
test(ssu_neck, [fail, cleanup(retractall(foo(_)))]) :-
	assertz((foo(X) => X = 1)),
	retract((foo(_) :- _)).
test(update_view, L == [ant,bee]) :-
	retractall(insect(_)),
	retractall(icopy(_)),
	assertz(insect(ant)),
	assertz(insect(bee)),
	(   retract(insect(I)),
	    assertz(icopy(I)),
	    retract(insect(bee)),
	    fail
	;   findall(I, retract(icopy(I)), L)
	).
test(concurrent, [condition(current_prolog_flag(threads,true)),
		  Sum == ConcurrentSum]) :-
	N = 10000,
	numlist(0, N, List),
	sum_list(List, Sum),
	forall(between(0, N, X),
	       assertz(a(X))),
	thread_self(Me),
	thread_create(collect(Me), Id1, []),
	thread_create(collect(Me), Id2, []),
	thread_join(Id1, true),
	thread_join(Id2, true),
	thread_get_message(collected(N1)),
	thread_get_message(collected(N2)),
	ConcurrentSum is N1+N2.

collect(Main) :-
	collect(0, N),
	thread_send_message(Main, collected(N)).

collect(N0, N) :-
	retract(a(A)), !,
	N1 is N0 + A,
	collect(N1, N).
collect(N, N).

% Unifying a clause with a pattern that carries constraints runs the
% constraints before the clause is erased: a clause they reject is neither
% returned nor erased.

:- dynamic
	rc_one/1, rc_none/1, rc_many/1, rc_error/1, rc_dif/1, rc_moved/2,
	rc_nondet/1.

test(constraint_rejects, [V-L == b-[a,c], cleanup(retractall(rc_one(_)))]) :-
	forall(member(X, [a,b,c]), assertz(rc_one(X))),
	freeze(V, V == b),
	once(retract(rc_one(V))),
	findall(X, rc_one(X), L).
test(constraint_rejects_all, [L == [a,b,c], cleanup(retractall(rc_none(_)))]) :-
	forall(member(X, [a,b,c]), assertz(rc_none(X))),
	freeze(V, V == z),
	\+ retract(rc_none(V)),
	findall(X, rc_none(X), L).
test(constraint_backtrack, [R-L == [a,c]-[b], cleanup(retractall(rc_many(_)))]) :-
	forall(member(X, [a,b,c]), assertz(rc_many(X))),
	findall(V, ( freeze(V, memberchk(V, [a,c])),
		     retract(rc_many(V))
		   ), R),
	findall(X, rc_many(X), L).
test(constraint_nondet,
     [S-L == [a-1,a-2,b-1,b-2,c-1,c-2]-[], cleanup(retractall(rc_nondet(_)))]) :-
	forall(member(X, [a,b,c]), assertz(rc_nondet(X))),
	freeze(V, member(W, [1,2])),	% alternatives of the constraint
	findall(V-W, retract(rc_nondet(V)), S),
	findall(X, rc_nondet(X), L).
test(constraint_nondet_once,
     [V-W-L == a-1-[b,c], cleanup(retractall(rc_nondet(_)))]) :-
	forall(member(X, [a,b,c]), assertz(rc_nondet(X))),
	freeze(V, member(W, [1,2])),
	once(retract(rc_nondet(V))),
	findall(X, rc_nondet(X), L).
test(constraint_error, [L == [a,b,c], cleanup(retractall(rc_error(_)))]) :-
	forall(member(X, [a,b,c]), assertz(rc_error(X))),
	freeze(V, throw(rc_error)),
	catch(retract(rc_error(V)), rc_error, true),
	findall(X, rc_error(X), L).
test(constraint_dif, [V-L == a-[b,c], cleanup(retractall(rc_dif(_)))]) :-
	forall(member(X, [b,a,c]), assertz(rc_dif(X))),
	dif(V, b),
	once(retract(rc_dif(V))),
	findall(X, rc_dif(X), L).
test(constraint_moves_stacks,
     [V-L == c-[k-a,k-b,j-x], cleanup(retractall(rc_moved(_,_)))]) :-
	forall(member(K-X, [k-a,k-b,j-x,k-c]), assertz(rc_moved(K, X))),
	freeze(V, ( numlist(1, 500000, Big),
		    length(Big, _),
		    V == c
		  )),
	retract(rc_moved(k, V)),
	findall(K-X, rc_moved(K, X), L).

:- end_tests(retract).

:- begin_tests(retractall).

:- dynamic
	db/2.

init_db :- forall(between(1,2,X),
		  forall(between(1,2,Y),
			 assert(db(X,Y)))).
clear_db :-
	retractall(db(_,_)).

test(all, [setup(init_db),cleanup(clear_db),All=[]]) :-
	retractall(db(_,_)),
	findall(db(X,Y), db(X,Y), All).
test(one, [setup(init_db),cleanup(clear_db),All=[db(2,1),db(2,2)]]) :-
	retractall(db(1,_)),
	findall(db(X,Y), db(X,Y), All).
test(shared, [setup(init_db),cleanup(clear_db),All=[db(1,2),db(2,1)]]) :-
	retractall(db(X,X)),
	findall(db(X,Y), db(X,Y), All).
test(type, error(type_error(callable, _))) :-
	retractall(3).
test(type, error(permission_error(modify, static_procedure, _))) :-
	retractall(retractall(_)).

:- dynamic
	rca_one/1, rca_none/1, rca_error/1, rca_moved/2.

test(constraint, [cleanup(retractall(rca_one(_))), L == [a,c]]) :-
	forall(member(X, [a,b,c]), assertz(rca_one(X))),
	freeze(V, V == b),
	retractall(rca_one(V)),
	findall(X, rca_one(X), L).
test(constraint_none, [cleanup(retractall(rca_none(_))), L == [a,b,c]]) :-
	forall(member(X, [a,b,c]), assertz(rca_none(X))),
	freeze(V, V == z),
	retractall(rca_none(V)),
	findall(X, rca_none(X), L).
test(constraint_error, [cleanup(retractall(rca_error(_))), L == [a,b,c]]) :-
	forall(member(X, [a,b,c]), assertz(rca_error(X))),
	freeze(V, throw(rca_error)),
	catch(retractall(rca_error(V)), rca_error, true),
	findall(X, rca_error(X), L).
test(constraint_moves_stacks,
     [cleanup(retractall(rca_moved(_,_))), L == [k-a,j-x,k-c]]) :-
	forall(member(K-X, [k-a,k-b,j-x,k-c]), assertz(rca_moved(K, X))),
	freeze(V, ( numlist(1, 500000, Big),
		    length(Big, _),
		    V == b
		  )),
	retractall(rca_moved(k, V)),
	findall(K-X, rca_moved(K, X), L).

:- end_tests(retractall).


:- begin_tests(dynamic).

test(make_dynamic, [true, cleanup(abolish(Name, 1))]) :-
	gensym(somepred, Name),
	Term =.. [Name, a],
	catch(Term, _, true),
	assertz(Term),
	Term.
% thread_local/1 changes the predicate in place, so the predicate may
% not be in use.  Declaring it dynamic first is fine.
test(thread_local_after_call,
     [ error(permission_error(modify, procedure, _)),
       cleanup(abolish(Name, 1))
     ]) :-
	gensym(tlpred, Name),
	dynamic(Name/1),
	Term =.. [Name, a],
	\+ Term,
	thread_local(Name/1).
test(thread_local_after_dynamic, [true, cleanup(retractall(Term))]) :-
	gensym(tlpred, Name),
	dynamic(Name/1),
	thread_local(Name/1),
	Term =.. [Name, a],
	assertz(Term),
	Term,
	predicate_property(Term, thread_local).
% abolish/1 resets the predicate, but its erased clauses remain until
% clause GC reclaimed them.
test(thread_local_after_abolish, [true, cleanup(retractall(Term))]) :-
	gensym(tlpred, Name),
	dynamic(Name/1),
	Term =.. [Name, a],
	\+ Term,
	abolish(Name/1),
	thread_local(Name/1),
	assertz(Term),
	Term.
% While a clause of the abolished predicate is running, its erased
% clauses cannot be reclaimed and thread_local/1 must raise an error.
% The choice point keeps the frame that runs the clause.
test(thread_local_while_running, E == in_use) :-
	gensym(tlpred, Name),
	dynamic(Name/1),
	Term =.. [Name, X],
	A =.. [Name, a], assertz(A),
	B =.. [Name, b], assertz(B),
	Term,
	abolish(Name/1),
	catch(thread_local(Name/1),
	      error(permission_error(modify, procedure, _), _),
	      E = in_use),
	X == a,
	!.
% After clause GC reclaimed the erased clauses, thread_local/1 is
% allowed.  Clause GC is conservative: it may find stale frames on the
% local stack.  So, we only test this if SWIPL_TEST_FAIL_ON_UNLIKELY is
% `y`.
test(thread_local_after_gc,
     [ condition(getenv('SWIPL_TEST_FAIL_ON_UNLIKELY', y)),
       setup(stop_gc_thread(Old)),
       cleanup(( retractall(Term),
		 set_prolog_gc_thread(Old) )),
       true
     ]) :-
	gensym(tlpred, Name),
	dynamic(Name/1),
	Term =.. [Name, a],
	assertz(Term),
	once(Term),
	abolish(Name/1),
	garbage_collect_clauses,
	thread_local(Name/1),
	predicate_property(Term, thread_local).
test(dynamic_as_local, true) :-
	gensym(tlpred, Name),
	dynamic([Name/1], [thread(local)]),
	Term =.. [Name, a],
	predicate_property(Term, thread_local).

:- end_tests(dynamic).

test_protected_code :-
	current_prolog_flag(protect_static_code, false),
	\+ set_prolog_flag(coverage_analysis, true).

:- begin_tests(protect, [ setup(set_prolog_flag(protect_static_code, true)),
			  condition(test_protected_code)
			]).

p1.
:- '$clausable'(p2/0).
p2.

test(clause, error(permission_error(access, private_procedure, _))) :-
	clause(p1, _).
test(clause, Body == true) :-
	clause(p2, Body).
test(dynamic, error(permission_error(modify, static_procedure, _))) :-
	dynamic(p1/0).
test(clausable, error(permission_error(modify, static_procedure, _))) :-
	'$clausable'(p1/0).

:- end_tests(protect).


:- begin_tests(res_compiler).

:- dynamic
        tmp/2.

test_big_clause(N) :-
        link_clause(N, V0, V, Body),
        retractall(tmp(_,_)),
        Clause = (tmp(V0, V) :- Body),
        assert(Clause, Ref),
        tmp(0, X),
        erase(Ref),
        assertion(X == N).

link_clause(1, V0, V, succ(V0, V)) :- !.
link_clause(N, V0, V, (succ(V0, V1), G)) :-
        N2 is N - 1,
        link_clause(N2, V1, V, G).

test(big_clause,
     [ true,
       cleanup(trim_stacks)
     ]) :-
	test_big_clause(60000).

:- end_tests(res_compiler).

%   Tests that need clause GC to complete stop the gc thread

stop_gc_thread(Old) :-
	current_prolog_flag(gc_thread, Old),
	set_prolog_gc_thread(false).

:- begin_tests(copy_predicate_clauses).

:- dynamic
	cp_from/1, cp_to/1.

cp_from(1).
cp_from(2).
cp_from(X) :- X > 2.

:- dynamic
	cp_rule/1, cp_rule_copy/1.

cp_rule(X) :- X > 2, succ(X, _).

set_break(Head, Ref, PC) :-
	clause(Head, _, Ref),
	once('$break_pc'(Ref, PC, _)),
	'$break_at'(Ref, PC, true).

%   Copies are accounted in the module and freed after they are
%   retracted.

test(program_size, S1 == S0) :-
	context_module(M),
	copy_predicate_clauses(cp_from(_), cp_to(_)), % one-time allocations
	retractall(cp_to(_)),
	module_property(M, program_size(S0)),
	copy_predicate_clauses(cp_from(_), cp_to(_)),
	retractall(cp_to(_)),
	module_property(M, program_size(S1)).
test(breakpoint,			% copy has no D_BREAK
     [ setup(set_break(cp_rule(_), Ref, PC)),
       cleanup('$break_at'(Ref, PC, false))
     ]) :-
	copy_predicate_clauses(cp_rule(_), cp_rule_copy(_)),
	cp_rule_copy(3).
test(free_copies,
     [ setup(stop_gc_thread(Old)),
       cleanup(set_prolog_gc_thread(Old)),
       C1 == C0
     ]) :-
	garbage_collect_clauses,
	statistics(clauses, C0),
	copy_predicate_clauses(cp_from(_), cp_to(_)),
	retractall(cp_to(_)),
	garbage_collect_clauses,
	statistics(clauses, C1).

:- end_tests(copy_predicate_clauses).

:- begin_tests(vm_assert).

:- dynamic
	vma/1.

%   '$vm_assert'/3 accounts the VM codes of the new clause once.  Do not
%   merge the facts into a table.

test(codes,
     [ setup(( stop_gc_thread(Old),
	       current_prolog_flag(fact_table_merge_threshold, Merge),
	       set_prolog_flag(fact_table_merge_threshold, 1 000 000 000) )),
       cleanup(( retractall(vma(_)),
		 set_prolog_flag(fact_table_merge_threshold, Merge),
		 set_prolog_gc_thread(Old) )),
       VMAsserted == Asserted
     ]) :-
	vm_codes(vma(a), Codes),
	statistics(codes, C0),
	assertz(vma(a)),
	statistics(codes, C1),
	'$vm_assert'(vma(_), Codes, _),
	statistics(codes, C2),
	Asserted is C1-C0,
	VMAsserted is C2-C1.

vm_codes(Fact, Codes) :-
	assertz(Fact),
	clause(Fact, true, Ref),
	'$fetch_vm'(Ref, 0, PC, I1),
	'$fetch_vm'(Ref, PC, _, I2),
	Codes = [I1,I2],
	retractall(Fact).

:- end_tests(vm_assert).

:- begin_tests(db_misc).

foo(1, a).
foo(2, b).
foo(3, c).
foo(1, d).
foo(2, e).
foo(3, f).

cpxx.					% for test current_predicate
cpxx(_,_).

cp_one :-
	assert(cp_foo(a)),
	assert(cp_foo(b)),
	cp_foo(_),
	compile_predicates([cp_foo/1]),
	abolish(cp_foo/1).

test(retractall, L1-L2 == [1-a, 3-c, 1-d, 3-f]-[]) :-
	forall(foo(A,B), assert(myfoo(A,B))),
	retractall(myfoo(2, _)),
	findall(A-B, myfoo(A,B), L1),
	retractall(myfoo(_,_)),
	findall(A-B, myfoo(A,B), L2).
test(retract_enum, Xs == [a, d]) :-
	forall(foo(A,B), assert(myfoo(A,B))),
	findall(X, retract(myfoo(1, X)), Xs),
	forall(retract(myfoo(_,_)), true),
	\+ clause(myfoo(_,_), _).
test(retract_body, Body == (A is B + 3)) :-
	assert((test_retract_2(X, Y) :- X is Y + 3)),
	retract((test_retract_2(A, B) :- Body)).
test(retract_rule, X == x) :-
	assert(myunit(1)),
	assert((myunit(2) :- x)),
	retract((myunit(2) :- X)),
	retractall(myunit(_)).
test(current_predicate, L == [0, 2]) :-
	setof(X, current_predicate(cpxx/X), L). % order is not defined!
test(compile_predicates, nondet) :-		% Bug#152
	cp_one, !, cp_one.
test(erase_static, throws(_)) :-
	clause(cpxx(_,_), true, Ref),
	erase(Ref).
test(current_predicate_type, error(type_error(atom, foo(bar)))) :-
	current_predicate(foo(bar) : baz/0).

:- end_tests(db_misc).

:- begin_tests(clause).

:- dynamic
	tcl/1.

tcl(a).
tcl(b) :- true.
tcl(c) :- write(hello).
tcl(a(X)) :- b(X).
tcl(x(G)) :- G.
tcl(a(X,X)) :- a(X).
tcl(scut) :- ( a *-> true ; b *-> c ).
tcl(cut) :-  ( a -> true  ; b -> c ).
tcl(vf) :- v(X), X = Y, v(Y).		% B_UNIFY_VF argument ordering

v(_).

test_db_mtcl:tcl(a) :- a.
test_db_mtcl:tcl(b) :- a, b.
test_db_mtcl:(tcl(c) :- a, b).

test(call, X == call(G)) :-
	clause(tcl(x(G)), X).
test(fact, X == true) :-
	clause(tcl(a), X).
test(true, X == true) :-
	clause(tcl(b), X).
test(body, X == write(hello)) :-
	clause(tcl(c), X).
test(head_var, B == b(X)) :-
	clause(tcl(a(X)), B).
test(body_bound, [nondet, H == a(a)]) :-
	clause(tcl(H), b(a)).
test(shared_head_var, X-B == a-a(a)) :-
	clause(tcl(a(a,X)), B).
test(module, [nondet, H-M == a-Unit]) :-
	context_module(Unit),
	clause(test_db_mtcl:tcl(H), M:a).
test(soft_cut, Body == ( a *-> true ; b *-> c )) :-
	clause(tcl(scut), Body).
test(if_then_else, Body == ( a -> true ; b -> c )) :-
	clause(tcl(cut), Body).
test(unify_vf, Body =@= (v(X), X = Y, v(Y))) :-
	clause(tcl(vf), Body).

:- end_tests(clause).

%	This suite tests whether all data-types can be compiled properly
%	and handled by the decompiler.

:- begin_tests(assert_types).

:- dynamic
	compiler_test/1.

mkterm(T) :-
	string_codes(S, `hello`),
	current_prolog_flag(max_tagged_integer, X),
	BigNum is X * 3,
	NegBigNum is -X*5,
	T = term(atom,			% an atom
		 S,			% a string
		 1,			% an integer
		 BigNum,		% large integer
		 -42,			% small negative integer
		 NegBigNum,		% large negative integer
		 3.4,			% a float
		 _,			% a singleton
		 A, A,			% a shared variable
		 [a, list]).		% a list

unify(X, X).

test(head, T =@= T0) :-			% verify head compile mode
	mkterm(T0),
	assert(compiler_test(T0)),
	compiler_test(T),
	retractall(compiler_test(_)).
test(head_unify) :-
	mkterm(T0),
	assert(compiler_test(T0)),
	compiler_test(T0),
	retractall(compiler_test(_)).
test(body, T =@= T0) :-			% verify body compile mode
	mkterm(T0),
	assert((compiler_test(X) :- unify(X, T0))),
	compiler_test(T),
	retractall(compiler_test(_)).
test(retract, T =@= T0) :-
	mkterm(T0),
	assert(compiler_test(T0)),
	retract(compiler_test(T)).
test(retract_unify) :-
	mkterm(T0),
	assert(compiler_test(T0)),
	retract(compiler_test(T0)).
test(many_args) :-
	numlist(0, 100, L),
	append(L, [_], A),
	T =.. [x|A],
	assert(T, Ref),
	once(T),
	erase(Ref).
test(decompile, BC =@= Body) :-
	Body = (a(A), A=[B|C], a(B), a(C)),
	Clause = (at:-Body),
	assert(Clause, Ref),
	clause(_H, BC, Ref),
	erase(Ref).

:- end_tests(assert_types).

:- begin_tests(update_view).

:- dynamic
	a/1.

test(assert, fail) :-
	retractall(a(_)),
	assert(a(1)),
	assert(a(2)),
	a(X),
	assert(a(3)),
	X = 3.
test(retract, Xs == [3,3]) :-
	retractall(a(_)),
	(   assert(a(1)),
	    assert(a(2)),
	    retract(a(_)),
	    assert(a(3)),
	    fail
	;   findall(X, a(X), Xs)
	),
	retractall(a(_)).
test(retract_2) :-
	retractall(a(_)),
	assert(a(1)),
	assert(a(2)),
	a(X),
	ignore(retract(a(2))),
	X = 2,
	retractall(a(_)).

:- end_tests(update_view).

:- begin_tests(flag).

test(arith, NV == 1) :-
	flag(f, Old, 0),
	flag(f, V, V+1),
	flag(f, NV, Old).

:- end_tests(flag).
