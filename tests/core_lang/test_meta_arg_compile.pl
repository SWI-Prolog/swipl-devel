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

:- module(test_meta_arg_compile, [test_meta_arg_compile/0]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(apply)).

/** <module> Test compiling meta-arguments to auxiliary predicates

Tests the Prolog flag `compile_meta_arguments`: control structures passed
as meta-argument are compiled to an auxiliary predicate
`__aux_meta_call_<hash>`.  The head of this predicate holds the variables
the meta-argument shares with the rest of the clause.

Each program is loaded into a fresh module.  Programs are given as a
string, so the variable names reach the compiler and singleton warnings
are reported as for a normal source file.
*/

test_meta_arg_compile :-
	run_tests([ meta_arg_semantics,
		    meta_arg_structure,
		    meta_arg_warnings
		  ]).

		 /*******************************
		 *            LOADING		*
		 *******************************/

:- thread_local
	captured/1,
	capturing/0.

:- multifile
	user:message_hook/3.

user:message_hook(Term, Kind, _Lines) :-
	capturing,
	memberchk(Kind, [warning, error]),
	assertz(captured(Kind-Term)).

%!	load_program(+Flag, +Text, -Module, -Messages) is det.
%
%	Load the program Text into a new module with the flag
%	`compile_meta_arguments` set to Flag.  Messages are the warnings
%	and errors printed while loading.

load_program(Flag, Text, M, Messages) :-
	gensym(test_mac_, M),
	format(string(Source), ":- module(~q, []).~n~s~n", [M, Text]),
	current_prolog_flag(compile_meta_arguments, Old),
	setup_call_cleanup(
	    ( set_prolog_flag(compile_meta_arguments, Flag),
	      retractall(captured(_)),
	      asserta(capturing),
	      open_string(Source, In)
	    ),
	    load_files(M, [stream(In), silent(true)]),
	    ( close(In),
	      retractall(capturing),
	      set_prolog_flag(compile_meta_arguments, Old)
	    )),
	findall(Msg, retract(captured(Msg)), Messages).

load_program(Flag, Text, M) :-
	load_program(Flag, Text, M, Messages),
	assertion(Messages == []).

%!	aux_calls(+Head, -Calls) is det.
%
%	Calls is a list of the aux meta calls in the clauses of Head.

aux_calls(Head, Calls) :-
	findall(Call,
		( clause(Head, Body),
		  sub_term(Call, Body),
		  aux(Call)
		),
		Calls).

aux_arities(Head, Arities) :-
	aux_calls(Head, Calls),
	maplist(arity, Calls, Arities).

arity(Term, Arity) :-
	functor(Term, _, Arity).

aux(Goal) :-
	callable(Goal),
	functor(Goal, Name, _),
	sub_atom(Name, 0, _, _, '__aux_meta_call_').

		 /*******************************
		 *           SEMANTICS		*
		 *******************************/

%!	program(?Name, ?Text, ?Template, ?Goal, ?Solutions)
%
%	Compiling meta-arguments must not change the solutions of
%	Goal: findall(Template, Goal, Solutions) must hold for all
%	values of `compile_meta_arguments`.

program(conj,
	"t(L) :- findall(X, (member(X, [1,2,3]), X > 1), L).",
	L, t(L), [[2,3]]).
program(disj,
	"t(L) :- findall(X, (X = a ; X = b), L).",
	L, t(L), [[a,b]]).
program(cut_local,
	"t(L) :- findall(X, (member(X, [1,2,3]), !), L).",
	L, t(L), [[1]]).
program(if_then_else,
	"t(L) :- findall(X, (member(X, [1,2,3]) -> true ; X = 0), L).",
	L, t(L), [[1]]).
program(soft_cut,
	"t(L) :- findall(X, (member(X, [1,2,3]) *-> true ; X = 0), L).",
	L, t(L), [[1,2,3]]).
program(negation,
	"t(L) :- findall(X, (member(X, [1,2,3]), \\+ X == 2), L).",
	L, t(L), [[1,3]]).
program(head_var,
	"t(Max, L) :- findall(X, (member(X, [1,2,3]), X =< Max), L).",
	L, t(2, L), [[1,2]]).
program(nested,
	"t(L) :- findall(X-Ys,
		         ( member(X, [1,2]),
		           findall(Y, (member(Y, [1,2,3]), Y > X), Ys)
		         ), L).",
	L, t(L), [[1-[2,3], 2-[3]]]).
program(bagof_free,
	"t(Y, L) :- bagof(X, (member(X-Y, [1-a,2-b,3-a]), X > 0), L).",
	Y-L, t(Y, L), [a-[1,3], b-[2]]).
% Y only appears in the goal: bagof/3 groups by it
program(bagof_free_local,
	"t(Ls) :- findall(L, bagof(X, (member(X-Y, [1-a,2-b,3-a]), atom(Y)), L), Ls).",
	Ls, t(Ls), [[[1,3],[2]]]).
program(setof_free_local,
	"t(Ls) :- findall(L, setof(X, (member(X-Y, [3-a,2-b,1-a]), atom(Y)), L), Ls).",
	Ls, t(Ls), [[[1,3],[2]]]).
program(bagof_exists,
	"t(L) :- bagof(X, Y^(member(X-Y, [1-a,2-b,3-a]), X > 0), L).",
	L, t(L), [[1,2,3]]).
program(setof_exists,
	"t(L) :- setof(X-Y, Z^(member(X-Y-Z, [2-b-y,1-a-x]), Z \\== q), L).",
	L, t(L), [[1-a,2-b]]).
program(aggregate_all,
	"t(C) :- aggregate_all(count, (member(X, [1,2,3]), X > 1), C).",
	C, t(C), [2]).
program(forall,
	"t(L) :- forall(member(X, L), (atom(X), X \\== a)).",
	L, (member(L, [[b,c], [b,a], [b,1]]), t(L)), [[b,c]]).
program(catch,
	"t(X) :- catch((member(X, [1,2]), X > 1), _, fail).",
	X, t(X), [2]).
program(catch_throw,
	"t(E) :- catch((member(X, [1,2]), X > 1, throw(found(X))), E, true).",
	E, t(E), [found(2)]).
program(module_qualified,
	"t(L) :- findall(X, lists:(member(X, [1,2]), X > 1), L).",
	L, t(L), [[2]]).
% The same goal in another module needs another aux predicate
program(other_module,
	"val(here).
	 t(A, B) :-
	     findall(X, (val(X) ; X = 2), A),
	     findall(X, test_meta_arg_compile:(val(X) ; X = 2), B).",
	A-B, t(A, B), [[here,2]-[there,2]]).
% The meta-predicate is called in another module
program(qualified_meta_call,
	"t(L) :- test_meta_arg_compile:findall(X, (member(X, [1,2,3]), X > 1), L).",
	L, t(L), [[2,3]]).
program(bagof_module_qualified,
	"t(L) :- bagof(X, lists:(member(X, [1,2,3]), X > 1), L).",
	L, t(L), [[2,3]]).
% Goal expansion rewrites a closure into a control structure
program(closure_expansion,
	":- meta_predicate app(1, ?).
	 app(G, X) :- call(G, X).
	 goal_expansion(twice_pos(X, Y), (Y is X*2, Y > 0)).
	 t(Y) :- app(twice_pos(3), Y).",
	Y, t(Y), [6]).
% A variable shared with a goal before \+ is passed to the aux predicate
program(negation_before,
	"t(List) :- Y = 3, \\+ catch((member(X, List), X == Y), _, fail).",
	List, (member(List, [[1,2],[2,3]]), t(List)), [[1,2]]).
program(meta_var,
	"t(G, L) :- findall(x, G, L).",
	L, t((true;true), L), [[x,x]]).
% A variable shared with a goal before the disjunction
program(var_before_disj,
	"t(L) :- X = 1, ( fail ; findall(X, member(X, [1,2]), L) ).",
	L, t(L), [[1]]).
% A variable shared with a goal after the disjunction
program(var_after_disj,
	"t(Y) :- ( catch((Z = 1, true), _, true) ; Z = 2 ), Y = Z.",
	Y, t(Y), [1,2]).
% A variable shared with the other branch of a disjunction.  The branches
% are independent: Ands is fresh when the meta-argument is called.
program(var_other_branch,
	"t(In, Out) :-
	     (   In == 0
	     ->  Ands = [], Out = Ands
	     ;   catch((Ands = [In], Out = Ands), _, fail)
	     ).",
	In-Out, (member(In, [0,1]), t(In, Out)), [0-[], 1-[1]]).
% Identical meta-arguments share variables.  The second var(Y) must fail
% as Y is bound by the first goal.
program(identical_meta_args,
	"t :- catch((var(Y), Y = 1), _, true), catch((var(Y), Y = 1), _, true).",
	x, t, []).
program(identical_meta_args_head,
	"t(Y) :- catch((var(Y), Y = 1), _, true), catch((var(Y), Y = 1), _, true).",
	Y, t(Y), []).
% Goal expansion inside the meta-argument
program(goal_expansion,
	"goal_expansion(twice(X,Y), Y is X*2).
	 t(L, Y) :- catch((member(X, L), twice(X, Y0), Y = Y0), _, fail).",
	Y, t([2,3], Y), [4,6]).
% Functional notation on dicts is expanded inside the meta-argument
program(dict_functions,
	"t(Ds, L) :- findall(X, (member(D, Ds), X = D.a), L).",
	L, t([_{a:1}, _{a:2}], L), [[1,2]]).

val(there).				% for program(other_module, ...)

semantics(Flag, Name, Solutions) :-
	program(Name, Text, Template, Goal, _),
	load_program(Flag, Text, M),
	findall(Template, M:Goal, Solutions).

:- begin_tests(meta_arg_semantics).

test(false, [ forall(program(Name, _, _, _, Expected)),
	      Name-Solutions =@= Name-Expected
	    ]) :-
	semantics(false, Name, Solutions).
test(control, [ forall(program(Name, _, _, _, Expected)),
	      Name-Solutions =@= Name-Expected
	    ]) :-
	semantics(control, Name, Solutions).
test(always, [ forall(program(Name, _, _, _, Expected)),
	      Name-Solutions =@= Name-Expected
	    ]) :-
	semantics(always, Name, Solutions).

% Variables that only appear in the meta-argument are fresh for each
% call of the aux predicate.  This is the documented difference between
% compiled and plain meta-arguments.

twice_program(
    ":- meta_predicate twice(0).
     twice(G) :- call(G), call(G).
     t :- twice((var(X), X = 1)).").

test(local_vars_shared, fail) :-
	twice_program(Text),
	load_program(false, Text, M),
	M:t.
test(local_vars_fresh) :-
	twice_program(Text),
	load_program(control, Text, M, _),	% "Test is always true"
	M:t.

:- end_tests(meta_arg_semantics).

		 /*******************************
		 *           STRUCTURE		*
		 *******************************/

:- begin_tests(meta_arg_structure).

test(false, Calls == []) :-
	load_program(false,
		     "t(L) :- findall(X, (member(X, [1,2]), X > 1), L).",
		     M),
	aux_calls(M:t(_), Calls).
test(control, Arities == [1]) :-
	load_program(control,
		     "t(L) :- findall(X, (member(X, [1,2]), X > 1), L).",
		     M),
	aux_arities(M:t(_), Arities).
test(control_simple, Calls == []) :-
	load_program(control,
		     "t(L) :- findall(X, member(X, [1,2]), L).",
		     M),
	aux_calls(M:t(_), Calls).
test(always_simple, Arities == [2]) :-
	load_program(always,
		     "t(L, R) :- findall(X, member(X, L), R).",
		     M),
	aux_arities(M:t(_,_), Arities).
test(control_var, Calls == []) :-
	load_program(control,
		     "t(G, L) :- findall(x, G, L).",
		     M),
	aux_calls(M:t(_,_), Calls).
% The outer aux predicate shares X and Ys with the template
test(nested, Arities == [2]) :-
	load_program(control,
		     "t(L) :- findall(X-Ys,
				      ( member(X, [1,2]),
					findall(Y, (member(Y, [1,2,3]), Y > X), Ys)
				      ), L).",
		     M),
	aux_arities(M:t(_), Arities).
% Only the variables shared with the clause are passed: L and Max.  X is
% the template of findall/3.
test(shared_only, Arities == [3]) :-
	load_program(control,
		     "t(Max, L) :- findall(X, (member(X, L), X > Max, Y = X, Y > 0), _).",
		     M),
	aux_arities(M:t(_,_), Arities).
% Variables introduced or removed by goal expansion are not passed
test(goal_expansion, Arities == [2]) :-
	load_program(control,
		     "goal_expansion(twice(X,Y), Y is X*2).
		      t(L, Y) :- catch((member(X, L), twice(X, Y0), Y = Y0), _, fail).",
		     M),
	aux_arities(M:t(_,_), Arities).
test(dict_functions, Arities == [2]) :-
	load_program(control,
		     "t(Ds, L) :- findall(X, (member(D, Ds), X = D.a), L).",
		     M),
	aux_arities(M:t(_,_), Arities).
% The alternative branch of a disjunction is not part of the context
test(other_branch, Arities == [2]) :-
	load_program(control,
		     "t(In, Out) :-
			  (   In == 0
			  ->  Ands = [], Out = Ands
			  ;   catch((Ands = [In], Out = Ands), _, fail)
			  ).",
		     M),
	aux_arities(M:t(_,_), Arities).
% Identical meta-arguments share Y
test(identical, Arities == [1,1]) :-
	load_program(control,
		     "t :- catch((var(Y), Y = 1), _, true),
			   catch((var(Y), Y = 1), _, true).",
		     M),
	aux_arities(M:t, Arities).
% The existential variable of bagof/3 is passed to the aux predicate
test(bagof_exists, Arities == [2]) :-
	load_program(control,
		     "t(L) :- bagof(X, Y^(member(X-Y, [1-a,2-b]), X > 0), L).",
		     M),
	aux_arities(M:t(_), Arities).
% Variant meta-arguments share the aux predicate
test(variant, N1 == N2) :-
	load_program(control,
		     "t(L) :- findall(X, (member(X, L), X > 1), _).
		      t(K) :- findall(Y, (member(Y, K), Y > 1), _).",
		     M),
	aux_calls(M:t(_), [C1,C2]),
	functor(C1, N1, _),
	functor(C2, N2, _).
test(module_qualified, Body = (lists:member(_,_), lists:(_>_))) :-
	load_program(control,
		     "t(L) :- findall(X, lists:(member(X, [1,2]), X > 1), L).",
		     M),
	aux_calls(M:t(_), [Call]),
	clause(M:Call, Body).

% The aux predicate is defined in the module of the clause, also if the
% meta-predicate is called in another module
test(qualified_meta_call, AuxM == M) :-
	load_program(control,
		     "t(L) :- test_meta_arg_compile:findall(X, (member(X, [1,2,3]), X > 1), L).",
		     M),
	clause(M:t(_), Body),
	once(( sub_term(AuxM:Aux, Body),
	       aux(Aux)
	     )).

% A helper that only exists in user must not satisfy "already defined"
% for another module: the module needs its own clause for .qlf.
test(own_definition, Impl == M) :-
	Text = "t(L) :- findall(X, lists:(member(X, [1,2,3]), X > 1), L).\n",
	current_prolog_flag(compile_meta_arguments, Old),
	setup_call_cleanup(
	    ( set_prolog_flag(compile_meta_arguments, control),
	      open_string(Text, In),
	      load_files(user:test_mac_user,
			 [stream(In), silent(true)]),
	      close(In)
	    ),
	    ( load_program(control, Text, M),
	      clause(M:t(_), Body),
	      once(( sub_term(Call, Body), aux(Call) )),
	      predicate_property(M:Call, implementation_module(Impl))
	    ),
	    ( unload_file(test_mac_user),
	      set_prolog_flag(compile_meta_arguments, Old)
	    )).

:- end_tests(meta_arg_structure).

		 /*******************************
		 *           WARNINGS		*
		 *******************************/

% Compiling meta-arguments must not cause singleton warnings in the
% calling clause.

warning_program(local_vars,
	"t(L, Bs) :-
	     (   ground(L) -> true
	     ;   catch((member(X, L), Y = X, throw(r(Bs,Y))), r(Bs,_), true),
	         atom(Bs)
	     ).").
warning_program(goal_expansion,
	"goal_expansion(twice(X,Y), Y is X*2).
	 t(L, Bs) :-
	     (   ground(L) -> true
	     ;   catch((member(X, L), twice(X, Z), throw(r(Bs,Z))), r(Bs,_), true),
	         atom(Bs)
	     ).").
warning_program(other_branch,
	"t(Sat) :-
	     (   Sat = [_,_|_], Ands = Sat ->
	         maplist(atom, Ands)
	     ;   catch((length(Sat, N), length(Ands, N), Ands == []), _, true)
	     ).").
warning_program(goal_expansion_outer,
	":- meta_predicate safely(0).
	 safely(G) :- catch(G, _, true).
	 goal_expansion(each(C, A), \\+ (C, \\+ A)).
	 t(S, Term, From) :-
	     each(safely(b(Term)),
	          safely((u(reply(Term), Message), s(S, Message, From)))).
	 b(_). u(_, m). s(_, _, _).").

% A variable in \+ or forall/2 that is shared with goals after it only
warning_program(negation_after,
	"t(List, R) :-
	     \\+ catch((member(Y, List), Y > 5), _, fail),
	     Y = none,
	     R = Y.").
warning_program(forall_after,		% as library(apply_macros)
	"goal_expansion(forall(C, A), \\+ (C, \\+ A)).
	 t(List, R) :-
	     forall(member(X, List), catch((atom(X), Y = X), _, true)),
	     Y = none,
	     R = Y.").

:- begin_tests(meta_arg_warnings).

test(control, [ forall(warning_program(Name, Text)),
		Name-Messages == Name-[]
	      ]) :-
	load_program(control, Text, _, Messages).

:- end_tests(meta_arg_warnings).
