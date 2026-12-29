/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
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

:- module(test_tabling_leader,
          [ test_tabling_leader/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(debug)).
:- use_module(library(wfs)).
:- use_module(library(prolog_stack)).

/** <module> Test running the leader of a new table

The leader of a new table runs the worker, completes the table and
returns the answers.  If its component is merged into the component of a
parent, it suspends.  The programs below call hook/0 all over the place.
We run them many times, performing an action on the N-th call of hook/0
for each N.  This way, the action happens while running the worker of
the leader, in a resumed goal while completing the component, before
and after merging components and after completion.

After raising an exception, the tables must be as if nothing happened,
so computing the answers again must give the right result.
*/

test_tabling_leader :-
    run_tests([ tabling_leader
              ]).

:- dynamic
    move/2,
    dep/1 as incremental.

:- dynamic(ihook/1).

:- table a/1, b/1, solo/1, none/1, one/1, win/1, outer/1, inner/1,
         deep/1, cleanup/1, attv/1, sub(_,max).
:- table inc/1 as incremental.
:- table sa/1 as shared.
:- table sb/1 as shared.
:- table ab/1 as subgoal_abstract(1).

                                        % b/1 is merged into a/1
a(X) :- hook, b(Y), hook, Y < 10, X is Y+1, hook.
a(0) :- hook.
b(X) :- hook, a(X), hook.
b(100) :- hook.

sa(X) :- hook, sb(Y), hook, Y < 10, X is Y+1, hook.
sa(0) :- hook.
sb(X) :- hook, sa(X), hook.
sb(100) :- hook.

solo(X) :- hook, between(1, 5, X), hook.
none(X) :- hook, member(X, [a,b]), hook, fail.
one(X) :- hook, X = f(_), hook.

win(X) :- hook, move(X, Y), hook, tnot(win(Y)), hook.

outer(X) :- hook, catch(inner(X), injected, X = caught), hook.
outer(X) :- hook, b(X), hook.
inner(X) :- hook, a(X), hook.

deep(0) :- !, hook.
deep(N) :- N1 is N-1, deep(N1), hook.

cleanup(X) :- setup_call_cleanup(hook, solo(X), hook), hook.

attv(X) :- hook, member(X, [1,2,3]), hook.

sub(a, X) :- hook, b(X), hook.

inc(X) :- hook, dep(X), hook.
inc(X) :- hook, inc(Y), hook, X is Y+10, X < 40.

ab(f(X)) :- hook, solo(X), hook.

dep(1).
dep(2).

moves([ 1-2, 2-3, 3-1, 3-4, 4-5, 5-6, 6-5, 7-1, 7-8, 9-9, 9-4 ]).

		 /*******************************
		 *	      INJECT		*
		 *******************************/

hook :-
    nb_getval(tl_hook, N),
    N1 is N-1,
    nb_setval(tl_hook, N1),
    (   N1 =:= 0
    ->  nb_getval(tl_action, Action),
        call(Action)
    ;   true
    ).

%!  inject(+Action, +N, :Goal, -Done)
%
%   Run Goal, calling Action on the N-th call to hook/0.  Done is `true`
%   if this hook was reached.

inject(Action, N, Goal, Done) :-
    nb_setval(tl_action, Action),
    nb_setval(tl_hook, N),
    call_cleanup(once(Goal), nb_getval(tl_hook, Left)),
    (   Left > 0
    ->  Done = false
    ;   Done = true
    ).

no_hook :-
    nb_setval(tl_action, true),
    nb_setval(tl_hook, 0).

%!  program(?Name, -Templ, -Goal)
%
%   Goal must produce the same set for Templ whatever we inject.

program(merge,    X,     a(X)).
program(merge2,   X,     b(X)).
program(solo,     X,     solo(X)).
program(none,     X,     none(X)).
program(one,      X,     one(X)).
program(first,    X,     once(solo(X))).
program(win,      X-D,   ( between(1, 9, X), call_delays(win(X), D0),
                           (D0 == true -> D = true ; D = undefined) )).
program(deep,     x,     deep(12)).
program(cleanup,  X,     cleanup(X)).
program(attvar,   X,     ( freeze(X, X > 1), attv(X) )).
program(moded,    X,     sub(a, X)).
program(inc,      X,     inc(X)).
program(abstract, X,     ab(f(X))).
program(shared,   X,     sa(X)) :-
    current_prolog_flag(threads, true).

answers(Name, Set) :-
    program(Name, Templ, Goal),
    findall(Templ, Goal, List),
    sort(List, Set).

setup :-
    retractall(move(_,_)),
    moves(Moves),
    forall(member(X-Y, Moves), assertz(move(X, Y))),
    no_hook,
    abolish_all_tables.

%!  steps(:Test)
%
%   Call call(Test, N, Done) for N=1,... until Done is `false`.

steps(Test) :-
    steps(1, Test).

steps(N, Test) :-
    call(Test, N, Done),
    (   Done == true
    ->  N1 is N+1,
        steps(N1, Test)
    ;   assertion(N > 1)
    ).

%!  action_ok(+Name, :Action, +Expected, +N, -Done)
%!  throw_ok(+Name, +Expected, +N, -Done)
%
%   Test program Name if we call Action or throw an exception at N.

action_ok(Name, Action, Expected, N, Done) :-
    abolish_all_tables,
    inject(Action, N, answers(Name, Set), Done),
    check(Name, N, Set, Expected),
    no_hook,
    answers(Name, Set2),
    check(Name, N, Set2, Expected).

throw_ok(Name, Expected, N, Done) :-
    abolish_all_tables,
    catch(inject(throw(injected), N, answers(Name, Set), Done),
          injected, true),
    (   Done == false
    ->  check(Name, N, Set, Expected)
    ;   var(Done)
    ->  Done = true
    ;   true                            % caught by the program
    ),
    no_hook,
    assertion(\+ '$tbl_scc'(_)),
    answers(Name, Set2),
    check(Name, N, Set2, Expected).

check(_, _, Set, Expected) :-
    Set =@= Expected,
    !.
check(Name, N, Set, _) :-
    print_message(error, format("~q: inject at ~q: ~p", [Name, N, Set])),
    fail.

shift_stacks :-
    numlist(1, 2000, L),
    grow(500, L),
    garbage_collect,
    trim_stacks.

grow(0, _) :- !.
grow(N, L) :- N1 is N-1, grow(N1, L), arg(1, L, 1).

trace_stack :-
    get_prolog_backtrace(50, Stack),
    assertion(Stack = [_|_]).

nested_table :-
    nb_getval(tl_nested, N0),
    N is N0+1,
    nb_setval(tl_nested, N),
    findall(X, extra(N, X), Xs),
    assertion(Xs == [N,x]).

:- initialization(nb_setval(tl_nested, 0)).

:- table extra/2.
extra(N, N).
extra(N, x) :- extra(N, N).

spin(0) :- !.
spin(N) :- N1 is N-1, spin(N1).

catch_ok(N, Done) :-
    abolish_all_tables,
    catch(inject(throw(injected), N, findall(X, outer(X), _), Done),
          injected, true),
    ignore(Done = true),
    no_hook,
    assertion(\+ '$tbl_scc'(_)),
    abolish_all_tables,
    findall(X, outer(X), L),
    sort(L, Set),
    numlist(0, 10, L0),
    append(L0, [100], Expected),
    assertion(Set == Expected).

:- begin_tests(tabling_leader, [setup(setup), cleanup(abolish_all_tables)]).

test(answers) :-
    numlist(0, 10, L),
    append(L, [100], L100),
    forall(member(Name-Expected,
                  [ merge-L, merge2-L100, solo-[1,2,3,4,5], none-[],
                    first-[1], deep-[x], attvar-[2,3], moded-[100],
                    inc-[1,2,11,12,21,22,31,32], abstract-[1,2,3,4,5]
                  ]),
           ( answers(Name, Set),
             assertion(Set == Expected)
           )).
test(throw, [forall(program(Name,_,_)), cleanup(no_hook)]) :-
    abolish_all_tables,
    answers(Name, Expected),
    steps(throw_ok(Name, Expected)).
test(gc, [forall(program(Name,_,_)), cleanup(no_hook)]) :-
    abolish_all_tables,
    answers(Name, Expected),
    steps(action_ok(Name, garbage_collect, Expected)).
test(stack_shift, [forall(program(Name,_,_)), cleanup(no_hook)]) :-
    abolish_all_tables,
    answers(Name, Expected),
    steps(action_ok(Name, shift_stacks, Expected)).
test(backtrace, [forall(program(Name,_,_)), cleanup(no_hook)]) :-
    abolish_all_tables,
    answers(Name, Expected),
    steps(action_ok(Name, trace_stack, Expected)).
                                        % Run another table from a leader
test(nested, [forall(program(Name,_,_)), cleanup(no_hook)]) :-
    abolish_all_tables,
    answers(Name, Expected),
    steps(action_ok(Name, nested_table, Expected)).
                                        % exception at any call port
test(limit, [forall(program(Name,_,_)), cleanup(no_hook)]) :-
    abolish_all_tables,
    answers(Name, Expected),
    forall(between(1, 400, N),
           ( abolish_all_tables,
             catch(call_with_inference_limit(answers(Name, _), N, _),
                   E, true),
             assertion(var(E)),
             assertion(\+ '$tbl_scc'(_)),
             answers(Name, Set),
             check(Name, N, Set, Expected)
           )).
                                        % catch inside a tabled goal
test(catch, cleanup(no_hook)) :-
    steps(catch_ok).
test(prune) :-                          % local scheduling: complete
    abolish_all_tables,
    once(b(_)),
    '$tbl_variant_table'(VT),
    findall(S, ( trie_gen(VT, _, T), '$tbl_table_status'(T, S) ), L),
    sort(L, Set),
    assertion(Set == [complete]),
    !.
test(idg) :-                            % current node is restored
    abolish_all_tables,
    answers(inc, Set1),
    setup_call_cleanup(
        assertz(test_tabling_leader:dep(5)),
        answers(inc, Set2),
        retractall(test_tabling_leader:dep(5))),
    answers(inc, Set3),
    assertion(Set2 == [1,2,5,11,12,15,21,22,25,31,32,35]),
    assertion(Set1 == Set3).
test(debug_mode, [forall(program(Name,_,_)),
                  cleanup(set_prolog_flag(debug, false))]) :-
    abolish_all_tables,
    answers(Name, Expected),
    abolish_all_tables,
    set_prolog_flag(debug, true),
    answers(Name, Set),
    set_prolog_flag(debug, false),
    assertion(Set =@= Expected).
test(signal, [ condition(current_prolog_flag(threads, true)) ]) :-
    abolish_all_tables,
    answers(merge, Expected),
    thread_self(Me),
    forall(between(1, 100, I),
           ( abolish_private_tables,
             thread_create(( thread_get_message(go),
                             spin(I),
                             thread_signal(Me, throw(cut_off))
                           ), Id),
             catch(( thread_send_message(Id, go),
                     answers(merge, _),
                     thread_get_message(no_such_message)
                   ), cut_off, true),
             thread_join(Id),
             answers(merge, Set),
             check(signal, I, Set, Expected)
           )).

:- end_tests(tabling_leader).
