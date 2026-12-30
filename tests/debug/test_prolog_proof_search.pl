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


:- module(test_prolog_proof_search, [test_prolog_proof_search/0]).
:- use_module(library(plunit)).
:- use_module(library(prolog_proof)).
:- use_module(library(prolog_proof_search)).
:- use_module(library(debug), [assertion/1]).
:- autoload(library(time), [call_with_time_limit/2]).
:- autoload(library(apply), [maplist/3, foldl/4]).
:- autoload(library(lists), [member/2, numlist/3, reverse/2, sum_list/2]).

/** <module> Test recording all calls and answers

The central check is check_search/2: the answers of each call in the
search must be the same as we get from running the goal by itself.
*/

test_prolog_proof_search :-
    run_tests([ proof_search,
                proof_search_budget,
                proof_search_diagnose
              ]).

:- if(current_predicate(system:'$search_new'/2)).

:- begin_tests(proof_search).

test(answers, N == Total) :-
    checked(perm([a,b,c], _), [], N, Total).
test(answers_nrev, N == Total) :-
    checked(nrev([1,2,3,4,5,6], _), [], N, Total).
test(answers_gc, N == Total) :-
    checked(gc(5, _), [], N, Total).
test(tree, Tree =@= [ p(_)-det-[p(2),p(3)]-
                     [ q(_)-det-[q(1),q(2),q(3)]-[],
                       r(1)-failed-[]-[],
                       r(2)-det-[r(2)]-[],
                       r(3)-det-[r(3)]-[]
                     ]]) :-
    tree(p(_), Tree).
test(undone, X-A == Y-1) :-             % no bindings, continue normally
    X = Y,
    A = 1,
    record_search(p(X), _),
    assertion(var(X)).
test(pruned, Status-Answers == pruned-[q(1)]) :-
    record_search(first(_), S),
    find(S, q(_), Q),
    search_status(Q, Status),
    goals(Q, Answers).
test(max_solutions_unbound, true) :-    % does not bind the goal
    record_search(p(X), _, [max_solutions(1)]),
    assertion(var(X)).
test(max_solutions, Status-Answers == pruned-[p(2)]) :-
    record_search(p(_), S, [max_solutions(1)]),
    find(S, p(_), P),
    search_status(P, Status),
    goals(P, Answers).
test(infinite, Answers == [nat(0),nat(1),nat(2)]) :-
    record_search(nat(_), S, [max_solutions(3)]),
    find(S, nat(_), N),
    goals(N, Answers).
test(max_answers, Count-Answers == 3-[q(1),q(2)]) :-
    record_search(q(_), S, [max_answers(2)]),
    find(S, q(_), Q),
    assertion(search_property(Q, partial)),
    search_property(Q, answer_count(Count)),
    goals(Q, Answers).
test(raised, Ex-Status-StatusQ == oops-raised-pruned) :-
    record_search(raise(_), S, [exception(Ex)]),
    find(S, raise(_), R),
    search_status(R, Status),
    find(S, q(_), Q),
    search_status(Q, StatusQ).
test(exception_hook, fail) :-           % do not record the hook
    use_module(library(prolog_stack)),
    record_search(raise(_), S),
    find(S, prolog_exception_hook(_,_,_,_,_), _).
test(caught, L == [raised, det]) :-     % recording continues after catch/3
    record_search(catch(raise(_), _, r(2)), S, [exception(Ex)]),
    assertion(Ex == []),
    find(S, raise(_), R),
    find(S, r(_), R2),
    maplist(search_status, [R,R2], L).
test(raised_callback, L == [raised, raised]) :- % through findall/3
    record_search(findall(X, raise(X), _), S, [exception(Ex)]),
    assertion(Ex == oops),
    find(S, raise(_), R),
    find(S, findall(_,_,_), F),
    maplist(search_status, [F,R], L).
test(usable_after_error, Count == 3) :-
    catch(record_search(raise(_), _), _, true),
    record_search(q(_), S),
    find(S, q(_), Q),
    search_property(Q, answer_count(Count)).
test(time_limit, [ condition(exists_source(library(time))),
                   Status-Ex == raised-time_limit_exceeded(proof_search) ]) :-
    record_search(loop, S, [time_limit(0.05), exception(Ex)]),
    find(S, loop, L),
    search_status(L, Status).
test(no_time_limit, [ condition(\+ exists_source(library(time))),
                      error(existence_error(source_sink, library(time))) ]) :-
    record_search(loop, _, [time_limit(0.05)]).
test(outer_time_limit, [ condition(exists_source(library(time))),
                         Ex == time_limit_exceeded ]) :- % pass to its owner
    catch(call_with_time_limit(0.05,
                               record_search(loop, _, [time_limit(10)])),
          Ex, true).
test(nested, error(permission_error(record, proof, proof))) :-
    record_proof(record_search(p(_), _), _).
test(before, Goals == [q(3)]) :-        % what led to r(3)
    record_search(p(_), S),
    find(S, r(3), R),
    search_before(R, Before),
    maplist(plain_goal, Before, Goals).
test(answer_proof, Goals == [q(3), r(3)]) :-
    record_search(p(_), S),
    find(S, p(_), P),
    search_answers(P, [_,A3]),
    answer_children(A3, Children),
    maplist(plain_goal, Children, Goals).
test(clause, true) :-
    record_search(p(_), S),
    find(S, p(_), P),
    find(S, r(3), R),
    search_answers(P, [A|_]),
    answer_clause(A, Clause),
    search_call_pc(R, Called, PC),
    assertion(Clause == Called),
    assertion(PC > 0),
    assertion(clause(p(_), _, Clause)).
test(condition, Tree == [ok(2)-failed-[]-[]]) :- % why is ok/1 false?
    record_proof(ite(2, _), Proof),
    proof_children(Proof, [Ite]),
    proof_search(Ite, S),
    search_children(S, [Ok|_]),
    call_tree(Ok, T),
    Tree = [T].
test(findall, Goals == [q(1),q(2),q(3)]) :-
    record_proof(findall(X, q(X), _), Proof),
    proof_children(Proof, [F]),
    proof_search(F, S),
    find(S, q(_), Q),
    goals(Q, Goals).
test(negation, Status-Goals == pruned-[q(1)]) :-
    record_search(\+ q(_), S),
    find(S, q(_), Q),
    search_status(Q, Status),
    goals(Q, Goals).
test(attvar, Goals == [pos(1)]) :-
    record_search((freeze(X, test_prolog_proof_search:pos(X)), q(X), X < 2),
                  S),
    find(S, pos(1), P),
    goals(P, Goals).
test(cyclic, true) :-
    X = f(X),
    record_search(same(X, _), S),
    find(S, same(_,_), P),
    goals(P, [same(Y,Z)]),
    assertion((cyclic_term(Y), Y == Z)).
test(survives_gc, N == Total) :-
    record_search(perm([a,b,c], _), S),
    garbage_collect,
    garbage_collect_atoms,
    check_search(S, N, Total).

:- end_tests(proof_search).

:- begin_tests(proof_search_budget).

test(size, true) :-
    record_search(fib(18, _), S, [max_nodes(1000)]),
    kept(S, Count),
    assertion(Count > 50),
    assertion(Count =< 1000).
test(big_goals, true) :-                % budget depends on the size of goals
    numlist(1, 2000, L),
    record_search(last_of(L, _), S, [max_nodes(1000)]),
    kept(S, Count),
    assertion(Count > 3),
    assertion(Count < 100).
test(calls, Calls == All) :-            % calls that were not kept count
    record_search(fib(15, _), S0),
    user_calls(S0, All),
    record_search(fib(15, _), S, [max_nodes(200)]),
    find(S, fib(15,_), Fib),
    find(S0, fib(15,_), Fib0),
    assertion(search_property(Fib0, calls(_))),
    fib_calls(Fib, Calls).
test(expand, Tree == Expected) :-
    tree(nrev([1,2,3,4,5,6], _), Expected0),
    tree(nrev([1,2,3,4,5,6], _), Tree0, [max_nodes(8)]),
    numbervars(Expected0, 0, _),
    numbervars(Tree0, 0, _),
    Expected = Expected0,
    Tree = Tree0.
test(expand_nondet, Tree =@= Expected) :-
    tree(perm([a,b,c], _), Expected),
    tree(perm([a,b,c], _), Tree, [max_nodes(8)]).
test(expand_infinite, true) :-          % do not ask for more answers
    record_search(first_deep(_), S, [max_nodes(6)]),
    all_calls(S, [max_nodes(6)]).
test(deep, true) :-                     % open calls while shedding
    record_search(count_down(20000), S, [max_nodes(100)]),
    kept(S, Count),
    assertion(Count =< 200),
    find(S, count_down(20000), C),
    search_property(C, calls(Calls)),
    assertion(Calls >= 20000).
test(wide, Ex-Status == resource-raised) :- % cannot be limited by depth
    record_search(generate, S, [max_nodes(100), exception(Ex0)]),
    Ex0 = error(resource_error(max_nodes), _),
    Ex = resource,
    find(S, generate, G),
    search_status(G, Status).
test(solutions, Count == 5000) :-       % solutions of the goal itself
    record_search(num(5000, _), S, [max_nodes(1500)]),
    find(S, num(_, _), B),
    search_property(B, answer_count(Count)).
test(replay_input, error(permission_error(replay([input]), goal, _))) :-
    setup_call_cleanup(
        open_string("a. b.", In),
        record_search(deep_read(20, In, _), S, [max_nodes(6)]),
        close(In)),
    all_calls(S, [max_nodes(6)]).

:- end_tests(proof_search_budget).

:- begin_tests(proof_search_diagnose).

%   The bugs are predicates that miss an answer.

test(missing, Bug == insert(2,[1],[1,2])) :-
    missing(bisort([2,1], [1,2]), [], Bug).
test(missing_deep, Bug == Expected) :-
    numlist(1, 6, L),
    reverse(L, R),
    missing(bisort(R, L), [max_nodes(10)], Bug),
    Bug = insert(X, [H|T], S),
    Expected = insert(X, [H|T], S),
    assertion(H < X).

:- end_tests(proof_search_diagnose).

                /*******************************
                *            HELPERS           *
                *******************************/

:- meta_predicate
    checked(0, +, -, -),
    tree(0, -),
    tree(0, -, +).

%   Number of calls for which we know all answers and that were verified,
%   and the number of all calls to user predicates

checked(G, Options, N, Total) :-
    record_search(G, S, Options),
    check_search(S, N, Total).

check_search(S, N, Total) :-
    search_children(S, Calls),
    check_calls(Calls, 0, N, 0, Total).

check_calls([], N, N, T, T).
check_calls([H|T], N0, N, T0, Total) :-
    (   search_property(H, trusted)
    ->  N2 = N0, T2 = T0
    ;   T1 is T0+1,
        (   correct(H)
        ->  N1 is N0+1
        ;   N1 = N0
        ),
        search_children(H, Children),
        check_calls(Children, N1, N2, T1, T2)
    ),
    check_calls(T, N2, N, T2, Total).

correct(Call) :-
    search_goal(Call, Goal),
    search_answers(Call, Answers),
    maplist(search_goal, Answers, Goals),
    findall(Goal, Goal, Expected),
    Goals =@= Expected.

tree(G, Tree) :-
    tree(G, Tree, []).

tree(G, Tree, Options) :-
    record_search(G, S, Options),
    search_children(S, Calls),
    call_trees(Calls, Tree).

call_trees([], []).
call_trees([H|T], Trees) :-
    (   search_property(H, trusted)
    ->  Trees = Rest
    ;   call_tree(H, Tree),
        Trees = [Tree|Rest]
    ),
    call_trees(T, Rest).

call_tree(Call, Goal-Status-Answers-Children) :-
    plain_goal(Call, Goal),
    search_status(Call, Status),
    goals(Call, Answers),
    search_children(Call, Calls),
    call_trees(Calls, Children).

plain_goal(Node, Goal) :-
    search_goal(Node, _:Goal).

goals(Call, Goals) :-
    search_answers(Call, Answers),
    maplist(plain_goal, Answers, Goals).

%   First call that unifies with Goal, depth first.

find(S, Goal, Call) :-
    find_(S, Goal, Call),
    !.

find_(S, Goal, Call) :-
    search_children(S, Calls, [expand(false)]),
    member(C, Calls),
    (   plain_goal(C, G),
        subsumes_term(Goal, G),
        Call = C
    ;   find_(C, Goal, Call)
    ).

kept(S, Count) :-
    search_children(S, Calls, [expand(false)]),
    maplist(kept, Calls, Counts),
    sum_list(Counts, Count0),
    Count is Count0+1.

all_calls(S, Options) :-
    search_children(S, Calls, Options),
    forall(member(C, Calls), all_calls(C, Options)).

user_calls(S, Count) :-
    search_children(S, Calls, [expand(false)]),
    foldl(user_call, Calls, 0, Count).

user_call(Call, Count0, Count) :-
    (   search_property(Call, trusted)
    ->  Count = Count0
    ;   user_calls(Call, Count1),
        Count is Count0+Count1+1
    ).

%   Same if calls were dropped.  Trusted calls are only counted if they
%   were recorded and dropped later, so ask for the calls again.

fib_calls(Call, Count) :-
    search_children(Call, Calls),
    foldl(fib_call, Calls, 1, Count).

fib_call(Call, Count0, Count) :-
    (   search_property(Call, trusted)
    ->  Count = Count0
    ;   fib_calls(Call, Count1),
        Count is Count0+Count1
    ).

%   Goal should be true, but it fails.  Find a call that fails and should
%   succeed, while all its children have the answers they should have.

missing(Goal, Options, Bug) :-
    record_search(Goal, S, Options),
    search_children(S, [Call]),
    missing_call(Call, Options, _:Bug).

missing_call(Call, Options, Bug) :-
    search_children(Call, Calls, Options),
    (   member(C, Calls),
        \+ search_property(C, trusted),
        incomplete(C)
    ->  missing_call(C, Options, Bug)
    ;   search_goal(Call, _:Goal),
        intended(Goal),
        Bug = user:Goal
    ).

incomplete(Call) :-
    search_goal(Call, _:Goal),
    goals(Call, Answers),
    intended(Goal),
    \+ ( member(Goal1, Answers), Goal1 =@= Goal ),
    !.

intended(bisort(L, S)) :- msort(L, S).
intended(insert(X, L, S)) :- msort([X|L], S).

                /*******************************
                *           PROGRAMS           *
                *******************************/

p(X) :- q(X), r(X).

:- dynamic p/1.

q(1).
q(2).
q(3).

r(X) :- X > 1.

pos(X) :- X > 0.

same(X, X).

first(X) :- q(X), !.

first_deep(X) :- wrap(X), !.

wrap(X) :- wrap2(X).
wrap2(X) :- wrap3(X).
wrap3(X) :- nat(X), X > 2.

nat(0).
nat(N) :- nat(N0), N is N0+1.

raise(X) :- q(X), throw(oops).

loop :- ok(1), loop.

ok(1).

mk(no).

ite(X, Y) :- ( ok(X) -> Y = yes ; mk(Y) ).

nrev([], []).
nrev([H|T], R) :- nrev(T, R0), app(R0, [H], R).

app([], L, L).
app([H|T], L, [H|R]) :- app(T, L, R).

perm([], []).
perm(L, [H|T]) :- sel(H, L, R), perm(R, T).

sel(X, [X|T], T).
sel(X, [H|T], [H|R]) :- sel(X, T, R).

gc(0, []).
gc(N, [f(N)|T]) :- N > 0, garbage_collect, N1 is N-1, gc(N1, T).

fib(0, 0).
fib(1, 1).
fib(N, F) :-
    N > 1, A is N-1, B is N-2, fib(A, FA), fib(B, FB), F is FA+FB.

count_down(0) :- !.
count_down(N) :- N1 is N-1, count_down(N1).

last_of([X], X) :- !.
last_of([_|T], X) :- last_of(T, X).

generate :- num(100000, X), test(X).

num(Max, X) :- between(1, Max, X).

test(X) :- X < 0.

deep_read(0, In, X) :- read(In, X).
deep_read(N, In, X) :- N > 0, N1 is N-1, deep_read(N1, In, X).

bisort([], []).
bisort([H|T], S) :- bisort(T, S0), insert(H, S0, S).

insert(X, [], [X]).
insert(X, [H|T], [X,H|T]) :- X =< H.
insert(X, [H|T], [H|R]) :- X > H, T = [_|_], insert(X, T, R). % bug: T = []

:- else.

test_prolog_proof_search.

:- endif.
