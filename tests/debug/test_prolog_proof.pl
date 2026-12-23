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


:- module(test_prolog_proof, [test_prolog_proof/0]).
:- use_module(library(plunit)).
:- use_module(library(prolog_proof)).
:- use_module(library(debug), [assertion/1]).
:- autoload(library(apply), [maplist/3]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(lists), [numlist/3, member/2, memberchk/2, append/3]).
:- autoload(library(ordsets), [ord_union/3]).
:- autoload(library(wfs), [call_delays/2]).

/** <module> Test recording proof trees

The trees of pure programs are compared to the ones created by a meta
interpreter.
*/

test_prolog_proof :-
    run_tests([ prolog_proof,
                proof_budget,
                proof_hazard,
                proof_table,
                proof_combined,
                proof_undefined
              ]).

:- if(current_predicate(system:'$proof_start'/1)).

:- begin_tests(prolog_proof).

test(nrev, Tree == Expected) :-
    G = nrev([1,2,3,4], _),
    tree(G, Tree),
    solve(G, Expected).
test(backtrack, Trees == Expected) :-
    findall(T, tree(p(_), T), Trees),
    findall(T, solve(p(_), T), Expected).
test(permutation, Trees == Expected) :-
    findall(T, tree(perm([a,b,c], _), T), Trees),
    findall(T, solve(perm([a,b,c], _), T), Expected).
test(gc, Tree == Expected) :-           % GC in the recorded goal
    G = gc(20, _),
    once(tree(G, Tree)),
    once(solve(G, Expected)).
test(large, Count-Calls == 5151-5151) :- % GC and stack shifts by the recorder
    numlist(1, 100, L),
    record_proof(nrev(L, _), Proof),
    proof_property(Proof, calls(Calls)),
    count(Proof, Count0),
    Count is Count0-1.
test(lco, Depth == 20001) :-            % needs no frames
    record_proof(count_down(20000), Proof),
    deepest(Proof, Depth).
test(maplist, Tree == [maplist(succ_or_same,[1,2],[2,3])-
                       [ succ_or_same(1,2)-[],
                         succ_or_same(2,3)-[]
                       ]]) :-
    tree(maplist(succ_or_same, [1,2], _), Tree).
test(condition, T1-T2 == [ite(1,yes)-[ok(1)-[]]]-[ite(2,no)-[mk(no)-[]]]) :-
    tree(ite(1, _), T1),
    tree(ite(2, _), T2).
test(catch, Tree == [catch(raise(2),oops,ok(1))-[ok(1)-[]]]) :-
    tree(catch(raise(_), _, ok(1)), Tree0),
    Tree0 = [catch(raise(_),E,R)-C],
    Tree = [catch(raise(2),E,R)-C].
test(findall, Tree =@= [findall(x, edge(_,_), [x,x])-[]]) :-
    tree(findall(x, edge(_,_), _), Tree).
test(wakeup, Goal == test_prolog_proof:pos(1)) :-
    record_proof((freeze(X, test_prolog_proof:pos(X)), q(X)), Proof),
    !,
    proof_children(Proof, [_,Q]),
    proof_children(Q, [W]),
    proof_children(W, [Pos]),
    proof_goal(Pos, Goal).
test(tabled, Tree == [path(a,c)-[]]) :-
    abolish_all_tables,
    tree(path(a,c), Tree).
test(clause, Heads == [p(2), q(2), r(2)]) :-
    record_proof(p(_), Proof),
    !,
    proof_children(Proof, [P]),
    proof_children(P, [Q,R]),
    maplist(node_head, [P,Q,R], Heads).
test(call_pc) :-                        % normal and last call
    record_proof(p(_), Proof),
    !,
    proof_children(Proof, [P]),
    proof_clause(P, Clause),
    proof_children(P, [Q,R]),
    proof_call_pc(Q, Clause, PC1),
    proof_call_pc(R, Clause, PC2),
    assertion(PC1 < PC2),
    assertion(called_at(Clause, PC1, q/1)),
    assertion(called_at(Clause, PC2, r/1)).
test(det, true) :-
    record_proof(ok(1), _).
test(fail, fail) :-
    record_proof(ok(2), _).
test(stopped) :-                        % no longer recording
    \+ record_proof(ok(2), _),
    catch(record_proof(raise(1), _), oops, true),
    once(record_proof(p(_), _)),
    forall(record_proof(p(_), _), true),
    record_proof(ok(1), _).
test(nested, error(permission_error(record, proof, proof))) :-
    record_proof(record_proof(ok(1), _), _).
test(erased, Clause == erased) :-       % clause is erased while in the tree
    retractall(dyn(_)),
    assertz((dyn(X) :- X = 1)),
    record_proof(dyn(_), Proof),
    retractall(dyn(_)),
    garbage_collect_clauses,
    garbage_collect_atoms,
    proof_children(Proof, [D]),
    proof_clause(D, Ref),
    (   clause(_, _, Ref)
    ->  Clause = Ref
    ;   Clause = erased
    ).

:- end_tests(prolog_proof).

:- begin_tests(proof_budget).

test(size, true) :-                     % close to the budget
    record_proof(fib(18, _), Proof, [max_nodes(1000)]),
    !,
    kept(Proof, Count),
    assertion(Count > 100),
    assertion(Count =< 1100).
test(expand, Tree == Expected) :-       % same tree after expanding
    G = nrev([1,2,3,4,5,6,7,8], _),
    tree(G, Expected),
    tree(G, Tree, [max_nodes(4)]).
test(expand_nondet, Trees == Expected) :-
    findall(T, tree(perm([a,b,c], _), T), Expected),
    findall(T, tree(perm([a,b,c], _), T, [max_nodes(3)]), Trees).
test(lco, true) :-                      % deep, but few nodes
    record_proof(count_down(20000), Proof, [max_nodes(100)]),
    kept(Proof, Count),
    assertion(Count =< 200).
test(cut) :-
    record_proof(fib(10, _), Proof, [max_nodes(10)]),
    !,
    proof_children(Proof, [Fib]),
    proof_children(Fib, [_,Sub|_]),
    assertion(proof_property(Sub, cut)),
    proof_children(Sub, [], [expand(false)]),
    proof_children(Sub, Children),
    assertion(length(Children, 4)).
test(wide, Len == 1000) :-              % budget is less than the children
    numlist(1, 1000, L),
    record_proof(maplist(succ_or_same, L, _), Proof, [max_nodes(100)]),
    proof_children(Proof, [Maplist]),
    proof_children(Maplist, Children),
    length(Children, Len).
test(gc, true) :-                       % prune while there are choice points
    record_proof(walk(200), Proof, [max_nodes(300)]),
    !,
    garbage_collect,
    kept(Proof, Count),
    assertion(Count =< 400).
test(bug, Bug == bfib(1,2)) :-          % find a bug in a large run
    record_proof(bfib(17, _), Proof, [max_nodes(500)]),
    !,
    proof_children(Proof, [Root]),
    diagnose(Root, Node),
    proof_goal(Node, _:Bug).

:- end_tests(proof_budget).

:- begin_tests(proof_hazard, [cleanup(cleanup_hazards)]).

test(database, E == [database]) :-
    hazards(assertz(dyn(1)), E).
test(failed, E == [global]) :-          % also if it failed
    hazards((nb_setval(test_prolog_proof, 1), fail ; true), E).
test(sink, E == []) :-
    hazards(format(atom(_), x, []), E).
test(output, E == [output]) :-
    hazards(with_output_to(string(_), write(x)), E).
test(stream, E == [external]) :-
    open_null_stream(S),
    call_cleanup(hazards(write(S, x), E), close(S)).
test(random, E == [random]) :-
    hazards(_ is random(10), E).
test(unstable, E == [unstable]) :-
    hazards(get_time(_), E).
test(cputime, E == [unstable]) :-
    hazards(_ is cputime, E).
test(message, E == [output]) :-
    hazards(print_message(silent, format(x, [])), E).
test(declared, E == [output]) :-        % declaration covers callees
    replay_hazard(test_prolog_proof:my_log/0, output),
    hazards(test_prolog_proof:my_log, E).
test(depth, E == [database]) :-         % below the depth limit
    record_proof(deep_effect(20), Proof, [max_nodes(4)]),
    !,
    proof_children(Proof, [Deep]),
    findall(Ef, proof_property(Deep, hazard(Ef)), E).
test(replay_database, true) :-          % replay does not change database
    clean_dyn,
    record_proof(deep_effect(20), Proof, [max_nodes(4)]),
    !,
    tree(Proof),
    aggregate_all(count, test_prolog_proof:dyn(_), Count),
    assertion(Count == 1).
test(replay_input, error(permission_error(replay([input]), goal, _))) :-
    setup_call_cleanup(
        open_string("a. b.", In),
        record_proof(deep_read(20, In, _), Proof, [max_nodes(4)]),
        close(In)),
    tree(Proof).
test(replay_different, error(permission_error(replay(different), goal, _))) :-
    clean_dyn,
    assertz(test_prolog_proof:dyn(1)),
    record_proof(deep_dyn(20, _), Proof, [max_nodes(4)]),
    !,
    clean_dyn,
    tree(Proof).

:- end_tests(proof_hazard).

:- begin_tests(proof_table, [cleanup(abolish_all_tables)]).

:- table tfib/2, tpath/2, tsp(_,_,min), tsum(_,sum), tself/1, tu/0, tv/0,
         tnq/1, tnr/1, tdd/2, tma/1, tmb/1, tlog/1.

tfib(0, 0).
tfib(1, 1).
tfib(N, F) :-
    N > 1,
    N1 is N-1,
    N2 is N-2,
    tfib(N1, F1),
    tfib(N2, F2),
    F is F1+F2.

te(1, 2, 5).
te(2, 2, 1).
te(1, 3, 1).
te(3, 2, 1).

tpath(X, Y) :- tpath(X, Z), te(Z, Y, _).
tpath(X, Y) :- te(X, Y, _).

tsp(X, Y, C) :- tsp(X, Z, C0), te(Z, Y, W), C is C0+W.
tsp(X, Y, C) :- te(X, Y, C).

tsum(X, C) :- te(X, _, C).

tself(X) :- tself(X).
tself(1).

tdd(X, Y) :- tdd(X, Z), tdd(Z, Y).
tdd(X, Y) :- tde(X, Y).

tde(1, 2).
tde(2, 3).
tde(3, 1).

tma(X) :- tmb(X).
tma(1).
tmb(X) :- tma(X).

:- dynamic tlogged/1.

tlog(X) :-
    thread_self(Me),
    (   Me == main
    ->  assertz(tlogged(main))
    ;   assertz(tlogged(other))
    ),
    X = 1.

tu :- tnot(tv).
tv :- tnot(tu).

tnp(1).
tnq(2).
tnr(X) :- tnp(X), tnot(tnq(X)).

%   Goals are the user goals used to prove Answer of the table for Variant

table_goals(Variant, Answer, Goals) :-
    forall(Variant, true),
    current_table(Variant, Table),
    table_proof(Table, Answer, Proof),
    assertion(proof_clause(Proof, _)),
    proof_children(Proof, Children),
    findall(G, ( member(C, Children),
                 proof_goal(C, _:G),
                 (   G = tnot(_)
                 ->  true
                 ;   \+ predicate_property(G, built_in)
                 )
               ), Goals).

%   Used is a list holding, for each tabled goal in the full proof of
%   Answer, the tabled goals it uses.  Fails if the proof is circular.

linked_proof(Variant, Answer, Goals, Used) :-
    abolish_all_tables,
    forall(Variant, true),
    current_table(Variant, Table),
    proof_tables(Tables),
    Options = [tables(Tables)],
    once(table_proof(Table, _:Answer, Proof, Options)),
    user_goals(Proof, Goals),
    findall(Us, used(Proof, [], Options, Us), Used0),
    sort(0, @=<, Used0, Used).

used(Proof, Path, Options, Used) :-
    proof_goal(Proof, Goal),
    \+ memberchk(Goal, Path),
    proof_open(Proof, Open, Options),
    proof_children(Open, Children),
    findall(C, (member(C, Children), proof_property(C, tabled)), Tabled),
    (   findall(G, (member(C, Tabled), proof_goal(C, _:G)), Used)
    ;   member(C, Tabled),
        (   used(C, [Goal|Path], Options, Used)
        *-> true
        ;   Used = circular
        )
    ).

user_goals(Proof, Goals) :-
    proof_children(Proof, Children),
    findall(G, ( member(C, Children),
                 proof_goal(C, _:G),
                 \+ predicate_property(G, built_in)
               ), Goals).

test(memo, Goals == [tfib(4,3),tfib(3,2)]) :-
    table_goals(tfib(5,_), _, Goals).
test(self, Goals == []) :-
    table_goals(tself(_), _, Goals).
test(left, all(Y-Goals == [ 2-[tpath(1,3),te(3,2,1)],
                            3-[te(1,3,1)] ])) :-
    table_goals(tpath(1,_), _:tpath(_,Y), Goals).
test(answer, Goals == [te(1,3,1)]) :-
    table_goals(tpath(1,_), _:tpath(1,3), Goals).
test(no_answer, fail) :-
    table_goals(tpath(1,_), _:tpath(1,9), _).
test(min, C-Goals == 2-[tsp(1,3,1),te(3,2,1)]) :-
    table_goals(tsp(1,2,_), _:tsp(_,_,C), Goals).
test(tnot, Goals == [tnp(1),tnot(tnq(1))]) :-
    table_goals(tnr(_), _, Goals).
test(undefined, Goals == [tnot(tv)]) :-
    table_goals(tu, _, Goals).
test(no_new_tables, Count == Count0) :-
    forall(tpath(1,_), true),
    aggregate_all(count, current_table(_:_, _), Count0),
    current_table(tpath(1,_), Table),
    forall(table_proof(Table, _, _), true),
    aggregate_all(count, current_table(_:_, _), Count).

test(bound_answer, Count == Count0) :-  % must not call tpath(1,2)
    abolish_all_tables,
    forall(tpath(1,_), true),
    aggregate_all(count, current_table(_:_, _), Count0),
    current_table(tpath(1,_), Table),
    once(table_proof(Table, _:tpath(1,2), _)),
    aggregate_all(count, current_table(_:_, _), Count).
test(open, Goals == [tpath(1,3),te(3,2,1)]) :-
    abolish_all_tables,
    once((tpath(1,X), X == 2)),         % table is for tpath(1,_)
    once(record_proof(tpath(1,_), Root)),
    proof_children(Root, [Leaf0]),
    proof_goal(Leaf0, M:_),
    proof_leaf(M:tpath(1,2), Leaf),
    proof_open(Leaf, Proof, []),
    proof_children(Proof, Children),
    findall(G, (member(C, Children), proof_goal(C, _:G)), Goals).
test(links, Goals-Used == [te(1,2,5)]-[[]]) :- % not the first proof otherwise
    linked_proof(tpath(1,_), tpath(1,2), Goals, Used).
test(links_double, Used == [ [], [], [], [tdd(1,2),tdd(2,1)],
                             [tdd(2,3),tdd(3,1)] ]) :-
    linked_proof(tdd(1,_), tdd(1,1), _, Used).
test(links_min, Goals == [tsp(1,3,1),te(3,2,1)]) :-
    linked_proof(tsp(1,_,_), tsp(1,2,2), Goals, _).
test(links_mutual, Used == [[],[tma(1)]]) :-
    linked_proof(tmb(_), tmb(1), _, Used).
test(links_private, Count == Count0) :- % does not affect our tables
    abolish_all_tables,
    forall(tpath(1,_), true),
    aggregate_all(count, current_table(_:_, _), Count0),
    current_table(tpath(1,_), Table),
    proof_tables(Tables),
    once(table_proof(Table, _:tpath(1,2), _, [tables(Tables)])),
    aggregate_all(count, current_table(_:_, _), Count).
test(links_database, Count == 0) :-     % evaluation does not change facts
    abolish_all_tables,
    retractall(tlogged(_)),
    linked_proof(tlog(_), tlog(1), _, _),
    retractall(tlogged(main)),
    aggregate_all(count, tlogged(_), Count).
test(open_no_table, error(permission_error(explain(no_table), goal, _))) :-
    once(record_proof(tpath(1,_), Root)),
    proof_children(Root, [Leaf]),
    abolish_all_tables,
    proof_open(Leaf, _, []).

:- end_tests(proof_table).

:- begin_tests(proof_combined, [cleanup(abolish_all_tables)]).

:- table msum(_,sum), mtot(_,sum), mset(_,lattice(union/3)), mmin(_,min),
         mtwo(_,min,max), mrec(_,_,sum), mflt(_,sum).

me(a, 1).
me(a, 5).
me(b, 2).

msum(X, C) :- me(X, C).

mtot(x, C) :- member(X, [a,b]), msum(X, C).

mflt(x, C) :- member(C, [0.1,0.2,0.3,0.7]).

%   Each set holds the nodes one can reach, using a cycle

mv(1, 2).
mv(2, 3).
mv(3, 1).

mset(X, S) :- mv(X, Y), mset(Y, S).
mset(X, [X]) :- mv(X, _).

union(S1, S2, S) :- ord_union(S1, S2, S).

mmin(X, C) :- me(X, C).

mtwo(X, C, C) :- me(X, C).

mrec(X, Y, 1) :- mv(X, Y).
mrec(X, Y, N) :- mv(X, Z), mrec(Z, Y, N), N < 5.

%   Goals are the goals of the results that are combined

results(Variant, Answer, Goals) :-
    moded_proof(Variant, Answer, Proof),
    assertion(proof_property(Proof, combined)),
    assertion(\+ proof_clause(Proof, _)),
    proof_children(Proof, Children),
    findall(G, ( member(C, Children),
                 assertion(proof_property(C, contribution)),
                 assertion(proof_clause(C, _)),
                 proof_goal(C, _:G)
               ), Goals).

moded_proof(Variant, Answer, Proof) :-
    abolish_all_tables,
    forall(Variant, true),
    current_table(Variant, Table),
    proof_tables(Tables),
    once(table_proof(Table, _:Answer, Proof, [tables(Tables)])).

test(sum, Goals == [msum(a,1),msum(a,5)]) :-
    results(msum(_,_), msum(a,6), Goals).
test(single, Goal == msum(b,2)) :-      % nothing to combine
    moded_proof(msum(_,_), msum(b,_), Proof),
    assertion(\+ proof_property(Proof, combined)),
    assertion(proof_clause(Proof, _)),
    proof_goal(Proof, _:Goal).
test(nested, Goals == [mtot(x,6),mtot(x,2)]) :-
    results(mtot(_,_), mtot(x,8), Goals).
test(float, Count == 4) :-
    results(mflt(_,_), _, Goals),
    length(Goals, Count).
test(origin, all(Results == [ [mset(1,[1]),mset(1,[1,2,3])],
                              [mset(2,[2]),mset(2,[1,2,3])],
                              [mset(3,[3]),mset(3,[1,2,3])]
                            ])) :-      % shows where each member is from
    member(X, [1,2,3]),
    results(mset(X,_), mset(X,_), Results).
test(select, Goal == mmin(a,1)) :-
    moded_proof(mmin(_,_), mmin(a,_), Proof),
    assertion(\+ proof_property(Proof, combined)),
    proof_goal(Proof, _:Goal).
test(two_modes, Goals == [mtwo(a,1,1),mtwo(a,5,5)]) :-
    results(mtwo(_,_,_), mtwo(a,1,5), Goals).
test(open, Goals == [msum(a,1),msum(a,5)]) :-
    abolish_all_tables,
    once(record_proof(msum(a,_), Root)),
    proof_children(Root, [Leaf]),
    proof_open(Leaf, Proof, []),
    proof_children(Proof, Children),
    maplist(proof_goal, Children, Goals0),
    findall(G, member(_:G, Goals0), Goals).
test(replaced, error(permission_error(replay(different), goal, _))) :-
    moded_proof(mrec(1,_,_), mrec(1,1,_), _).

:- end_tests(proof_combined).

:- begin_tests(proof_undefined, [cleanup(abolish_all_tables)]).

:- table loop_a/0, loop_b/0, loop_c/0, loop_d/0, un/1, ut/1, us/1.

loop_a :- loop_b.                       % loop_a and loop_b support each other
loop_a :- tnot(loop_c).
loop_b :- loop_a.
loop_b :- tnot(loop_d).
loop_c :- tnot(loop_a).
loop_d :- tnot(loop_b).

un(X) :- um(X, Y), tnot(un(Y)).
um(1, 1).
um(2, 3).

ut(X) :- member(X, [1,2,3]).
us(X) :- un(X).
us(3).

plain(X) :- um(X, _), helper(X).
helper(X) :- us(X).

:- table ur/1 as max_answers(1).

ur(X) :- member(X, [1,2,3]).

undefined_goals(Proof, Goals) :-
    findall(G, ( sub_proof(Proof, Sub),
                 proof_property(Sub, undefined),
                 proof_goal(Sub, _:G)
               ), Goals).

sub_proof(Proof, Proof).
sub_proof(Proof, Sub) :-
    proof_children(Proof, Children),
    member(Child, Children),
    sub_proof(Child, Sub).

%   Open Goal and follow the first undefined goal.  Path are the goals.

follow(Goal, Path) :-
    abolish_all_tables,
    ignore(call_delays(Goal, _)),
    strip_module(Goal, M, Plain),
    proof_leaf(M:Plain, Leaf),
    follow_leaf(Leaf, [], Path).

follow_leaf(Leaf, Path0, Path) :-
    proof_goal(Leaf, _:Goal),
    (   memberchk(Goal, Path0)
    ->  Path = [again(Goal)|Path0]
    ;   proof_open(Leaf, Proof, []),
        proof_children(Proof, Children),
        (   member(Child, Children),
            proof_property(Child, tabled),
            proof_property(Child, undefined)
        ->  follow_leaf(Child, [Goal|Path0], Path)
        ;   Path = [Goal|Path0]
        )
    ).

test(recorded, Goals == [plain(1), helper(1), us(1)]) :-
    abolish_all_tables,
    call_delays(record_proof(plain(1), Root), _),
    proof_children(Root, [Proof]),
    undefined_goals(Proof, Goals).
test(root, true) :-
    abolish_all_tables,
    call_delays(record_proof((ut(1),us(1),ut(2)), Root), _),
    assertion(proof_property(Root, undefined)).
test(true, Goals == []) :-
    abolish_all_tables,
    record_proof((ut(1),us(3)), Root),
    undefined_goals(Root, Goals).
test(backtrack, Goals == []) :-         % us(1) is undone
    abolish_all_tables,
    record_proof((member(X, [1,3]), us(X), X > 1), Root),
    undefined_goals(Root, Goals).
test(delays, Delays == true) :-         % opening does not add delays
    abolish_all_tables,
    ignore(call_delays(us(_), _)),
    proof_leaf(plunit_proof_undefined:us(1), Leaf),
    call_delays(proof_open(Leaf, _, []), Delays).
test(answer, Goals == [us(1), un(1)]) :-
    abolish_all_tables,
    ignore(call_delays(us(_), _)),
    current_table(us(_), Table),
    once(table_proof(Table, _:us(1), Proof)),
    undefined_goals(Proof, Goals).
test(true_answer, Goals == []) :-
    abolish_all_tables,
    ignore(call_delays(us(_), _)),
    current_table(us(_), Table),
    once(table_proof(Table, _:us(3), Proof)),
    undefined_goals(Proof, Goals).
test(not_circular, Path-Path2 == [loop_a]-[loop_b]) :- % use the tnot/1 clause
    follow(loop_a, Path),
    follow(loop_b, Path2).
test(restraint, error(permission_error(explain(restraint), goal, _))) :-
    abolish_all_tables,
    forall(call_delays(ur(_), _), true),
    current_table(ur(_), Table),
    forall(table_proof(Table, _, _), true).

:- end_tests(proof_undefined).

                /*******************************
                *            HELPERS           *
                *******************************/

%   Both create a list of Goal-Children, ignoring calls to built-in
%   predicates.

:- meta_predicate tree(0, -), tree(0, -, +), hazards(0, -), run(0).

tree(G, Tree) :-
    tree(G, Tree, []).

tree(G, Tree, Options) :-
    record_proof(G, Proof, Options),
    proof_children(Proof, Children),
    trees(Children, Tree).

tree(Proof) :-
    proof_children(Proof, Children),
    trees(Children, _).

hazards(G, Hazards) :-
    record_proof(run(G), Proof),
    !,
    proof_children(Proof, [Node]),
    findall(E, proof_property(Node, hazard(E)), Hazards).

run(G) :- call(G).

%   Number of nodes without expanding

kept(Proof, Count) :-
    proof_children(Proof, Children, [expand(false)]),
    maplist(kept, Children, Counts),
    sum(Counts, 1, Count).

%   Top down search for bfib/2, using fib/2 as oracle

diagnose(Node, Bug) :-
    proof_children(Node, Children, [max_nodes(500)]),
    (   member(Child, Children),
        proof_goal(Child, _:bfib(N,F)),
        \+ fib(N, F)
    ->  diagnose(Child, Bug)
    ;   Bug = Node
    ).

clean_dyn :-
    retractall(dyn(_)).

cleanup_hazards :-
    clean_dyn,
    nb_delete(test_prolog_proof).

trees([], []).
trees([H|T], Trees) :-
    proof_property(H, trusted),
    proof_children(H, []),
    proof_goal(H, _:G),
    \+ keep(G),
    !,
    trees(T, Trees).
trees([H|T], [G-Sub|Trees]) :-
    proof_goal(H, _:G),
    proof_children(H, Children),
    trees(Children, Sub),
    trees(T, Trees).

keep(findall(_,_,_)).

solve(G, [G-Tree]) :-
    clause(G, Body),
    solve_body(Body, Tree).

solve_body((A,B), Tree) :-
    !,
    solve_body(A, TA),
    solve_body(B, TB),
    append(TA, TB, Tree).
solve_body(G, []) :-
    predicate_property(G, built_in),
    !,
    call(G).
solve_body(G, Tree) :-
    solve(G, Tree).

count(Proof, Count) :-
    proof_children(Proof, Children),
    maplist(count, Children, Counts),
    sum(Counts, 1, Count).

sum([], S, S).
sum([H|T], S0, S) :-
    S1 is S0+H,
    sum(T, S1, S).

deepest(Proof, Depth) :-
    proof_children(Proof, Children),
    (   append(_, [Last], Children)
    ->  deepest(Last, Depth)
    ;   proof_property(Proof, depth(Depth))
    ).

node_head(Node, Head) :-
    proof_goal(Node, M:Head),
    proof_clause(Node, Ref),
    clause(M:Head, _, Ref).

%   True when the instruction that ends at PC calls PI.

called_at(Clause, PC, PI) :-
    called_at(Clause, 0, PC, PI).

called_at(Clause, PC0, PC, PI) :-
    PC0 < PC,
    '$fetch_vm'(Clause, PC0, Next, Instruction),
    (   Next == PC
    ->  arg(_, Instruction, Called),
        strip_module(Called, _, PI),
        !
    ;   called_at(Clause, Next, PC, PI)
    ).

                /*******************************
                *           PROGRAMS           *
                *******************************/

:- dynamic
    nrev/2, app/3, p/1, q/1, r/1, perm/2, sel/3, gc/2, dyn/1.

nrev([], []).
nrev([H|T], R) :- nrev(T, R0), app(R0, [H], R).

app([], L, L).
app([H|T], L, [H|R]) :- app(T, L, R).

p(X) :- q(X), r(X).

q(1).
q(2).
q(3).

r(X) :- X > 1.

pos(X) :- X > 0.

perm([], []).
perm(L, [H|T]) :- sel(H, L, R), perm(R, T).

sel(X, [X|T], T).
sel(X, [H|T], [H|R]) :- sel(X, T, R).

gc(0, []).
gc(N, [f(N)|T]) :- N > 0, garbage_collect, N1 is N-1, gc(N1, T).

count_down(0) :- !.
count_down(N) :- N1 is N-1, count_down(N1).

succ_or_same(X, Y) :- Y is X+1.

ite(X, Y) :- ( ok(X) -> Y = yes ; mk(Y) ).

fib(0, 0).
fib(1, 1).
fib(N, F) :-
    N > 1, A is N-1, B is N-2, fib(A, FA), fib(B, FB), F is FA+FB.

bfib(0, 0).
bfib(1, 2).                             % bug
bfib(N, F) :-
    N > 1, A is N-1, B is N-2, bfib(A, FA), bfib(B, FB), F is FA+FB.

walk(0) :- !.
walk(N) :- member(_, [a,b]), nrev([a,b,c], _), N1 is N-1, walk(N1).

deep_effect(0) :- assertz(dyn(1)).
deep_effect(N) :- N > 0, N1 is N-1, deep_effect(N1).

deep_read(0, In, X) :- read(In, X).
deep_read(N, In, X) :- N > 0, N1 is N-1, deep_read(N1, In, X).

deep_dyn(0, X) :- dyn(X).
deep_dyn(N, X) :- N > 0, N1 is N-1, deep_dyn(N1, X).

my_log :-
    nb_setval(test_prolog_proof, 1),
    get_time(_).

ok(1).

mk(no).

raise(X) :- q(X), throw(oops).

edge(a, b).
edge(b, c).

:- table path/2.

path(X, Y) :- edge(X, Y).
path(X, Y) :- path(X, Z), edge(Z, Y).

:- else.

test_prolog_proof.

:- endif.
