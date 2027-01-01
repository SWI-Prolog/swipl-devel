/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2027, SWI-Prolog Solutions b.v.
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


:- module(test_prolog_table_dependencies,
          [ test_prolog_table_dependencies/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(prolog_table_dependencies)).
:- autoload(library(prolog_proof), [record_proof/2]).
:- autoload(library(error), [type_error/2]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(apply), [maplist/2]).
:- autoload(library(lists), [member/2, memberchk/2]).
:- autoload(library(solution_sequences), [distinct/2]).

/** <module> Test finding the dependencies between completed tables
*/

:- set_test_options([load(always)]).

test_prolog_table_dependencies :-
    run_tests([ table_dependencies
              ]).

:- dynamic([edge/2, move/2, off/1], [incremental(true)]).
:- table (path/2, win/1, top/1, both/1) as incremental.

edge(1,2).
edge(2,3).
edge(3,1).

move(1,2).
move(2,1).
move(2,3).
move(3,4).

path(X,Y) :- edge(X,Y).
path(X,Y) :- path(X,Z), edge(Z,Y).

win(X) :- move(X,Y), tnot(win(Y)).

top(X) :- path(1,X), \+ off(X), both(X).

both(X) :- win(X), path(X,_).
both(X) :- path(X,99), win(99).

%   Goals that are called in another way

:- dynamic([num/1, rule/1, cyc/1]).

num(1).
num(2).
rule(X) :- leaf(X).

:- table leaf/1, all/1, each/1, neg/1, neg2/1, agg/1, best(_,max), deep/1,
         via_rule/1, out/1, cyclic/1, constrained/1, raises/1.
:- table tdyn/1 as dynamic.

leaf(1).
leaf(2).

all(L) :- findall(X, leaf(X), L).
each(X) :- forall(num(Y), leaf(Y)), maplist(leaf, [1,2]), X = 1.
neg(X) :- num(X), tnot(leaf(3)).
neg2(X) :- num(X), not_exists(plain(X)).
agg(X) :- aggregate_all(max(Y), best(1,Y), X).
best(1,X) :- leaf(X).
deep(X) :- plain(X).
via_rule(X) :- rule(X).
cyclic(X) :- num(X), C = f(C), \+ cyc(C).
constrained(X) :- freeze(Y, true), leaf(Y), X = Y.
raises(1).
raises(X) :- leaf(X), flag(tdeps, N, N), N > 0, type_error(integer, a).
tdyn(X) :- leaf(X).
out(X) :- leaf(X), write(X), assertz(num(X)).

plain(X) :- plain2(X).
plain2(X) :- leaf(X), !.

%   graph(:Goal, -Names, -Edges) runs Goal and gives the names of the
%   predicates in the graph and the edges between them.

graph(Goal, Names, Edges) :-
    abolish_all_tables,
    forall(Goal, true),
    table_dependencies([Goal], graph(Nodes, Edges0), []),
    findall(Name,
            ( member(node(_,_:G,_), Nodes),
              functor(G, Name, _)
            ), Names0),
    sort(Names0, Names),
    edge_names(Edges0, Nodes, Edges).

edge_names(Edges0, Nodes, Edges) :-
    findall(From-To-Sign,
            ( member(edge(F,T,Sign), Edges0),
              node_name(F, Nodes, From),
              node_name(T, Nodes, To)
            ), Edges1),
    sort(Edges1, Edges).

%   Change the data in this module; the tests run in that of the unit.

del_move(X, Y) :-
    retract(move(X,Y)).
add_move(X, Y) :-
    assertz(move(X,Y)).

forget_leaf :-
    abolish_table_subgoals(leaf(_)).
count_num(Count) :-
    aggregate_all(count, num(_), Count).
reset_num :-
    retractall(num(_)),
    assertz(num(1)),
    assertz(num(2)).

node_name(Id, Nodes, Name) :-
    memberchk(node(Id,_:G,_), Nodes),
    functor(G, Name, _).

:- begin_tests(table_dependencies, [cleanup(abolish_all_tables)]).

%   As our graph, but found by incremental tabling

test(idg, Edges == IDG) :-
    graph(top(_), _, Edges0),
    findall(F-T, member(F-T-_, Edges0), Edges1),
    sort(Edges1, Edges),
    thread_self(Me),
    '$idg_predicate_edges'(Me, _, PEdges),
    findall(F-T, member(edge(_:F/_,_:T/_,_), PEdges), IDG0),
    sort(IDG0, IDG).
test(negative, Signs == [negative]) :-
    graph(top(_), _, Edges),
    findall(Sign, member(win-win-Sign, Edges), Signs).
test(goals, [First,Win] == [node(1,win(1),table(1,1)),
                            win(2)-table(1,1)]) :-
    abolish_all_tables,
    del_move(2,3),
    forall(win(1), true),
    table_dependencies([win(1)], graph([node(1,_:G,K)|Nodes], _), []),
    add_move(2,3),
    First = node(1,G,K),
    memberchk(node(_,_:win(2),K2), Nodes),
    Win = win(2)-K2.
test(findall, Edges == [leaf-all-positive]) :-
    graph(all(_), _, Edges).
test(forall, Edges == [leaf-each-positive, num-each-positive]) :-
    graph(each(_), _, Edges).
test(tnot, Edges == [leaf-neg-negative, num-neg-positive]) :-
    graph(neg(_), _, Edges).
test(not_exists, Edges == [leaf-neg2-negative, num-neg2-positive]) :-
    graph(neg2(_), _, Edges).
test(moded, Edges == [best-agg-positive, leaf-best-positive]) :-
    graph(agg(_), _, Edges).
test(plain, Names-Edges == [deep,leaf]-[leaf-deep-positive]) :-
    graph(deep(_), Names, Edges).
test(dynamic_rule, Edges == [leaf-via_rule-positive, rule-via_rule-positive]) :-
    graph(via_rule(_), _, Edges).
test(side_effects, [Out,Count] == ["",Count0]) :-
    abolish_all_tables,
    with_output_to(string(_), forall(out(_), true)),
    count_num(Count0),
    with_output_to(string(Out), table_dependencies([out(_)], _, [])),
    count_num(Count),
    reset_num.
test(max_tables, [Count,More,More2] == [1,true,false]) :-
    abolish_all_tables,
    forall(top(_), true),
    table_dependencies([top(_)], graph(_, Edges),
                       [max_tables(1), more(More)]),
    findall(To, distinct(To, member(edge(_,To,_), Edges)), Tos),
    length(Tos, Count),
    table_dependencies([top(_)], _, [more(More2)]).
test(max_edges, More-More2 == true-false) :-
    abolish_all_tables,
    forall(path(1,_), true),
    table_dependencies([path(1,_)], _, [max_edges(3), more(More)]),
    table_dependencies([path(1,_)], _, [max_edges(5), more(More2)]).
test(cyclic, Edges == [cyc-cyclic-positive, num-cyclic-positive]) :-
    graph(cyclic(_), _, Edges).
test(attvar, Edges == [leaf-constrained-positive]) :-
    graph(constrained(_), _, Edges).
test(exception, Edges == [leaf-raises-positive]) :-
    flag(tdeps, _, 0),
    abolish_all_tables,
    forall(raises(_), true),
    flag(tdeps, _, 1),
    table_dependencies([raises(_)], graph(Nodes, Edges0), []),
    edge_names(Edges0, Nodes, Edges).
test(tabled_dynamic, Edges == [leaf-tdyn-positive]) :-
    graph(tdyn(_), _, Edges).
test(incomplete, Edges == [leaf-deep-positive]) :-
    abolish_all_tables,                 % calls leaf/1, which has no table
    forall(deep(_), true),
    forget_leaf,
    table_dependencies([deep(_)], graph(Nodes, Edges0), []),
    edge_names(Edges0, Nodes, Edges).
test(not_recording, error(permission_error(record, proof, proof))) :-
    abolish_all_tables,
    forall(leaf(_), true),
    record_proof(table_dependencies([leaf(_)], _, []), _).
test(no_table, Nodes =@= [node(1,user:no_table(_),no_table)]) :-
    abolish_all_tables,
    user:table(no_table/1),
    table_dependencies([user:no_table(_)], graph(Nodes, []), []).
test(shared_node, Count == 1) :-        % several goals, same table
    abolish_all_tables,
    forall(leaf(_), true),
    table_dependencies([leaf(_), leaf(_)], graph(Nodes, []), []),
    length(Nodes, Count).

:- end_tests(table_dependencies).
