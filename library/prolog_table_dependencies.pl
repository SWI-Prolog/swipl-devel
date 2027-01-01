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


:- module(prolog_table_dependencies,
          [ table_dependencies/3        % :Goals, -Graph, +Options
          ]).
:- autoload(library(error), [must_be/2]).
:- autoload(library(option), [option/2, option/3]).
:- autoload(library(prolog_proof),
            [ negated_goal/2, table_answer/4, moded_goal/2, proof_root/3,
              replay/4
            ]).

:- meta_predicate
    table_dependencies(:, -, +).

/** <module> Dependencies between completed tables

Incremental tabling maintains the dependencies between tables.  This library
finds them for tables that are not incremental, after they have been
completed.  It runs the clauses of each table once more and collects the
tabled and dynamic goals that are called.  Tabled goals called by these
clauses use their tables, so this does not run the whole program again for
each table.
*/

%!  table_dependencies(:Goals, -Graph, +Options) is det.
%
%   Find the tables that were used, directly or not, for the tables of the
%   tabled goals in the list Goals.  Graph is a term graph(Nodes, Edges).
%   Nodes is a list node(Id, Goal, Kind), where Id is an integer and Goal is a
%   qualified goal, the variant of the table or call.  The first nodes are the
%   ones for Goals.  Kind is one of
%
%     - table(AnswerCount, UndefinedCount)
%       A completed table.  UndefinedCount is the number of answers that are
%       undefined according to the well-founded semantics.
%     - no_table
%       Tabled goal without a completed table.  We do not know what it
%       depends on.
%     - dynamic
%       Call to a dynamic predicate.
%
%   Edges is a list edge(From, To, Sign), where From and To are node
%   identifiers.  It means that the table To used From, i.e., the direction is
%   the same as for incremental tabling.  Sign is `negative` if From was
%   called by tnot/1 or not_exists/1 and `positive` otherwise.  Both edges may
%   exist.  Goals that are not tabled and not dynamic are not in the graph.
%   The goals called by these are considered to be called by the table.
%
%   Options:
%
%     - max_tables(+Count)
%       Do not find the dependencies of more than Count tables. Default is
%       10,000.
%     - max_edges(+Count)
%       Stop if there are more than Count edges.  Default is 1,000,000.
%     - more(-Boolean)
%       `true` if the graph is not complete due to one of the limits.
%
%   The clauses are run in snapshot/1, discarding output and without checking
%   replay_hazard/2.  The result describes the current program. This differs
%   from what was used to create the tables if dynamic predicates or global
%   variables have been changed.

table_dependencies(M:Goals, Graph, Options) :-
    must_be(list, Goals),
    option(max_tables(MaxTables), Options, 10 000),
    must_be(nonneg, MaxTables),
    option(max_edges(MaxEdges), Options, 1 000 000),
    must_be(between(1, 100 000 000), MaxEdges),
    setup_call_cleanup(
        trie_new(Index),
        dependencies(Goals, M, limit(MaxTables,MaxEdges), Index, Nodes, Edges,
                     More),
        trie_destroy(Index)),
    Graph = graph(Nodes, Edges),
    (   option(more(More0), Options)
    ->  More0 = More
    ;   true
    ).

dependencies(Goals, M, Limit, Index, Nodes, Edges, More) :-
    start_nodes(Goals, M, Index, 0, N, Nodes, Nodes1, Queue, Tail),
    open_tables(Queue, Tail, N, Limit, Index, Nodes1, Edges, More).

start_nodes([], _, _, N0, N, Nodes0, Nodes, Queue0, Queue) =>
    N = N0,
    Nodes = Nodes0,
    Queue = Queue0.
start_nodes([H|T], M, Index, N0, N, Nodes0, Nodes, Queue0, Queue) =>
    strip_module(M:H, M1, Plain),
    definition(M1:Plain, Goal),
    goal_node(Goal, Index, _, N0, N1, Nodes0, Nodes1, Queue0, Queue1),
    start_nodes(T, M, Index, N1, N, Nodes1, Nodes, Queue1, Queue).

%   open_tables(+Queue, ?Tail, +Count, +Limit, +Index, -Nodes, -Edges, -More)
%
%   Breadth first, so we have the tables nearest to the start if we stop at
%   the limits.  Queue is an open list of Id-Goal with tail Tail.

open_tables(Queue, Tail, _, _, _, Nodes, Edges, More), Queue == Tail =>
    Nodes = [],
    Edges = [],
    More = false.
open_tables(_, _, _, limit(0,_), _, Nodes, Edges, More) =>
    Nodes = [],
    Edges = [],
    More = true.
open_tables([Id-Goal|Queue], Tail, N0, limit(MaxTables,MaxEdges), Index,
            Nodes, Edges, More),
    table_calls(Goal, MaxEdges, Calls, Count) =>
    call_nodes(Calls, Id, Index, N0, N, Nodes, Nodes1, Edges, Edges1,
               Tail, Tail1),
    MaxTables1 is MaxTables-1,
    MaxEdges1 is MaxEdges-Count,
    open_tables(Queue, Tail1, N, limit(MaxTables1,MaxEdges1), Index,
                Nodes1, Edges1, More).
open_tables(_, _, _, _, _, Nodes, Edges, More) =>
    Nodes = [],
    Edges = [],
    More = true.

call_nodes([], _, _, N0, N, Nodes0, Nodes, Edges0, Edges, Queue0, Queue) =>
    N = N0,
    Nodes = Nodes0,
    Edges = Edges0,
    Queue = Queue0.
call_nodes([call(Goal,Sign)|T], To, Index, N0, N, Nodes0, Nodes, Edges0, Edges,
           Queue0, Queue) =>
    goal_node(Goal, Index, From, N0, N1, Nodes0, Nodes1, Queue0, Queue1),
    (   trie_insert(Index, edge(From,To,Sign), true)
    ->  Edges0 = [edge(From,To,Sign)|Edges1]
    ;   Edges1 = Edges0                 % calls that use the same table
    ),
    call_nodes(T, To, Index, N1, N, Nodes1, Nodes, Edges1, Edges,
               Queue1, Queue).

%   goal_node(+Goal, +Index, -Id, +N0, -N, -Nodes, ?NodesTail,
%             -Queue, ?QueueTail)
%
%   Id is the node for Goal.  Creates this node if it does not exist.

goal_node(Goal0, Index, Id, N0, N, Nodes0, Nodes, Queue0, Queue) :-
    (   goal_table(Goal0, Table, Goal)
    ->  true
    ;   Goal = Goal0
    ),
    (   trie_lookup(Index, goal(Goal), Id)
    ->  N = N0,
        Nodes = Nodes0,
        Queue = Queue0
    ;   N is N0+1,
        Id = N,
        trie_insert(Index, goal(Goal), Id),
        Nodes0 = [node(Id,Goal,Kind)|Nodes],
        (   nonvar(Table)
        ->  table_counts(Table, Answers, Undefined),
            Kind = table(Answers, Undefined),
            Queue0 = [Id-Goal|Queue]
        ;   tabled(Goal)
        ->  Kind = no_table,
            Queue = Queue0
        ;   Kind = (dynamic),
            Queue = Queue0
        )
    ).

%   goal_table(+Goal0, -Table, -Goal) is semidet.
%
%   Table is the completed table that is used for Goal0 and Goal is the goal of
%   this table.  This may be more general than Goal0.

goal_table(M:Goal0, Table, M:Goal) :-
    tabled(M:Goal0),
    M:'$table_mode'(Goal0, Variant0, _),
    (   variant_table(Variants),
        trie_lookup(Variants, M:Variant0, Table),
        complete(Table)
    ->  true
    ;   variant_table(Variants),        % e.g., subsumptive tabling
        copy_term(Variant0, General),
        trie_gen(Variants, M:General, Table),
        '$tbl_table_status'(Table, complete, M:Variant1, _),
        subsumes_term(Variant1, Variant0)
    ->  true
    ),
    '$tbl_table_status'(Table, _, M:Variant, _),
    M:'$table_mode'(Goal, Variant, _).

variant_table(Variants) :-
    '$tbl_local_variant_table'(Variants).
variant_table(Variants) :-
    '$tbl_global_variant_table'(Variants).

complete(Table) :-
    '$tbl_table_status'(Table, Status),
    Status == complete.

table_counts(Table, Answers, Undefined) :-
    State = count(0, 0),
    (   table_answer(Table, _, _, Condition),
        add_count(1, State),
        Condition \== true,
        add_count(2, State),
        fail
    ;   State = count(Answers, Undefined)
    ).

add_count(I, State) :-
    arg(I, State, N0),
    N is N0+1,
    nb_setarg(I, State, N).

%   table_calls(+Goal, +Max, -Calls, -Count) is semidet.
%
%   Calls is a list call(Goal, Sign) for the tabled and dynamic goals that are
%   called by the clauses for the table of Goal.  Each variant appears once.
%   Fails if there are more than Max.

table_calls(Goal, Max, Calls, Count) :-
    (   moded_goal(Goal, M:Plain)
    ->  true
    ;   copy_term(Goal, M:Plain)
    ),
    '$wrapped_implementation'(M:Plain, table, Implementation),
    setup_call_cleanup(
        trie_new(Seen),
        ( called([(M:Implementation)-positive], Seen, Max),
          findall(Called-Sign, trie_gen(Seen, call(Called,Sign)), Pairs)
        ),
        trie_destroy(Seen)),
    length(Pairs, Count),
    sort(Pairs, Sorted),
    pairs_calls(Sorted, Calls).

pairs_calls([], []).
pairs_calls([Goal-Sign|T0], [call(Goal,Sign)|T]) :-
    pairs_calls(T0, T).

%   called(+Agenda, +Seen, +Max) is semidet.
%
%   Add call(Goal, Sign) to the trie Seen for all goals called by the goals of
%   Agenda.  Both negated goals that are not tabled and dynamic predicates
%   that have rules are goals between two tables.  The rules run as part of
%   the goal that calls them.  A negated goal must be called again.

called([], _, _).
called([Goal-Sign|Agenda0], Seen, Max) :-
    collect_goals(Goal, Max, Goals),
    add_called(Goals, Sign, Seen, Agenda0, Agenda),
    trie_property(Seen, value_count(Count)),
    Count =< Max,
    called(Agenda, Seen, Max).

add_called([], _, _, Agenda, Agenda).
add_called([Goal0|T], Sign0, Seen, Agenda0, Agenda) :-
    (   negated_goal(Goal0, Goal1)
    ->  Sign = negative,
        definition(Goal1, Goal2)
    ;   Sign = Sign0,
        Goal2 = Goal0
    ),
    copy_term(Goal2, Goal, _),          % no constraints
    (   depends_on(Goal)
    ->  ignore(trie_insert(Seen, call(Goal,Sign), true)),
        Agenda1 = Agenda0
    ;   trie_insert(Seen, called(Goal), true)
    ->  Agenda1 = [Goal-Sign|Agenda0]
    ;   Agenda1 = Agenda0
    ),
    add_called(T, Sign0, Seen, Agenda1, Agenda).

%   collect_goals(:Goal, +Max, -Goals) is semidet.
%
%   Goals are the variants of tabled and dynamic goals that are called while
%   finding all answers of Goal, as well as tnot/1 and not_exists/1.  Goals
%   called by these are not included.  Fails if there are more than Max.

collect_goals(Goal, Max, Goals) :-
    setup_call_cleanup(
        trie_new(Trie),
        ( proof_root(Max, Trie, Root),
          replay(Goal, [], run(Root, Goal, Ex), []),
          \+ too_many(Ex),
          findall(Called, trie_gen(Trie, Called), Goals)
        ),
        trie_destroy(Trie)).

run(Root, Goal, Exception) :-
    catch(run(Root, Goal), Ex, true),
    (   var(Ex)
    ->  Exception = []
    ;   stop_exception(Ex)
    ->  throw(Ex)
    ;   Exception = Ex
    ).

run(Root, Goal) :-
    (   '$proof_start'(Root),           % stopped by backtracking
        call(Goal),
        fail
    ;   true
    ).

too_many(error(resource_error(max_nodes), _)).

stop_exception(unwind(_)).
stop_exception(time_limit_exceeded).
stop_exception(time_limit_exceeded(_)).
stop_exception(error(permission_error(record, proof, _), _)).

depends_on(Goal) :-
    tabled(Goal),
    !.
depends_on(Goal) :-
    '$get_predicate_attribute'(Goal, (dynamic), 1),
    \+ '$get_predicate_attribute'(Goal, system, 1).

tabled(Goal) :-
    '$get_predicate_attribute'(Goal, tabled, 1).

definition(M0:Goal, M:Goal) :-
    (   callable(Goal),
        predicate_property(M0:Goal, imported_from(M1))
    ->  M = M1
    ;   M = M0
    ).
