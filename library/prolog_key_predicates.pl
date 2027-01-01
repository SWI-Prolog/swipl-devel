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

:- module(prolog_key_predicates,
          [ key_predicates/2            % :Goal, -PIs
          ]).
:- autoload(library(apply), [foldl/4, include/3, exclude/3]).
:- autoload(library(assoc), [get_assoc/3, list_to_assoc/2]).
:- autoload(library(lists), [member/2, append/2]).
:- autoload(library(ordsets),
            [ ord_memberchk/2, ord_subtract/3, ord_union/3, ord_intersection/3
            ]).
:- autoload(library(prolog_call_cycles), [call_graph/2, ugraph_sccs/2]).
:- autoload(library(ugraph_dominators), [ugraph_dominators/3]).
:- autoload(library(ugraphs), [vertices_edges_to_ugraph/3]).

:- meta_predicate
    key_predicates(0, -).

/** <module> Find the predicates that explain a program

Most predicates of a program are auxiliary: they only exist to implement
another predicate.  This library finds the others, using the static call graph
of a goal.  It is used to show a small part of a large proof.
*/

%!  key_predicates(:Goal, -PIs:list) is det.
%
%   PIs is an ordered set of predicate indicators Module:Name/Arity for the
%   predicates that can be reached from Goal and are not auxiliary.  This
%   only considers predicates in user modules.  The _entries_ are the
%   predicates that are
%
%     - called by Goal
%     - exported or called from another file of the same module
%     - called through negation, i.e., \+/1, not/1, tnot/1 or not_exists/1.
%
%   PIs are the entries and the predicates that are not dominated by another
%   predicate if we start from the entries (see ugraph_dominators/3), with
%   these changes:
%
%     - A loop, i.e., predicates that call each other without negation, is
%       represented by its entries and tabled predicates.  If there are
%       none, by the predicates that are called from outside the loop.
%     - Predicates that only have facts are not included: the answer tells
%       it all.
%
%   Calls that are not known to the static call graph are ignored.

key_predicates(Goal, PIs) :-
    call_graph(Graph, [goal(Goal)]),
    include(user_predicate, Graph.vertices, Vertices),
    calls(Graph, Vertices, Negated, Calls, Positive),
    include(is_entry(Calls), Vertices, Entries0),
    append([Graph.roots, Negated, Entries0], Entries1),
    sort(Entries1, Entries2),
    ord_intersection(Entries2, Vertices, Entries),
    vertices_edges_to_ugraph(Vertices, Calls, UGraph),
    ugraph_dominators(UGraph, Entries, IDom),
    include(not_dominated(IDom), Vertices, PIs0),
    vertices_edges_to_ugraph(Vertices, Positive, PositiveUGraph),
    ugraph_sccs(PositiveUGraph, Components),
    include(is_loop, Components, Loops),
    foldl(represent_loop(Entries, Calls), Loops, PIs0, PIs1),
    exclude(only_facts, PIs1, PIs).

user_predicate(M:_) :-
    module_property(M, class(Class)),
    \+ memberchk(Class, [system,library]).

%   Negated is a list of predicates that are called through negation.  Calls
%   and Positive are ordered sets From-To, where the latter does not include
%   calls through negation.

calls(Graph, Vertices, Negated, Calls, Positive) :-
    findall(call(From-To, Clause),
            ( member(Edge, Graph.edges),
              #{from:From, to:To, clause:Clause} :< Edge,
              From \== To,
              ord_memberchk(From, Vertices),
              ord_memberchk(To, Vertices)
            ), All0),
    sort(All0, All),
    findall(Call, member(call(Call,_), All), Calls0),
    sort(Calls0, Calls),
    findall(Clause, member(call(_,Clause), All), Clauses0),
    sort(Clauses0, Clauses),
    findall(Clause-PIs,
            ( member(Clause, Clauses),
              findall(PI, negated_call(Clause, PI), PIs)
            ), NegatedPairs),
    list_to_assoc(NegatedPairs, NegatedCalls),
    findall(PI, (member(_-PIs, NegatedPairs), member(PI, PIs)), Negated),
    findall(From-To,
            ( member(call(From-To, Clause), All),
              get_assoc(Clause, NegatedCalls, PIs),
              \+ memberchk(To, PIs)
            ), Positive0),
    sort(Positive0, Positive).

%   PI is called through negation in Clause.

negated_call(Clause, PI) :-
    blob(Clause, clause),
    clause(Head, Body, Clause),
    strip_module(Head, M, _),
    called(Body, M, false, true, PI).

%   called(+Body, +Module, +Negated0, +Negated, -PI) is nondet.

called(Goal, _, _, _, _), var(Goal) => fail.
called(M:Goal, _, N0, N, PI), atom(M) =>
    called(Goal, M, N0, N, PI).
called(Goal, M, N0, N, PI), is_negation(Goal) =>
    arg(1, Goal, Arg),
    negate(N0, N1),
    called(Arg, M, N1, N, PI).
called(Goal, M, N0, N, PI), callable(Goal), atom(M) =>
    (   N0 == N,
        goal_pi(M:Goal, PI)
    ;   compound(Goal),
        predicate_property(M:Goal, meta_predicate(Spec)),
        arg(I, Spec, 0),
        arg(I, Goal, Arg),
        called(Arg, M, N0, N, PI)
    ).
called(_, _, _, _, _) => fail.

is_negation(\+(_)).
is_negation(not(_)).
is_negation(tnot(_)).
is_negation(not_exists(_)).

negate(true, false).
negate(false, true).

goal_pi(M:Goal, IM:Name/Arity) :-
    (   predicate_property(M:Goal, imported_from(IM0))
    ->  IM = IM0
    ;   IM = M
    ),
    functor(Goal, Name, Arity).

is_entry(_, PI) :-
    pi_property(PI, exported),
    !.
is_entry(Calls, PI) :-
    PI = M:_,
    pi_property(PI, file(File)),
    member((M:Caller)-PI, Calls),
    pi_property(M:Caller, file(File2)),
    File2 \== File,
    !.

pi_property(M:Name/Arity, Property) :-
    functor(Head, Name, Arity),
    predicate_property(M:Head, Property),
    !.

not_dominated(IDom, PI) :-
    get_assoc(PI, IDom, '$root').

is_loop([_,_|_]).

represent_loop(Entries, Calls, Loop0, PIs0, PIs) :-
    sort(Loop0, Loop),
    findall(PI,
            ( member(PI, Loop),
              (   ord_memberchk(PI, Entries)
              ->  true
              ;   pi_property(PI, tabled)
              )
            ), Main0),
    (   Main0 \== []
    ->  Main = Main0
    ;   include(called_from_outside(Calls, Loop, PIs0), Loop, Main)
    ),
    ord_subtract(PIs0, Loop, PIs1),
    ord_union(PIs1, Main, PIs).

called_from_outside(Calls, Loop, PIs, PI) :-
    ord_memberchk(PI, PIs),
    member(From-PI, Calls),
    \+ ord_memberchk(From, Loop),
    !.

only_facts(PI) :-
    (   pi_property(PI, number_of_rules(0))
    ->  true
    ;   \+ pi_property(PI, number_of_clauses(_))
    ).
