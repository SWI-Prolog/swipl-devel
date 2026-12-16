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


:- module(prolog_table_reload,
          [ table_reload_snapshot/2,    % +File, -Snapshot
            table_reload_abolish/1      % +Snapshot
          ]).
:- autoload(library(lists), [member/2, append/3]).
:- autoload(library(apply), [maplist/2]).
:- autoload(library(ordsets), [ord_subtract/3]).
:- autoload(library(pairs), [pairs_keys/2, group_pairs_by_key/2]).
:- autoload(library(assoc),
            [empty_assoc/1, get_assoc/3, put_assoc/4, list_to_assoc/2]).

/** <module> Abolish tables affected by reloading a file

When a file is reloaded, tables  of   tabled  predicates  may hold answers
that depend on the old definition  of   the  predicates  in the file. This
library finds the tabled predicates with live   tables that may depend on
a predicate whose definition was changed by  the reload and abolishes the
tables of these predicates.

The system loads this library  on  demand   when  a  file  is reloaded
while there are tables.

The dependencies are found by walking  the   clauses  of the predicates
reachable from tabled predicates. This  analysis   is  conservative: a
tabled predicate that may call an unknown goal,  e.g., call(G) where G is
unbound, is considered affected.  Its limitations are:

  - Only the tables of the calling thread and shared tables are
    considered.
  - Predicates whose clauses are loaded from a .qlf file are not
    tracked.
*/

%!  table_reload_snapshot(+File, -Snapshot) is det.
%
%   Snapshot records the modification generation  of the predicates
%   defined in File before it is reloaded.

table_reload_snapshot(File, snapshot(File, Gens)) :-
    findall(PI-Gen, file_predicate_generation(File, PI, Gen), Pairs),
    sort(Pairs, Gens).

file_predicate_generation(File, M:Name/Arity, Gen) :-
    source_file(M:Head, File),
    \+ predicate_property(M:Head, imported_from(_)),
    functor(Head, Name, Arity),
    predicate_property(M:Head, last_modified_generation(Gen)).

%!  table_reload_abolish(+Snapshot) is det.
%
%   Abolish the tables of tabled predicates that  may depend on a
%   predicate of the file that was modified since Snapshot was taken.

table_reload_abolish(snapshot(File, Gens0)) :-
    table_reload_snapshot(File, snapshot(File, Gens1)),
    changed_predicates(Gens0, Gens1, Changed),
    (   Changed == []
    ->  true
    ;   findall(PI, live_tabled_predicate(PI), PIs0),
        sort(PIs0, Tabled),
        affected(Tabled, Changed, Affected),
        maplist(abolish_pi_tables, Affected),
        (   Affected == []
        ->  true
        ;   print_message(silent, table_reload(File, Affected))
        )
    ).

%!  changed_predicates(+Before, +After, -Changed) is det.
%
%   Changed is an ordered set of predicates  that  were added, removed or
%   modified.

changed_predicates(Before, After, Changed) :-
    ord_subtract(Before, After, Old),
    ord_subtract(After, Before, New),
    pairs_keys(Old, OldPIs),
    pairs_keys(New, NewPIs),
    append(OldPIs, NewPIs, PIs),
    sort(PIs, Changed).

live_tabled_predicate(M:Name/Arity) :-
    current_table(M:Variant, _),
    functor(Variant, Name0, Arity0),
    tabled_pi(M, Name0, Arity0, Name, Arity).

%   For moded tables, Variant is the term without the moded arguments.
%   Map it back to the predicate.

tabled_pi(M, Name, Arity, Name, Arity) :-
    functor(Head, Name, Arity),
    predicate_property(M:Head, tabled),
    !.
tabled_pi(M, VName, VArity, Name, Arity) :-
    functor(Variant, VName, VArity),
    M:'$table_mode'(Head, Variant, _),
    functor(Head, Name, Arity).

abolish_pi_tables(M:Name/Arity) :-
    functor(Head, Name, Arity),
    abolish_table_subgoals(M:Head).

%!  affected(+Tabled, +Changed, -Affected) is det.
%
%   Affected is the subset of Tabled  that   can  call  a predicate in
%   Changed or an unknown goal.  We first   build  the call graph of all
%   predicates reachable from Tabled and  then   walk  it backwards from
%   Changed and `unknown`.

affected(Tabled, Changed, Affected) :-
    empty_assoc(Seen),
    call_graph(Tabled, Seen, [], Edges),
    keysort(Edges, Sorted),
    group_pairs_by_key(Sorted, Grouped),
    list_to_assoc(Grouped, Callers),
    empty_assoc(Reached0),
    backward([unknown|Changed], Callers, Reached0, Reached),
    include_reached(Tabled, Reached, Affected).

%   call_graph(+Agenda, +Seen, +Edges0, -Edges)
%
%   Edges is a list Callee-Caller for all predicates reachable from
%   Agenda.

call_graph([], _, Edges, Edges).
call_graph([PI|T], Seen, Edges0, Edges) :-
    (   get_assoc(PI, Seen, _)
    ->  call_graph(T, Seen, Edges0, Edges)
    ;   put_assoc(PI, Seen, true, Seen1),
        findall(Callee, pi_callee(PI, Callee), Callees0),
        sort(Callees0, Callees),
        callee_edges(Callees, PI, Edges0, Edges1, Agenda, T),
        call_graph(Agenda, Seen1, Edges1, Edges)
    ).

%   callee_edges(+Callees, +Caller, +Edges0, -Edges, -Agenda, +Tail)
%
%   Add an edge Callee-Caller to Edges0 for  each callee and add the
%   callees to the agenda, which ends in Tail.

callee_edges([], _, Edges, Edges, Tail, Tail).
callee_edges([C|Cs], Caller, Edges0, [C-Caller|Edges], Agenda, Tail) :-
    (   C == unknown
    ->  Agenda = Agenda1
    ;   Agenda = [C|Agenda1]
    ),
    callee_edges(Cs, Caller, Edges0, Edges, Agenda1, Tail).

%   backward(+Agenda, +CallerAssoc, +Reached0, -Reached)
%
%   Reached holds all predicates from which a predicate in Agenda can
%   be reached.

backward([], _, Reached, Reached).
backward([PI|T], CallerAssoc, Reached0, Reached) :-
    (   get_assoc(PI, Reached0, _)
    ->  backward(T, CallerAssoc, Reached0, Reached)
    ;   put_assoc(PI, Reached0, true, Reached1),
        (   get_assoc(PI, CallerAssoc, Callers)
        ->  append(Callers, T, Agenda)
        ;   Agenda = T
        ),
        backward(Agenda, CallerAssoc, Reached1, Reached)
    ).

include_reached([], _, []).
include_reached([PI|T0], Reached, Affected) :-
    (   get_assoc(PI, Reached, _)
    ->  Affected = [PI|T]
    ;   Affected = T
    ),
    include_reached(T0, Reached, T).

%!  pi_callee(+PI, -Callee) is nondet.
%
%   Callee is a predicate indicator called by   a  clause of PI, or the
%   atom `unknown` if a clause calls a goal we cannot determine.

pi_callee(M:Name/Arity, Callee) :-
    functor(Head, Name, Arity),
    \+ predicate_property(M:Head, foreign),
    predicate_property(M:Head, number_of_rules(N)),
    N > 0,
    catch(clause(M:Head, Body), _, fail),
    body_callee(Body, M, Callee),
    Callee \== system.

body_callee(Var, _, unknown) :-
    var(Var),
    !.
body_callee(M:G, _, Callee) :-
    !,
    (   atom(M)
    ->  body_callee(G, M, Callee)
    ;   Callee = unknown
    ).
body_callee((A,B), M, Callee) :-
    !,
    (   body_callee(A, M, Callee)
    ;   body_callee(B, M, Callee)
    ).
body_callee((A;B), M, Callee) :-
    !,
    (   body_callee(A, M, Callee)
    ;   body_callee(B, M, Callee)
    ).
body_callee((A->B), M, Callee) :-
    !,
    (   body_callee(A, M, Callee)
    ;   body_callee(B, M, Callee)
    ).
body_callee((A*->B), M, Callee) :-
    !,
    (   body_callee(A, M, Callee)
    ;   body_callee(B, M, Callee)
    ).
body_callee(\+ A, M, Callee) :-
    !,
    body_callee(A, M, Callee).
body_callee(Goal, M, Callee) :-
    callable(Goal),
    !,
    (   goal_pi(Goal, M, PI)
    ->  (   Callee = PI
        ;   meta_callee(Goal, M, Callee)
        )
    ;   Callee = unknown
    ).
body_callee(_, _, unknown).

%   goal_pi(+Goal, +M, -PI) is semidet.
%
%   PI is the predicate called by Goal.  Fails for undefined
%   predicates.  System predicates are not tracked, but we must
%   still walk their meta arguments.

goal_pi(Goal, M, PI) :-
    (   predicate_property(M:Goal, imported_from(M2))
    ->  true
    ;   predicate_property(M:Goal, defined)
    ->  M2 = M
    ),
    functor(Goal, Name, Arity),
    (   module_property(M2, class(Class)),
        system_class(Class)
    ->  PI = system
    ;   PI = M2:Name/Arity
    ).

system_class(system).
system_class(library).

meta_callee(Goal, M, Callee) :-
    predicate_property(M:Goal, meta_predicate(Spec)),
    arg(I, Spec, S),
    meta_arg(S, Extra),
    arg(I, Goal, Arg),
    (   Extra == 0
    ->  body_callee(Arg, M, Callee)
    ;   strip_module(M:Arg, AM, Plain),
        (   callable(Plain)
        ->  extend_goal(Plain, Extra, Extended),
            body_callee(Extended, AM, Callee)
        ;   Callee = unknown
        )
    ).

meta_arg(I, I) :- integer(I), !.
meta_arg(^, 0).
meta_arg(//, 2).

extend_goal(Goal, Extra, Extended) :-
    Goal =.. List0,
    length(Ex, Extra),
    append(List0, Ex, List),
    Extended =.. List.

:- multifile prolog:message//1.

prolog:message(table_reload(File, Affected)) -->
    [ 'Reloading ~w: abolished tables of ~p'-[File, Affected] ].
