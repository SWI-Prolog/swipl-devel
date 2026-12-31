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


:- module(prolog_diagnose,
          [ dd_kind/2,                % +Node, -Kind
            dd_goal/2,                % +Node, -Goal
            dd_children/2,            % +Node, -Children
            dd_children/3,            % +Node, -Children, +Options
            dd_search/3,              % +Node, -Call, +Options
            dd_open_tabled/4,         % +Node, -Open, -Why, +Options
            dd_clause/2,              % +Node, -ClauseRef
            dd_clauses/4,             % +Node, +Children, -Clauses, +Options
            dd_location/2,            % +Node, -Location
            dd_call_site/3,           % +Node, -ClauseRef, -PC
            dd_call_location/2,       % +Node, -Location
            dd_call_locations/2,      % +Nodes, -Locations
            dd_property/2,            % +Node, ?Property
            dd_bindings/2,            % +Node, -Bindings
            dd_clause_bindings/4,     % +Node, +Children, +Clause, -Bindings
            dd_residual_program/2,    % +Node, -Clauses
            dd_start/2,               % +Root, -Node
            dd_hides_goals/1,         % +Node
            dd_is_leaf/1,             % +Node
            dd_normal_verdict/3,      % +Node, +Verdict0, -Verdict
            dd_must_search/2,         % +Node, +Verdict
            dd_may_search/1,          % +Node
            dd_next_question/6,       % +Node, +Children, :Judge, -Type, -Steps,
                                      % +Options
            dd_diagnose/4             % +Node, :Oracle, -Bug, +Options
          ]).

/** <module> Find the cause of wrong and missing answers

This library provides _declarative debugging_ (_algorithmic debugging_)
for goals that are recorded by library(prolog_proof) or
library(prolog_proof_search).  It is the basis for user interfaces, such as
library(prolog_ddebug), and for automatic diagnosis, where another program
or a specification decides whether a result is correct.

There are three kinds of nodes.  The question about a node depends on the
kind.

  - proof
    Node of a proof.  Is the goal, as it is instantiated by the proof,
    true?
  - answer
    Answer from a search.  Same question.
  - call
    Call from a search.  Are the answers correct and complete?

If a node is wrong while everything it depends on is correct, the node
itself is the cause.  Next to `correct` and `wrong`, a node can be judged
`inadmissible`:  the goal should not have been called this way, for example
because an argument has the wrong type.  Now the cause is in the caller,
or in one of the goals before it.

## Undefined goals {#diagnose-undefined}

Tabled goals and goals that depend on them can be _undefined_ according to
the well-founded semantics.  These nodes have the property `undefined`.
Truth is ordered: false, undefined, true.  A node can be wrong in two ways:

  - It is _more_ true than it should be: it is true or undefined and should
    be false, or it is true and should be undefined.  The cause is in its
    proof.
  - It is _less_ true than it should be: it is undefined and should be true.
    No clause is true, so the cause can be in any of them.  We need all calls
    made by the goal, see dd_search/3.

So, if a node of kind `proof` or `answer` is undefined, the verdict must
tell what it should be: `true` or `false` instead of `wrong`.  See
dd_normal_verdict/3.  For a call, the question includes whether the right
answers are undefined.

## Tables with modes {#diagnose-moded}

If a table has modes such as `min` or `sum`, there is one answer that is
selected or combined from all results of the clauses.

  - If the answer is _selected_, it can be wrong because its proof is wrong or
    because a better result is missing.  We first look at the proof.  If this
    is correct we continue with all calls made by the goal.
  - If the answer is _combined_, any result may be wrong or missing.  We
    continue with all calls made by the goal.  The children of the node are
    the results.  They have the property `contribution`.  As these are not
    answers of the table, they are judged separately.
*/

:- autoload(library(apply), [convlist/3, exclude/3, include/3, maplist/3]).
:- autoload(library(error), [domain_error/2, existence_error/2]).
:- autoload(library(lists),
            [ append/2, last/2, list_to_set/2, max_list/2, member/2, memberchk/2
            ]).
:- autoload(library(option), [option/3]).
:- autoload(library(pairs),
            [group_pairs_by_key/2, pairs_keys/2, pairs_keys_values/3]).
:- autoload(library(prolog_code), [comma_list/2, is_control_goal/1]).
:- autoload(library(prolog_clause), [clause_info/5]).
:- autoload(library(prolog_proof),
            [ proof_goal/2, proof_children/3, proof_open/3, proof_leaf/2,
              negated_goal/2, moded_goal/2,
              proof_clause/2,
              proof_call_pc/3, proof_property/2
            ]).
:- autoload(library(prolog_proof_search),
            [ search_goal/2, search_children/3, search_open/3,
              search_negated/3, proof_search/3, answer_undefined/1,
              answer_children/3,
              answer_call/2, answer_clause/2, search_call_pc/3,
              search_property/2, search_answers/2, search_started/2,
              search_status/2, search_is_leaf/1
            ]).
:- autoload(library(solution_sequences), [limit/2]).
:- autoload(library(prolog_stack), [clause_goal_lines/4]).
:- autoload(library(wfs), [delays_residual_program/2]).

:- meta_predicate
    dd_next_question(+, +, 2, -, -, +),
    dd_diagnose(+, 2, -, +),
    untrusted(2, +, -).

                /*******************************
                *             NODES            *
                *******************************/

%!  dd_kind(+Node, -Kind) is det.
%
%   Kind is one of `proof`, `answer` or `call`.

dd_kind(Node, Kind) :-
    compound(Node),
    compound_name_arity(Node, Name, _),
    kind(Name, Kind).

kind('$proof',  proof).
kind('$answer', answer).
kind('$search', call).

%!  dd_goal(+Node, -Goal) is det.
%
%   Goal is the qualified goal of Node.

dd_goal(Node, Goal) :-
    dd_kind(Node, Kind),
    dd_goal(Kind, Node, Goal).

dd_goal(proof, Node, Goal) :-
    !,
    proof_goal(Node, Goal).
dd_goal(_, Node, Goal) :-
    search_goal(Node, Goal).

%!  dd_children(+Node, -Children) is det.
%!  dd_children(+Node, -Children, +Options) is det.
%
%   Children are the nodes that Node depends on.  They have the same kind
%   as Node, except for the answers of tabled goals, which have proofs as
%   children.  Tabled goals are opened unless the option expand(false) is
%   given.  The only child of tnot(Goal) and not_exists(Goal) is a node of
%   kind `call` for Goal, unless expand(false) is given. It has no answers
%   if the negation is true.  Options and errors are the same as for proof_children/3.
%   Children is `[]` for tabled goals that cannot be opened.  See dd_open_tabled/4.

dd_children(Node, Children) :-
    dd_children(Node, Children, []).

dd_children(Node, Children, Options) :-
    option(expand(true), Options, true),
    dd_goal(Node, Goal),
    negated_goal(Goal, Negated),
    !,
    search_negated(Negated, Call, Options),
    Children = [Call].
dd_children(Node, Children, Options) :-
    (   option(expand(true), Options, true)
    ->  dd_open_tabled(Node, Open, _, Options)
    ;   Open = Node
    ),
    dd_kind(Open, Kind),
    dd_children(Kind, Open, Children, Options).

%!  dd_open_tabled(+Node, -Open, -Why, +Options) is det.
%
%   Open is the same as Node, but if Node is a tabled goal or an answer of a
%   tabled goal it has the clause and children.  In this case the kind of
%   Open is `proof`.  Why is `[]`, unless Node cannot be opened. In that case
%   Open is Node and Why is one of the terms below.   See proof_open/3.
%
%     - explain(Reason)
%       Reason is one of `no_table`, `incomplete`, `restraint` or
%       `circular`.
%     - replay(different)
%       The clauses do not give the answer.

dd_open_tabled(Node, Open, Why, Options) :-
    dd_property(Node, tabled),
    dd_kind(Node, Kind),
    dd_open_tabled(Kind, Node, Leaf),
    !,
    catch(proof_open(Leaf, Open0, Options),
          error(permission_error(Why0, _, _), _),
          true),
    (   var(Why0)
    ->  Open = Open0,
        Why = []
    ;   Open = Node,
        Why = Why0
    ).
dd_open_tabled(Node, Node, [], _).

dd_open_tabled(proof, Node, Node).
dd_open_tabled(answer, Node, Leaf) :-
    search_goal(Node, Goal),
    proof_leaf(Goal, Leaf).

dd_children(proof, Node, Children, Options) :-
    proof_children(Node, Children, Options).
dd_children(answer, Node, Children, Options) :-
    answer_children(Node, Children, Options).
dd_children(call, Node, Children, Options) :-
    (   option(expand(true), Options, true)
    ->  search_open(Node, Open, Options)
    ;   Open = Node
    ),
    search_children(Open, Children, Options).

%!  dd_search(+Node, -Call, +Options) is semidet.
%
%   Call is a node of kind `call` for the goal of Node.  For a proof this
%   runs the goal again.  For an answer it is the call that gave the answer.
%   Fails if Node is a call.

dd_search(Node, Call, Options) :-
    dd_kind(Node, Kind),
    dd_search(Kind, Node, Call, Options).

dd_search(proof, Node, Call, Options) :-
    proof_search(Node, Call, Options).
dd_search(answer, Node, Call, _) :-
    answer_call(Node, Call).

%!  dd_clause(+Node, -ClauseRef) is semidet.
%
%   ClauseRef is the clause used to prove Node.  Fails for calls, trusted
%   predicates and if the clause does not exist anymore.

dd_clause(Node, Clause) :-
    dd_kind(Node, Kind),
    dd_clause(Kind, Node, Clause),
    clause_property(Clause, predicate(_)),
    !.

dd_clause(proof, Node, Clause) :-
    proof_clause(Node, Clause).
dd_clause(answer, Node, Clause) :-
    answer_clause(Node, Clause).

%!  dd_clauses(+Node, +Children, -Clauses, +Options) is semidet.
%
%   Tells for each clause of the predicate called by Node, which must be of
%   kind `call`, what happened.  Children are the children of Node as
%   provided by dd_children/3.  Does not run goals.  Clauses is a list of
%   terms clause(ClauseRef,Status), where Status is one of
%
%     - no_match
%       The head does not unify with the goal.  This includes unifications
%       at the start of the body that are moved into the head.
%     - answers(Count)
%       The clause gave Count answers.
%     - undefined(Count)
%       The clause gave Count answers, which are all undefined.
%     - failed(PC)
%       The clause gave no answers.  The goal that returns to PC is the last
%       one that was called and it has no answers.  See dd_call_site/3.
%     - raised(PC)
%       As failed(PC), but the goal raised an exception.
%     - stopped(PC)
%       The clause gave no answers.  The goal that returns to PC is the last
%       one that was called and it has answers.  Thus, something that is not
%       recorded failed after it, such as a unification.
%     - match
%       The head unifies and the clause gave no answers.  There is no
%       recorded goal.  Either a goal that is not recorded failed or
%       the clause was not used because an earlier clause has a cut.
%
%   This uses the current clauses, so the result may be wrong for a dynamic
%   predicate that was changed.  The _last_ goal is the last one in the
%   clause.  Options:
%
%     - max_clauses(+Count)
%       If the predicate has more than Count clauses, do not include those
%       that have status `no_match` and stop after Count.  Default is 100.
%
%   Fails if there are no clauses we can access.

dd_clauses(Node, Children, Clauses, Options) :-
    dd_kind(Node, call),
    dd_goal(Node, Goal0),
    callable_goal(Goal0),
    predicate_property(Goal0, implementation_module(M)),
    \+ module_property(M, class(system)),
    strip_module(Goal0, _, Goal1),
    copy_term_nat(Goal1, Goal),
    predicate_property(M:Goal, number_of_clauses(Total)),
    Total > 0,
    option(max_clauses(Max), Options, 100),
    clause_answers(Node, Children, Answers),
    findall(Clause-(PC-Child),
            ( member(Child, Children),
              node_call(Child, Clause-PC)
            ), Calls),
    (   predicate_property(M:Goal, ssu)
    ->  Match = subsumes
    ;   Match = unify
    ),
    functor(Goal, Name, Arity),
    functor(General, Name, Arity),
    catch(findall(clause(Clause,Status),
                  limit(Max,
                        ( clause(M:General, _, Clause),
                          clause_status(Match, Goal, General, Clause,
                                        Answers, Calls, Status),
                          \+ ( Status == no_match, Total > Max )
                        )),
                  Clauses),
          error(permission_error(_,_,_), _), fail).

%   Answers is a list Clause-Truth, where Truth is `true` or `undefined`, for
%   the clauses that gave an answer.  The answers of a
%   tabled goal come from its table and have no clause.  In this case the
%   children are from running the clauses.

clause_answers(Node, Children, Clauses) :-
    (   dd_property(Node, tabled),
        Children = [Child|_],
        dd_kind(Child, call)
    ->  search_started(Child, Call)
    ;   Call = Node
    ),
    search_answers(Call, Answers),
    convlist(clause_answer, Answers, Clauses).

clause_answer(Answer, Clause-Truth) :-
    answer_clause(Answer, Clause),
    (   answer_undefined(Answer)
    ->  Truth = undefined
    ;   Truth = true
    ).

clause_status(_, _, _, Clause, Answers, _, Status),
    findall(Truth, member(Clause-Truth, Answers), Truths),
    Truths = [_|_] =>
    length(Truths, Count),
    (   memberchk(true, Truths)
    ->  Status = answers(Count)
    ;   Status = undefined(Count)
    ).
clause_status(_, _, _, Clause, _, Calls, Status),
    findall(PC-Child, member(Clause-(PC-Child), Calls), Called),
    Called = [_|_] =>
    pairs_keys(Called, PCs),
    max_list(PCs, Last),
    findall(Child, member(Last-Child, Called), LastCalls),
    (   member(Call, LastCalls),
        search_status(Call, raised)
    ->  Status = raised(Last)
    ;   member(Call, LastCalls),
        \+ dd_property(Call, answer_count(0))
    ->  Status = stopped(Last)
    ;   Status = failed(Last)
    ).
clause_status(unify, Goal, Head, _, _, _, Status), Goal \= Head =>
    Status = no_match.
clause_status(subsumes, Goal, Head, _, _, _, Status),
    \+ subsumes_term(Head, Goal) =>
    Status = no_match.
clause_status(_, _, _, _, _, _, Status) =>
    Status = match.

%!  dd_location(+Node, -Location) is semidet.
%
%   Location is a term File:Line for the clause used to prove Node. For a
%   call this is the location of the predicate, unless this is a system
%   predicate.

dd_location(Node, File:Line) :-
    dd_kind(Node, Kind),
    (   Kind == call
    ->  true
    ;   Kind == proof,
        dd_property(Node, combined)
    ),
    !,
    dd_goal(Node, Goal),
    callable_goal(Goal),
    predicate_property(Goal, implementation_module(M)),
    \+ module_property(M, class(system)),
    predicate_property(Goal, file(File)),
    predicate_property(Goal, line_count(Line)),
    !.
dd_location(Node, File:Line) :-
    dd_clause(Node, Clause),
    clause_property(Clause, file(File)),
    clause_property(Clause, line_count(Line)),
    !.

callable_goal(_:Goal) :-
    callable(Goal).

%!  dd_call_site(+Node, -ClauseRef, -PC) is semidet.
%
%   Node is called from ClauseRef and returns to PC.  Fails if there is no
%   such clause, e.g., for the first node.

dd_call_site(Node, Clause, PC) :-
    node_call(Node, Clause-PC).

%!  dd_call_location(+Node, -Location) is semidet.
%
%   Location is a term File:Line for the place from where Node is called.

dd_call_location(Node, Location) :-
    dd_call_locations([Node], [Location]),
    Location = _:_.

%!  dd_call_locations(+Nodes, -Locations) is det.
%
%   Locations has the location from where the node is called for each node
%   of Nodes.  This is `-` if there is no  such location.  As this reads
%   the source of each calling clause  once,  it   is  a  lot faster than
%   calling dd_call_location/2 for each node.

dd_call_locations(Nodes, Locations) :-
    maplist(node_call, Nodes, Calls),
    exclude(==(-), Calls, Pairs0),
    sort(Pairs0, Pairs),
    group_pairs_by_key(Pairs, Clauses),
    maplist(goal_locations, Clauses, Found0),
    append(Found0, Found),
    maplist(call_location(Found), Calls, Locations).

node_call(Node, Clause-PC) :-
    dd_kind(Node, Kind),
    call_pc(Kind, Node, Clause, PC),
    clause_property(Clause, predicate(PI)),
    PI \= prolog_search_goal:_,         % called by the recorder
    !.
node_call(_, -).

%   Found is a list call(Clause,PC,Location).

goal_locations(Clause-PCs, Found) :-
    catch(clause_goal_lines(Clause, PCs, File, Lines), error(_,_), fail),
    !,
    findall(call(Clause,PC,File:Line), member(PC-Line, Lines), Found).
goal_locations(_, []).

call_location(Found, Clause-PC, Location) :-
    memberchk(call(Clause,PC,Location0), Found),
    !,
    Location = Location0.
call_location(_, _, -).

call_pc(proof, Node, Clause, PC) :-
    proof_call_pc(Node, Clause, PC).
call_pc(call, Node, Clause, PC) :-
    search_call_pc(Node, Clause, PC).
call_pc(answer, Node, Clause, PC) :-
    answer_call(Node, Call),
    search_call_pc(Call, Clause, PC).

%!  dd_property(+Node, ?Property) is nondet.
%
%   Properties of proof_property/2 or search_property/2. For an answer,
%   these are the properties of its call and `undefined`.

dd_property(Node, Property) :-
    dd_kind(Node, Kind),
    dd_property(Kind, Node, Property).

dd_property(proof, Node, Property) :-
    proof_property(Node, Property).
dd_property(answer, Node, undefined) :-
    answer_undefined(Node).
dd_property(answer, Node, Property) :-
    answer_call(Node, Call),
    search_property(Call, Property).
dd_property(call, Node, Property) :-
    search_property(Node, Property).

%!  dd_residual_program(+Node, -Clauses) is semidet.
%
%   Clauses is the residual program that explains why Node, or one or more
%   of the answers of Node if this is a call, is undefined.  This is a list
%   of clauses for the tabled goals involved.  If Node is not a tabled goal
%   or its negation, the program starts with a clause for each undefined
%   answer.  See delays_residual_program/2.  Does not run goals, but uses
%   the current tables.  Fails if Node is not undefined.
%
%   @error existence_error(table, Goal) if the table for Goal was
%   abolished.

dd_residual_program(Node, Clauses) :-
    dd_goal(Node, M:Goal),
    (   is_delay(Node)
    ->  once(undefined_node(Node, _)),
        Delays = [Goal],
        Clauses1 = []
    ;   findall((Goal1:-Body)-Delays0,
                ( undefined_node(Node, Undefined),
                  dd_goal(Undefined, _:Goal1),
                  node_delays(Undefined, M, Delays0),
                  Delays0 \== [],
                  comma_list(Body, Delays0)
                ), Pairs),
        Pairs \== [],
        pairs_keys_values(Pairs, Clauses1, DelayLists),
        append(DelayLists, Delays)
    ),
    maplist(must_have_table(M), Delays),
    comma_list(Conj, Delays),
    delays_residual_program(M:Conj, M:Clauses2),
    append(Clauses1, Clauses2, Clauses3),
    list_to_set(Clauses3, Clauses).

undefined_node(Node, Undefined) :-
    dd_kind(Node, call),
    !,
    search_answers(Node, Answers),
    member(Undefined, Answers),
    answer_undefined(Undefined).
undefined_node(Node, Node) :-
    \+ \+ dd_property(Node, undefined).

%   Delays are the undefined tabled goals and their negation that were used
%   to prove Node.

node_delays(Node, M, Delays) :-
    dd_children(Node, Children, [expand(false)]),
    include(is_undefined_node, Children, Undefined),
    maplist(child_delays(M), Undefined, Delays0),
    append(Delays0, Delays1),
    list_to_set(Delays1, Delays).

child_delays(M, Node, Delays) :-
    is_delay(Node),
    !,
    dd_goal(Node, M1:Goal),
    (   M1 == M
    ->  Delays = [Goal]
    ;   qualify_delay(Goal, M1, Delay),
        Delays = [Delay]
    ).
child_delays(M, Node, Delays) :-
    findall(Node1, undefined_node(Node, Node1), Nodes),
    maplist(node_delays_(M), Nodes, Delays0),
    append(Delays0, Delays).

node_delays_(M, Node, Delays) :-
    node_delays(Node, M, Delays).

is_undefined_node(Node) :-
    once(undefined_node(Node, _)).

is_delay(Node) :-
    dd_goal(Node, M:Goal),
    (   Goal = tnot(_)
    ->  true
    ;   predicate_property(M:Goal, tabled)
    ->  true
    ).

qualify_delay(tnot(Goal), M, Delay) =>
    Delay = tnot(M:Goal).
qualify_delay(Goal, M, Delay) =>
    Delay = M:Goal.

must_have_table(M, tnot(Goal)) =>
    must_have_table(M, Goal).
must_have_table(M, Goal0) =>
    strip_module(M:Goal0, M1, Goal),
    (   predicate_property(M1:Goal, implementation_module(M2)),
        M2:'$table_mode'(Goal, Variant, _),
        current_table(M2:Variant1, _),
        subsumes_term(Variant1, Variant)
    ->  true
    ;   existence_error(table, M1:Goal)
    ).

%!  dd_start(+Root, -Node) is det.
%
%   Root is the result of recording a goal.  If the goal is not a control
%   structure, Node is the only child of Root.  Else it is Root.

dd_start(Root, Node) :-
    (   dd_children(Root, [Node0], [expand(false)])
    ->  Node = Node0
    ;   Node = Root
    ).

%!  dd_bindings(+Node, -Bindings:list) is semidet.
%
%   Bindings is a list Name=Value for the variables of the clause that was
%   used to prove Node. The values are those after completing the clause.
%   They are found from the goal and the goals of the children, so
%   variables that only appear in other goals may be unbound.  This holds
%   for inlined goals, although we do handle unifications that are not part
%   of a control structure.  Values of an answer have no attributes.
%
%   Fails if Node has no clause or the source is not accessible. Children
%   are only used if they are available.

dd_bindings(Node, Bindings) :-
    dd_clause(Node, Clause),
    clause_variables(Clause, Head0, Body, Bindings0),
    dd_goal(Node, _:Goal0),
    dd_children(Node, Children, [expand(false)]),
    findall(Path, child_position(Children, Clause, Path), Paths),
    include(called_from(Clause), Children, Called),
    maplist(dd_goal, Called, Goals0),
    (   dd_kind(Node, answer)
    ->  copy_term_nat(Goal0-Goals0, Goal-Goals)
    ;   Goal-Goals = Goal0-Goals0
    ),
    strip_module(Head0, _, Goal),
    maplist(unify_subgoal((Head0:-Body)), Paths, Goals),
    unifications(Body),
    exclude(is_void, Bindings0, Bindings).

clause_variables(Clause, Head, Body, Bindings) :-
    catch(clause_info(Clause, _File, _TermPos, _Offsets,
                      [ head(Head), body(Body), variable_names(Bindings) ]),
          error(_,_), fail).

%!  dd_clause_bindings(+Node, +Children, +Clause, -Bindings:list) is semidet.
%
%   Node is of kind `call`, Children are its children and Clause is one of
%   the clauses of dd_clauses/4.  Bindings is a list Name=Value as for
%   dd_bindings/2.  The clause may be used for several answers and need not
%   have succeeded.  Therefore, this only uses the head and the goals that
%   were called once and have one answer.  If these are in conflict, e.g.,
%   because they are in different branches, it only uses the head.  Values
%   have no attributes.
%
%   Fails if the head does not match or the source is not accessible.

dd_clause_bindings(Node, Children, Clause, Bindings) :-
    clause_variables(Clause, Head0, Body, Bindings0),
    dd_goal(Node, _:Goal0),
    copy_term_nat(Goal0, Goal),
    strip_module(Head0, _, Goal),
    findall(Path-Child,
            ( member(Child, Children),
              called_from(Clause, Child, PC),
              '$clause_term_position'(Clause, PC, Path),
              Path = [_|_]
            ), Called),
    convlist(once_called(Called), Called, Answers),
    pairs_keys_values(Answers, Paths, Goals),
    ignore(maplist(unify_answer((Head0:-Body)), Paths, Goals)),
    exclude(is_void, Bindings0, Bindings).

%   Child is the only call of the goal at Path and has one answer.  Note
%   that a goal may have more than one PC.

once_called(Called, Path-Child, Path-Goal) :-
    findall(x, member(Path-_, Called), [_]),
    search_property(Child, answer_count(1)),
    search_answers(Child, [Answer]),
    dd_goal(Answer, Goal0),
    copy_term_nat(Goal0, Goal).

unify_answer(ClauseTerm, Path, _:Goal) :-
    subterm(Path, ClauseTerm, Sub),
    (   var(Sub)
    ->  true
    ;   strip_module(Sub, _, Goal)
    ).

%   `_Name` is normally not a variable of the compiled clause.

is_void(Name=Value) :-
    var(Value),
    sub_atom(Name, 0, _, _, '_').

child_position(Children, Clause, Path) :-
    member(Child, Children),
    called_from(Clause, Child, PC),
    (   '$clause_term_position'(Clause, PC, Path0),
        is_list(Path0)
    ->  Path = Path0
    ;   Path = []
    ).

called_from(Clause, Child) :-
    called_from(Clause, Child, _).

called_from(Clause, Child, PC) :-
    dd_kind(Child, Kind),
    call_pc(Kind, Child, Clause, PC).

unify_subgoal(_, [], _) :-
    !.
unify_subgoal(ClauseTerm, Path, _:Goal) :-
    (   subterm(Path, ClauseTerm, Sub),
        nonvar(Sub),
        strip_module(Sub, _, Goal1),
        Goal1 = Goal
    ->  true
    ;   true                            % var(Sub): called as call(Sub)
    ).

subterm([], Term, Term).
subterm([H|T], Term, Sub) :-
    (   compound(Term),
        Term \= _:_
    ->  arg(H, Term, Arg)
    ;   nonvar(Term),
        Term = _:Term1,
        arg(H, Term1, Arg)
    ),
    subterm(T, Arg, Sub).

unifications(_:Body) =>
    unifications(Body).
unifications((A,B)) =>
    unifications(A),
    unifications(B).
unifications(A=B) =>
    ignore(A=B).
unifications(_) =>
    true.

%!  dd_is_leaf(+Node) is semidet.
%
%   True if we know that Node has no children, i.e., dd_children/2 succeeds
%   with an empty list.  This does not run goals.  Fails if we must run a goal
%   to find out: for tabled goals, negated tabled goals and if the children
%   were not kept.

dd_is_leaf(Node) :-
    \+ dd_property(Node, tabled),
    \+ dd_property(Node, cut),
    dd_goal(Node, Goal),
    \+ negated_goal(Goal, _),
    dd_kind(Node, Kind),
    no_children(Kind, Node).

no_children(call, Node) :-              % may have many children
    !,
    search_is_leaf(Node).
no_children(_, Node) :-
    dd_children(Node, [], [expand(false)]).

%!  dd_hides_goals(+Node) is semidet.
%
%   True if Node is part of a proof while it may depend on goals that are
%   not in the proof:  a condition that failed, `\+ Goal` or a predicate
%   such as findall/3.  Use proof_search/2 to get these.

dd_hides_goals(Node) :-
    \+ dd_kind(Node, call),
    (   dd_clause(Node, Clause)
    ->  clause(_, Body, Clause),
        hidden_in_body(Body)
    ;   dd_property(Node, trusted),
        dd_goal(Node, Goal),
        hidden_in_call(Goal)
    ),
    !.

hidden_in_body(_:Goal) =>
    hidden_in_body(Goal).
hidden_in_body((Cond;Else)), if_then(Cond, If, Then) =>
    (   may_fail(If)
    ;   hidden_in_body(Then)
    ;   hidden_in_body(Else)
    ).
hidden_in_body(\+ Goal) =>
    may_fail(Goal).
hidden_in_body(Goal), is_control_goal(Goal) =>
    arg(_, Goal, Arg),
    hidden_in_body(Arg).
hidden_in_body(_) =>
    fail.

if_then((If0->Then0), If, Then) =>
    If = If0,
    Then = Then0.
if_then((If0*->Then0), If, Then) =>
    If = If0,
    Then = Then0.
if_then(_, _, _) =>
    fail.

%   Goal calls predicates that we do not trust.

may_fail(Goal), var(Goal) =>
    true.
may_fail(_^Goal) =>                     % setof/3, bagof/3
    may_fail(Goal).
may_fail(_:Goal) =>
    may_fail(Goal).
may_fail(Goal), is_control_goal(Goal) =>
    arg(_, Goal, Arg),
    may_fail(Arg),
    !.
may_fail(Goal) =>
    \+ predicate_property(system:Goal, defined).

%   Only predicates that call their argument to fail or to find all
%   answers.  Others, such as maplist/3 have the calls as children.

hidden_in_call(_:Goal) :-
    all_solutions(Goal, Called),
    may_fail(Called).

all_solutions(\+ G, G).
all_solutions(findall(_,G,_), G).
all_solutions(findall(_,G,_,_), G).
all_solutions(findnsols(_,_,G,_), G).
all_solutions(findnsols(_,_,G,_,_), G).
all_solutions(aggregate_all(_,G,_), G).
all_solutions(aggregate_all(_,_,G,_), G).
all_solutions(aggregate(_,G,_), G).
all_solutions(aggregate(_,_,G,_), G).
all_solutions(bagof(_,G,_), G).
all_solutions(setof(_,G,_), G).
all_solutions(forall(C,A), (C,A)).

                /*******************************
                *           DIAGNOSIS          *
                *******************************/

%!  dd_normal_verdict(+Node, +Verdict0, -Verdict) is det.
%
%   Translate a verdict that uses the truth value that the goal should have.
%   Verdict0 is one of
%
%     - correct
%     - inadmissible
%     - wrong
%       Not for undefined proofs and answers, as we do not know what they
%       should be.
%     - true
%     - undefined
%     - false
%       The truth value the goal should have.  Not for a node of kind `call`.
%
%   Verdict is one of `correct`, `inadmissible`, `wrong` or `true`.  The
%   latter means that the goal is undefined and should be true.  An undefined
%   goal that is `wrong` should be false.
%
%   @error domain_error(Verdicts, Verdict0) if Verdict0 is not possible for
%   Node.

dd_normal_verdict(Node, Verdict0, Verdict) :-
    (   dd_kind(Node, call)
    ->  Truth = call
    ;   dd_property(Node, undefined)
    ->  Truth = undefined
    ;   Truth = true
    ),
    (   normal_verdict(Verdict0, Truth, Verdict1)
    ->  Verdict = Verdict1
    ;   findall(V, normal_verdict(V, Truth, _), Allowed),
        domain_error(oneof(Allowed), Verdict0)
    ).

normal_verdict(correct,      _,         correct).
normal_verdict(inadmissible, _,         inadmissible).
normal_verdict(wrong,        call,      wrong).
normal_verdict(wrong,        true,      wrong).
normal_verdict(true,         true,      correct).
normal_verdict(undefined,    true,      wrong).
normal_verdict(false,        true,      wrong).
normal_verdict(true,         undefined, true).
normal_verdict(undefined,    undefined, correct).
normal_verdict(false,        undefined, wrong).

%!  dd_next_question(+Node, +Children, :Judge, -Type, -Steps,
%!                   +Options) is det.
%
%   Node is wrong and Children are its children.  Find out what to ask next
%   to find the cause.  This calls call(Judge, SubNode, Verdict) on nodes
%   below it, where Verdict is a verdict as defined by dd_normal_verdict/3.
%   Judge fails if the verdict is not known.  Trusted predicates without a
%   verdict are correct if everything they call is correct.  Steps is the
%   path to the resulting node.  It is a list of step(Index, SubNode, Count,
%   Children), where SubNode is child Index (from 1) out of Count.  Children
%   are the children of SubNode or unbound if these were not needed.  A
%   tabled goal that is wrong is opened, see dd_open_tabled/4.  If a goal is
%   undefined and should be true, there is a step step(s, Call, 1, Children)
%   after its step, where Call is from dd_search/3.  This is also used for
%   tables with modes.  Node itself must be handled by the caller, which must
%   use the call and its children instead if dd_must_search/2 is true or
%   dd_may_search/1 is true and the result is that Node is the cause.  Type
%   is one of:
%
%     - question
%       We need a verdict on the last node.
%     - bug
%       The last node is wrong, but its children are correct.  If Steps
%       is `[]`, this is Node.
%     - bug_call
%       The clause that called the last node should not have done so.  The
%       answers of the goals before it are correct.
%
%   Tabled goals may depend on themselves.  If a goal that is wrong depends
%   on itself we ignore this dependency.  If there are several goals that
%   depend on each other, all these are wrong and there is no other cause
%   below them, the node for the first one is returned as `bug`.  In this case
%   it has children that are wrong.
%
%   Options are passed to dd_children/3.
%
%   @error permission_error(replay(Reasons), goal, Goal) if we need the
%   children of a node that cannot be created.

dd_next_question(Node, Children, Judge, Type, Steps, Options) :-
    dd_goal(Node, Goal),
    scan(Children, [Goal], Judge, Options, Type0, Steps),
    (   no_cause(Type0)
    ->  Type = bug
    ;   Type = Type0
    ).

%   Path are the goals from the current goal to the first one.  They are all
%   wrong.  Type is `cycle(Goal)` if all nodes are correct, except for nodes
%   that are wrong and depend on Goal, a member of Path.  If there are more
%   it is the one that is closest to the start.

no_cause(correct).
no_cause(cycle(_)).

scan(Children, Path, Judge, Options, Type, Steps) :-
    length(Children, Count),
    scan(Children, 1, Count, Path, Judge, Options, correct, Type, Steps).

scan([], _, _, _, _, _, Type0, Type, Steps) =>
    Type = Type0,
    Steps = [].
scan([H|T], I, Count, Path, Judge, Options, Type0, Type, Steps) =>
    sub_question(H, Open, Children, Path, Judge, Options, Type1, Steps0),
    (   no_cause(Type1)
    ->  I2 is I+1,
        first_cycle(Type0, Type1, Path, Type2),
        scan(T, I2, Count, Path, Judge, Options, Type2, Type, Steps)
    ;   Type = Type1,
        Steps = [step(I,Open,Count,Children)|Steps0]
    ).

first_cycle(correct, Type, _, Type) :-
    !.
first_cycle(Type, correct, _, Type) :-
    !.
first_cycle(cycle(G1), cycle(G2), Path, cycle(G)) :-
    append(_, [G0|Older], Path),
    (   G0 =@= G1
    ->  Other = G2
    ;   G0 =@= G2
    ->  Other = G1
    ),
    !,
    (   member(G3, Older),
        G3 =@= Other
    ->  G = Other
    ;   G = G0
    ).

sub_question(Node, Open, Children, Path, Judge, Options, Type, Steps) :-
    call(Judge, Node, Verdict0),
    !,
    dd_normal_verdict(Node, Verdict0, Verdict),
    (   wrong_verdict(Verdict)
    ->  dd_goal(Node, Goal),
        (   member(Goal0, Path),
            Goal0 =@= Goal
        ->  Type = cycle(Goal),
            Steps = []
        ;   dd_open_tabled(Node, Open, _, Options),
            (   dd_must_search(Open, Verdict)
            ->  search_question(Open, [Goal|Path], Judge, Options, Type,
                                Steps)
            ;   dd_children(Open, Children0, Options),
                scan(Children0, [Goal|Path], Judge, Options, Type0, Steps0),
                wrong_type(Type0, Goal, Type1),
                (   Type1 == bug,
                    dd_may_search(Open)
                ->  search_question(Open, [Goal|Path], Judge, Options, Type,
                                    Steps)
                ;   Type = Type1,
                    Steps = Steps0,
                    Children = Children0
                )
            )
        )
    ;   Open = Node,
        verdict_type(Verdict, Type),
        Steps = []
    ).
sub_question(Node, Node, Children, Path, Judge, Options, Type, Steps) :-
    dd_property(Node, trusted),
    \+ dd_hides_goals(Node),
    !,
    dd_children(Node, Children, Options),
    scan(Children, Path, Judge, Options, Type, Steps).
sub_question(Node, Node, _, _, _, _, question, []).

%   Find the cause in the calls made by Node, whose goal is the first of Path.

search_question(Node, Path, Judge, Options, Type, Steps) :-
    dd_search(Node, Call, Options),
    dd_children(Call, Children, Options),
    Steps = [step(s,Call,1,Children)|Steps1],
    scan(Children, Path, Judge, Options, Type0, Steps1),
    Path = [Goal|_],
    wrong_type(Type0, Goal, Type).

wrong_verdict(wrong).
wrong_verdict(true).

%!  dd_must_search(+Node, +Verdict) is semidet.
%
%   Node is wrong according to Verdict (see dd_normal_verdict/3) and the cause
%   may be in goals that are not in its proof.  This is the case if Node is
%   undefined and should be true or if its answer combines several results.
%   Use dd_search/3 to get all calls.

dd_must_search(Node, true) :-           % the only child of tnot(Goal) is
    dd_goal(Node, Goal),                % its call: no need to search
    \+ negated_goal(Goal, _),
    !.
dd_must_search(Node, wrong) :-
    dd_kind(Node, proof),
    proof_property(Node, combined),
    !.

%!  dd_may_search(+Node) is semidet.
%
%   True if Node can be wrong while its proof is correct because the table
%   selects the best result, for example using the mode `min`.  In that case
%   a better result is missing.

dd_may_search(Node) :-
    dd_property(Node, tabled),
    dd_goal(Node, Goal),
    moded_goal(Goal, _),
    \+ dd_kind(Node, call),
    !.

%   Goal is wrong.  It is the cause if everything below it is correct or only
%   depends on Goal.

wrong_type(correct, _, Type) =>
    Type = bug.
wrong_type(cycle(Goal0), Goal, Type), Goal0 =@= Goal =>
    Type = bug.
wrong_type(Type0, _, Type) =>
    Type = Type0.

verdict_type(correct,      correct).
verdict_type(inadmissible, bug_call).

%!  dd_diagnose(+Node, :Oracle, -Bug, +Options) is semidet.
%
%   Find the cause of a wrong Node automatically.   Oracle is called as
%   call(Oracle, SubNode, Verdict).  See dd_normal_verdict/3 for the values
%   of Verdict.  Oracle is not called for trusted predicates.  If Node is
%   undefined, Oracle is called to find what Node should be.  Bug is one of
%
%     - bug(SubNode)
%       SubNode is wrong, but everything it depends on is correct.  If
%       SubNode has kind `call`, a clause is wrong or missing.
%     - bug_call(Caller, SubNode)
%       SubNode should not have been called by the clause of Caller.
%     - unknown(SubNode)
%       Oracle failed on SubNode.
%
%   If Bug is bug(SubNode) and dd_hides_goals(SubNode) is true, the cause may
%   be a goal that is not in the proof.  Diagnosis can be continued on the
%   result of proof_search/2.  Options are passed to dd_children/3.

dd_diagnose(Node0, Oracle, Bug, Options) :-
    dd_open_tabled(Node0, Open, _, Options),
    diagnose_node(Open, Oracle, Node, Options),
    diagnose(Node, Oracle, Bug0, Options),
    (   Bug0 = bug(Node1),
        Node1 == Node,
        dd_may_search(Node)
    ->  dd_search(Node, Call, Options),
        diagnose(Call, Oracle, Bug, Options)
    ;   Bug = Bug0
    ).

diagnose(Node, Oracle, Bug, Options) :-
    dd_children(Node, Children, Options),
    dd_next_question(Node, Children, untrusted(Oracle), Type, Steps, Options),
    step_nodes(Steps, Nodes),
    last([Node|Nodes], Sub),
    diagnosed(Type, Node, Nodes, Sub, Bug).

diagnose_node(Node, Oracle, Call, Options) :-
    (   dd_property(Node, undefined)
    ->  call(Oracle, Node, Verdict0),
        dd_normal_verdict(Node, Verdict0, Verdict)
    ;   Verdict = wrong
    ),
    dd_must_search(Node, Verdict),
    !,
    dd_search(Node, Call, Options).
diagnose_node(Node, _, Node, _).

step_nodes([], []).
step_nodes([step(_,Node,_,_)|T0], [Node|T]) :-
    step_nodes(T0, T).

untrusted(Oracle, Node, Verdict) :-
    (   dd_property(Node, trusted)
    ->  dd_hides_goals(Node)
    ;   true
    ),
    call(Oracle, Node, Verdict).

diagnosed(bug, _, _, Sub, bug(Sub)).
diagnosed(question, _, _, Sub, unknown(Sub)).
diagnosed(bug_call, Node, Nodes, Sub, bug_call(Caller, Sub)) :-
    caller(Nodes, Node, Caller).

%   Caller is the last node before Sub that has clauses.

caller([_], Caller, Caller) :-
    !.
caller([Node|T], Caller0, Caller) :-
    (   dd_property(Node, trusted)
    ->  Caller1 = Caller0
    ;   Caller1 = Node
    ),
    caller(T, Caller1, Caller).
