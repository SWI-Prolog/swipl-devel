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


:- module(prolog_ddebug_session,
          [ dd_session/3,               % +Node, +Options, -Session
            dd_current/2,               % +Session, -Node
            dd_current_children/2,      % +Session, -Children
            dd_no_children/2,           % +Session, -Text
            dd_callers/2,               % +Session, -Callers
            dd_path/2,                  % +Session, -Path
            dd_path/3,                  % +Session, +Up, -Path
            dd_path_below/3,            % +Session, +Steps, -Path
            dd_move/3,                  % +Move, +Session0, -Session
            dd_judge/4,                 % +Verdict, +Session0, -Session, -Next
            dd_judge/5,                 % +Verdict, +Reason, +Session0,
                                        % -Session, -Next
            dd_verdicts/2,              % +Session, -Verdicts
            dd_undo/2,                  % +Session0, -Session
            dd_verdict/3,               % +Session, +Node, -Verdict
            dd_find/3,                  % +Term, +Session, -Hits
            dd_filter/4,                % +Term, +Session, -Dict, +Options
            dd_query/3,                 % +Text, -Term, +Options
            dd_query_prefix/3,          % +Text, -Compare, -Rest
            dd_outline/4,                % +Session0, -Session, -Dict, +Options
            dd_question/2,              % +Node, -Question
            dd_named_bindings/2,        % +Node, -Bindings
            dd_describe/3,              % +Session, -Dict, +Options
            dd_open/4,                  % :Goal, +Options, -Id, -Reply
            dd_request/3,               % +Id, +Request, -Reply
            dd_close/1                  % +Id
          ]).

/** <module> Sessions for declarative debugging

This library implements browsing recorded goals and finding bugs, without
user interaction.  It is shared by user interfaces.  There are two layers:

  - A _session_ is a term that holds the current node and the verdicts.
    The predicates that change it return a new session.
  - A _shared session_ is identified by an integer and keeps the recorded
    goal and session in an engine.  It is controlled by requests and gives
    replies as dicts that only hold text and numbers.  This is intended for
    remote users, such as a model using MCP.

## Paths {#ddebug-session-paths}

A node is identified by the path from the first node.  A path is an atom
that consists of steps separated by a dot.  The path of the first node is
`top`.  The steps are:

  - An integer N: the Nth child.
  - `s`: all calls made by a node of a proof, or the call that gave an
    answer.
  - `aN`: the Nth answer of a call.

For example, `2.s.1` is the first call made while running the second goal
of the clause.
*/

:- use_module(library(ansi_term), []).          % flag ellipsis_term
:- autoload(library(apply), [ exclude/3, include/3, maplist/3, foldl/4, foldl/6 ]).
:- autoload(library(error), [must_be/2, existence_error/2, syntax_error/1]).
:- autoload(library(lists),
            [ last/2, member/2, nth1/3, reverse/2, append/3, append/2 ]).
:- autoload(library(solution_sequences), [distinct/2, limit/2]).
:- autoload(library(option), [option/2, option/3, select_option/4]).
:- autoload(library(pairs), [pairs_keys/2]).
:- autoload(library(prolog_diagnose),
            [ dd_kind/2, dd_goal/2, dd_children/3, dd_open_tabled/4,
              dd_property/2,
              dd_search/3, dd_normal_verdict/3,
              dd_must_search/2, dd_may_search/1,
              dd_start/2, dd_next_question/6, dd_location/2,
              dd_call_location/2, dd_bindings/2, dd_hides_goals/1,
              dd_is_leaf/1
            ]).
:- autoload(library(prolog_proof),
            [ record_proof/3, replay/4, proof_tables/1,
              proof_clause/2, proof_children/3, proof_goal/2
            ]).
:- autoload(library(prolog_proof_search),
            [ record_search/3, search_answers/2 ]).

:- meta_predicate
    dd_open(0, +, -, -).

%   Session is a dict holding
%
%     - path
%       List of at(Step, Node, Index, Count), the current node first
%     - children
%       Children of the current node
%     - opened
%       See opened/4
%     - tables
%       List of Goal-Path for the tables that are open in the tree of
%       dd_outline/4.
%     - judged
%       List of judged(Key, Verdict, Reason), last one first.  Verdict is
%       normalised, see dd_normal_verdict/3
%     - options

%!  dd_session(+Node, +Options, -Session) is det.
%
%   Create a session, starting at Node.  Options are passed to
%   dd_children/3.  The default for tables(Tables) is a new handle, see
%   proof_tables/1.

dd_session(Node, Options0, Session) :-
    (   option(tables(_), Options0)
    ->  Options = Options0
    ;   proof_tables(Tables),
        Options = [tables(Tables)|Options0]
    ),
    go([at(top,Node,1,1)],
       #{ path:[], children:[], judged:[], opened:[], tables:[],
          options:Options },
       Session).

%!  dd_current(+Session, -Node) is det.
%
%   Node is the current node.

dd_current(Session, Node) :-
    Session.path = [at(_,Node,_,_)|_].

%!  dd_current_children(+Session, -Children) is det.
%
%   Children are the nodes below the current node.

dd_current_children(Session, Session.children).

%!  dd_no_children(+Session, -Text:string) is semidet.
%
%   Text explains why we do not know the nodes below the current node. Fails
%   if we do.

dd_no_children(Session, Text) :-
    Why = Session.no_children,
    Why \== [],
    no_children_text(Why, Text).

no_children_text(table(Why), Text) =>
    table_text(Why, Text).
no_children_text(Why, Text) =>
    format(string(Text), 'Cannot run this goal again: ~w', [Why]).

table_text(explain(no_table), Text) =>
    Text = "The table of this goal no longer exists".
table_text(explain(incomplete), Text) =>
    Text = "The table of this goal is not complete".
table_text(explain(restraint), Text) =>
    Text = "This is undefined because the table does not have all answers".
table_text(explain(circular), Text) =>
    Text = "All proofs we found for this tabled goal depend on itself".
table_text(replay(different), Text) =>
    Text = "The clauses of this tabled predicate do not give this answer".

%!  dd_callers(+Session, -Callers) is det.
%
%   Callers is a list caller(Node, Index, Count) for the nodes from the
%   current node to the first one, where the node before it is child Index
%   out of Count.

dd_callers(Session, Callers) :-
    callers(Session.path, Callers).

callers([_], []) :-
    !.
callers([at(_,_,I,Count),At|T0], [caller(Node,I,Count)|T]) :-
    At = at(_,Node,_,_),
    callers([At|T0], T).

%!  dd_path(+Session, -Path) is det.
%!  dd_path(+Session, +Up, -Path) is semidet.
%!  dd_path_below(+Session, +Steps, -Path) is det.
%
%   Path identifies a node.  See above.  This is the current node, the
%   caller that is Up levels above it or the node that is reached from the
%   current node using the list Steps, the last step first.

dd_path(Session, Path) :-
    dd_path(Session, 0, Path).

dd_path(Session, Up, Path) :-
    length(Skip, Up),
    append(Skip, At, Session.path),
    !,
    At = [_|_],
    path_id(At, [], Path).

dd_path_below(Session, Steps, Path) :-
    path_id(Session.path, Steps, Path).

path_id(At, Below, Path) :-
    maplist(arg(1), At, Steps0),
    append(Below, Steps0, RevSteps),
    reverse(RevSteps, [top|Steps]),
    steps_id(Steps, Path).

steps_id([], top) :-
    !.
steps_id(Steps, Id) :-
    atomic_list_concat(Steps, '.', Id).

%!  dd_move(+Move, +Session0, -Session) is semidet.
%
%   Change the current node.  Fails if there is no such node.  Move is
%   one of
%
%     - up
%     - down(N)
%       Go to the Nth child.
%     - sibling(Offset)
%       Go to the sibling at Offset, e.g., -1 for the previous one.
%     - top
%       Go to the first node.
%     - search
%       From a proof, go to the call with all calls it made.  From an
%       answer, go to its call.  If the current node is wrong or should be
%       true, the call is wrong.
%     - answer(N)
%       Go to the Nth answer of the current call.
%     - path(Path)
%       Go to the node at Path.  Keeps the nodes on the path to the current
%       node, so we do not run goals again for these.
%
%   @error permission_error(replay(Reasons), goal, Goal) if this needs
%   running a goal and this is not possible.  See proof_children/3.

dd_move(up, S0, S) =>
    S0.path = [_|Path],
    Path = [_|_],
    go(Path, S0, S).
dd_move(down(I), S0, S) =>
    Children = S0.children,
    nth1(I, Children, Node),
    !,
    length(Children, Count),
    push(I, Node, I, Count, S0, S).
dd_move(sibling(Offset), S0, S) =>
    S0.path = [at(Step,_,I0,Count)|_],
    integer(Step),
    I is I0+Offset,
    I >= 1,
    I =< Count,
    dd_move(up, S0, S1),
    dd_move(down(I), S1, S).
dd_move(top, S0, S) =>
    last(S0.path, Top),
    go([Top], S0, S).
dd_move(search, S0, S) =>
    dd_current(S0, Node),
    (   opened([at(s,-,1,1)|S0.path], S0, Call, _)
    ->  true
    ;   dd_search(Node, Call, S0.options)
    ),
    push(s, Call, 1, 1, S0, S1),
    (   not_correct(S0, Node, _)
    ->  add_verdict(Call, wrong, "", S1, S)
    ;   S = S1
    ).
dd_move(answer(I), S0, S) =>
    dd_current(S0, Node),
    dd_kind(Node, call),
    search_answers(Node, Answers),
    nth1(I, Answers, Answer),
    !,
    atom_concat(a, I, Step),
    push(Step, Answer, 1, 1, S0, S).
dd_move(path(Path), S0, S) =>
    path_steps(Path, Steps),
    reverse(S0.path, [Top|Down]),
    common_path(Steps, Down, [Top], Kept, Rest),
    (   Kept == S0.path
    ->  S1 = S0
    ;   go(Kept, S0, S1)
    ),
    maplist(step_move, Rest, Moves),
    foldl(dd_move, Moves, S1, S).

common_path([Step|Steps], [At|Down], Kept0, Kept, Rest) :-
    At = at(Step,_,_,_),
    !,
    common_path(Steps, Down, [At|Kept0], Kept, Rest).
common_path(Rest, _, Kept, Kept, Rest).

%   Steps are the steps after `top`.  A step is an integer, `s` or `aN`.

path_steps(top, Steps) :-
    !,
    Steps = [].
path_steps(Path, Steps) :-
    atomic_list_concat(Atoms, '.', Path),
    maplist(atom_step, Atoms, Steps).

atom_step(Atom, Step) :-
    (   atom_number(Atom, I),
        integer(I)
    ->  Step = I
    ;   Step = Atom
    ).

step_move(I, Move) :-
    integer(I),
    !,
    Move = down(I).
step_move(s, Move) :-
    !,
    Move = search.
step_move(Step, answer(I)) :-
    atom_concat(a, N, Step),
    atom_number(N, I),
    integer(I).

%   Make the first of Path the current node.  If we are not allowed to run
%   the goal to find the children, we can still show the node.  If this is
%   a tabled goal, replace it by a node that has the clause and children.

go(Path, S0, S) :-
    opened(Path, S0, Node, Children),
    !,
    Path = [at(Step,_,I,Count)|Up],
    S = S0.put(#{ path:[at(Step,Node,I,Count)|Up],
                  children:Children,
                  no_children:[]
                }).
go(Path, S0, S) :-
    Path = [at(Step,Node0,I,Count)|Up],
    dd_open_tabled(Node0, Node, WhyNot, S0.options),
    catch(dd_children(Node, Children, S0.options),
          error(permission_error(replay(Why), _, _), _),
          true),
    Path1 = [at(Step,Node,I,Count)|Up],
    (   WhyNot \== []
    ->  S = S0.put(#{path:Path1, children:[], no_children:table(WhyNot)})
    ;   var(Why)
    ->  S1 = S0.put(#{path:Path1, children:Children, no_children:[]}),
        (   (   Step == s
            ;   Children \== [],
                dd_children(Node0, [], [expand(false)])
            )
        ->  add_opened(Path1, Node, Children, S1, S)
        ;   S = S1
        )
    ;   S = S0.put(#{path:Path1, children:[], no_children:Why})
    ).

%   The key `opened` of the session is a list Steps-open(Node,Children),
%   where Steps are the steps from the first node.  It holds the nodes whose
%   children are not part of what was recorded for the first node: the calls
%   we get using the step `s` and goals for which we had to run something to
%   get the children, such as tabled goals and their negation.  We keep these
%   to find goals in them and to avoid that we must run these goals again.

opened(Path, S, Node, Children) :-
    path_down(Path, Steps),
    memberchk(Steps-open(Node,Children), S.opened).

add_opened(Path, Node, Children, S0, S) :-
    path_down(Path, Steps),
    S = S0.put(opened, [Steps-open(Node,Children)|S0.opened]).

path_down(Path, Steps) :-
    maplist(arg(1), Path, Steps0),
    reverse(Steps0, [top|Steps]).

push(Step, Node, I, Count, S0, S) :-
    go([at(Step,Node,I,Count)|S0.path], S0, S).

                /*******************************
                *            VERDICTS          *
                *******************************/

%!  dd_judge(+Verdict, +Session0, -Session, -Next) is det.
%!  dd_judge(+Verdict, +Reason:string, +Session0, -Session, -Next) is det.
%
%   Judge the current node.  Verdict is one of `correct`, `wrong` or
%   `inadmissible`.  If the current node is an undefined proof or answer,
%   use `true` or `false` instead of `wrong`.  See dd_normal_verdict/3 and
%   library(prolog_diagnose) for the meaning.  Goes to
%   the next node of interest.  Reason explains the verdict.  See
%   dd_verdicts/2.  Next is one of
%
%     - question
%       Ask for a verdict on the current node.
%     - bug
%       The current node is wrong and all it depends on is correct.
%     - bug_call
%       The current node should not have been called by the clause that
%       did so.
%     - caller
%       The node should not have been called.  Now at the caller, which
%       we know nothing about.
%     - none
%       No node that is wrong depends on the current node.

dd_judge(Verdict, S0, S, Next) :-
    dd_judge(Verdict, "", S0, S, Next).

dd_judge(Verdict0, Reason, S0, S, Next) :-
    must_be(oneof([correct,wrong,inadmissible,true,undefined,false]),
            Verdict0),
    dd_current(S0, Node),
    dd_normal_verdict(Node, Verdict0, Verdict),
    add_verdict(Node, Verdict, Reason, S0, S1),
    (   wrong_path(S1.path, S1, Path)
    ->  go(Path, S1, S2),
        must_search(S2, S3),
        continue(S3, S, Next)
    ;   Verdict == inadmissible,
        dd_move(up, S1, S2)
    ->  S = S2,
        Next = caller
    ;   S = S1,
        Next = none
    ).

%   Go to all calls made by the current node if we need these to find the
%   cause.

must_search(S0, S) :-
    dd_current(S0, Node),
    not_correct(S0, Node, Verdict),
    dd_must_search(Node, Verdict),
    !,
    dd_move(search, S0, S).
must_search(S, S).

%   not_correct(+Session, +Node, -Verdict) is semidet.
%
%   Node is `wrong` or should be `true`.

not_correct(Session, Node, Verdict) :-
    dd_verdict(Session, Node, Verdict),
    memberchk(Verdict, [wrong,true]).

%   Go up to the first node that is wrong.

wrong_path(Path, Session, WrongPath) :-
    Path = [at(_,Node,_,_)|Up],
    (   not_correct(Session, Node, _)
    ->  WrongPath = Path
    ;   wrong_path(Up, Session, WrongPath)
    ).

continue(S0, S, Next) :-
    dd_current(S0, Node),
    (   can_have_children(S0.no_children)
    ->  Children = S0.children
    ;   dd_children(Node, Children, S0.options) % raises
    ),
    dd_next_question(Node, Children, dd_verdict(S0), Next0, Steps,
                     S0.options),
    (   Next0 == bug,
        Steps == [],
        dd_may_search(Node)
    ->  dd_move(search, S0, S1),
        continue(S1, S, Next)
    ;   Next = Next0,
        down_steps(Steps, S0, S)
    ).

%   We cannot do better for a tabled goal without a proof.

can_have_children([]).
can_have_children(table(_)).

%   The children of the last node may already be known.  We do not want to
%   run its goal again.

down_steps([], S, S) :-
    !.
down_steps(Steps, S0, S) :-
    foldl(add_step, Steps, S0.path, Path),
    last(Steps, step(_,_,_,Children)),
    (   ( var(Children) ; Children == [] ) % [] if we cannot open it
    ->  go(Path, S0, S)
    ;   S1 = S0.put(#{path:Path, children:Children, no_children:[]}),
        (   Path = [at(s,Call,_,_)|_],
            \+ opened(Path, S0, _, _)
        ->  add_opened(Path, Call, Children, S1, S)
        ;   S = S1
        )
    ).

add_step(step(s,Node,_,_), Path, [at(s,Node,1,1)|Path]) :-
    !.
add_step(step(I,Node,Count,_), Path, [at(I,Node,I,Count)|Path]).

%!  dd_undo(+Session0, -Session) is semidet.
%
%   Remove the last verdict.  Does not change the current node.  Fails if
%   there is no verdict.

dd_undo(S0, S) :-
    S0.judged = [_|Judged],
    S = S0.put(judged, Judged).

%!  dd_verdict(+Session, +Node, -Verdict) is semidet.
%
%   Verdict is the verdict on Node, normalised by dd_normal_verdict/3.
%   Verdicts are for goals rather than for nodes, so we do not ask twice for
%   the same goal.  If the goal is ground, the verdict on an answer also
%   tells whether the call is correct, and an answer is correct if the call
%   is.

dd_verdict(Session, Node, Verdict) :-
    Judged = Session.judged,
    Judged \== [],
    verdict_key(Node, Key),
    (   judged(Key, Judged, Verdict0)
    ->  true
    ;   ground_verdict(Key, Judged, Verdict0)
    ),
    Verdict = Verdict0.

judged(Key, Judged, Verdict) :-
    member(judged(Key1,Verdict,_), Judged),
    Key1 =@= Key,
    !.

ground_verdict(call(Goal,[Answer|Answers],Status), Judged, Verdict),
    ground(Goal), Status \== raised =>
    (   memberchk(true(_), [Answer|Answers])
    ->  Truth = true(Goal)
    ;   Truth = Answer
    ),
    judged(answer(Truth), Judged, Verdict0),
    (   Verdict0 == true
    ->  Verdict = wrong
    ;   Verdict = Verdict0
    ).
ground_verdict(answer(Truth), Judged, Verdict), ground(Truth) =>
    arg(1, Truth, Goal),
    member(judged(call(Goal1,Answers,_),correct,_), Judged),
    Goal1 == Goal,
    memberchk(Truth, Answers),
    !,
    Verdict = correct.
ground_verdict(_, _, _) =>
    fail.

add_verdict(Node, Verdict, Reason, S0, S) :-
    verdict_key(Node, Key),
    exclude(same_key(Key), S0.judged, Judged),
    S = S0.put(judged, [judged(Key,Verdict,Reason)|Judged]).

same_key(Key, judged(Key1,_,_)) :-
    Key =@= Key1.

%!  dd_verdicts(+Session, -Verdicts:list) is det.
%
%   Verdicts is a list verdict(Kind, Goal, Verdict, Reason) with all
%   verdicts, the first one that was given first.  Kind is `answer` if this
%   is about the goal being true, `call` if this is about all answers of
%   the goal and `contribution` if this is about a result that is combined
%   with others.  Verdict is `true` or `false` if the goal is undefined and
%   this is what it should be.

dd_verdicts(Session, Verdicts) :-
    findall(verdict(Kind,Goal,Verdict,Reason),
            ( member(judged(Key,Verdict0,Reason), Session.judged),
              key_goal(Key, Kind, Goal, Undefined),
              shown_verdict(Undefined, Verdict0, Verdict)
            ), Verdicts0),
    reverse(Verdicts0, Verdicts).

key_goal(answer(true(Goal)), answer, Goal, false).
key_goal(answer(undefined(Goal)), answer, Goal, true).
key_goal(answer(contribution(Goal,_,_)), contribution, Goal, false).
key_goal(call(Goal,_,_), call, Goal, false).

shown_verdict(true, wrong, Verdict) =>
    Verdict = false.
shown_verdict(_, Verdict0, Verdict) =>
    Verdict = Verdict0.

verdict_key(Node, Key) :-
    dd_kind(Node, Kind),
    dd_goal(Node, Goal),
    (   Kind == call
    ->  search_answers(Node, Answers),
        maplist(answer_truth, Answers, Goals),
        dd_property(Node, status(Status)),
        Key0 = call(Goal, Goals, Status)
    ;   answer_truth(Node, Truth),
        Key0 = answer(Truth)
    ),
    copy_term_nat(Key0, Key).

%   A result that is combined with others is not an answer.  There may be
%   several for the same goal.

answer_truth(Node, Truth) :-
    dd_goal(Node, Goal),
    (   is_contribution(Node)
    ->  proof_clause(Node, Clause),
        proof_children(Node, Children, [expand(false)]),
        maplist(proof_goal, Children, Goals),
        Truth = contribution(Goal, Clause, Goals)
    ;   dd_property(Node, undefined)
    ->  Truth = undefined(Goal)
    ;   Truth = true(Goal)
    ).

is_contribution(Node) :-
    dd_kind(Node, proof),
    dd_property(Node, contribution),
    !.

%!  dd_find(+Term, +Session, -Hits) is det.
%
%   Find goals below the current node.  Hits is a list Steps-Node.  Use
%   dd_path_below/3 to get the path from Steps.  Term is text(Text) to find
%   goals whose printed text contains Text.  This ignores white space and,
%   if Text has no upper case characters, case.  If Term is
%   match(Compare,Pattern,Condition), find goals as described with
%   dd_query/3.  Otherwise Term unifies with the goal or is an atom that is
%   the name of the predicate.  Does not run goals, except for Condition.
%   This includes the goals below a node for which the user asked for all
%   calls (move `search`) and below tabled goals that have been visited.

dd_find(text(Text), Session, Hits) =>
    find_text(Text, Find),
    dd_find(Find, Session, Hits).
dd_find(Term, Session, Hits) =>
    session_hits(Term, Session, Hits0),
    maplist(hit_steps, Hits0, Hits).

session_hits(Term, Session, Hits) :-
    path_down(Session.path, Steps),
    findall(Below, ( member(Opened-_, Session.opened),
                     append(Steps, Below, Opened)
                   ), Belows),
    opened_below(Belows, Steps, Session.opened, Opened),
    hits(Session.children, 1, [], Opened, Term, Hits, Hits1),
    search_hits(Opened, [], Term, Hits1, []).

%   Do not copy the nodes.

opened_below([], _, _, []).
opened_below([Below|T0], Steps, Opened, [Below-Node|T]) :-
    append(Steps, Below, Key),
    memberchk(Key-Node, Opened),
    opened_below(T0, Steps, Opened, T).

hit_steps(At, Steps-Node) :-
    At = [_-Node|_],
    pairs_keys(At, Steps).

%   Hits is a list of lists Step-Node, holding the hit and its callers.  Do
%   not use findall/3: this copies the entire proof for each hit.   The hit
%   is first, so the hits share their callers.  Opened is a list Steps-Node
%   with the nodes that have been opened, relative to the caller.

hits([], _, _, _, _, Hits0, Hits) =>
    Hits = Hits0.
hits([Node0|T], I, Steps0, Opened0, Term, Hits0, Hits) =>
    opened_step(Opened0, I, Opened),
    (   memberchk([]-open(Node1,Children1), Opened)
    ->  Node = Node1,
        Children = Children1
    ;   Node = Node0,
        dd_children(Node, Children, [expand(false)])
    ),
    Steps = [I-Node|Steps0],
    (   dd_goal(Node, Goal),
        goal_matches(Term, Goal)
    ->  Hits0 = [Steps|Hits1]
    ;   Hits1 = Hits0
    ),
    hits(Children, 1, Steps, Opened, Term, Hits1, Hits2),
    search_hits(Opened, Steps, Term, Hits2, Hits3),
    I2 is I+1,
    hits(T, I2, Steps0, Opened0, Term, Hits3, Hits).

%   Find goals in the calls we got using the step `s`.  The goal of this node
%   itself is the same as the goal of the node it is below.

search_hits(Opened0, Steps0, Term, Hits0, Hits) :-
    opened_step(Opened0, s, Opened),
    (   memberchk([]-open(Call,Children), Opened)
    ->  Steps = [s-Call|Steps0],
        hits(Children, 1, Steps, Opened, Term, Hits0, Hits)
    ;   Hits = Hits0
    ).

opened_step([], _, []).
opened_step([Steps-Node|T0], Step, Opened) :-
    (   Steps = [Step0|Below],
        Step0 == Step
    ->  Opened = [Below-Node|T]
    ;   Opened = T
    ),
    opened_step(T0, Step, T).

%!  dd_filter(+Term, +Session, -Dict, +Options) is det.
%
%   Find goals below the current node  and   the  goals  between these and
%   the current node, i.e., the part of the tree that leads to a match.  See
%   dd_find/3 for Term.  Dict has these keys:
%
%     - count
%       Number of goals that match.
%     - shown
%       Number of goals that match and are in `goals`.
%     - goals
%       List of dicts as `children` of dd_describe/3, with the additional
%       keys `path` and, if the goal matches, `match:true` and
%       `hidden_match`.  Callers are before the goals they call.
%
%   Options are the options of dd_describe/3 and
%
%     - max_goals(+Count)
%       Maximum length of `goals`.  Default is 500.

dd_filter(text(Text), Session, Dict, Options) =>
    find_text(Text, Find),
    dd_filter(Find, Session, Dict, Options).
dd_filter(Term, Session, Dict, Options) =>
    session_hits(Term, Session, Hits),
    length(Hits, Count),
    option(max_goals(Max), Options, 500),
    filtered(Hits, [], Max, 0, Shown, Term, Session, Goals, Options),
    Dict = #{count:Count, shown:Shown, goals:Goals}.

%   Callers of a hit we already have are the callers it shares with the
%   previous one.

filtered([], _, _, Shown0, Shown, _, _, Goals, _) =>
    Shown = Shown0,
    Goals = [].
filtered([Hit|Hits], Previous, Max, Shown0, Shown, Term, S, Goals, Options) =>
    reverse(Hit, Path),
    new_steps(Path, Previous, [], New),
    length(New, Len),
    (   Len > Max
    ->  Shown = Shown0,
        Goals = []
    ;   Left is Max-Len,
        Shown1 is Shown0+1,
        describe_steps(New, Term, S, Goals, Tail, Options),
        filtered(Hits, Path, Left, Shown1, Shown, Term, S, Tail, Options)
    ).

%   New is a list of lists Step-Node, the last step first

new_steps([I-_|T0], [I-Node|T], Above, New) :-
    !,
    new_steps(T0, T, [I-Node|Above], New).
new_steps(Path, _, Above, New) :-
    all_steps(Path, Above, New).

all_steps([], _, []).
all_steps([H|T], Above, [[H|Above]|New]) :-
    all_steps(T, [H|Above], New).

describe_steps([], _, _, Goals, Goals, _).
describe_steps([At|T], Term, S, [Dict|Goals], Tail, Options) :-
    At = [I-Node|_],
    pairs_keys(At, Steps),
    dd_path_below(S, Steps, Path),
    child_dict(S, I, Node, Dict0, Options),
    (   T == []
    ->  Dict1 = Dict0.put(#{path:Path, match:true}),
        (   hidden_match(Term, Node, Places, Options)
        ->  Dict = Dict1.put(hidden_match, Places)
        ;   Dict = Dict1
        )
    ;   Dict = Dict0.put(path, Path)
    ),
    describe_steps(T, Term, S, Goals, Tail, Options).

%!  dd_outline(+Session0, -Session, -Dict, +Options) is det.
%
%   Get the tree of the _selected_ goals, leaving out the goals between them.
%   By default, these are the tabled goals.  The root of this tree is the
%   first node.  A goal is _open_ if we know the goals below it.  This opens
%   the root and the selected goals on the path to the current node, unless
%   they are open already.  Session has the same
%   current node as Session0 and remembers which goals are open. Dict has
%   these keys:
%
%     - goals
%       Goals below the nodes in `opened` and the selected goals on the path
%       to the current node.  This is a list of dicts as `children` of
%       dd_describe/3, with these additional keys.  Goals are before the
%       goals below them.
%       - path, parent
%         Path of the goal and the goal above it in the tree.
%       - negated
%         `true` if the goal above it depends on the negation of this goal.
%       - seen
%         Path of a variant of this goal that is open.  Such goals are not
%         opened, unless this is on the path to the current node.  This is
%         only used for tabled goals.
%     - opened
%       Paths of the nodes that have been opened.
%     - more
%       `true` if there are more goals than allowed by max_goals(Count).
%
%   Options are the options of dd_describe/3 and
%
%     - select(+Which)
%       Goals to select.  One of `tabled` (default) or `predicates(PIs)` for
%       goals of a predicate in the list PIs of Module:Name/Arity.  See also
%       key_predicates/2.
%     - open(+Which)
%       Also open other goals, nearest to the root first.  Which is one of
%       `path` (default, do not open other goals), `undefined`, `decisive`
%       or `all`.  Using `decisive`, open the goals that decide the result
%       of the goal above them:
%       - If this is undefined, open the undefined goals.
%       - If this is true, open the negated goals or, if there is only one
%         goal, this goal.
%       - If this has no answers, open the goals that are not true if
%         some of the other goals are true or if there is only one goal.
%         Close a goal again if it has no answers and there are several
%         goals below it that all have no answers.
%     - undefined(+Boolean)
%       If `true`, only include goals that are undefined or have undefined
%       answers.  Default is `false`.
%     - reset(+Boolean)
%       If `true`, forget which goals are open.  Default is `false`.
%     - max_goals(+Count)
%       Do not open more goals if `goals` has this length.  Default is 500.
%
%   Opening a tabled goal uses its clauses and the completed tables.  See
%   proof_open/3.

dd_outline(S0, S, Dict, Options) :-
    (   option(reset(true), Options)
    ->  S1 = S0.put(tables, [])
    ;   S1 = S0
    ),
    option(max_goals(Max), Options, 500),
    option(open(Which), Options, path),
    reverse(S0.path, [Top|Down]),
    (   memberchk(Which, [undefined,decisive])
    ->  open_path([], [Top], top, S1, S2, Items0, [], Options),
        count_goals(Items0, 0, Count0),
        open_items(Items0, [], Count0, Max, S2, S3, Goals0, More0, Options)
    ;   S3 = S1,
        Goals0 = [],
        More0 = false
    ),
    open_path(Down, [Top], top, S3, S4, Items, [], Options),
    count_goals(Items, 0, Count1),
    open_items(Items, [], Count1, Max, S4, S5, Goals1, More1, Options),
    append(Goals0, Goals1, Goals2),
    findall(Goal, distinct(Path, goal_path(Goals2, Goal, Path)), Goals),
    findall(Path, ( member(_-Path, S5.tables),
                    \+ memberchk(_-Path, S1.tables)
                  ), Opened0),
    reverse(Opened0, Opened),
    (   memberchk(true, [More0,More1])
    ->  More = true
    ;   More = false
    ),
    S = S0.put(#{opened:S5.opened, tables:S5.tables}),
    Dict = #{goals:Goals, opened:Opened, more:More}.

goal_path(Goals, Goal, Path) :-
    member(Goal, Goals),
    Path = Goal.path.

%   open_path(+Down, +At, +Path, +S0, -S, -Items, ?Tail, +Options)
%
%   Open the node At and the tabled goals that are below it on the path to
%   the current node.  Items is a list of dicts for goals and open(At,Path)
%   for goals that must be opened.  The latter is used to do the work
%   breadth first.  We only do this for goals below the current node.

open_path(Down, At, Path, S0, S, Items, Tail, Options) :-
    next_on_path(Down, At, Below, Next, Options),
    (   Next = [at(_,Node1,_,_)|_],
        in_tree(Node1, S0, Options)
    ->  open_node(At, Path, S0, S1, Items, [Dict|Tail1],
                  [open(path)|Options]),
        path_id(Next, [], NextPath),
        table_dict(Next, NextPath, Path, false, S1, Dict, Options),
        open_path(Below, Next, NextPath, S1, S, Tail1, Tail, Options)
    ;   open_node(At, Path, S0, S, Items, Tail, Options)
    ).

open_node(_, Path, S0, S, Items, Tail, _),
    memberchk(_-Path, S0.tables) =>
    S = S0,
    Items = Tail.
open_node(At, Path, S0, S, Items, Tail, Options) =>
    At = [at(_,Node,_,_)|_],
    table_goal(Node, Goal),
    claim(Goal, Path, S0, S1),
    open_table(At, Path, S1, S, Items, Tail, Options).

next_on_path([], _, [], [], _).
next_on_path([H|T], At0, Down, Next, Options) :-
    At = [H|At0],
    H = at(_,Node,_,_),
    (   selected(Node, Options)
    ->  Down = T,
        Next = At
    ;   next_on_path(T, At, Down, Next, Options)
    ).

in_tree(Node, S, Options) :-
    (   option(undefined(true), Options)
    ->  child_dict(S, 0, Node, Dict, Options),
        undefined_dict(Dict)
    ;   true
    ).

undefined_dict(Dict) :-
    (   get_dict(undefined, Dict, true)
    ->  true
    ;   get_dict(undefined_count, Dict, _)
    ).

%   Goal we use to find that a table is already open.  Other goals are not
%   shared: their proofs may be different.

table_goal(Node, Goal) :-
    is_tabled(Node),
    !,
    dd_goal(Node, Goal).
table_goal(_, -).

claim(Goal, Path, S0, S) :-
    S = S0.put(tables, [Goal-Path|S0.tables]).

is_claimed(Goal, S) :-
    Goal = _:_,
    claimed(S.tables, Goal, _).

%   Path is the first node for Goal that was opened.  Tables has the last
%   one first.

claimed([Goal1-Path1|T], Goal, Path) :-
    (   claimed(T, Goal, Path0)
    ->  Path = Path0
    ;   Goal1 =@= Goal,
        Path = Path1
    ).

%   Breadth first: Items are handled before Later, a reversed list of
%   lists.

open_items([], Later, Count, Max, S0, S, Goals, More, Options) =>
    (   Later == []
    ->  S = S0,
        Goals = [],
        More = false
    ;   reverse(Later, Lists),
        append(Lists, Items),
        open_items(Items, [], Count, Max, S0, S, Goals, More, Options)
    ).
open_items([open(_,Path)|T], Later, Count, Max, S0, S, Goals, More, _),
    Count >= Max =>
    More = true,
    unclaim([open(-,Path)|T], S0, S1),
    foldl(unclaim, Later, S1, S),
    phrase(goal_dicts(Later, T), Goals).
open_items([open(At,Path)|T], Later, Count, Max, S0, S, Goals, More, Options) =>
    open_table(At, Path, S0, S0a, Items0, [], Options),
    (   option(open(decisive), Options),
        no_support(At, Items0, S0a, Options)
    ->  Items = [],
        unclaim([open(At,Path)], S0a, S1)
    ;   Items = Items0,
        S1 = S0a
    ),
    count_goals(Items, Count, Count1),
    open_items(T, [Items|Later], Count1, Max, S1, S, Goals, More, Options).
open_items([Dict|T], Later, Count, Max, S0, S, Goals, More, Options) =>
    Goals = [Dict|Goals1],
    open_items(T, Later, Count, Max, S0, S, Goals1, More, Options).

%   True if the node At failed and none of the goals below it tells why.

no_support([at(_,Node,_,_)|_], Items, S, Options) :-
    child_dict(S, 0, Node, Dict, Options),
    goal_truth(Dict, false),
    findall(-(-,Item), (member(Item, Items), is_dict(Item)), Goals),
    Goals = [_,_|_],
    goal_paths(Goals, _, true, []),
    goal_paths(Goals, _, undefined, []).

count_goals(Items, Count0, Count) :-
    include(is_dict, Items, Goals),
    length(Goals, New),
    Count is Count0+New.

unclaim(Items, S0, S) :-
    findall(Path, member(open(_,Path), Items), Paths),
    exclude(is_table(Paths), S0.tables, Tables),
    S = S0.put(tables, Tables).

is_table(Paths, _-Path) :-
    memberchk(Path, Paths).

goal_dicts(Later, Items) -->
    { reverse(Later, Lists),
      append([Items|Lists], All),
      include(is_dict, All, Dicts)
    },
    Dicts.

%   open_table(+At, +Path, +S0, -S, -Items, ?Tail, +Options) is det.
%
%   Items is the list of dicts for the selected goals nearest to the node At.
%   A dict is followed by open(At,Path) if the goal must be opened.

open_table(At, Path, S0, S, Items, Tail, Options) :-
    go(At, S0, S1),
    phrase(nearest(S1.children, S1.path, false, S1, S2, Options),
           Nearest),
    table_dicts(Nearest, [], Path, S2, Goals, Options),
    option(open(Which), Options, path),
    goals_to_open(Which, At, S2, Goals, Open, Options),
    open_goals(Goals, Open, S2, S, Items, Tail).

open_goals([], _, S0, S, Items, Tail) =>
    S = S0,
    Items = Tail.
open_goals([At-Dict|T], Open, S0, S, Items, Tail) =>
    At = [at(_,Node,_,_)|_],
    table_goal(Node, Goal),
    Path = Dict.path,
    (   memberchk(Path, Open),
        \+ is_claimed(Goal, S0)
    ->  Items = [Dict,open(At,Path)|Items1],
        claim(Goal, Path, S0, S1)
    ;   Items = [Dict|Items1],
        S1 = S0
    ),
    open_goals(T, Open, S1, S, Items1, Tail).

%   goals_to_open(+Which, +At, +S, +Goals, -Paths, +Options)
%
%   Paths are the paths of the Goals below At that must be opened.

goals_to_open(path, _, _, _, Paths, _) =>
    Paths = [].
goals_to_open(all, _, _, Goals, Paths, _) =>
    goal_paths(Goals, _, _, Paths).
goals_to_open(undefined, _, _, Goals, Paths, _) =>
    goal_paths(Goals, _, undefined, Paths).
goals_to_open(decisive, [at(_,Node,_,_)|_], S, Goals, Paths, Options) =>
    child_dict(S, 0, Node, Dict, Options),
    goal_truth(Dict, Truth),
    decisive(Truth, Goals, Paths).

decisive(undefined, Goals, Paths) =>
    goal_paths(Goals, _, undefined, Paths).
decisive(true, [Goal], Paths) =>
    goal_paths([Goal], _, _, Paths).
decisive(true, Goals, Paths) =>
    goal_paths(Goals, true, true, Paths).
decisive(false, Goals, Paths) =>
    goal_paths(Goals, _, true, True),
    (   (   True = [_|_]
        ;   Goals = [_]
        )
    ->  goal_paths(Goals, _, false, False),
        goal_paths(Goals, _, undefined, Undefined),
        append(False, Undefined, Paths)
    ;   Paths = []
    ).

%   goal_paths(+Goals, ?Negated, ?Truth, -Paths)
%
%   Truth is what the goal contributes to the goal above it, i.e., the truth
%   of `not Goal` if Goal is negated.

goal_paths(Goals, Negated, Truth, Paths) :-
    findall(Path,
            ( member(_-Dict, Goals),
              goal_truth(Dict, Truth0),
              (   get_dict(negated, Dict, true)
              ->  Negated = true,
                  negated_truth(Truth0, Truth)
              ;   Negated = false,
                  Truth = Truth0
              ),
              Path = Dict.path
            ), Paths).

negated_truth(true,      false).
negated_truth(false,     true).
negated_truth(undefined, undefined).

goal_truth(Dict, Truth) :-
    (   undefined_dict(Dict)
    ->  Truth = undefined
    ;   get_dict(answer_count, Dict, 0)
    ->  Truth = false
    ;   Truth = true
    ).

%   nearest(+Children, +At, +Negated, +S0, -S, +Options)// is det.
%
%   Produce the selected goals nearest to At as nearest(At, Node, Negated).

nearest(Children, At, Negated, S0, S, Options) -->
    { length(Children, Count) },
    nearest(Children, 1, Count, At, Negated, S0, S, Options).

nearest([], _, _, _, _, S, S, _) -->
    [].
nearest([Node|T], I, Count, At0, Negated, S0, S, Options) -->
    { At = [at(I,Node,I,Count)|At0],
      I2 is I+1
    },
    (   { selected(Node, Options) }
    ->  [nearest(At, Node, Negated)],
        { S1 = S0 }
    ;   { below(At, Node, Children, Negated1, S0, S0a) },
        nearest(Children, At, Negated1, S0a, S1, Options)
    ),
    nearest(T, I2, Count, At0, Negated, S1, S, Options).

%   We must open a tabled negation to find its goal.

below(At, Node, Children, Negated, S0, S) :-
    dd_goal(Node, _:Goal),
    negation(Goal, How),
    !,
    Negated = true,
    (   How == tabled
    ->  go(At, S0, S),
        Children = S.children
    ;   S = S0,
        dd_children(Node, Children, [expand(false)])
    ).
below(_, Node, Children, false, S, S) :-
    dd_children(Node, Children, [expand(false)]).

negation(Goal, _), var(Goal) => fail.
negation(tnot(_), How) => How = tabled.
negation(not_exists(_), How) => How = tabled.
negation(\+(_), How) => How = plain.
negation(_, _) => fail.

selected(Node, Options) :-
    option(select(Which), Options, tabled),
    selected_by(Which, Node).

selected_by(tabled, Node) =>
    is_tabled(Node).
selected_by(predicates(PIs), Node) =>
    dd_goal(Node, Goal),
    goal_predicate(Goal, PI),
    memberchk(PI, PIs).

%   goal_predicate(+Goal, -PI) is semidet.
%
%   PI is the predicate Module:Name/Arity, where Module is where it is
%   defined.

goal_predicate(M0:Goal, PI) :-
    callable(Goal),
    (   predicate_property(M0:Goal, imported_from(M1))
    ->  M = M1
    ;   M = M0
    ),
    functor(Goal, Name, Arity),
    PI = M:Name/Arity.

%   positive(+Goal, -Positive)
%
%   Positive is the goal that is negated by Goal or Goal if this is not a
%   negation.

positive(M0:Goal0, Positive) :-
    strip_module(M0:Goal0, M, Goal),
    (   negation(Goal, _)
    ->  arg(1, Goal, Goal1),
        positive(M:Goal1, Positive)
    ;   Positive = M:Goal
    ).

is_tabled(Node) :-
    child_description(tabled, -, Node, true, []),
    !.

%   table_dicts(+Nearest, +Done, +Parent, +S, -Goals, +Options)
%
%   Goals is a list At-Dict.  Include the same tabled goal only once, e.g.,
%   if several clauses call it.

table_dicts([], _, _, _, Goals, _) =>
    Goals = [].
table_dicts([nearest(_,Node,Negated)|T], Done, Parent, S, Goals, Options),
    table_goal(Node, Goal),
    Goal = _:_,
    member(Goal1-Negated, Done), Goal1 =@= Goal =>
    table_dicts(T, Done, Parent, S, Goals, Options).
table_dicts([nearest(At,Node,Negated)|T], Done, Parent, S, Goals, Options) =>
    table_goal(Node, Goal),
    path_id(At, [], Path),
    table_dict(At, Path, Parent, Negated, S, Dict, Options),
    (   option(undefined(true), Options),
        \+ undefined_dict(Dict)
    ->  Goals = Goals1
    ;   Goals = [At-Dict|Goals1]
    ),
    table_dicts(T, [Goal-Negated|Done], Parent, S, Goals1, Options).

table_dict([at(Step,Node,_,_)|_], Path, Parent, Negated, S, Dict, Options) :-
    child_dict(S, Step, Node, Dict0, Options),
    table_goal(Node, Goal),
    findall(Key-Value,
            (   Key = negated,
                Negated == true,
                Value = true
            ;   Key = seen,
                Goal = _:_,
                claimed(S.tables, Goal, Value),
                Value \== Path
            ), Pairs),
    dict_pairs(Extra, #, [path-Path,parent-Parent|Pairs]),
    Dict = Dict0.put(Extra).

%!  dd_query(+Text, -Term, +Options) is det.
%
%   Translate what a user typed to find goals into Term for dd_find/3.  If
%   Text starts with `=`, `==` or `=@=` it is followed by a pattern that is
%   compared to the goals, optionally followed by a condition.  For example,
%   this finds calls to member/2 on a list with more than 1,000 elements:
%
%       = member(_,L), length(L,N), N > 1000
%
%   This is translated to match(Compare,Pattern,Condition):
%
%     - Compare is one of `=`, `==` or `=@=`.
%     - Pattern is compared to the goal without its module, unless Pattern
%       is a term `Module:Goal`.  In the latter case Module is the module
%       that defines the predicate.
%     - Condition is called after unifying Pattern with the goal.  The goal
%       matches if the first solution of Condition does not instantiate the
%       goal.  So, the above does not match a partial list.   A condition
%       that raises an error because the goal is not sufficiently
%       instantiated or has arguments of the wrong type is false.  Other
%       errors, e.g., for a procedure that does not exist, are passed to the
%       caller of dd_find/3.
%
%   Any other text is translated to text(Text).  This includes text that
%   starts with white space and longer symbols such as ``=..`` and ``=:=``.
%   Options:
%
%     - module(+Module)
%       Module used for the syntax and for calling the condition.  Default
%       is the typein module.
%
%   @error syntax_error(Message) if the pattern is not valid syntax.
%   @error type_error(callable, Term) if Pattern or Condition is not
%   callable.

dd_query(Text, Term, Options) :-
    (   dd_query_prefix(Text, Compare, Rest)
    ->  (   option(module(M), Options)
        ->  true
        ;   '$current_typein_module'(M)
        ),
        read_query(Rest, M, Query),
        query_condition(Query, Pattern, Condition),
        (   var(Pattern)
        ->  true
        ;   must_be(callable, Pattern)
        ),
        must_be(callable, Condition),
        Term = match(Compare, Pattern, M:Condition)
    ;   text_to_string(Text, String),
        Term = text(String)
    ).

%!  dd_query_prefix(+Text, -Compare, -Rest:string) is semidet.
%
%   True if dd_query/3 considers Text to be Compare, one of `=`, `==` or
%   `=@=`, followed by the pattern Rest.  Does not check the syntax of Rest.

dd_query_prefix(Text, Compare, Rest) :-
    text_to_string(Text, String),
    member(Compare, [=@=, ==, =]),
    string_concat(Compare, Rest, String),
    !,
    \+ ( sub_string(Rest, 0, 1, _, Next),
         char_type(Next, prolog_symbol)
       ).

read_query(Text, _, _),
    split_string(Text, "", " \t\n", [""]) =>
    syntax_error(end_of_file).
read_query(Text, M, Query) =>
    term_string(Query, Text, [module(M)]).

query_condition(Query, Pattern, Condition), var(Query) =>
    Pattern = Query,
    Condition = true.
query_condition((Pattern0,Condition0), Pattern, Condition) =>
    Pattern = Pattern0,
    Condition = Condition0.
query_condition(Query, Pattern, Condition) =>
    Pattern = Query,
    Condition = true.

find_text(Text, find_text(Normal, Case)) :-
    (   string_lower(Text, Lower),
        text_to_string(Text, String),
        String == Lower
    ->  Case = false
    ;   Case = true
    ),
    normal_text(Case, Text, Normal).

normal_text(Case, Text, Normal) :-
    split_string(Text, " \t\n", "", Parts),
    atomics_to_string(Parts, Normal0),
    (   Case == true
    ->  Normal = Normal0
    ;   string_lower(Normal0, Normal)
    ).

%   goal_matches(+Term, +Goal) is semidet.
%
%   Term is as for dd_find/3 or the result of find_text/2.

goal_matches(text(Text), Goal) =>
    find_text(Text, Find),
    goal_matches(Find, Goal).
goal_matches(find_text(Text, Case), Goal) =>
    text_of_goal(Goal, String, [max_depth(0)]),
    normal_text(Case, String, Normal),
    once(sub_string(Normal, _, _, _, Text)).
goal_matches(match(Compare, Pattern, Condition), Goal0) =>
    pattern_goal(Pattern, Goal0, Goal),
    \+ \+ ( compare_goal(Compare, Pattern, Goal),
            goal_condition(Condition, Goal)
          ).
goal_matches(Term, Goal), \+ Term \= Goal =>
    true.
goal_matches(Term, _:Goal), \+ Term \= Goal =>
    true.
goal_matches(Term, _:Goal) =>
    atom(Term),
    callable(Goal),
    functor(Goal, Term, _).
goal_matches(_, _) =>
    fail.

pattern_goal(Pattern, Goal0, Goal), nonvar(Pattern), Pattern = _:_ =>
    Goal = Goal0.
pattern_goal(_, _:Goal0, Goal) =>
    Goal = Goal0.
pattern_goal(_, Goal0, Goal) =>
    Goal = Goal0.

compare_goal(=, Pattern, Goal) =>
    Pattern = Goal.
compare_goal(==, Pattern, Goal) =>
    Pattern == Goal.
compare_goal(=@=, Pattern, Goal) =>
    Pattern =@= Goal,
    Pattern = Goal.

%   Using the first solution avoids that e.g., length/2 on a partial list
%   keeps creating longer lists.

goal_condition(_:true, _) =>
    true.
goal_condition(Condition, Goal) =>
    term_variables(Goal, Vars),
    catch(once(Condition), error(Error, Context),
          condition_error(Error, Context)),
    term_variables(Vars, After),
    After == Vars.

%   True if the error is raised because this goal has other arguments than
%   the condition expects.  Fails as this means the condition is false.

condition_error(Error, Context) :-
    (   argument_error(Error)
    ->  fail
    ;   throw(error(Error, Context))
    ).

argument_error(instantiation_error)          => true.
argument_error(uninstantiation_error(_))     => true.
argument_error(type_error(_, _))             => true.
argument_error(domain_error(_, _))           => true.
argument_error(representation_error(_))      => true.
argument_error(evaluation_error(_))          => true.
argument_error(_)                            => fail.

                /*******************************
                *         DESCRIPTION          *
                *******************************/

%!  dd_describe(+Session, -Dict, +Options) is det.
%
%   Describe the current node using only text and numbers.  Dict has the
%   keys below.  Keys are omitted if they do not apply.
%
%     - path, kind, goal, verdict
%     - undefined
%       `true` if this is a proof or answer that is undefined according to
%       the well-founded semantics.
%     - tabled
%       `true` if this is a goal for a tabled predicate.
%     - predicate
%       Predicate of the goal as Module:Name/Arity, where Module is where
%       it is defined.  For a negated goal this is the predicate that is
%       negated.  Only if the option predicate(true) is given, as this is
%       a term.
%     - match
%       `true` if the goal matches the option match(Term).
%     - hidden_match
%       If `goal` is abbreviated and Term of the option match(Term) is
%       text(Text), a list with the offsets in `goal` of the ellipses that
%       hide (part of) a match.  Not present if there are none.
%     - undefined_count
%       Number of answers of a call that are undefined.  Not present if
%       there are none.
%     - combined
%       `true` if this is an answer that combines the results in `children`.
%     - leaf
%       `true` if we know there are no children.  Not present if we must run
%       the goal to find out.
%     - location, called_from
%       Text File:Line for the clause and the call.
%     - question
%       What should be judged.
%     - status, answer_count, answers
%       For a call.  Answers is a list of dicts with keys `step`,
%       `goal` and `undefined`.
%     - bindings
%       List of dicts with keys `name` and `value`.
%     - children
%       List of dicts with keys `step`, `goal`, `verdict`, `undefined`,
%       `trusted`, `tabled`, `leaf`, `status`, `answer_count` and
%       `undefined_count`.
%     - no_children
%       Reasons for not being allowed to find the children.
%     - hides_goals
%       `true` if the result also depends on goals that failed, etc.  Use
%       the step `s` to get these.
%     - callers
%       List of goals, the direct caller first.
%
%   Options:
%
%     - max_depth(+Depth)
%       Limit the depth of terms.  Default is 10.
%     - max_answers(+Count)
%       Maximum number of answers.  Default is 10.
%     - max_children(+Count)
%       Maximum number of children.  Default is 100.  If there are more,
%       `child_count` is the number of children.
%     - predicate(+Boolean)
%       If `true` (default `false`), add the key `predicate` to the node and
%       its children.  This option is also processed by dd_filter/4 and
%       dd_outline/4.
%     - match(+Term)
%       Add the key `match` to the node and its children if they match Term.
%       See dd_find/3 for Term.  This option is also processed by
%       dd_outline/4.

dd_describe(Session, Dict, Options) :-
    dd_current(Session, Node),
    findall(Key-Value, description(Key, Session, Node, Value, Options),
            Pairs),
    dict_pairs(Dict, #, Pairs).

description(path, S, _, Path, _) :-
    dd_path(S, Path).
description(callers, S, _, Callers, Options) :-
    dd_callers(S, Callers0),
    Callers0 \== [],
    findall(Text,
            ( member(caller(Caller,_,_), Callers0),
              goal_text(Caller, Text, Options)
            ), Callers).
description(called_from, _, Node, Text, _) :-
    dd_call_location(Node, Location),
    location_text(Location, Text).
description(location, _, Node, Text, _) :-
    dd_location(Node, Location),
    location_text(Location, Text).
description(question, _, Node, Text, _) :-
    dd_question(Node, Text).
description(answers, _, Node, Answers, Options) :-
    dd_kind(Node, call),
    search_answers(Node, Nodes),
    option(max_answers(Max), Options, 10),
    findall(Dict,
            ( limit(Max, nth1(I, Nodes, Answer)),
              atom_concat(a, I, Step),
              goal_text(Answer, Text, Options),
              Dict0 = #{step:Step, goal:Text},
              (   dd_property(Answer, undefined)
              ->  Dict = Dict0.put(undefined, true)
              ;   Dict = Dict0
              )
            ), Answers).
description(bindings, _, Node, Bindings, Options) :-
    dd_named_bindings(Node, Bindings0),
    findall(#{name:Name, value:Text},
            ( member(Name=Value, Bindings0),
              term_text(Value, Text, Options)
            ), Bindings).
description(children, S, _, Children, Options) :-
    option(max_children(Max), Options, 100),
    findall(Dict,
            ( limit(Max, nth1(I, S.children, Child)),
              child_dict(S, I, Child, Dict, Options)
            ), Children).
description(child_count, S, _, Count, Options) :-
    option(max_children(Max), Options, 100),
    length(S.children, Count),
    Count > Max.
description(no_children, S, _, Why, _) :-
    dd_no_children(S, Why).
description(hides_goals, _, Node, true, _) :-
    dd_hides_goals(Node).
description(Key, S, Node, Value, Options) :-
    child_description(Key, S, Node, Value, Options).

child_dict(S, I, Child, Dict, Options) :-
    findall(K-V, child_description(K, S, Child, V, Options), Pairs),
    dict_pairs(Dict, #, [step-I|Pairs]).

%   Enumerates the keys, so these clauses must not use a cut.

child_description(goal, _, Node, Text, Options) :-
    goal_text(Node, Text, Options).
child_description(kind, _, Node, Kind, _) :-
    dd_kind(Node, Kind).
child_description(undefined, _, Node, true, _) :-
    is_undefined(Node).
child_description(tabled, _, Node, true, _) :-
    dd_goal(Node, Goal),                % the property is lost if we open it
    Goal = _:Plain,
    callable(Plain),
    \+ \+ predicate_property(Goal, tabled).
child_description(predicate, _, Node, PI, Options) :-
    option(predicate(true), Options),
    dd_goal(Node, Goal),
    positive(Goal, Positive),
    goal_predicate(Positive, PI).
child_description(match, _, Node, true, Options) :-
    option(match(Term), Options),
    dd_goal(Node, Goal),
    goal_matches(Term, Goal).
child_description(hidden_match, _, Node, Places, Options) :-
    option(match(Term), Options),
    hidden_match(Term, Node, Places, Options).
child_description(combined, _, Node, true, _) :-
    dd_kind(Node, proof),
    \+ \+ dd_property(Node, combined).
child_description(verdict, S, Node, Verdict, _) :-
    dd_verdict(S, Node, Verdict0),
    (   dd_property(Node, undefined)
    ->  shown_verdict(true, Verdict0, Verdict)
    ;   Verdict = Verdict0
    ).
child_description(status, _, Node, Status, _) :-
    dd_kind(Node, call),
    dd_property(Node, status(Status)).
child_description(answer_count, _, Node, Count, _) :-
    dd_kind(Node, call),
    dd_property(Node, answer_count(Count)).
child_description(undefined_count, _, Node, Count, _) :-
    dd_kind(Node, call),
    search_answers(Node, Answers),
    include(is_undefined, Answers, Undefined),
    length(Undefined, Count),
    Count > 0.
child_description(leaf, _, Node, true, _) :-
    dd_is_leaf(Node).
child_description(trusted, _, Node, true, _) :-
    \+ \+ dd_property(Node, trusted).

is_undefined(Node) :-
    \+ \+ dd_property(Node, undefined).

%!  dd_question(+Node, -Question:string) is det.
%
%   Question is what the user should judge about Node.

dd_question(Node, Question) :-
    (   dd_kind(Node, call)
    ->  search_answers(Node, Answers),
        (   dd_property(Node, status(raised))
        ->  Question = "Should this raise an exception?"
        ;   Answers == []
        ->  Question = "Should this fail?"
        ;   Question = "Are the answers correct and complete?"
        )
    ;   dd_property(Node, undefined)
    ->  Question = "Is it correct that this is undefined?"
    ;   is_contribution(Node)
    ->  Question = "Is it correct that this is one of the results?"
    ;   Question = "Is this correct?"
    ).

location_text(File:Line, Text) :-
    format(string(Text), '~w:~d', [File, Line]).

goal_text(Node, Text, Options) :-
    dd_goal(Node, Goal),
    text_of_goal(Goal, Text, Options).

text_of_goal(Goal0, Text, Options) :-
    printable_goal(Goal0, Goal),
    term_text(Goal, Text, Options).

printable_goal(Goal0, Goal) :-
    strip_user(Goal0, Goal1),
    copy_term(Goal1, Goal, _),
    numbervars(Goal, 0, _, [singletons(true)]).

%!  hidden_match(+Term, +Node, -Places, +Options) is semidet.
%
%   Places are the offsets of the ellipses in the text of the goal of Node
%   (see goal_text/3) that hide at least a part of a match.  To find these we
%   write the goal using the option soft_max_depth(Depth) of write_term/2,
%   which includes the hidden text in the output.

hidden_match(text(Text), Node, Places, Options) =>
    find_text(Text, Find),
    hidden_match(Find, Node, Places, Options).
hidden_match(find_text(Find, Case), Node, Places, Options) =>
    Find \== "",
    dd_goal(Node, Goal0),
    printable_goal(Goal0, Goal),
    term_text(Goal, Text, Options),
    soft_term_text(Goal, Soft, Options),
    text_segments(Soft, Segments),
    Segments = [_,_|_],                 % has an ellipsis
    visible_text(Segments, Text),       % or we cannot use the offsets
    foldl(normal_segment(Case), Segments, Normals, Placed, 0-0, _),
    atomics_to_string(Normals, Full),
    string_length(Find, Len),
    findall(Place, ( member(hidden(Place,Start,End), Placed),
                     From is max(0, Start-Len+1),
                     Size is End+Len-1-From,
                     sub_text(Full, From, Size, Window),
                     once(sub_string(Window, _, _, _, Find))
                   ), Places),
    Places \== [].
hidden_match(_, _, _, _) =>
    fail.

sub_text(String, From, Size, Sub) :-
    string_length(String, Len),
    Size1 is min(Size, Len-From),
    sub_string(String, From, Size1, _, Sub).

%   Segments is a list of visible(Text) and hidden(Text,Label), where Label is
%   what is visible instead of Text.  See "Soft ellipses" in pl-write.c for the
%   syntax.

text_segments(Soft, Segments) :-
    (   split_at(Soft, "\e]8230;", Before, Rest0)
    ->  split_at(Rest0, "\e\\", Hidden0, Rest1),
        split_at(Rest1, "\e]8230;\e\\", Label, Rest),
        hidden_text(Hidden0, Hidden),
        Segments = [visible(Before),hidden(Hidden,Label)|Segments1],
        text_segments(Rest, Segments1)
    ;   Segments = [visible(Soft)]
    ).

split_at(String, Separator, Before, After) :-
    sub_string(String, B, _, A, Separator),
    !,
    sub_string(String, 0, B, _, Before),
    sub_string(String, _, A, 0, After).

%   An ellipsis in hidden text is SO <hidden> US <label> SI.  Delete the
%   labels.  A label has no ellipses.

hidden_text(Text0, Text) :-
    split_string(Text0, "\x0F\", "", Parts0),
    append(Parts1, [Last], Parts0),
    maplist(delete_label, Parts1, Parts2),
    append(Parts2, [Last], Parts3),
    atomics_to_string(Parts3, Text1),
    split_string(Text1, "\x0E\\x1F\", "", Parts),
    atomics_to_string(Parts, Text).

delete_label(Part, Text) :-
    split_string(Part, "\x1F\", "", Parts0),
    append(Parts, [_Label], Parts0),
    atomics_to_string(Parts, Text).

visible_text(Segments, Text) :-
    maplist(segment_label, Segments, Labels),
    atomics_to_string(Labels, Text).

segment_label(visible(Text), Text).
segment_label(hidden(_, Label), Label).

%   Normal is the normalised text.  At and Pos are the offsets in the visible
%   and the normalised text.  The ellipsis is the last character of Label.

normal_segment(Case, Segment, Normal, Placed, At0-Pos0, At-Pos) :-
    segment_label(Segment, Label),
    string_length(Label, LabelLen),
    At is At0+LabelLen,
    arg(1, Segment, Text),
    normal_text(Case, Text, Normal),
    string_length(Normal, Len),
    Pos is Pos0+Len,
    (   Segment = hidden(_,_)
    ->  Place is At-1,
        Placed = hidden(Place, Pos0, Pos)
    ;   Placed = visible
    ).

strip_user(user:Goal, Goal) :-
    !.
strip_user(system:Goal, Goal) :-
    !.
strip_user(Goal, Goal).

%!  dd_named_bindings(+Node, -Bindings) is semidet.
%
%   As dd_bindings/2, but bind the variables that are unbound to
%   '$VAR'(Name).  Bindings is a copy that has no attributes.

dd_named_bindings(Node, Bindings) :-
    dd_bindings(Node, Bindings0),
    copy_term(Bindings0, Bindings, _),
    name_variables(Bindings).

name_variables([]).
name_variables([Name=Var|T]) :-
    (   var(Var)
    ->  Var = '$VAR'(Name)
    ;   true
    ),
    name_variables(T).

term_text(Term, Text, Options) :-
    option(max_depth(Depth), Options, 10),
    text_options(WriteOptions),
    term_string(Term, Text, [max_depth(Depth)|WriteOptions]).

text_options([ quoted(true), portray(true), numbervars(true),
               spacing(next_argument)
             ]).

%   As term_text/3, but include what is hidden.  This is only supported for
%   terminals and if the flag `ellipsis_term` is true.  This flag is created
%   by library(ansi_term).  As flags are local to threads, this thread may not
%   have it.

soft_term_text(Term, Text, Options) :-
    option(max_depth(Depth), Options, 10),
    text_options(WriteOptions),
    (   current_prolog_flag(ellipsis_term, Old)
    ->  true
    ;   Old = false,
        create_prolog_flag(ellipsis_term, Old, [type(boolean)])
    ),
    setup_call_cleanup(
        set_prolog_flag(ellipsis_term, true),
        with_output_to(string(Text),
                       write_soft(Term, [soft_max_depth(Depth)|WriteOptions])),
        set_prolog_flag(ellipsis_term, Old)).

write_soft(Term, Options) :-
    set_stream(current_output, tty(true)),
    write_term(Term, Options).

                /*******************************
                *        SHARED SESSIONS       *
                *******************************/

:- dynamic
    shared_session/2.                   % Id, Engine

%!  dd_open(:Goal, +Options, -Id, -Reply) is det.
%
%   Record Goal and create a shared session for its first answer, or for
%   the search if there is no answer or an exception.  Reply is the same as
%   for dd_request/3.  Options are passed to record_proof/3 and
%   dd_describe/3.  In addition:
%
%     - mode(+Mode)
%       Use `search` to start with the search.

dd_open(Goal, Options, Id, Reply) :-
    engine_create(Reply0, serve(Goal, Options, Reply0), Engine),
    flag('$ddebug_session', Id0, Id0+1),
    Id is Id0+1,
    asserta(shared_session(Id, Engine)),
    catch(engine_next(Engine, Reply), Ex,
          ( retractall(shared_session(Id, _)),
            throw(Ex)
          )).

%!  dd_request(+Id, +Request, -Reply) is det.
%
%   Send Request to a shared session.  If this raises an exception, e.g.,
%   because it is interrupted, the session is destroyed.
%    Reply is a dict as described with
%   dd_describe/3, extended with the keys below.   If the request cannot be
%   satisfied, Reply only has the key `error`.
%
%     - event
%       One of `answer` (new proof), `search` (there are no (more)
%       answers) or the result `Next` from dd_judge/4.
%     - exception
%       Message if the goal raised an exception.
%
%   Request is one of
%
%     - show
%     - move(Move)
%       See dd_move/3.
%     - judge(Verdict)
%       See dd_judge/4.
%     - judge(Verdict, Reason)
%       See dd_judge/5.
%     - verdicts
%       The reply has a key `verdicts`, a list of dicts with the keys
%       `kind`, `goal`, `verdict` and `reason`.  See dd_verdicts/2.
%     - undo
%     - find(Term)
%       The reply has a key `hits`, a list of dicts with the keys `path` and
%       `goal`.
%     - next
%       Go to the next answer of the goal.  Verdicts are preserved.

dd_request(Id, Request, Reply) :-
    must_be(nonvar, Request),
    (   shared_session(Id, Engine)
    ->  catch(engine_post(Engine, Request, Reply), Ex,
              ( retractall(shared_session(Id, _)),
                throw(Ex)
              ))
    ;   existence_error(ddebug_session, Id)
    ).

%!  dd_close(+Id) is det.
%
%   Destroy a shared session.

dd_close(Id) :-
    (   retract(shared_session(Id, Engine))
    ->  engine_destroy(Engine)
    ;   existence_error(ddebug_session, Id)
    ).

%   Runs in the engine.  Each solution is a reply.  The request for the
%   next one is available using engine_fetch/1.

serve(Goal, Options, Reply) :-
    select_option(mode(Mode), Options, Options1, auto),
    State = state([], proof),
    (   Mode \== search,
        catch(record_proof(Goal, Proof, Options1), Ex, true),
        (   var(Ex)
        ->  dd_start(Proof, Node),
            serve_node(Node, answer, State, Options1, Reply)
        ;   !,
            message_to_string(Ex, Msg),
            serve_search(Goal, State, Options1, Reply0),
            Reply = Reply0.put(exception, Msg)
        )
    ;   serve_search(Goal, State, Options1, Reply)
    ).

serve_search(Goal, State, Options, Reply) :-
    nb_setarg(2, State, search),
    replay(Goal, [], record_search(Goal, Root, Options), Options),
    dd_start(Root, Node),
    serve_node(Node, search, State, Options, Reply).

serve_node(Node, Event, State, Options, Reply) :-
    dd_session(Node, Options, S0),
    arg(1, State, Judged),
    S1 = S0.put(judged, Judged),
    (   reply(S1, Event, Options, Reply)
    ;   serve_requests(S1, State, Options, Reply)
    ).

serve_requests(S0, State, Options, Reply) :-
    engine_fetch(Request),
    (   Request == next,
        arg(2, State, proof)
    ->  nb_setarg(1, State, S0.judged),
        fail
    ;   catch(request(Request, S0, S, Options, Reply0), Ex, true),
        (   var(Ex)
        ->  true
        ;   Ex = unwind(_)
        ->  throw(Ex)
        ;   message_to_string(Ex, Msg),
            S = S0,
            Reply0 = #{error:Msg}
        )
    ->  (   Reply = Reply0
        ;   serve_requests(S, State, Options, Reply)
        )
    ;   failed_request(Request, Msg),
        Reply = #{error:Msg}
    ;   serve_requests(S0, State, Options, Reply)
    ).

failed_request(next, Msg) => Msg = "No more answers".
failed_request(undo, Msg) => Msg = "There are no verdicts".
failed_request(_, Msg)    => Msg = "No such node".

request(next, _, _, _, _) =>
    fail.
request(show, S0, S, Options, Reply) =>
    S = S0,
    dd_describe(S, Reply, Options).
request(move(Move), S0, S, Options, Reply) =>
    dd_move(Move, S0, S),
    dd_describe(S, Reply, Options).
request(judge(Verdict), S0, S, Options, Reply) =>
    dd_judge(Verdict, S0, S, Event),
    reply(S, Event, Options, Reply).
request(judge(Verdict,Reason), S0, S, Options, Reply) =>
    dd_judge(Verdict, Reason, S0, S, Event),
    reply(S, Event, Options, Reply).
request(verdicts, S0, S, Options, Reply) =>
    S = S0,
    dd_verdicts(S, Verdicts),
    findall(#{kind:Kind, goal:Text, verdict:Verdict, reason:Reason},
            ( member(verdict(Kind,Goal,Verdict,Reason), Verdicts),
              text_of_goal(Goal, Text, Options)
            ), Dicts),
    Reply = #{verdicts:Dicts}.
request(undo, S0, S, Options, Reply) =>
    dd_undo(S0, S),
    dd_describe(S, Reply, Options).
request(find(Term), S0, S, Options, Reply) =>
    S = S0,
    dd_find(Term, S, Hits),
    maplist(describe_hit(S, Options), Hits, Dicts),
    Reply = #{hits:Dicts}.
request(Request, _, _, _, _) =>
    must_be(oneof([show,move(_),judge(_),judge(_,_),verdicts,
                   undo,find(_),next]), Request).

describe_hit(S, Options, Steps-Node, #{path:Path, goal:Text}) :-
    dd_path_below(S, Steps, Path),
    goal_text(Node, Text, Options).

reply(S, Event, Options, Reply) :-
    dd_describe(S, Reply0, Options),
    Reply = Reply0.put(event, Event).
