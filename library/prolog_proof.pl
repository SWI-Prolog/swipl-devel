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


:- module(prolog_proof,
          [ record_proof/2,             % :Goal, -Proof
            record_proof/3,             % :Goal, -Proof, +Options
            replay_hazard/2,            % :PredicateIndicator, +Hazard
            replay/4,                   % +For, +Hazards, :Goal, +Options
            proof_goal/2,               % +Proof, -Goal
            proof_children/2,           % +Proof, -Children
            proof_children/3,           % +Proof, -Children, +Options
            proof_clause/2,             % +Proof, -ClauseRef
            proof_call_pc/3,            % +Proof, -ClauseRef, -PC
            proof_property/2,           % +Proof, ?Property
            proof_open/3,               % +Proof0, -Proof, +Options
            table_proof/3,              % +Table, ?Answer, -Proof
            table_proof/4,              % +Table, ?Answer, -Proof, +Options
            proof_tables/1,             % -Tables
            print_proof/1,              % +Proof
            print_proof/2,              % +Proof, +Options
                                        % Shared with prolog_proof_search
            negated_goal/2,             % +Goal0, -Goal
            table_answer/4,             % +Table, -Variant, ?Answer, -Condition
            moded_goal/2,               % +Goal, -General
            combines_answers/1,         % +Goal
            proof_leaf/2,               % +Goal, -Proof
            record_proof_/3,            % :Goal, -Proof, +Root
            proof_recorder/2,           % -Root, +Options
            recorded_hazards/2,         % +Root, -Hazards
            refused_hazards/3,          % +Hazards, -Refused, +Options
            proof_root/3,               % +MaxNodes, +Search, -Root
            proof_info_property/4       % ?Property, +Info, +Id, +Calls
          ]).

/** <module> Record the proof tree of a goal

This library records how a goal was proved.  This is the basis for
explaining answers and for finding the clause that is responsible for a
wrong answer (_declarative debugging_).

The recorder is part of the virtual machine.  It does not run the program
in debug mode, so last call optimization is preserved.  Recording and
profiling cannot be combined.  The proof is created on the stacks.
Failed branches are discarded by backtracking.

A proof is a tree of nodes.  Nodes are opaque.  Use the predicates of
this library to access them.  The following is recorded:

  - All calls to user predicates that contributed to the answer.
  - Calls from user predicates to _trusted_ predicates, i.e., predicates
    defined in C or in a system or library module.  Calls made by
    trusted predicates are not recorded, except for calls to user
    predicates.  The latter are children of the trusted predicate.
  - Calls to tabled predicates, but not how their answers were derived.
    See proof_open/3.

The goals in the tree are not copied.  They share variables with the
recorded goal and are thus instantiated by the remainder of the
computation.

The size of the tree is limited.  If there are too many nodes, the deepest
ones are discarded.  The children of the remaining nodes are created if
needed by proving the goal of the node again.  This does not work for
goals that, for example, read input.  See proof_children/3 and
replay_hazard/2.

Not recorded are inlined goals (e.g., arithmetic if the flag `optimise`
is `true`, and unification), and goals that left no trace because they
were called to fail or to find all answers:  a failed condition, `\+ Goal`
and findall/3 have no children.  Use library(prolog_proof_search) for
these.
*/


:- autoload(library(apply), [maplist/2, maplist/3, partition/4]).
:- autoload(library(lists), [member/2, memberchk/2, subtract/3]).
:- autoload(library(option), [option/2, option/3]).
:- autoload(library(prolog_code), [pi_head/2]).
:- autoload(library(error), [must_be/2, permission_error/3]).

:- meta_predicate
    record_proof(0, -),
    record_proof(0, -, +),
    record_proof_(0, -, +),
    replay_hazard(:, +),
    replay(+, +, 0, +),
    discard_output(0).

%!  record_proof(:Goal, -Proof) is nondet.
%!  record_proof(:Goal, -Proof, +Options) is nondet.
%
%   Run Goal as call/1 and unify Proof with the root of the proof  tree.
%   The root represents Goal itself. Its   children are the user goals
%   and trusted goals called by Goal.   Recording stops if Goal succeeds,
%   fails or raises an exception and is resumed when backtracking into
%   Goal.  Options:
%
%     - max_nodes(+Count)
%       Keep at most about Count nodes.  Default is 100,000.  The goal and
%       its children are always kept.
%
%   @error permission_error(record, proof, Tool) if Tool is active, one of
%   `profile` or `proof`.

record_proof(Goal, Proof) :-
    record_proof(Goal, Proof, []).

record_proof(Goal, Proof, Options) :-
    proof_recorder(Root, Options),
    record_proof_(Goal, Proof, Root).

%   proof_recorder(-Root, +Options) is det.
%   record_proof_(:Goal, -Proof, +Root) is nondet.
%   recorded_hazards(+Root, -Hazards) is det.
%
%   Same as record_proof/3, but allow for getting the hazards of all calls
%   after the goal failed or raised an exception.  Not a PlDoc comment as
%   these are only exported for library(prolog_ddebug).

proof_recorder(Root, Options) :-
    option(max_nodes(MaxNodes), Options, 100 000),
    must_be(between(1, 1 000 000 000), MaxNodes),
    proof_root(MaxNodes, [], Root).

recorded_hazards(Root, Hazards) :-
    arg(5, Root, Info),
    findall(Hazard, proof_info_property(hazard(Hazard), Info, 0, 0), Hazards).

record_proof_(Goal, Proof, Root) :-
    Goal = M:Plain,
    '$proof_start'(Root),
    call(Goal),
    '$proof_stop'(Root, Tip, Calls, Det),
    (   Det == true
    ->  !
    ;   true
    ),
    Proof = '$proof'(Plain, M, [], 0, Tip, [], [], 0, 0, Calls,
                     Undefined),
    root_undefined(Tip, Undefined).

%   A sequence of goals is undefined if one of them is.

root_undefined([], []) :-
    !.
root_undefined(Node, Undefined) :-
    (   proof_property(Node, undefined)
    ->  Undefined = undefined
    ;   arg(6, Node, Previous),
        root_undefined(Previous, Undefined)
    ).

%   proof_root(+MaxNodes, +Search, -Root) is det.
%
%   Root is the argument for '$proof_start'/1.  Search is `[]` to only
%   record the proof.  This term is modified destructively.  Not a PlDoc
%   comment as this is only exported for library(prolog_proof_search).

proof_root(MaxNodes, Search, Root) :-
    MaxDepth = 1 000 000 000,
    functor(Root, '$proof_root', 5),
    arg(1, Root, []),
    arg(2, Root, MaxNodes),
    arg(3, Root, MaxDepth),
    arg(4, Root, Search),
    arg(5, Root, 0).

%!  proof_goal(+Proof, -Goal) is det.
%
%   Goal is the qualified goal of this  node. For transparent predicates
%   the qualification is the context module.

proof_goal('$proof'(Goal, M, _,_,_,_,_,_,_,_,_), M:Goal).

%!  proof_children(+Proof, -Children:list) is det.
%!  proof_children(+Proof, -Children:list, +Options) is det.
%
%   Children are the nodes for the calls made  by  Proof, in the order in
%   which they were called.   If the children are not available (see the
%   property `cut`), prove the goal again. The goal is instantiated as in
%   the proof.  It runs inside snapshot/1, so changes to the database are
%   undone, and output to `current_output` is discarded.  Options:
%
%     - expand(+Boolean)
%       If `false` (default `true`), do not prove goals again.  Children
%       is `[]` if the children are not available.
%     - hazards(+List)
%       Prove goals again if they have only the given hazards.  Default
%       is `[database,output,random,unstable]`.  See replay_hazard/2.
%     - max_nodes(+Count)
%       Passed to record_proof/3.
%
%   A tabled goal has no children.  See proof_open/3.
%
%   Note that for programs that do not only depend on their  arguments we
%   may find another proof for the same goal.
%
%   @error permission_error(replay(Hazards), goal, Goal) if Goal has
%   hazards that do not allow for proving it again.
%   @error permission_error(replay(different), goal, Goal) if Goal cannot
%   be proved again with the same result.

proof_children(Proof, Children) :-
    proof_children(Proof, Children, []).

proof_children(Proof, Children, Options) :-
    proof_property(Proof, cut),
    !,
    (   option(expand(true), Options, true)
    ->  expand(Proof, Children0, Options)
    ;   Children0 = []
    ),
    Children = Children0.
proof_children(Proof, Children, _) :-
    arg(5, Proof, Tip),
    siblings(Tip, [], Children0),
    Children = Children0.

expand(Proof, Children, Options) :-
    proof_goal(Proof, Goal),
    findall(Hazard, proof_property(Proof, hazard(Hazard)), Hazards),
    copy_term(Goal, Copy),
    (   replay(Goal, Hazards,
               ( record_proof(Copy, Again, Options),
                 Copy =@= Goal
               ), Options)
    ->  proof_children(Again, [Node]),
        (   proof_property(Node, cut)
        ->  Children = []               % budget is too small
        ;   proof_children(Node, Children)
        )
    ;   permission_error(replay(different), goal, Goal)
    ).

%!  replay(+For, +Hazards, :Goal, +Options) is semidet.
%
%   Run once(Goal), which runs the recorded goal For  again. Hazards are
%   the hazards of For.  Goal runs in snapshot/1 and  its output is
%   discarded. Options processed is hazards(List), see proof_children/3.
%
%   @error permission_error(replay(Bad), goal, For) if Hazards has members
%   that are not allowed.

replay(For, Hazards, Goal, Options) :-
    refused_hazards(Hazards, Bad, Options),
    (   Bad == []
    ->  '$tbl_delay_list'(Delays),
        discard_output(snapshot(Goal)),
        '$tbl_set_delay_list'(Delays)   % Goal may be undefined
    ;   permission_error(replay(Bad), goal, For)
    ).

%   Refused are the Hazards that do not allow for running a goal again.  Not
%   a PlDoc comment as this is only exported for library(prolog_ddebug).

refused_hazards(Hazards, Refused, Options) :-
    option(hazards(Allowed), Options, [database,output,random,unstable]),
    subtract(Hazards, Allowed, Refused).

discard_output(Goal) :-
    current_output(Old),
    setup_call_cleanup(
        ( open_null_stream(Out),
          set_output(Out)
        ),
        once(Goal),
        ( set_output(Old),
          close(Out)
        )).

siblings([], Children, Children) :-
    !.
siblings(Node, Children0, Children) :-
    arg(6, Node, Previous),
    siblings(Previous, [Node|Children0], Children).

%!  proof_clause(+Proof, -ClauseRef) is semidet.
%
%   ClauseRef is the clause used to prove the goal. Fails for the root and
%   for trusted predicates.

proof_clause(Proof, Clause) :-
    arg(3, Proof, Clause),
    blob(Clause, clause).

%!  proof_call_pc(+Proof, -ClauseRef, -PC) is semidet.
%
%   The goal of Proof was called from  ClauseRef and returns to PC. Fails
%   if the goal is not called from the body of a recorded clause.

proof_call_pc(Proof, Clause, PC) :-
    arg(4, Proof, PC),
    PC > 0,
    arg(7, Proof, Parent),
    compound(Parent),
    proof_clause(Parent, Clause).

%!  proof_property(+Proof, ?Property) is nondet.
%
%   True when Property is a property of the node.  Defined properties:
%
%     - trusted
%       Predicate is trusted.
%     - tabled
%       Predicate is tabled.  The derivation is not recorded.
%     - undefined
%       The goal is undefined according to the well-founded semantics, i.e.,
%       it depends on tabled goals that are undefined.
%     - combined
%       This is the answer of a table that combines several results, for
%       example using the mode `sum`.  Its children are the results that were
%       combined.  See table_proof/3.
%     - contribution
%       This is a child of a node that has the property `combined`.
%     - cut
%       The children of this node were not kept.  They are created on
%       demand by proof_children/2.
%     - hazard(Hazard)
%       This call or a call below it has this hazard.  This includes
%       calls that failed.  See replay_hazard/2.
%     - depth(Depth)
%       Depth in the tree.  The root has depth 0.  If the children of a
%       node are the result of proving it again, the depth starts from
%       there.
%     - id(Id)
%       Number of the call since recording started, counting from 1.
%       Includes calls that failed.  Not available for the root.
%     - calls(Count)
%       Number of calls made below this one, including calls that failed.
%       Calls that were too deep to be recorded are only counted if they
%       call a user predicate.

proof_property(Proof, undefined) :-
    arg(11, Proof, undefined).
proof_property(Proof, combined) :-
    arg(3, Proof, combined).
proof_property(Proof, contribution) :-
    arg(7, Proof, contribution).
proof_property(Proof, Property) :-
    arg(8, Proof, Info),
    arg(9, Proof, Id),
    arg(10, Proof, Calls),
    proof_info_property(Property, Info, Id, Calls).

%   proof_info_property(?Property, +Info, +Id, +Calls) is nondet.
%
%   Property is a property that follows from the depth and flags in Info,
%   the number Id of a call and the number of calls it made.  Not a PlDoc
%   comment as this is only exported for library(prolog_proof_search).

proof_info_property(trusted, Info, _, _) :-
    Info /\ 0b001 =\= 0.
proof_info_property(tabled, Info, _, _) :-
    Info /\ 0b010 =\= 0.
proof_info_property(cut, Info, _, _) :-
    Info /\ 0b100 =\= 0.
proof_info_property(hazard(Hazard), Info, _, _) :-
    hazard_bit(Hazard, Bit),
    Info /\ (1<<Bit) =\= 0.
proof_info_property(depth(Depth), Info, _, _) :-
    Depth is Info>>10.
proof_info_property(id(Id), Info, Id, _) :-
    Info =\= 0.
proof_info_property(calls(Count), _, _, Count).

%   Keep consistent with P_HAZARD_* in pl-incl.h and PRF_HAZARD_SHIFT in
%   pl-ddebug.c

hazard_bit(database, 3).
hazard_bit(global,   4).
hazard_bit(input,    5).
hazard_bit(output,   6).
hazard_bit(external, 7).
hazard_bit(random,   8).
hazard_bit(unstable, 9).

%!  table_proof(+Table, ?Answer, -Proof) is nondet.
%!  table_proof(+Table, ?Answer, -Proof, +Options) is nondet.
%
%   Proof is a node that explains Answer, an answer of Table.  Table is an
%   answer trie as returned by current_table/2.  Answer is a qualified goal.
%   On backtracking we get the other answers of Table, each with a single
%   proof.
%
%   The proof is not stored with the table.  We run the clauses of the
%   predicate again until they produce Answer.  Tabled goals called by the
%   clauses get their answers from their tables and are leaves of the proof.
%   Options are the same as for proof_children/3.  As we do not know the
%   hazards of the clauses, they are run without checking replay_hazard/2.
%
%   If Answer is undefined according to the well-founded semantics, Proof is
%   for a clause whose body is undefined, i.e., some goals in it are undefined
%   (see proof_property/2) and the others are true.  Other clauses may be
%   undefined as well.
%
%   If the table has modes that combine results, such as `sum` and `lattice`,
%   there may be no clause that gives Answer.  In that case Proof has the
%   property `combined` and its children are the results of the clauses
%   that, when combined, give Answer.  Results that do not change the
%   combination are not included.  For example, if `total(6)` combines 1 and
%   5, the children are the proofs of `total(1)` and `total(5)`.
%
%   Proof does not use Answer itself.  If tables depend on each other,
%   opening the leaves of the proof one by one may still lead back to Answer.
%   For undefined goals this only happens through negation, i.e., tnot/1. For
%   true ones this is avoided using the option below.
%
%     - tables(+Tables)
%       Prefer a proof that only uses answers that were found before Answer
%       when evaluating the goal.  This includes the answers of incomplete
%       tables that were used to find Answer first. Tables is created by
%       proof_tables/1 and must be the same when opening the leaves of the
%       proof.  If there is no such proof, act as without this option.  This
%       happens for moded tables if the proof uses a value that was replaced
%       later.
%
%   @error permission_error(explain(incomplete), table, Table) if Table is
%   not complete.
%   @error permission_error(explain(restraint), goal, Answer) if Answer is
%   undefined because the table is incomplete due to a restraint, such as
%   `max_answers`.
%   @error permission_error(explain(circular), goal, Answer) if all proofs
%   we found use Answer.
%   @error permission_error(replay(different), goal, Answer) if running the
%   clauses does not produce Answer.  This may be due to changes of the data
%   or because a combined answer used values that were replaced later.

table_proof(Table, Answer, Proof) :-
    table_proof(Table, Answer, Proof, []).

table_proof(Table, Answer, Proof, Options) :-
    '$tbl_table_status'(Table, Status),
    (   Status == complete
    ->  true
    ;   permission_error(explain(incomplete), table, Table)
    ),
    table_answer(Table, Variant, Answer, Condition),
    (   Condition == true
    ->  answer_proof(Variant, Answer, Proof0, Options)
    ;   undefined_proof(Variant, Answer, Proof0, Options)
    ),
    Proof = Proof0.

%!  table_answer(+Table, -Variant, ?Answer, -Condition) is nondet.
%
%   Answer is an answer of Table, which is the table for Variant. Condition
%   is `true` if Answer is true and describes why it is undefined otherwise.
%   Does not call Answer as this may create a new table.

table_answer(Table, Variant, Answer, Condition) :-
    table_goal(Table, Variant, _, _),
    table_goal(Table, Answer, Skeleton, Moded),
    (   no_modes(Moded)
    ->  '$tbl_answer'(Table, Skeleton, Condition)
    ;   '$tbl_answer'(Table, Skeleton, Moded, Condition)
    ).

table_goal(Table, M:Goal, Skeleton, Moded) :-
    '$tbl_table_status'(Table, _, M:NonModed, Skeleton),
    M:'$table_mode'(Goal, NonModed, Moded).

no_modes(Moded) :-
    '$tbl_trienode'(NoModes),
    Moded == NoModes.

%!  proof_open(+Proof0, -Proof, +Options) is det.
%
%   Proof is the same as Proof0, but has the clause and children if Proof0 is
%   a tabled goal.  Any complete table that has the answer may be used, also
%   if this is not the table that was used by the recorded goal.  If the
%   answer has several proofs, this may not be the one that was found first.
%   If Proof0 is not a tabled goal, Proof is Proof0.
%
%   This is not done by proof_children/3 because opening all goals may not
%   terminate if tables depend on each other.
%
%   @error permission_error(explain(no_table), goal, Goal) if there is no
%   such table.
%   @error See table_proof/3 for other errors.

proof_open(Leaf, Proof, Options) :-
    tabled_leaf(Leaf),
    !,
    proof_goal(Leaf, Goal),
    (   answer_table(Goal, Table)
    ->  true
    ;   permission_error(explain(no_table), goal, Goal)
    ),
    copy_term(Goal, Copy),
    once(( table_proof(Table, Copy, Opened, Options),
           Copy =@= Goal )),
    Goal = Copy,
    Leaf   = '$proof'(Plain,M,_,PC,_,Previous,Parent,Info0,Id,_,_),
    Opened = '$proof'(_,_,Clause,_,Children,_,_,Info1,_,Calls,Undefined),
    Info is Info0 \/ (Info1 /\ 0b100),
    Proof = '$proof'(Plain,M,Clause,PC,Children,Previous,Parent,Info,Id,Calls,
                     Undefined).
proof_open(Proof, Proof, _).

%   proof_leaf(+Goal, -Leaf) is det.
%
%   Leaf is the node for a tabled goal that is not part of a proof.  Not a
%   PlDoc comment as this is only exported for library(prolog_diagnose).

proof_leaf(M:Plain, '$proof'(Plain,M,[],0,[],[],[],Info,0,0,[])) :-
    Info is (1<<10) \/ 0b010.

%   Tabled goal as it was recorded, i.e., not opened.

tabled_leaf(Proof) :-
    arg(3, Proof, []),
    arg(8, Proof, Info),
    Info /\ 0b010 =\= 0.

%   Find a complete table that has the answer Goal.  Prefer tables where
%   this is true over those where it is undefined.

answer_table(Goal, Table) :-
    findall(Condition-Table0,
            ( candidate_table(Goal, Table0),
              '$tbl_table_status'(Table0, complete),
              copy_term(Goal, Answer),
              table_answer(Table0, _, Answer, Condition0),
              Answer =@= Goal,
              (   Condition0 == true
              ->  Condition = true
              ;   Condition = undefined
              )
            ), Pairs),
    (   memberchk(true-Table1, Pairs)
    ->  Table = Table1
    ;   Pairs = [_-Table|_]
    ).

%   Table is the table for Goal or a more general goal.

candidate_table(M:Goal, Table) :-
    M:'$table_mode'(Goal, NonModed, _),
    !,
    (   '$tbl_local_variant_table'(Variants)
    ;   '$tbl_global_variant_table'(Variants)
    ),
    copy_term(NonModed, General),
    trie_gen(Variants, M:General, Table),
    '$tbl_table_status'(Table, _, M:Variant, _),
    subsumes_term(Variant, NonModed).

answer_proof(Variant, Answer, Proof, Options) :-
    combines_answers(Answer),
    combined_proof(Variant, Answer, Proof, Options),
    !.
answer_proof(Variant, Answer, Proof, Options) :-
    option(tables(Tables), Options),
    ask_tables(Tables, explain(Variant, Answer), link(Linked, Serial, Premises)),
    member(Required, [Premises, []]),
    replay(Answer, [],
           ( implementation_proof(Linked, Answer, true, Proof, Options),
             tabled_goals(Proof, Goals, Options),
             linked(Goals, Required),
             maplist(older(Serial, Tables), Goals)
           ), Options),
    !.
answer_proof(Variant, Answer, Proof, Options) :-
    any_proof(Variant, Answer, true, Proof, Options).

%   any_proof(+Variant, +Answer, +Truth, -Proof, +Options) is det.
%
%   Proof is the first one that does not use Answer.

any_proof(Variant, Answer, Truth, Proof, Options) :-
    Found = found(different),
    (   replay(Answer, [],
               ( implementation_proof(Variant, Answer, Truth, Proof, Options),
                 (   circular(Proof, Answer, Options)
                 ->  nb_setarg(1, Found, circular),
                     fail
                 ;   true
                 )
               ), Options)
    ->  true
    ;   arg(1, Found, circular)
    ->  permission_error(explain(circular), goal, Answer)
    ;   permission_error(replay(different), goal, Answer)
    ).

%   Run the clauses for the variant.  Running them for the answer calls
%   other variants of the tabled goals in the body.  Answer is an instance of
%   what we get if the program made it more specific afterwards.  Truth is
%   one of `true` or `undefined`.

implementation_proof(Variant, Answer, Truth, Proof, Options) :-
    copy_term(Variant, Copy),
    Copy = M:_,
    '$wrapped_implementation'(Copy, table, Implementation),
    record_proof(M:Implementation, Root, Options),
    proof_truth(Root, Truth),
    subsumes_term(Copy, Answer),
    Copy = Answer,
    proof_children(Root, [Proof], Options).

proof_truth(Proof, Truth) :-
    (   proof_property(Proof, undefined)
    ->  Truth = undefined
    ;   Truth = true
    ).

%   True when Proof uses Answer.

circular(Proof, Answer, Options) :-
    tabled_goal(Proof, Goal, _, Options),
    Goal =@= Answer,
    !.

tabled_goals(Proof, Goals, Options) :-
    findall(Goal, tabled_goal(Proof, Goal, _, Options), Goals).

%   Goal is a tabled goal or tnot(TabledGoal) used by Proof and Node is its
%   node.  Enumerates in the order in which they were called.

tabled_goal(Proof, Goal, Node, Options) :-
    proof_children(Proof, Children, Options),
    member(Child, Children),
    proof_goal(Child, Goal0),
    (   proof_property(Child, tabled)
    ->  Goal = Goal0,
        Node = Child
    ;   negated_goal(Goal0, Negated)
    ->  Goal = tnot(Negated),
        Node = Child
    ;   tabled_goal(Child, Goal, Node, Options)
    ).

%   negated_goal(+Goal, -Negated) is semidet.
%
%   Goal is true because the qualified goal Negated is false.  Not a PlDoc
%   comment as this is only exported for library(prolog_diagnose).

negated_goal(M:Goal0, Negated) :-
    callable(Goal0),
    (   Goal0 = tnot(Goal)
    ;   Goal0 = not_exists(Goal)
    ),
    !,
    strip_module(M:Goal, M1, Plain),
    Negated = M1:Plain.

%   linked(+Goals, +Premises) is semidet.
%
%   True when the tabled goals Goals include Premises, in this order.  Other
%   goals called a complete table.

linked(_, []) =>
    true.
linked([G|T], [P|PT]), G =@= P =>
    linked(T, PT).
linked([_|T], Premises) =>
    linked(T, Premises).
linked([], _) =>
    fail.

%   True when we knew that Goal is true before the answer with number Serial.
%   This ensures that following the proofs of the goals always ends.

older(Serial, Tables, Goal) :-
    ask_tables(Tables, serial(Goal), serial(Older)),
    Older < Serial.

                /*******************************
                *        COMBINED ANSWERS      *
                *******************************/

%   moded_goal(:Goal, -General) is semidet.
%
%   Goal is a goal on a table with modes, such as `min` or `sum`.  General
%   is the same goal, where the arguments that have a mode are unbound.  Not
%   a PlDoc comment as this is only exported for related libraries.

moded_goal(M0:Goal, M0:General) :-
    '$get_predicate_attribute'(M0:Goal, tabled, 1),
    table_module(M0:Goal, M),
    M:'$table_mode'(Goal, NonModed, Moded),
    \+ no_modes(Moded),
    !,
    copy_term(NonModed, Copy),
    M:'$table_mode'(General, Copy, _).

table_module(Goal, M) :-
    (   predicate_property(Goal, imported_from(M0))
    ->  M = M0
    ;   strip_module(Goal, M, _)
    ).

%   combines_answers(:Answer) is semidet.
%
%   True if the table may combine results rather than selecting one of them.
%   This is the case for sum/3, user defined lattices and if multiple
%   arguments have a mode, as each is updated independently.  Not a PlDoc
%   comment as this is only exported for library(prolog_ddebug).

combines_answers(M0:Goal) :-
    moded_goal(M0:Goal, _),
    table_module(M0:Goal, M),
    clause(M:'$table_update'(Goal, _, _, _), Body),
    !,
    \+ selects(Body).

selects((_->_;_)).                      % po(Pred)
selects(_:Goal) :-
    selects(Goal).
selects('$tabling':Goal) :-
    functor(Goal, Name, 3),
    memberchk(Name, [first,last,min,max]).

%   combined_proof(+Variant, +Answer, -Proof, +Options) is semidet.
%
%   Combine the results of all clauses.  We start with the results that do
%   not depend on tables, such that these are shown if tables depend on each
%   other.  Results that depend on goals that became true after Answer are
%   only used if we need them.  Fails if this does not give Answer.  This
%   happens if tables depend on each other and combining a result twice
%   matters.

combined_proof(Variant, Answer, Proof, Options) :-
    (   option(tables(Tables), Options)
    ->  ask_tables(Tables, explain(Variant, Answer), link(_, Serial, _)),
        Than = older(Serial, Tables)
    ;   Than = any
    ),
    replay(Answer, [],
           findall(part(Rank, Value, Part),
                   contribution(Variant, Answer, Than, Rank, Value, Part,
                                Options),
                   Parts0), Options),
    sort(1, @=<, Parts0, Parts1),
    partition(older_part, Parts1, Older, _),
    (   contributing(Older, Answer, Proofs)
    ->  true
    ;   contributing(Parts1, Answer, Proofs)
    ),
    (   Proofs = [Proof]
    ->  true
    ;   combined_node(Answer, Proofs, Proof)
    ).

older_part(part(Rank, _, _)) :-
    Rank < 2.

%   Enumerate the results of the clauses.  Rank is 0 if the result does not
%   depend on tables, 1 if it only depends on goals older than Answer and 2
%   otherwise.

contribution(Variant, Answer, Than, Rank, Value, Part, Options) :-
    Answer = M:Plain,
    copy_term(Variant, Copy),
    Copy = M:Head,
    copy_term(Plain, Plain1),
    M:'$table_mode'(Plain1, NonModed, _),
    '$wrapped_implementation'(Copy, table, Implementation),
    record_proof(M:Implementation, Root, Options),
    proof_truth(Root, true),
    M:'$table_mode'(Head, NonModed1, Value),
    NonModed1 =@= NonModed,
    proof_children(Root, [Part], Options),
    tabled_goals(Part, Goals, Options),
    \+ ( member(Goal, Goals),
         Goal =@= Answer
       ),
    contribution_rank(Goals, Than, Rank).

contribution_rank([], _, Rank) =>
    Rank = 0.
contribution_rank(Goals, older(Serial, Tables), Rank),
    \+ maplist(older(Serial, Tables), Goals) =>
    Rank = 2.
contribution_rank(_, _, Rank) =>
    Rank = 1.

%   combine(+Old, +Head, +Value, -New) is semidet.
%
%   Old and New are `[]` or value(Combined).  Fails if Value does not make a
%   difference.

combine([], _, Value, New) =>
    New = value(Value).
combine(value(Old), M:Head, Value, New) =>
    M:'$table_update'(Head, Old, Value, Combined),
    !,
    Combined \=@= Old,
    New = value(Combined).

%   contributing(+Parts, +Answer, -Proofs) is semidet.
%
%   Proofs are the proofs of the members of Parts that change the combined
%   value.  Fails if the final value is not the one of Answer.

contributing(Parts, Answer, Proofs) :-
    Answer = M:Plain,
    M:'$table_mode'(Plain, _, Expected),
    combine_parts(Parts, Answer, [], value(Value), Proofs),
    same_value(Value, Expected).

combine_parts([], _, Value, Value, []).
combine_parts([part(_, Value, Proof)|T], Answer, Value0, Combined, Proofs) :-
    (   combine(Value0, Answer, Value, Value1)
    ->  Proofs = [Proof|Proofs1]
    ;   Value1 = Value0,
        Proofs = Proofs1
    ),
    combine_parts(T, Answer, Value1, Combined, Proofs1).

%   As we may combine in another order, the sum of floats can be slightly
%   different.

same_value(V1, V2) :-
    V1 =@= V2,
    !.
same_value(V1, V2) :-
    float(V1),
    float(V2),
    !,
    abs(V1-V2) =< 1.0e-9*max(abs(V1),abs(V2)).
same_value(V1, V2) :-
    compound(V1),
    compound(V2),
    compound_name_arguments(V1, Name, Args1),
    compound_name_arguments(V2, Name, Args2),
    maplist(same_value, Args1, Args2).

%   Node for Answer that has Proofs as children.

combined_node(M:Plain, Proofs, Node) :-
    link_contributions(Proofs, [], Tip),
    proof_leaf(M:Plain, Node),
    setarg(3, Node, combined),
    setarg(5, Node, Tip).

link_contributions([], Tip, Tip).
link_contributions([H0|T], Previous, Tip) :-
    H0 = '$proof'(Goal,M,Clause,PC,Children,_,_,Info0,Id,Calls,Undefined),
    Info is Info0 /\ \0b010,            % do not open it
    H = '$proof'(Goal,M,Clause,PC,Children,Previous,contribution,Info,Id,Calls,
                 Undefined),
    link_contributions(T, H, Tip).

                /*******************************
                *       UNDEFINED ANSWERS      *
                *******************************/

%   undefined_proof(+Variant, +Answer, -Proof, +Options) is det.
%
%   Proof explains why Answer is undefined rather than false.  An answer is
%   not undefined because it depends on itself without negation, as in
%   `a :- b.  b :- a`.  To avoid such proofs, also if we follow them, all
%   undefined goals of the proof that are not negated must have a lower rank
%   than Answer.

undefined_proof(Variant, Answer, Proof, Options) :-
    undefined_ranks(Answer, Ranks),
    (   Ranks == restraint
    ->  permission_error(explain(restraint), goal, Answer)
    ;   undefined_rank(Ranks, Answer, Rank),
        replay(Answer, [],
               ( implementation_proof(Variant, Answer, undefined, Proof,
                                      Options),
                 forall(( tabled_goal(Proof, Goal, Node, Options),
                          Goal \= tnot(_),
                          proof_property(Node, undefined)
                        ),
                        ( undefined_rank(Ranks, Goal, Lower),
                          Lower < Rank
                        ))
               ), Options)
    ->  true
    ;   any_proof(Variant, Answer, undefined, Proof, Options)
    ).

undefined_rank(ranks(Ids, Ranks), Goal, Rank) :-
    copy_term(Goal, Copy),
    trie_gen(Ids, Copy, Id),
    Copy =@= Goal,                      % Goal may be an instance
    !,
    arg(Id, Ranks, Rank),
    integer(Rank).

%   undefined_ranks(+Goal, -Ranks) is det.
%
%   Goal is an undefined answer.  Compute the rank of all undefined answers
%   that Goal depends on without using negation.  The rank is 1 if some
%   condition of the answer has only negated goals and one more than the
%   highest rank of the goals in the condition otherwise, using the
%   condition for which this is the lowest.  As the ranks follow from the
%   completed tables, they do not depend on Goal.
%
%   Ranks is ranks(Ids, Vector), where Ids maps goals to their index in
%   Vector.  Ranks is `restraint` if all conditions of Goal are due to a
%   restraint.

undefined_ranks(Goal, Ranks) :-
    trie_new(Ids),
    trie_insert(Ids, Goal, 1),
    conditions(Goal, Conditions),
    (   Conditions = [_|_],
        forall(member(Condition, Conditions), restraint(Condition))
    ->  Ranks = restraint
    ;   rules([Goal-1|Tail], Tail, Ids, 1, Count, Rules, Facts),
        functor(Vector, v, Count),
        functor(Users, v, Count),
        rule_users(Rules, Users),
        fact_ranks(Facts, 1, Vector, New),
        rank_users(New, 1, Users, Vector),
        Ranks = ranks(Ids, Vector)
    ).

restraint(Condition) :-
    member(system:Name, Condition),
    memberchk(Name, [answer_count_restraint, radial_restraint]),
    !.

%   rules(+Agenda, ?Tail, +Ids, +Count0, -Count, -Rules, -Facts)
%
%   Rules is a list rule(HeadId, Waiting, BodyIds) for the conditions of all
%   goals.  Facts are the ids of goals with an empty body.

rules(Agenda, Tail, _, Count0, Count, Rules, Facts), Agenda == Tail =>
    Count = Count0,
    Rules = [],
    Facts = [].
rules([Goal-Id|T], Tail, Ids, Count0, Count, Rules, Facts) =>
    conditions(Goal, Conditions),
    goal_rules(Conditions, Id, Ids, Tail, Tail1, Count0, Count1,
               Rules, Rules1, Facts, Facts1),
    rules(T, Tail1, Ids, Count1, Count, Rules1, Facts1).

goal_rules([], _, _, Tail, Tail1, Count0, Count, Rules0, Rules,
           Facts0, Facts) =>
    Tail1 = Tail,
    Count = Count0,
    Rules = Rules0,
    Facts = Facts0.
goal_rules([Body|T], Id, Ids, Tail0, Tail, Count0, Count, Rules0, Rules,
           Facts0, Facts) =>
    goal_ids(Body, Ids, Tail0, Tail1, Count0, Count1, BodyIds0),
    sort(BodyIds0, BodyIds),
    length(BodyIds, Waiting),
    (   Waiting == 0
    ->  Facts0 = [Id|Facts1],
        Rules1 = Rules0
    ;   Rules0 = [rule(Id,Waiting,BodyIds)|Rules1],
        Facts1 = Facts0
    ),
    goal_rules(T, Id, Ids, Tail1, Tail, Count1, Count, Rules1, Rules,
               Facts1, Facts).

goal_ids([], _, Tail0, Tail, Count0, Count, Ids) =>
    Tail = Tail0,
    Count = Count0,
    Ids = [].
goal_ids([Goal|T], Trie, Tail0, Tail, Count0, Count, Ids) =>
    Ids = [Id|Ids1],
    (   trie_lookup(Trie, Goal, Id)
    ->  goal_ids(T, Trie, Tail0, Tail, Count0, Count, Ids1)
    ;   Id is Count0+1,
        trie_insert(Trie, Goal, Id),
        Tail0 = [Goal-Id|Tail1],
        goal_ids(T, Trie, Tail1, Tail, Id, Count, Ids1)
    ).

%   Argument Id of Users is a list of the rules that have Id in their body.

rule_users([], _).
rule_users([Rule|T], Users) :-
    Rule = rule(_, _, Body),
    add_users(Body, Rule, Users),
    rule_users(T, Users).

add_users([], _, _).
add_users([Id|T], Rule, Users) :-
    arg(Id, Users, Rules0),
    (   var(Rules0)
    ->  Rules0 = [Rule]
    ;   setarg(Id, Users, [Rule|Rules0])
    ),
    add_users(T, Rule, Users).

%   Set the rank of all goals, one rank at a time.

rank_users([], _, _, _) :-
    !.
rank_users(Ids, Rank0, Users, Vector) :-
    Rank is Rank0+1,
    satisfied(Ids, Users, Heads, []),
    fact_ranks(Heads, Rank, Vector, New),
    rank_users(New, Rank, Users, Vector).

%   New are the members of Ids that did not yet have a rank.

fact_ranks([], _, _, []).
fact_ranks([Id|T], Rank, Vector, New) :-
    arg(Id, Vector, Rank0),
    (   var(Rank0)
    ->  Rank0 = Rank,
        New = [Id|New1]
    ;   New = New1
    ),
    fact_ranks(T, Rank, Vector, New1).

satisfied([], _, Heads, Heads).
satisfied([Id|T], Users, Heads0, Heads) :-
    arg(Id, Users, Rules),
    (   var(Rules)
    ->  Heads1 = Heads0
    ;   satisfied_rules(Rules, Heads0, Heads1)
    ),
    satisfied(T, Users, Heads1, Heads).

satisfied_rules([], Heads, Heads).
satisfied_rules([Rule|T], Heads0, Heads) :-
    Rule = rule(Head, Waiting0, _),
    Waiting is Waiting0-1,
    setarg(2, Rule, Waiting),
    (   Waiting == 0
    ->  Heads0 = [Head|Heads1]
    ;   Heads1 = Heads0
    ),
    satisfied_rules(T, Heads1, Heads).

%   conditions(+Goal, -Conditions) is det.
%
%   Conditions is a list for the alternative conditions of an undefined
%   answer.  Each is a list of the goals that are not negated.

conditions(Goal, Conditions) :-
    (   answer_table(Goal, Table),
        copy_term(Goal, Copy),
        table_answer(Table, _, Copy, Condition),
        Copy =@= Goal,
        Condition \== true
    ->  phrase(alternatives(Condition), Conditions)
    ;   Conditions = []
    ).

alternatives((A;B)) ==>
    alternatives(A),
    alternatives(B).
alternatives(Condition) ==>
    { phrase(positive(Condition), Goals) },
    [Goals].

positive((A,B)) ==>
    positive(A),
    positive(B).
positive(tnot(_)) ==>
    [].
positive((M:Variant)/ModeArgs) ==>
    { M:'$table_mode'(Goal, Variant, ModeArgs) },
    [M:Goal].
positive(M:Goal) ==>
    [M:Goal].
positive(_) ==>                         % no information
    [].


                /*******************************
                *        LINKED TABLES         *
                *******************************/

%!  proof_tables(-Tables) is det.
%
%   Tables is a handle for the option tables(Tables) of table_proof/4  and
%   proof_open/3. It is an engine that evaluates the goals we want to explain
%   again, remembering for each answer which answers of incomplete tables were
%   used to derive it. This happens the first time an answer of a table is
%   explained.  It is evaluated in snapshot/1 and output is discarded.  The
%   tables of the calling thread are not affected.
%
%   An engine does not see the clauses of thread local predicates, global
%   variables and flags of the calling thread, nor the changes to the database
%   made by its current transaction.
%
%   Tables is subject to (atom) garbage collection.  It may also be destroyed
%   using engine_destroy/1.

proof_tables(Tables) :-
    engine_create(Reply, table_server(Reply), Tables).

ask_tables(Tables, Request, Reply) :-
    engine_post(Tables, Request, Reply0),
    (   Reply0 = error(Error)
    ->  throw(Error)
    ;   Reply = Reply0
    ).

table_server(Reply) :-
    '$tbl_links'(_, true),
    repeat,
    engine_fetch(Request),
    (   catch(serve(Request, Reply0), Error, true)
    ->  (   var(Error)
        ->  Reply = Reply0
        ;   Reply = error(Error)
        )
    ;   Reply = false
    ).

%   Evaluating Variant may already have been done to explain a goal that
%   depends on it.

serve(explain(Variant, Answer), Reply) =>
    Reply = link(Linked, Serial, Premises),
    (   answer_link(Answer, Linked, Serial, Links)
    ->  true
    ;   copy_term(Variant, Goal),
        discard_output(snapshot(forall(Goal, true))),
        answer_link(Answer, Linked, Serial, Links)
    ),
    maplist(link_goal, Links, Premises).
serve(serial(tnot(Goal)), Reply) =>
    Reply = serial(Serial),
    false_table(Goal, Table),
    '$tbl_false_serial'(Table, Serial).
serve(serial(Answer), Reply) =>
    Reply = serial(Serial),
    answer_link(Answer, _, Serial, _).

%   Several tables may have the answer.  Use the one that was the first to
%   find it.

answer_link(Goal, Variant, Serial, Links) :-
    findall(link(Serial0, Table, Links0),
            ( candidate_table(Goal, Table),
              '$tbl_table_status'(Table, complete),
              copy_term(Goal, Answer),
              table_goal(Table, Answer, Skeleton, Moded),
              answer_skeleton(Skeleton, Moded, Table, Key),
              Answer =@= Goal,
              '$tbl_answer_link'(Table, Key, Serial0, Links0)
            ), Found),
    sort(1, @<, Found, [link(Serial, Table, Links)|_]),
    table_goal(Table, Variant, _, _).

answer_skeleton(Skeleton, Moded, Table, Key) :-
    (   no_modes(Moded)
    ->  Key = Skeleton,
        '$tbl_answer'(Table, Skeleton, true)
    ;   Key = Skeleton/Moded,
        '$tbl_answer'(Table, Skeleton, Moded, true)
    ).

%   Table used by tnot(Goal) or not_exists(Goal)

false_table(Goal, Table) :-
    '$get_predicate_attribute'(Goal, tabled, 1),
    '$tnot_implementation'(Goal, Tabled),
    current_table(Tabled, Table),
    !.
false_table(Goal, Table) :-
    '$tnot_implementation'(system:tabled_call(Goal), Tabled),
    current_table(Tabled, Table).

link_goal(tnot(Table), Goal) =>
    Goal = tnot(Negated),
    table_goal(Table, Goal0, _, _),
    (   Goal0 = _:tabled_call(Called)
    ->  Negated = Called
    ;   Negated = Goal0
    ).
link_goal(answer(Table, Key), Goal) =>
    table_goal(Table, Goal, Skeleton, Moded),
    (   no_modes(Moded)
    ->  Key = Skeleton
    ;   Key = Skeleton/Moded
    ).

%!  replay_hazard(:PredicateIndicator, +Hazard) is det.
%
%   Declare why running a predicate again may be unsafe or may give another
%   result.  Built-in predicates are already declared.  Predicates that
%   call such a predicate need no declaration.  If there is one, it covers
%   everything the predicate calls.  So, declaring a predicate that writes
%   a log file as `output` tells that it may be called again.  Hazard is
%   one of
%
%     - database
%       Changes the Prolog database.  Changes are undone if the goal is
%       proved again, but the goal may run using another database than it
%       did originally.
%     - global
%       Changes global variables or flags.  These changes are not undone.
%     - input
%       Reads data that is consumed.
%     - output
%       Produces output.
%     - external
%       Depends on or changes something outside Prolog, such as files,
%       processes and threads.
%     - random
%       Uses random numbers.  This includes the arithmetic functions.
%     - unstable
%       May give another result each time, but is safe to run again.  For
%       example, the time.
%
%   Goals that are `random` or `unstable` are proved again by default.  If
%   the result is different this is reported as an error.

replay_hazard(Spec, Hazard) :-
    must_be(oneof([database,global,input,output,external,random,unstable]),
            Hazard),
    pi_head(Spec, Head),
    atom_concat(hazard_, Hazard, Attribute),
    '$set_predicate_attribute'(Head, Attribute, true).

%!  print_proof(+Proof) is det.
%!  print_proof(+Proof, +Options) is det.
%
%   Print the proof as an indented tree to `current_output`.  If Proof is
%   the root, print its children. Options are passed to proof_children/3,
%   except that the default for expand(Boolean) is `false`.  A node whose
%   children are not available is followed by the number of calls below it.

print_proof(Proof) :-
    print_proof(Proof, []).

print_proof(Proof, Options) :-
    option(expand(Expand), Options, false),
    (   proof_property(Proof, depth(0))
    ->  print_children(Proof, 0, [expand(Expand)|Options])
    ;   print_node(Proof, 0, [expand(Expand)|Options])
    ).

print_node(Proof, Indent, Options) :-
    proof_goal(Proof, Goal),
    (   proof_property(Proof, cut),
        option(expand(false), Options)
    ->  proof_property(Proof, calls(Calls)),
        format(atom(Cut), ' ... (~D calls)', [Calls])
    ;   Cut = ''
    ),
    \+ \+ ( numbervars(Goal, 0, _, [singletons(true)]),
            format('~t~*|~p~w~n', [Indent, Goal, Cut])
          ),
    Indent1 is Indent+2,
    print_children(Proof, Indent1, Options).

print_children(Proof, Indent, Options) :-
    proof_children(Proof, Children, Options),
    forall(member(Child, Children),
           print_node(Child, Indent, Options)).

                /*******************************
                *      BUILT-IN HAZARDS        *
                *******************************/

%   Predicates defined in C, and some whose implementation has hazards that
%   are not visible to the user.  The hazards of others follow from the
%   predicates they call.

declare_hazards :-
    forall(( hazard(Hazard, PIs),
             member(PI, PIs),
             pi_head(PI, Head),
             hazard_module(Head, M)
           ),
           replay_hazard(M:PI, Hazard)).

hazard_module(Head, M) :-
    '$c_current_predicate'(_, system:Head),
    (   predicate_property(system:Head, imported_from(M))
    ->  true
    ;   M = system
    ).

hazard(database,
       [ assert/1, assert/2, asserta/1, asserta/2, assertz/1, assertz/2,
         retract/1, retractall/1, abolish/1, abolish/2,
         copy_predicate_clauses/2
       ]).
hazard(global,
       [ nb_setval/2, nb_linkval/2, nb_delete/1, set_flag/2, flag/3,
         set_prolog_flag/2, create_prolog_flag/3, op/3,
         recorda/2, recorda/3, recordz/2, recordz/3, erase/1,
         trie_insert/2, trie_insert/3, trie_insert/4, trie_update/3,
         trie_delete/3, prompt/2, set_stream/2, set_random/1
       ]).
hazard(input,
       [ read/1, read/2, read_term/2, read_term/3, read_clause/3,
         get/1, get/2, get0/1, get0/2, skip/1, skip/2,
         get_byte/1, get_byte/2, get_char/1, get_char/2,
         get_code/1, get_code/2, get_single_char/1,
         read_string/3, read_string/5, fast_read/2,
         read_pending_codes/3, read_pending_chars/3, fill_buffer/1,
         copy_stream_data/2, copy_stream_data/3
       ]).
hazard(output,
       [ write/1, writeln/1, writeq/1, print/1, write_canonical/1,
         write_term/2, nl/0, tab/1, put/1, put_byte/1, put_char/1,
         put_code/1, format/1, format/2, flush_output/0,
         print_message/2
       | Stream ]) :-
    to_stream(Stream).
hazard(external,
       [ see/1, seen/0, tell/1, append/1, told/0, open/3, open/4,
         close/1, close/2, seek/4, set_stream_position/2,
         sleep/1,
         shell/1, shell/2, setenv/2, unsetenv/1, halt/1,
         delete_file/1, rename_file/2, make_directory/1,
         delete_directory/1, tmp_file/2, tmp_file_stream/3,
         thread_create/3, thread_join/2, thread_detach/1,
         thread_send_message/2, thread_send_message/3,
         thread_get_message/1, thread_get_message/2,
         thread_get_message/3, thread_signal/2, thread_wait/2,
         engine_next/2, engine_post/2, engine_post/3, engine_fetch/1,
         engine_destroy/1, wait_for_input/3
       | Stream ]) :-
    to_stream(Stream).

hazard(random,
       [ random_property/1
       ]).
hazard(unstable,
       [ get_time/1, statistics/2
       ]).

%   Predicates whose first argument is an output stream.  This is known to
%   the recorder, which decides on the hazard for each call.

to_stream([ write/2, writeln/2, writeq/2, print/2, write_canonical/2,
            write_term/3, nl/1, tab/2, put/2, put_byte/2, put_char/2,
            put_code/2, format/3, flush_output/1, fast_write/2
          ]).

:- initialization(declare_hazards, now).
