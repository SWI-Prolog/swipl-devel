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


:- module(prolog_proof_search,
          [ record_search/2,            % :Goal, -Call
            record_search/3,            % :Goal, -Call, +Options
            proof_search/2,             % +Proof, -Call
            proof_search/3,             % +Proof, -Call, +Options
            search_goal/2,              % +CallOrAnswer, -Goal
            search_status/2,            % +Call, -Status
            search_answers/2,           % +Call, -Answers
            search_children/2,          % +Call, -Calls
            search_children/3,          % +Call, -Calls, +Options
            search_open/3,              % +Call0, -Call, +Options
            search_negated/3,           % +Goal, -Call, +Options
            search_started/2,           % +Call0, -Call
            search_before/2,            % +Call, -Answers
            answer_children/2,          % +Answer, -Answers
            answer_children/3,          % +Answer, -Answers, +Options
            answer_call/2,              % +Answer, -Call
            answer_clause/2,            % +Answer, -ClauseRef
            answer_undefined/1,         % +Answer
            search_call_pc/3,           % +Call, -ClauseRef, -PC
            search_property/2,          % +Call, ?Property
            search_is_leaf/1,           % +Call
            print_search/1,             % +Call
            print_search/2              % +Call, +Options
          ]).

/** <module> Record all calls and answers of a goal

This library records everything that happened while running a goal: all
calls, whether they succeeded or failed, and all their answers.  This is
the basis for explaining why a goal has no answer or why an answer is
missing.  It also explains what a proof (see library(prolog_proof)) does
not show: why a condition failed, and `\+ Goal` or findall/3.

There are two types of opaque objects:

  - A _call_ has a goal as it was when it was called, a status, zero or
    more answers and the calls it made (search_children/2).
  - An _answer_ has the goal as it was when the call succeeded, the clause
    that was used and the answers of the goals called by this clause
    (answer_children/2).  This is a proof of the answer.

Unlike proofs, goals are copied and stored outside the stacks.  This is
slower, notably for goals with large arguments.  The calls that are
recorded and the limit on the size are the same as for record_proof/3.
*/

:- autoload(library(error),
            [must_be/2, permission_error/3, existence_error/2]).
:- autoload(library(lists), [member/2, nth1/3]).
:- autoload(library(option), [option/2, option/3, merge_options/3]).
:- autoload(library(prolog_proof),
            [ replay/4, proof_goal/2, proof_property/2, proof_root/3, moded_goal/2,
              proof_info_property/4
            ]).
:- autoload(library(time), [call_with_time_limit/3]).

:- meta_predicate
    record_search(0, -),
    record_search(0, -, +).

%!  record_search(:Goal, -Call) is det.
%!  record_search(:Goal, -Call, +Options) is det.
%
%   Run Goal, asking for all its answers.  Call represents Goal, i.e., its
%   children are the goals called by Goal.   Bindings are undone. If Goal
%   raises an exception, the search ends.  Options:
%
%     - max_nodes(+Count)
%       Keep at most about Count calls and answers.  Default is 100,000.
%       A goal that takes more than 512 bytes counts as multiple nodes.
%       The deepest ones are discarded.  The calls made by the predicates
%       called by Goal are always kept.  If there are 10 times more nodes
%       than Count that cannot be discarded, the search ends with a
%       resource error.
%     - max_answers(+Count)
%       Keep at most the first Count answers of each call.  Default is
%       1,000.  The property answer_count(Count) of the call provides the
%       real number.
%     - max_solutions(+Count)
%       Stop after Count answers of Goal.  Default is `infinite`.
%     - time_limit(+Seconds)
%       End the search with the exception
%       time_limit_exceeded(proof_search).  This requires library(time),
%       which is not available in the single threaded version.
%     - exception(-Exception)
%       Unify Exception with the exception that ended the search or `[]`.
%       If this option is not provided, exceptions are only visible from
%       the status of the calls.
%
%   Exceptions that are requests to stop, i.e., unwind(Term), and time
%   limits that are not due to the time_limit(Seconds) option are passed
%   to the caller.

record_search(Goal, Call) :-
    record_search(Goal, Call, []).

record_search(Goal, Call, Options) :-
    option(max_nodes(MaxNodes), Options, 100 000),
    must_be(between(1, 100 000 000), MaxNodes),
    option(max_answers(MaxAnswers), Options, 1 000),
    must_be(positive_integer, MaxAnswers),
    option(max_solutions(Max), Options, infinite),
    check_time_limit(Options),
    '$search_new'(Search, MaxAnswers),
    proof_root(MaxNodes, Search, Root),
    catch(\+ \+ run_limited(Options, Root, Goal, Max), Ex, true),
    (   var(Ex)
    ->  Ex = []
    ;   pass_exception(Ex)
    ->  throw(Ex)
    ;   true
    ),
    ignore(option(exception(Ex), Options)),
    Call = '$search'(Search, 1).

pass_exception(unwind(_)).
pass_exception(time_limit_exceeded).
pass_exception(time_limit_exceeded(Context)) :-
    Context \== proof_search.
pass_exception(error(permission_error(record, proof, _), _)).

%   Raise an error rather than reporting the missing library as an
%   exception of the goal.

check_time_limit(Options) :-
    option(time_limit(_), Options),
    \+ exists_source(library(time)),
    !,
    existence_error(source_sink, library(time)).
check_time_limit(_).

run_limited(Options, Root, Goal, Max) :-
    option(time_limit(Time), Options),
    !,
    call_with_time_limit(Time, run(Root, Goal, Max), proof_search).
run_limited(_, Root, Goal, Max) :-
    run(Root, Goal, Max).

run(Root, Goal, Max) :-
    Count = count(0),
    (   '$proof_start'(Root),
        prolog_search_goal:search_goal(Goal),
        '$proof_stop'(Root, _, _, _),
        arg(1, Count, C0),
        C is C0+1,
        nb_setarg(1, Count, C),
        C == Max
    ->  true
    ;   true
    ).

%   The first call of a search.  This must be in a user module, otherwise
%   calls to built-in predicates by the goal are not recorded.

:- set_module(prolog_search_goal:class(user)).

prolog_search_goal:search_goal(Goal) :-
    call(Goal).

%!  proof_search(+Proof, -Call) is det.
%!  proof_search(+Proof, -Call, +Options) is det.
%
%   Run the goal of a node of a proof again to find all calls and answers.
%   This explains conditions that failed, as well as `\+ Goal`, findall/3
%   and similar predicates.  The children of Call are the calls made by
%   the goal of Proof.  Options are passed to record_search/3 and
%   replay/4.
%
%   @bug The goal is instantiated by the remainder of the proof.  If this
%   affects the result, the search is not the one of the original goal.

proof_search(Proof, Call) :-
    proof_search(Proof, Call, []).

proof_search(Proof, Call, Options) :-
    proof_goal(Proof, Goal),
    findall(H, proof_property(Proof, hazard(H)), Hazards),
    (   moded_goal(Goal, General)
    ->  search_again(General, Hazards, Call, Options)
    ;   search_again(Goal, Hazards, Call, Options)
    ).

search_again(Goal, Hazards, Call, Options) :-
    replay(Goal, Hazards, record_search(Goal, Root, Options), Options),
    goal_call(Root, Call).

%   The call for a goal that is not a control structure is the only child
%   of the root.

goal_call(Root, Call) :-
    (   search_children(Root, [Call0], [expand(false)])
    ->  Call = Call0
    ;   Call = Root
    ).

%!  search_started(+Call0, -Call) is det.
%
%   Call is the call for the goal for which the search that holds Call0 was
%   started.  If Call0 is a child of the result of search_open/3 this gives
%   the call that has the answers with their clauses.

search_started('$search'(S, _), Call) :-
    goal_call('$search'(S, 1), Call).

%   call_field(+Field, +Search, +Index, -Value) is det.
%
%   Get data about a call.  The order is the one of '$search_call'/3.  Zero
%   for a call or answer means there is none.

call_field(Field, S, I, Value) :-
    call_field_index(Field, Index),
    '$search_call'(S, I, Info),
    arg(Index, Info, Value).

call_field_index(module,        1).
call_field_index(clause,        2).
call_field_index(pc,            3).
call_field_index(first_child,   4).
call_field_index(next,          5).
call_field_index(previous,      6).     % answer of the preceding goal
call_field_index(first_answer,  7).
call_field_index(answer_count,  8).
call_field_index(flags,         9).
call_field_index(depth,        10).
call_field_index(id,           11).
call_field_index(status,       12).

%!  search_goal(+CallOrAnswer, -Goal) is det.
%
%   Goal is the qualified goal.  For a call,  this is the goal as it was
%   called. For an answer it is instantiated by the answer.  Each call
%   creates a copy with fresh variables.

search_goal('$search'(S, I), Goal) :-
    goal(S, I, 0, Goal).
search_goal('$answer'(S, A), Goal) :-
    '$search_answer'(S, A, Info),
    arg(1, Info, I),
    goal(S, I, A, Goal).

goal(S, 1, A, Goal) :-
    !,
    '$search_goal'(S, 1, A, search_goal(Goal0)),
    Goal = Goal0.
goal(S, I, A, Goal) :-
    '$search_goal'(S, I, A, Plain),
    call_field(module, S, I, M),
    Goal = M:Plain.

%!  search_status(+Call, -Status) is det.
%
%   Tells how the call ended and thus whether we know all answers:
%
%     - failed
%       Failed after giving zero or more answers.  There are no others.
%     - det
%       The last answer left no choice points.  There are no others.
%     - pruned
%       The last answer left choice points that were never used.  There
%       may be more answers.
%     - raised
%       Terminated by an exception.

search_status('$search'(S, I), Status) :-
    call_field(status, S, I, Status0),
    (   Status0 == nondet
    ->  Status = pruned
    ;   Status = Status0
    ).

%!  search_answers(+Call, -Answers:list) is det.
%
%   Answers of Call in the order in which they were found.

search_answers('$search'(S, I), Answers) :-
    call_field(first_answer, S, I, First),
    answers(First, S, Answers).

answers(0, _, Answers) =>
    Answers = [].
answers(A, S, Answers) =>
    Answers = ['$answer'(S, A)|Rest],
    '$search_answer'(S, A, Info),
    arg(3, Info, Next),
    answers(Next, S, Rest).

%!  search_children(+Call, -Calls:list) is det.
%!  search_children(+Call, -Calls:list, +Options) is det.
%
%   Calls are the calls made by Call, in the order in which they were made.
%   This includes calls that failed.  If they were not kept, run the goal
%   again.  See proof_children/3 for the options and errors.  A tabled goal
%   has no children.  See search_open/3.

search_children(Call, Calls) :-
    search_children(Call, Calls, []).

search_children(Call, Calls, Options) :-
    search_property(Call, cut),
    !,
    (   option(expand(true), Options, true)
    ->  expand(Call, Again, Options),
        (   search_property(Again, cut)
        ->  Calls0 = []                 % budget is too small
        ;   search_children(Again, Calls0, Options)
        )
    ;   Calls0 = []
    ),
    Calls = Calls0.
search_children('$search'(S, I), Calls, _) :-
    call_field(first_child, S, I, First),
    calls(First, S, Calls0),
    Calls = Calls0.

calls(0, _, Calls) =>
    Calls = [].
calls(I, S, Calls) =>
    Calls = ['$search'(S, I)|Rest],
    call_field(next, S, I, Next),
    calls(Next, S, Rest).

%   True if no children of Call are recorded.  Not a PlDoc comment as this is
%   only exported for library(prolog_diagnose).

search_is_leaf('$search'(S, I)) :-
    call_field(first_child, S, I, 0).

%!  search_open(+Call0, -Call, +Options) is det.
%
%   Call is a call for the same goal as Call0, but has children if Call0 is
%   tabled.  This runs the clauses, where the tabled goals they call use
%   their tables.  Call may have the same answer multiple times and its
%   caller is not known.  If Call0 is not tabled, Call is Call0.  Clauses are
%   run without checking replay_hazard/2.  If the table has modes, such as
%   `min` or `sum`, the answers of Call are all results of the clauses rather
%   than the selected or combined one.

search_open(Call, Call, _) :-
    \+ search_property(Call, tabled),
    !.
search_open(Call, Again, Options) :-
    search_goal(Call, Goal),
    (   moded_goal(Goal, M:Plain)
    ->  true
    ;   copy_term(Goal, M:Plain)
    ),
    '$wrapped_implementation'(M:Plain, table, Implementation),
    search_again(M:Implementation, [], Again, Options).

%!  search_negated(:Goal, -Call, +Options) is det.
%
%   Call is a call for Goal, where tnot(Goal) or not_exists(Goal) was called.
%   It has no answers if the negation is true.  Goal is called  again, which
%   uses its table if this still exists.

search_negated(Goal, Call, Options) :-
    copy_term(Goal, Copy),
    search_again(Copy, [], Call, Options).

%   Run the goal of a call again.  If we do not know that all answers were
%   found, we must stop at the last one as finding the next may not
%   terminate.

expand(Call, Again, Options) :-
    search_goal(Call, Goal),
    findall(H, search_property(Call, hazard(H)), Hazards),
    search_status(Call, Status),
    search_property(Call, answer_count(Count)),
    (   Status == pruned
    ->  Max = Count
    ;   Max = infinite
    ),
    merge_options([max_solutions(Max)], Options, Options1),
    search_again(Goal, Hazards, Again, Options1),
    (   search_status(Again, Status),
        search_property(Again, answer_count(Count)),
        same_answers(Call, Again)
    ->  true
    ;   permission_error(replay(different), goal, Goal)
    ).

same_answers(Call1, Call2) :-
    search_answers(Call1, Answers1),
    search_answers(Call2, Answers2),
    same_answers_(Answers1, Answers2).

same_answers_([H1|T1], [H2|T2]) :-
    !,
    search_goal(H1, G1),
    search_goal(H2, G2),
    G1 =@= G2,
    same_answers_(T1, T2).
same_answers_(_, _).                    % max_answers may differ

%!  search_before(+Call, -Answers:list) is det.
%
%   Answers are the answers of the goals  that were called before Call by
%   the same clause and led to Call.  If  Call has no answer because it
%   was called with the wrong arguments, one of these is wrong.

search_before('$search'(S, I), Answers) :-
    call_field(previous, S, I, Tip),
    contour(Tip, S, [], Answers0),
    Answers = Answers0.

contour(0, _, Answers0, Answers) =>
    Answers = Answers0.
contour(A, S, Answers0, Answers) =>
    '$search_answer'(S, A, Info),
    arg(1, Info, I),
    call_field(previous, S, I, Previous),
    contour(Previous, S, ['$answer'(S, A)|Answers0], Answers).

%!  answer_children(+Answer, -Answers:list) is det.
%!  answer_children(+Answer, -Answers:list, +Options) is det.
%
%   Answers are the answers of the goals that were used to prove Answer.
%   If these were not kept, run the goal again as search_children/3.

answer_children(Answer, Answers) :-
    answer_children(Answer, Answers, []).

answer_children(Answer, Answers, Options) :-
    answer_call(Answer, Call),
    search_property(Call, cut),
    !,
    (   option(expand(true), Options, true)
    ->  search_answers(Call, All),
        nth1(Nth, All, Answer0),
        Answer0 == Answer,
        !,
        expand(Call, Again, Options),
        (   search_property(Again, cut)
        ->  Answers0 = []
        ;   search_answers(Again, AllAgain),
            nth1(Nth, AllAgain, AnswerAgain)
        ->  answer_children(AnswerAgain, Answers0, Options)
        ;   Answers0 = []
        )
    ;   Answers0 = []
    ),
    Answers = Answers0.
answer_children('$answer'(S, A), Answers, _) :-
    '$search_answer'(S, A, Info),
    arg(4, Info, Tip),
    contour(Tip, S, [], Answers0),
    Answers = Answers0.

%!  answer_call(+Answer, -Call) is det.
%
%   Answer is an answer of Call.

answer_call('$answer'(S, A), '$search'(S, I)) :-
    '$search_answer'(S, A, Info),
    arg(1, Info, I).

%!  answer_clause(+Answer, -ClauseRef) is semidet.
%
%   ClauseRef is the clause that gave the answer.  Fails for predicates
%   that are not defined by recorded clauses.

answer_clause('$answer'(S, A), Clause) :-
    '$search_answer'(S, A, Info),
    arg(2, Info, Clause),
    Clause \== [].

%!  answer_undefined(+Answer) is semidet.
%
%   True when Answer is undefined according to the well-founded semantics,
%   i.e., it depends on tabled goals that are undefined.

answer_undefined('$answer'(S, A)) :-
    '$search_answer'(S, A, Info),
    arg(5, Info, true).

%!  search_call_pc(+Call, -ClauseRef, -PC) is semidet.
%
%   Call was called from ClauseRef and returns to PC.

search_call_pc('$search'(S, I), Clause, PC) :-
    call_field(clause, S, I, Clause),
    Clause \== [],
    call_field(pc, S, I, PC).

%!  search_property(+Call, ?Property) is nondet.
%
%   True when Property is a property of the call.  The properties
%   `trusted`, `tabled`, `cut`, hazard(Hazard), depth(Depth), id(Id) and
%   calls(Count) are the same as for proof_property/2.  Additional
%   properties are:
%
%     - answer_count(Count)
%       Number of answers.
%     - partial
%       There are more answers than search_answers/2 gives.
%     - status(Status)
%       See search_status/2.

search_property(Call, Property) :-
    property_type(Property, Type),
    search_property(Type, Property, Call).

property_type(trusted,         info).
property_type(tabled,          info).
property_type(cut,             info).
property_type(hazard(_),       info).
property_type(depth(_),        info).
property_type(id(_),           info).
property_type(calls(_),        call).
property_type(answer_count(_), call).
property_type(partial,         call).
property_type(status(_),       call).

search_property(info, Property, '$search'(S, I)) :-
    call_field(flags, S, I, Flags),
    call_field(depth, S, I, Depth),
    call_field(id, S, I, Id),
    Info is Depth<<10 \/ Flags,
    proof_info_property(Property, Info, Id, _).
search_property(call, Property, Call) :-
    call_property(Property, Call).

call_property(calls(Count), '$search'(S, I)) :-
    '$search_calls'(S, I, Count).
call_property(answer_count(Count), '$search'(S, I)) :-
    call_field(answer_count, S, I, Count).
call_property(partial, Call) :-
    search_property(Call, answer_count(Count)),
    search_answers(Call, Answers),
    length(Answers, Kept),
    Kept < Count.
call_property(status(Status), Call) :-
    search_status(Call, Status).

%!  print_search(+Call) is det.
%!  print_search(+Call, +Options) is det.
%
%   Print the calls with their status and answers as an indented tree to
%   `current_output`.  Options are passed to search_children/3, except that
%   the default for expand(Boolean) is `false`.

print_search(Call) :-
    print_search(Call, []).

print_search(Call, Options) :-
    option(expand(Expand), Options, false),
    print_call(Call, 0, [expand(Expand)|Options]).

print_call(Call, Indent, Options) :-
    search_goal(Call, Goal),
    search_status(Call, Status),
    print_goal(Indent, Goal),
    format(' [~w]', [Status]),
    (   search_property(Call, cut),
        option(expand(false), Options)
    ->  search_property(Call, calls(Calls)),
        format(' ... (~D calls)', [Calls])
    ;   true
    ),
    nl,
    Indent1 is Indent+2,
    search_answers(Call, Answers),
    forall(member(Answer, Answers),
           ( search_goal(Answer, AGoal),
             print_goal(Indent, '=>'(AGoal)),
             nl
           )),
    search_children(Call, Children, Options),
    forall(member(Child, Children),
           print_call(Child, Indent1, Options)).

print_goal(Indent, '=>'(Goal)) :-
    !,
    format('~t~*|=> ', [Indent]),
    print_goal(0, Goal).
print_goal(Indent, Goal) :-
    \+ \+ ( numbervars(Goal, 0, _, [singletons(true)]),
            format('~t~*|~p', [Indent, Goal])
          ).
