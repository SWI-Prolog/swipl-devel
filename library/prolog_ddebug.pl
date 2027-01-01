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


:- module(prolog_ddebug,
          [ ddebug/1,                   % :Goal
            ddebug/2,                   % :Goal, +Options
            dd_navigate/2                  % +Node, +Options
          ]).

/** <module> Declarative debugger for the terminal

Find out why a goal has a wrong answer or why an answer is missing.  Run

    ?- ddebug(Goal).

This runs Goal and shows how the answer was proved.  The user can browse
the goals or judge whether they are correct.  If a goal is wrong, we ask
for the goals it depends on until we find a wrong goal that only depends
on correct ones.  If there are no (more) answers, all calls that were made
are shown with their answers, such that we can find the call that misses
an answer.

Unlike the tracer, we look at _results_ and can go in any direction.

In Epilog, the number before a goal is a link to go there.  The goal itself
is a link to the source: the place where it is called or, for an answer,
the clause that was used.  Verdicts are links as well.  A link refers to
the goal it was printed for, so links in older output remain valid until the user quits or
asks for the next answer.  Use Control-click (MacOS: Command-click) to
follow a link.

All output is printed using print_message/2 and a term ddebug(Message).

@see https://doi.org/10.4204/EPTCS.385.20 by Wlodek Drabent.
*/

:- autoload(library(apply), [exclude/3, include/3, maplist/3, foldl/5]).
:- autoload(library(edit), [edit/1]).
:- autoload(library(listing), [listing/2]).
:- autoload(library(lists), [nth1/3, append/3, member/2, select/3, list_to_set/2]).
:- autoload(library(option), 
            [ option/2, select_option/3, select_option/4, meta_options/3
            ]).
:- autoload(library(pairs), [pairs_values/2, pairs_keys_values/3]).
:- autoload(library(prolog_ddebug_session),
            [ dd_no_children/2, dd_session/3,
              dd_current/2,
              dd_current_children/2,
              dd_callers/2,
              dd_path/2,
              dd_path/3,
              dd_path_below/3,
              dd_move/3,
              dd_judge/4,
              dd_undo/2,
              dd_verdicts/2,
              dd_verdict/3,
              dd_find/3,
              dd_query/3,
              dd_question/2,
              dd_named_bindings/2
            ]).
:- if(exists_source(library(pce))).
:- autoload(library(pce), [get/3, send/3, send/4, send/2]).
:- endif.
:- autoload(library(prolog_diagnose),
            [ dd_kind/2,
              dd_goal/2,
              dd_children/3,
              dd_clause/2,
              dd_location/2,
              dd_call_location/2,
              dd_call_locations/2,
              dd_property/2,
              dd_start/2,
              dd_hides_goals/1
            ]).
:- autoload(library(prolog_proof), 
            [ replay/4, negated_goal/2, combines_answers/1, record_proof_/3,
              proof_recorder/2, recorded_hazards/2, refused_hazards/3
            ]).
:- autoload(library(prolog_proof_search), [record_search/3, search_answers/2]).
:- autoload(library(readutil), [read_line_to_string/2]).
:- autoload(library(terms), [term_factorized/3, term_size/2]).

:- meta_predicate
    ddebug(0),
    ddebug(0, :).

%!  ddebug(:Goal) is nondet.
%!  ddebug(:Goal, +Options) is nondet.
%
%   Run Goal and browse the recorded data for each  answer.  The command
%   `q` makes this succeed with the bindings of the current answer and `n`
%   asks for the next answer.  If there are no more answers or an exception
%   is raised, the goal is started again to record all calls. This runs in
%   snapshot/1 and discards the output.  If the goal has side effects that
%   this does not undo, such as reading input or changing a file, ask for
%   confirmation first.  See replay_hazard/2.  Finally, fail or raise the
%   exception.  The exception is printed with its backtrace before showing
%   the calls and raised without the backtrace.  Options:
%
%     - mode(+Mode)
%       One of `auto` (default, see above), `proof` to never run the goal
%       again if it has no more answers or `search` to only do so.
%
%     - hazards(+List)
%       Side effects for which we do not ask for confirmation. Default is
%       `[database,output,random,unstable]`.  See proof_children/3.
%
%     - navigator(:Closure)
%       Browse the recorded data using call(Closure, Node, Options, Action)
%       instead of the terminal, where Node is a node as defined by
%       library(prolog_diagnose).  Must unify Action with `next` to ask for
%       the next answer or `quit`.
%
%     - confirm(:Closure)
%       Call call(Closure, Message) instead of using the terminal to ask
%       whether a goal that has side effects can be run again.  Message is
%       a term for message_to_string/2 that explains the side effects.
%
%   Other options are passed to record_proof/3 and record_search/3.

ddebug(Goal) :-
    ddebug(Goal, []).

ddebug(Goal, QOptions) :-
    meta_options(is_meta, QOptions, Options),
    select_option(mode(Mode), Options, Options1, auto),
    ddebug(Mode, Goal, Options1).

is_meta(navigator).
is_meta(confirm).

ddebug(search, Goal, Options) :-
    !,
    search(Goal, Options),
    fail.
ddebug(Mode, Goal, Options) :-
    Done = done(false),
    proof_recorder(Recorder, Options),
    (   catch_with_backtrace(record_proof_(Goal, Proof, Recorder), Ex, true),
        (   var(Ex)
        ->  true
        ;   !,
            raised(Ex, Plain),
            no_more_answers(Mode, Goal, Recorder, Options),
            throw(Plain)
        ),
        dd_start(Proof, Node),
        navigate(Node, Options, Action),
        (   Action == next
        ->  fail
        ;   nb_setarg(1, Done, true)
        )
    ;   arg(1, Done, false),
        print_message(information, ddebug(no_more_answers)),
        no_more_answers(Mode, Goal, Recorder, Options),
        fail
    ).

%!  raised(+Exception, -Plain) is det.
%
%   Print Exception with its backtrace.  Plain is the exception to raise
%   after browsing.  This has an empty backtrace.  Without, library
%   prolog_stack adds a new one that tells the error comes from ddebug/3.
%   Abort, halt, etc. are not related to the goal.

raised(Ex, _), Ex = unwind(_) =>
    throw(Ex).
raised(Ex, Plain), Ex = error(Formal, _) =>
    print_message(error, Ex),
    Plain = error(Formal, context(prolog_stack([]), _)).
raised(Ex, Plain) =>
    print_message(error, unhandled_exception(Ex)),
    Plain = Ex.

no_more_answers(proof, _, _, _) :-
    !.
no_more_answers(_, Goal, Recorder, Options) :-
    recorded_hazards(Recorder, Hazards),
    refused_hazards(Hazards, Refused, Options),
    (   confirm_again(Refused, Goal, Options)
    ->  search(Goal, Options)
    ;   true
    ).

%   Ask whether we can run Goal again if it has side effects that we cannot
%   undo.  At the end of the input, the answer is no.

confirm_again([], _, _) :-
    !.
confirm_again(Hazards, Goal, Options) :-
    Goal = M:_,
    display_goal(M, Goal, Goal1),
    Message = ddebug(side_effects(Goal1, Hazards)),
    confirm_again_(Message, Options).

confirm_again_(Message, Options) :-
    option(confirm(Closure), Options),
    !,
    call(Closure, Message).
confirm_again_(Message, _) :-
    print_message(debug, Message),
    flag('$ddebug_navigate', Id, Id+1),
    ask_again(#{id:Id}).

ask_again(State) :-
    print_message(debug, ddebug(ask_again)),
    read_key(State, Key),
    print_message(debug, ddebug(end_of_line)),
    (   again_key(Key, Again)
    ->  Again == true
    ;   ask_again(State)
    ).

again_key(y,           true).
again_key(n,           false).
again_key(q,           false).
again_key(end_of_file, false).

search(Goal, Options) :-
    print_message(information, ddebug(recording)),
    replay(Goal, [], record_search(Goal, Root, Options), Options),
    dd_start(Root, Node),
    navigate(Node, Options, _).

navigate(Node, Options, Action) :-
    select_option(navigator(Closure), Options, Options1),
    !,
    call(Closure, Node, Options1, Action).
navigate(Node, Options, Action) :-
    dd_navigate(Node, Options, Action).

%!  dd_navigate(+Node, +Options) is det.
%
%   Browse from Node, which is an object of library(prolog_proof)  or
%   library(prolog_proof_search).  Options are passed to dd_children/3.

dd_navigate(Node, Options) :-
    dd_navigate(Node, Options, _).

%   The state is a dict holding
%
%     - id
%       Integer that identifies this call in links
%     - session
%       See library(prolog_ddebug_session)
%     - phase
%       One of `browse`, `judge` or `found`
%     - limit
%       Maximum number of goals and answers to show
%     - next
%       `true` if we can ask for the next answer
%     - factorize
%       Show large terms that appear multiple times only once
%     - module
%       Do not qualify goals from this module

dd_navigate(Node, Options, Action) :-
    (   dd_kind(Node, proof)
    ->  Next = true
    ;   Next = false
    ),
    default_limit(Limit),
    dd_session(Node, Options, Session),
    dd_goal(Node, Module:_),
    flag('$ddebug_navigate', Id, Id+1),
    nav(#{ id:Id,
           session:Session,
           phase:browse,
           limit:Limit,
           next:Next,
           factorize:true,
           module:Module
         }, show, Action).

default_limit(20).

nav(State, Show, Action) :-
    (   Show == show
    ->  print_state(State)
    ;   true
    ),
    read_command(State, Command),
    (   end_command(Command)
    ->  Action = Command
    ;   catch(command(Command, State, State1, Show1), Ex, true)
    ->  (   var(Ex)
        ->  nav(State1, Show1, Action)
        ;   Ex = unwind(_)
        ->  throw(Ex)
        ;   print_error(Ex),
            nav(State, quiet, Action)
        )
    ;   no_more(Command),
        nav(State, quiet, Action)
    ).

no_more(at(Path, _)) :-
    !,
    feedback(no_goal(Path)).
no_more(Command) :-
    feedback(not_possible(Command)).

end_command(quit).
end_command(next).

print_error(error(permission_error(replay(Why), goal, Goal), _)) :-
    !,
    display_goal(user, Goal, Goal1),
    feedback(no_replay(Why, Goal1)).
print_error(Ex) :-
    print_message(error, Ex).

                /*******************************
                *            COMMANDS          *
                *******************************/

%!  command(+Command, +State0, -State, -Show) is semidet.

command(at(Path, Command), S0, S, Show) =>
    (   dd_path(S0.session, Path)
    ->  S1 = S0
    ;   move(path(Path), S0, S1, _)
    ),
    (   Command == show
    ->  S = S1,
        Show = show
    ;   command(Command, S1, S, Show)
    ).
command(up, S0, S, Show) =>
    move(up, S0, S, Show).
command(down, S0, S, Show) =>
    move(down(1), S0, S, Show).
command(down(N), S0, S, Show) =>
    move(down(N), S0, S, Show).
command(left, S0, S, Show) =>
    move(sibling(-1), S0, S, Show).
command(right, S0, S, Show) =>
    move(sibling(1), S0, S, Show).
command(top, S0, S, Show) =>
    move(top, S0, S, Show).
command(find(Text), S0, S, Show) =>
    find_goal(Text, S0, S, Show).
command(more, S0, S, Show) =>
    hidden(S0),
    Limit is S0.limit*5,
    S = S0.put(limit, Limit),
    Show = show.
command(search, S0, S, Show) =>
    current_node(S0, Node),
    move(search, S0, S1, _),
    (   not_correct(S0, Node)
    ->  judge(wrong, S1, S, Show)
    ;   S = S1,
        Show = show
    ).
command(answers, S0, S, Show) =>
    current_node(S0, Node),
    select_answer(Node, S0, Command),
    command(Command, S0, S, Show).
command(answer(I), S0, S, Show) =>
    move(answer(I), S0, S, Show).
command(correct, S0, S, Show) =>
    judge(correct, S0, S, Show).
command(wrong, S0, S, Show) =>
    current_node(S0, Node),
    (   is_undefined(Node)
    ->  ask_truth(S0, Command),
        command(Command, S0, S, Show)
    ;   judge(wrong, S0, S, Show)
    ).
command(true, S0, S, Show) =>
    judge(true, S0, S, Show).
command(false, S0, S, Show) =>
    judge(false, S0, S, Show).
command(inadmissible, S0, S, Show) =>
    judge(inadmissible, S0, S, Show).
command(undo, S0, S, Show) =>
    dd_undo(S0.session, Session),
    dd_verdicts(Session, Verdicts),
    (   member(verdict(_,_,Verdict,_), Verdicts),
        memberchk(Verdict, [wrong,true,false])
    ->  Phase = judge
    ;   Phase = browse
    ),
    S = S0.put(#{session:Session, phase:Phase}),
    Show = show.
command(values, S0, S, Show) =>
    S = S0,
    Show = quiet,
    current_node(S, Node),
    (   dd_named_bindings(Node, Bindings)
    ->  print_message(debug, ddebug(bindings(Bindings)))
    ;   feedback(no_bindings)
    ).
command(goals, S0, S, Show) =>
    S = S0,
    Show = quiet,
    print_backtrace(S).
command(factorize, S0, S, Show) =>
    negate(S0.factorize, New),
    S = S0.put(factorize, New),
    Show = show.
command(edit, S0, S, Show) =>
    S = S0,
    Show = quiet,
    current_node(S, Node),
    (   dd_location(Node, Location)
    ->  edit(Location)
    ;   feedback(no_source)
    ).
command(listing, S0, S, Show) =>
    S = S0,
    Show = quiet,
    current_node(S, Node),
    print_message(debug, ddebug(line)),
    (   dd_clause(Node, Clause)
    ->  listing(Clause, [source(true)])
    ;   dd_goal(Node, M:Goal),
        callable(Goal)
    ->  functor(Goal, Name, Arity),
        listing(M:Name/Arity, [source(true)])
    ;   true
    ),
    print_message(debug, ddebug(line)).
command(break, S0, S, Show) =>
    S = S0,
    Show = quiet,
    break.
command(abort, _, _, _) =>
    abort.

negate(true, false).
negate(false, true).

%   Node is wrong or undefined while it should be true.

not_correct(State, Node) :-
    dd_verdict(State.session, Node, Verdict),
    memberchk(Verdict, [wrong,true]).

current_node(State, Node) :-
    dd_current(State.session, Node).

move(Move, S0, S, show) :-
    dd_move(Move, S0.session, Session),
    default_limit(Limit),
    S = S0.put(#{session:Session, limit:Limit}).

select_answer(Node, State, Command) :-
    dd_kind(Node, call),
    search_answers(Node, Answers),
    length(Answers, Count),
    (   Count == 1
    ->  Command = answer(1)
    ;   Count > 1,
        ask_select(answer, Count, State, Selected),
        (   integer(Selected)
        ->  Command = answer(Selected)
        ;   Command = Selected
        )
    ).

%!  find_goal(+Text:string, +State0, -State, -Show) is semidet.
%
%   Find a goal below the current node  that   matches  Text.  This is plain
%   text or a pattern that starts with  `=`, `==` or `=@=`, see dd_query/3.

find_goal(Text, S0, S, Show) :-
    dd_query(Text, Term, []),
    dd_find(Term, S0.session, Hits),
    (   Hits == []
    ->  (   at_top(S0),
            dd_current(S0.session, Node),
            dd_kind(Node, proof)
        ->  feedback(no_match(proof))
        ;   at_top(S0)
        ->  feedback(no_match(top))
        ;   feedback(no_match(below))
        ),
        S = S0,
        Show = quiet
    ;   Hits = [Steps-_]
    ->  dd_path_below(S0.session, Steps, Path),
        move(path(Path), S0, S, Show)
    ;   length(Hits, Count),
        feedback(hits(Count)),
        default_limit(Limit),
        select_hit(Hits, Hits, 1, Count, Limit, S0, Command),
        command(Command, S0, S, Show)
    ).

%   Show the hits in pages of Limit goals.

select_hit(Rest, Hits, From, Count, Limit, State, Command) :-
    limited(Limit, Rest, Page, More),
    print_message(debug, ddebug(hits(Page, From, More, State))),
    ask_select(goal, Count, State, Selected),
    (   integer(Selected)
    ->  nth1(Selected, Hits, Steps-_),
        dd_path_below(State.session, Steps, Path),
        Command = at(Path, show)
    ;   Selected == more
    ->  More > 0,
        append(Page, Rest1, Rest),
        !,
        From1 is From+Limit,
        select_hit(Rest1, Hits, From1, Count, Limit, State, Command)
    ;   Command = Selected
    ).

                /*******************************
                *            DIAGNOSIS         *
                *******************************/

%!  judge(+Verdict, +State0, -State, -Show)
%
%   Judge the current node and move to the next one to be judged.

judge(Verdict, S0, S, Show) :-
    dd_judge(Verdict, S0.session, Session, Next),
    next_phase(Next, Phase),
    default_limit(Limit),
    S = S0.put(#{session:Session, phase:Phase, limit:Limit}),
    Show = quiet,
    print_state(S),
    next(Next, S).

next_phase(question, judge).
next_phase(caller,   judge).
next_phase(bug,      found).
next_phase(bug_call, found).
next_phase(none,     browse).

next(question, _).
next(bug, S) :-
    print_message(information, ddebug(bug(S))).
next(bug_call, S) :-
    print_message(information, ddebug(bug_call(S))).
next(caller, _) :-
    feedback(caller_admissible).
next(none, _).

                /*******************************
                *             PRINT            *
                *******************************/

%!  print_state(+State) is det.
%
%   Print the current node as a clause.

print_state(State) :-
    current_node(State, Node),
    dd_callers(State.session, AllCallers),
    limited(3, AllCallers, Callers, HiddenCallers), % `g` shows all
    dd_current_children(State.session, AllChildren),
    limited(State.limit, AllChildren, Children, Hidden),
    Module = State.module,
    maplist(caller(Module), Callers, Path0),
    display_node(Module, Node, Goal0),
    maplist(display_node(Module), Children, Goals0),
    copy_term(v(Goal0,Goals0,Path0), Copy, Constraints0),
    maplist(display_goal(Module), Constraints0, Constraints),
    factorize(State.factorize, Copy, v(Goal,Goals,Path), Subst),
    \+ \+ ( numbervars(v(Goal,Goals,Path,Subst,Constraints), 0, _,
                       [singletons(true)]),
            print_message(debug,
                          ddebug(goal(#{ node:Node,
                                         goal:Goal,
                                         goals:Goals,
                                         children:Children,
                                         hidden:Hidden,
                                         path:Path,
                                         callers:Callers,
                                         hidden_callers:HiddenCallers,
                                         where:Subst,
                                         constraints:Constraints
                                       }, State)))
          ).

%   Shown are the first Limit elements of List.  A call that has many answers
%   causes the calls after it to be made for each answer.

limited(Limit, List, Shown, Hidden) :-
    length(List, Count),
    (   Count > Limit
    ->  length(Shown, Limit),
        append(Shown, _, List),
        Hidden is Count-Limit
    ;   Shown = List,
        Hidden = 0
    ).

hidden(State) :-
    dd_current_children(State.session, Children),
    limited(State.limit, Children, _, Hidden),
    Hidden > 0,
    !.
hidden(State) :-
    current_node(State, Node),
    dd_kind(Node, call),
    search_answers(Node, Answers),
    limited(State.limit, Answers, _, Hidden),
    Hidden > 0.

caller(Module, caller(Node,_,_), Goal) :-
    display_node(Module, Node, Goal).

display_node(Module, Node, Goal) :-
    dd_goal(Node, Goal0),
    display_goal(Module, Goal0, Goal).

%   Remove the module if the goal means the same in Module.

display_goal(Module, M:Goal, Display) :-
    callable(Goal),
    (   M == Module
    ;   M == system
    ;   predicate_property(M:Goal, implementation_module(IM)),
        predicate_property(Module:Goal, implementation_module(IM))
    ),
    !,
    Display = Goal.
display_goal(_, Goal, Goal).

%   Print the current goal and its callers up to the query, one per line.
%   If there are too many we skip those before the query.  The user can
%   see these by going to the last one and asking for the goals again.

print_backtrace(State) :-
    current_node(State, Node),
    dd_callers(State.session, Callers),
    append(Callers1, [caller(Query,_,_)], Callers),
    limited(State.limit, Callers1, Shown, Hidden),
    append([caller(Node,_,_)|Shown], [caller(Query,_,_)], Show),
    maplist(caller(State.module), Show, Goals0),
    copy_term(Goals0, Goals, _),
    maplist(arg(1), Show, Nodes),
    source_locations(Nodes, Locations),
    \+ \+ ( numbervars(Goals, 0, _, [singletons(true)]),
            append(Goals1, [Goal], Goals),
            append(Locations1, [Location], Locations),
            length(Callers, Up),
            print_message(debug,
                          ddebug(backtrace(Goals1, Locations1, Hidden,
                                           Goal, Location, Up, State)))
          ).

%!  source_locations(+Nodes, -Locations) is det.
%
%   Locations are the sources to show for  Nodes:   for  an answer this is
%   the clause that was used (exit port),  otherwise the place where it is
%   called (call port).  This is `-` if there is no source.  This is called
%   for all goals we print together because dd_call_locations/2 is slow.

source_locations(Nodes, Locations) :-
    exclude(is_answer, Nodes, Calls),
    dd_call_locations(Calls, CallLocations),
    source_locations(Nodes, CallLocations, Locations).

source_locations([], _, []).
source_locations([Node|T], Calls, [Location|LT]) :-
    is_answer(Node),
    !,
    (   dd_location(Node, Location0)
    ->  Location = Location0
    ;   Location = (-)
    ),
    source_locations(T, Calls, LT).
source_locations([_|T], [Location|Calls], [Location|LT]) :-
    source_locations(T, Calls, LT).

is_answer(Node) :-
    dd_kind(Node, answer).

%!  factorize(+Bool, +Term, -Factorized, -Subst) is det.
%
%   Print subterms that appear more than once separately.  Not for terms
%   that are small and not for the goals themselves.

factorize(false, Term, Term, []).
factorize(true, Term, Factorized, Subst) :-
    term_factorized(Term, Factorized, Subst0),
    rebind_small(Subst0, Subst1),
    Factorized = v(Goal,Goals,Path),
    append([Goal|Goals], Path, All),
    rebind_goals(All, Subst1, Subst).

rebind_small([], []).
rebind_small([Var=Value|T0], T) :-
    term_size(Value, Size),
    Size < 20,
    !,
    Var = Value,
    rebind_small(T0, T).
rebind_small([H|T0], [H|T]) :-
    rebind_small(T0, T).

rebind_goals([], Subst, Subst).
rebind_goals([H0|T], Subst0, Subst) :-
    strip_module(H0, _, H),
    var(H),
    select(X=Value, Subst0, Subst1),
    X == H,
    !,
    H = Value,
    rebind_goals(T, Subst1, Subst).
rebind_goals([_|T], Subst0, Subst) :-
    rebind_goals(T, Subst0, Subst).

%!  feedback(+Message) is det.
%
%   Tell about the command the user typed.  This continues the line of the
%   prompt.

feedback(Message) :-
    print_message(information, ddebug(feedback(Message))).

                /*******************************
                *         READ COMMANDS        *
                *******************************/

%!  read_command(+State, -Command) is det.
%
%   Get a new command from the user.  At end of file, Command is `quit`.

read_command(State, Command) :-
    print_prompt(State),
    read_key(State, Key),
    (   Key == end_of_file
    ->  Command = quit,
        feedback(command(quit))
    ;   Key = link(Command)
    ->  feedback(command(Command))
    ;   key_command(Key, _, Command0, _Help)
    ->  (   Command0 == help
        ->  help(State),
            read_command(State, Command)
        ;   relevant(Command0, State)
        ->  command_args(Command0, Command)
        ;   no_more(Command0),
            read_command(State, Command)
        )
    ;   char_type(Key, digit(D)),
        D > 0
    ->  Command = down(D),
        feedback(goal_number(D))
    ;   feedback(unknown_command),
        read_command(State, Command)
    ).

print_prompt(State) :-
    dd_path(State.session, Path),
    print_message(debug, ddebug(prompt(State.phase, Path))).

command_args(Command, Command) :-
    atom(Command),
    !,
    feedback(command(Command)).
command_args(Command0, Command) :-
    Command0 =.. [Name,Type],
    print_message(debug, ddebug(argument(Name))),
    current_input(In),
    read_line_to_string(In, Line),
    (   end_of_file(Line)
    ->  Command = quit
    ;   convert_arg(Type, Line, Arg)
    ->  Command =.. [Name,Arg]
    ;   feedback(invalid_argument),
        command_args(Command0, Command)
    ).

convert_arg(int, String, Int) =>
    catch(number_string(Int, String), error(_,_), fail),
    integer(Int).
convert_arg(text, String, Text) =>
    split_string(String, "", " \t", [Stripped]),
    Stripped \== "",
    Text = String.                      % leading space: see dd_query/3

end_of_file(end_of_file) :-
    !.
end_of_file(-1).

%   key_command(?Key, ?Label, ?Command, ?Help)
%
%   Label is how Key is shown in the help.  Commands are shown in the order
%   of this table.

key_command(c,     c,        correct,
            "Correct").
key_command(w,     w,        wrong,
            "Wrong").
key_command(i,     i,        inadmissible,
            "Inadmissible").
key_command(u,     u,        undo,         "Undo the last verdict").
key_command(up,    '\u2191', up,           "Go to the caller").
key_command(k,     k,        up,           "Go to the caller").
key_command(down,  '\u2193', down,         "Go to the first goal").
key_command(j,     j,        down,         "Go to the first goal").
key_command(left,  '\u2190', left,         "Go to the previous goal").
key_command(h,     h,        left,         "Go to the previous goal").
key_command(right, '\u2192', right,        "Go to the next goal").
key_command(l,     l,        right,        "Go to the next goal").
key_command('1-9', '1-9',    down(int),    "Go to goal with this number").
key_command(d,     d,        down(int),    "Go to goal with this number").
key_command(t,     t,        top,          "Go to the query").
key_command(g,     g,        goals,        "Show the goals that lead here (backtrace)").
key_command(m,     m,        more,         "Show more goals and answers").
key_command(v,     v,        answers,      "Go to the proof of an answer").
key_command(s,     s,        search,
            "Show all calls made by this goal, including failed ones").
key_command('/',   /,        find(text),   "Find goal below this one, using text or = Pattern").
key_command('V',   'V',      values,       "Show the variables of the clause").
key_command(e,     e,        edit,         "Edit the source").
key_command('L',   'L',      listing,      "List the source").
key_command('F',   'F',      factorize,
            "Show terms that appear more than once only once (toggle)").
key_command(n,     n,        next,         "Next answer of the query").
key_command(b,     b,        break,        "Run nested toplevel").
key_command(a,     a,        abort,        "Abort").
key_command(q,     q,        quit,         "Quit").
key_command('\u0004', 'Ctrl-D', quit,      "Quit").
key_command('?',   ?,        help,         "Help").

%   Verdicts mean something else for a goal that is true and a call.

verdict_help(Command, State, Help) :-
    current_node(State, Node),
    dd_kind(Node, Kind),
    (   Kind == call
    ->  Type = call
    ;   is_undefined(Node)
    ->  Type = undefined
    ;   Type = goal
    ),
    verdict_help_(Command, Type, Help).

verdict_help_(correct, goal, "Correct: this is true").
verdict_help_(wrong,   goal, "Wrong: this is not true").
verdict_help_(correct, undefined, "Correct: this is undefined").
verdict_help_(wrong,   undefined, "Wrong: this is true or false").
verdict_help_(correct, call, "Correct: the answers are true and none is missing").
verdict_help_(wrong,   call, "Wrong: an answer is wrong or missing").
verdict_help_(inadmissible, _,
              "Inadmissible: should not be called with these arguments").

command_help(true, Help) :-
    !,
    Help = "Should be true".
command_help(false, Help) :-
    !,
    Help = "Should be false".
command_help(Command, Help) :-
    key_command(_, _, Command, Help0),
    !,
    Help = Help0.
command_help(Command, Help) :-
    compound(Command),
    compound_name_arity(Command, Name, 1),
    compound_name_arity(General, Name, 1),
    key_command(_, _, General, Help0),
    !,
    Help = Help0.
command_help(Command, Command).

%!  relevant(+Command, +State) is semidet.
%
%   True when Command makes sense in the current state.

relevant(up, State) =>
    \+ at_top(State).
relevant(top, State) =>
    \+ at_top(State).
relevant(goals, State) =>
    \+ at_top(State).
relevant(down, State) =>
    has_children(State).
relevant(down(_), State) =>
    has_children(State).
relevant(find(_), State) =>
    has_children(State).
relevant(left, State) =>
    dd_callers(State.session, [caller(_,I,_)|_]),
    I > 1.
relevant(right, State) =>
    dd_callers(State.session, [caller(_,I,Count)|_]),
    I < Count.
relevant(more, State) =>
    hidden(State).
relevant(undo, State) =>
    dd_verdicts(State.session, [_|_]).
relevant(search, State) =>
    current_node(State, Node),
    \+ dd_kind(Node, call).
relevant(answers, State) =>
    current_node(State, Node),
    dd_kind(Node, call),
    search_answers(Node, [_|_]).
relevant(values, State) =>
    current_node(State, Node),
    dd_clause(Node, _).
relevant(edit, State) =>
    current_node(State, Node),
    \+ \+ dd_location(Node, _).
relevant(next, State) =>
    State.next == true.
relevant(_, _) =>
    true.

at_top(State) :-
    dd_path(State.session, top).

has_children(State) :-
    dd_current_children(State.session, [_|_]).

%   Ask for a number between 1 and High.  Selected is an integer, `more`
%   or the command for the link the user clicked.

ask_select(What, High, State, Selected) :-
    print_message(debug, ddebug(select(What, High))),
    (   High =< 9
    ->  read_key(State, Key),
        print_message(debug, ddebug(end_of_line)),
        (   Key = link(Selected)
        ->  true
        ;   char_type(Key, digit(Selected))
        )
    ;   current_input(In),
        waiting(line, State, read_line_to_string(In, Line)),
        string(Line),
        (   link_text(Selected, Line)
        ->  true
        ;   split_string(Line, "", " ", ["m"])
        ->  Selected = more
        ;   catch(number_string(Selected, Line), error(_,_), fail)
        )
    ),
    (   integer(Selected)
    ->  Selected >= 1,
        Selected =< High
    ;   true
    ).

%   Ask what the truth value of an undefined goal should be.

ask_truth(State, Command) :-
    print_message(debug, ddebug(ask_truth)),
    read_key(State, Key),
    print_message(debug, ddebug(end_of_line)),
    (   Key = link(Command)
    ->  true
    ;   truth_key(Key, Command)
    ).

truth_key(t, true).
truth_key(f, false).

%   Show the commands that make sense now.

help(State) :-
    findall(Command, key_command(_, _, Command, _), Commands0),
    list_to_set(Commands0, Commands),
    findall(Labels-Help,
            ( member(Command, Commands),
              Command \== help,
              relevant(Command, State),
              command_labels(Command, State, Labels, Help)
            ),
            Lines),
    feedback(help(Lines)).

command_labels(Command, State, Labels, Help) :-
    findall(Label-Help0, key_command(_, Label, Command, Help0), Pairs),
    pairs_keys_values(Pairs, LabelList, [Help1|_]),
    (   verdict_help(Command, State, Help2)
    ->  Help = Help2
    ;   Help = Help1
    ),
    atomics_to_string(LabelList, ', ', Labels).

%!  read_key(+State, -Key) is det.
%
%   Read the first character for the command.  Key is a character, the name
%   of a cursor key, `end_of_file` or link(Command) if the user clicked a
%   link.  See follow_link/2.

read_key(State, Key) :-
    waiting(key, State, with_tty_raw(read_key_(Key, []))).

read_key_(Key, Sofar) :-
    get_code(Code),
    append(Sofar, [Code|T], Codes),
    (   Code == -1
    ->  Key = end_of_file
    ;   append(Sofar, [Code], `\e_`)
    ->  read_string(current_input, "\e", "", _, Text),
        get_code(_),                    % \
        (   link_text(Command, Text)
        ->  Key = link(Command)
        ;   Key = '\e'
        )
    ;   key_code(Key0, Codes)
    ->  (   T == []
        ->  Key = Key0
        ;   append(Sofar, [Code], Sofar1),
            read_key_(Key, Sofar1)
        )
    ;   char_code(Key, Code)
    ).

key_code(up,    `\e[A`).
key_code(down,  `\e[B`).
key_code(left,  `\e[D`).
key_code(right, `\e[C`).

                /*******************************
                *             LINKS            *
                *******************************/

%   A link is written as
%
%       ddebug:Id:Path:Command
%
%   where Id identifies the call to dd_navigate/3 and `Path:Command` is the
%   text for the command at(Path,Command).  If the link is clicked we send
%   this text to the terminal, provided dd_navigate/3 is waiting for a
%   command.  This way it is processed as if it was typed.

:- dynamic
    waiting_for/3.                      % Thread, Id, How

%   True when this thread runs in an Epilog terminal.  Not the flag
%   `epilog`, which is only true if Epilog is the main window.

in_epilog :-
    current_predicate(epilog:ep_has_console/1),
    thread_self(Me),
    epilog:ep_has_console(Me),
    !.

%!  link_text(+Command, -Text) is det.
%!  link_text(-Command, +Text) is semidet.
%
%   Fails if Text is not valid.  As any program can write a link, we only
%   accept commands that move or judge.

link_text(at(Path,Command), Text) :-
    nonvar(Path),
    !,
    format(string(Text), '~w:~w', [Path,Command]).
link_text(at(Path,Command), Text) :-
    split_string(Text, ":", " \r\n", [PathS,CommandS]),
    atom_string(Path, PathS),
    atom_codes(Path, Codes),
    forall(member(C, Codes), (code_type(C, alnum) ; C == 0'.)),
    atom_string(Command, CommandS),
    link_command(Command, _).

link_command(show,         'go to ~w').
link_command(search,       'show all calls made by ~w').
link_command(answers,      'select an answer of ~w').
link_command(more,         'show more goals of ~w').
link_command(goals,        'show the goals that lead to ~w').
link_command(correct,      'judge ~w as correct').
link_command(wrong,        'judge ~w as wrong').
link_command(true,         'judge ~w: it should be true').
link_command(false,        'judge ~w: it should be false').
link_command(inadmissible, 'judge ~w as inadmissible call').

%   Run Goal, which waits for input, telling follow_link/2 how to send a
%   command.  How is one of `key` or `line`.

:- meta_predicate
    waiting(+, +, 0).

waiting(How, State, Goal) :-
    in_epilog,
    !,
    thread_self(Me),
    thread_property(Me, id(Thread)),
    Id = State.id,
    setup_call_cleanup(
        asserta(waiting_for(Thread, Id, How), Ref),
        once(Goal),
        erase(Ref)).
waiting(_, _, Goal) :-
    once(Goal).

%   epilog:tty_link_hook(+Terminal, +Link, -Label, -Goal, +Options) is
%   semidet.
%
%   Handle clicking `ddebug:` links in Epilog.  Not a PlDoc comment as this
%   would add the hook to the manual.

:- multifile
    epilog:tty_link_hook/5.

epilog:tty_link_hook(Terminal, URL, Label,
                     prolog_ddebug:follow_link(Terminal, URL), _Options) :-
    parse_link(URL, _Id, at(Path,Command)),
    link_command(Command, Format),
    goal_name(Path, Name),
    format(string(Label), Format, [Name]).

parse_link(URL, Id, Command) :-
    parse_link(URL, Id, _, Command).

parse_link(URL, Id, Text, Command) :-
    atom_concat('ddebug:', Rest, URL),
    sub_atom(Rest, B, _, A, :),
    !,
    sub_atom(Rest, 0, B, _, IdA),
    atom_number(IdA, Id),
    sub_atom(Rest, _, A, 0, Text),
    link_text(Command, Text).

follow_link(Terminal, URL) :-
    parse_link(URL, Id, Text, _),
    (   get(Terminal, thread, Me),
        thread_property(Me, id(Thread)),
        waiting_for(Thread, Id0, How)
    ->  (   Id0 == Id
        ->  link_input(How, Text, Input),
            send(Terminal, send, Input)
        ;   send(Terminal, report, warning,
                 'This goal is not from the current answer')
        )
    ;   send(Terminal, report, warning,
             'ddebug/1 is not waiting for a command')
    ).

link_input(key, Text, Input) :-
    format(string(Input), '\e_~w\e\\', [Text]).
link_input(line, Text, Input) :-
    format(string(Input), '~w\r', [Text]).

                /*******************************
                *            MESSAGES          *
                *******************************/

%   All output is printed using print_message/2.  We use
%
%     - `information` for lines that start with "% "
%     - `debug`, as the tracer, for the goals, prompts and anything else
%       that has its own layout.
%
%   We do not use `warning` for feedback on a command as this may stop
%   Prolog.  See the command line option ``--on-warning``.

:- multifile
    prolog:message//1.

prolog:message(ddebug(Message)) -->
    dd_message(Message).

dd_message(feedback(Message)) -->
    [ at_same_line, '% ' ],
    feedback(Message).
dd_message(no_more_answers) -->
    [ 'No more answers' ].
dd_message(recording) -->
    [ 'Recording all calls' ].
dd_message(goal(Goal, State)) -->
    goal_message(Goal, State).
dd_message(bug(State)) -->
    found_bug,
    { current_node(State, Node) },
    bug(Node, State).
dd_message(bug_call(State)) -->
    found_bug,
    [ nl,
      ansi(warning, 'This goal should not be called this way, \c
                     while the goals before', []),
      nl,
      ansi(warning, 'it are correct.  The clause that calls it is wrong.', [])
    ],
    { current_node(State, Node) },
    (   { dd_call_location(Node, Location) }
    ->  [ nl, ansi(warning, 'Called from ', []), url(Location) ]
    ;   []
    ).
dd_message(hits(Goals, From, More, State)) -->
    goals(Goals, State, '[~d]', From),
    (   { More > 0 }
    ->  [ ansi(comment, '% ... ~D more (`m`)', [More]), nl ]
    ;   []
    ).
dd_message(backtrace(Goals, Locations, Hidden, Query, Location, Up, State)) -->
    frames(Goals, Locations, 0, State),
    (   { Hidden > 0 }
    ->  [ ansi(comment, '~t~8|... ~D more goals', [Hidden]), nl ]
    ;   []
    ),
    frames([Query], [Location], Up, State).
dd_message(bindings(Bindings)) -->
    [ ansi(comment, '% Variables', []), nl ],
    { maplist(named_value, Bindings, Values) },
    values(Values).
dd_message(prompt(Phase, Path)) -->
    { goal_name(Path, Name),
      prompt_phase(Phase, Text)
    },
    [ ansi(bold, '~w ~w: ', [Text, Name]), flush ].
dd_message(argument(Name)) -->
    { arg_prompt(Name, Prompt) },
    [ at_same_line, ansi(code, '~w: ', [Prompt]), flush ].
dd_message(select(What, High)) -->
    { select_prompt(What, Prompt) },
    [ ansi(bold, '~w (1-~d): ', [Prompt, High]), flush ].
dd_message(ask_truth) -->
    [ ansi(bold, 'Should it be (t)rue or (f)alse: ', []), flush ].
dd_message(side_effects(Goal, Hazards)) -->
    [ 'To show all calls we must run ~p again.  This goal'-[Goal] ],
    side_effects(Hazards).
dd_message(ask_again) -->
    [ ansi(bold, 'Run it again? (y/n) ', []), flush ].
dd_message(end_of_line) -->
    [ at_same_line, nl ].
dd_message(line) -->
    line.

side_effects([]) -->
    [].
side_effects([H|T]) -->
    { side_effect(H, Text) },
    [ nl, '  - ~w'-[Text] ],
    side_effects(T).

side_effect(database, 'changes the database').
side_effect(global,   'changes global variables or flags').
side_effect(input,    'reads input').
side_effect(output,   'writes output').
side_effect(external, 'uses files, processes, threads, etc.').
side_effect(random,   'uses random numbers').
side_effect(unstable, 'may give another result each time').

prompt_phase(browse, 'Browsing').
prompt_phase(judge,  'Judging').
prompt_phase(found,  'Found the bug.  Browsing').

arg_prompt(down, 'Go to goal number').
arg_prompt(find, 'Find goal with text or = Pattern').

select_prompt(answer, 'Answer').
select_prompt(goal,   'Goal').

%   Feedback on commands.

feedback(command(at(Path, show))) -->
    !,
    { goal_name(Path, Name) },
    [ 'Go to ~w'-[Name] ].
feedback(command(at(Path, Command))) -->
    !,
    { goal_name(Path, Name),
      command_help(Command, Help)
    },
    [ '~w: ~w'-[Name, Help] ].
feedback(command(Command)) -->
    { command_help(Command, Help) },
    [ '~w'-[Help] ].
feedback(goal_number(Nth)) -->
    [ 'Goal ~w'-[Nth] ].
feedback(unknown_command) -->
    [ ansi(warning, 'Unknown command (? for help)', []) ].
feedback(invalid_argument) -->
    [ ansi(warning, 'Invalid argument', []) ].
feedback(no_goal(Path)) -->
    [ ansi(warning, 'There is no goal ~w', [Path]) ].
feedback(not_possible(Command)) -->
    { command_help(Command, Help) },
    [ ansi(warning, 'Not possible: ~w', [Help]) ].
feedback(no_replay(different, Goal)) -->
    !,
    [ ansi(warning, 'Running ~p again gives another result', [Goal]) ].
feedback(no_replay(Why, Goal)) -->
    [ ansi(warning, 'Cannot run ~p again: ~w', [Goal, Why]) ].
feedback(no_bindings) -->
    [ ansi(warning, 'No bindings', []) ].
feedback(no_source) -->
    [ ansi(warning, 'No source', []) ].
feedback(no_match(top)) -->
    [ 'No matching goals' ].
feedback(no_match(proof)) -->
    [ 'No matching goals in the proof of this answer (`s` shows all calls ',
      'made by the current goal)'
    ].
feedback(no_match(below)) -->
    [ 'No matching goals below this one (`t` goes to the top)' ].
feedback(hits(Count)) -->
    [ 'Found ~D goals'-[Count] ].
feedback(caller_admissible) -->
    [ 'Is this goal, which made the call, admissible?' ].
feedback(help(Lines)) -->
    [ 'Commands' ],
    help_lines(Lines).

help_lines([]) -->
    [].
help_lines([Labels-Help|T]) -->
    [ nl,
      '  ', ansi(bold, '~w', [Labels]), '~t~16|'-[], '~w'-[Help]
    ],
    help_lines(T).

%   Describe the bug.

found_bug -->
    [ ansi([bold,fg(red)], 'Found the bug', []) ].

bug(Node, State) -->
    { wrong_child(Node, State) },
    !,
    bug_line('This goal and wrong goals it calls depend on each other.'),
    bug_line('A clause of one of these predicates is wrong or missing.').
bug(Node, State) -->
    { dd_kind(Node, call) },
    !,
    bug_line('This call is wrong, but the calls it makes are correct.'),
    bug_line('A clause of this predicate is wrong or missing.'),
    (   { dd_goal(Node, Goal),
          combines_answers(Goal)
        }
    ->  bug_line('Or, the way the table combines the results is wrong.')
    ;   []
    ),
    (   { dd_current_children(State.session, Children),
          member(Child, Children),
          dd_property(Child, status(pruned)),
          \+ dd_property(Child, trusted)
        }
    ->  bug_line('Some calls may have more answers.  Check for cuts.')
    ;   []
    ).
bug(Node, State) -->
    { dd_property(Node, tabled),
      dd_no_children(State.session, _)
    },
    !,
    bug_line('This tabled goal is wrong.  We do not know its proof.').
bug(Node, State) -->
    bug_line('This goal is wrong, but the goals it depends on are correct.'),
    (   { dd_hides_goals(Node) }
    ->  bug_line('It also depends on goals that failed or findall/3, etc.'),
        [ nl ],
        { dd_path(State.session, Path) },
        link(at(Path,search), State, warning, 'Use `s` to check these.', [])
    ;   []
    ).

%   A goal called by Node is wrong.  Normally this is the cause, but not if it
%   depends on Node.

wrong_child(Node, State) :-
    dd_goal(Node, Goal),
    dd_current_children(State.session, Children),
    member(Child0, Children),
    dd_goal(Child0, Goal0),
    (   negated_goal(Goal0, _)
    ->  dd_children(Child0, [Child], State.session.options)
    ;   Child = Child0
    ),
    dd_goal(Child, Goal1),
    Goal1 \=@= Goal,
    not_correct(State, Child),
    !.

bug_line(Text) -->
    [ nl, ansi(warning, '~w', [Text]) ].

%!  goal_message(+Goal:dict, +State)//
%
%   Show the current goal as a clause.  See print_state/1.

goal_message(Goal, State) -->
    line,
    callers(Goal.path, Goal.callers, Goal.hidden_callers, State),
    location(Goal.node, State),
    head(Goal.node, Goal.goal, Goal.children, State),
    body(Goal.goals, Goal.children, Goal.hidden, State),
    where(Goal.where),
    constraints(Goal.constraints),
    node_answers(Goal.node, State),
    no_children(State.session),
    question(State).

callers([], _, _, _) -->
    [].
callers([H|T], Callers, Hidden, State) -->
    { maplist(arg(1), Callers, Nodes),
      source_locations(Nodes, Locations)
    },
    [ ansi(comment, '% Callers: ', []) ],
    callers_([H|T], Locations, 1, State),
    (   { Hidden > 0 }
    ->  { dd_path(State.session, Path) },
        [ ansi(comment, ' <- ', []) ],
        link(at(Path,goals), State, comment, '... ~D more (g)', [Hidden])
    ;   []
    ),
    [ nl ].

callers_([], _, _, _) -->
    [].
callers_([Goal|T], [Location|LT], Up, State) -->
    { dd_path(State.session, Up, Path) },
    link(at(Path,show), State, comment, '[\u2191~d]', [Up]),
    [ ' ' ],
    goal(Goal, code, Location),
    (   { T == [] }
    ->  []
    ;   [ ansi(comment, ' <- ', []) ],
        { Up1 is Up+1 },
        callers_(T, LT, Up1, State)
    ).

frames([], _, _, _) -->
    [].
frames([Goal|T], [Location|LT], Up, State) -->
    { dd_path(State.session, Up, Path),
      (   Up == 0
      ->  Format = '[~d]'
      ;   Format = '[\u2191~d]'
      ),
      Up1 is Up+1
    },
    index(Format, Up, at(Path,show), State),
    goal(Goal, code, Location),
    [ nl ],
    frames(T, LT, Up1, State).

%   Tell what we are looking at.

location(Node, State) -->
    { dd_path(State.session, Path),
      goal_name(Path, Name),
      dd_kind(Node, Kind)
    },
    (   { Kind == call }
    ->  [ ansi(comment, '% All calls and answers of ~w', [Name]) ],
        { Source = 'Predicate' }
    ;   { dd_property(Node, combined) }
    ->  [ ansi(comment, '% Results that are combined for ~w', [Name]) ],
        { Source = 'Predicate' }
    ;   [ ansi(comment, '% Proof of ~w', [Name]) ],
        { Source = 'Clause' }
    ),
    (   { dd_location(Node, Location) }
    ->  [ ansi(comment, '.  ~w: ', [Source]), url(Location) ]
    ;   []
    ),
    [ nl ].

goal_name(top, 'the query') :-
    !.
goal_name(Path, Name) :-
    atom_concat('goal ', Path, Name).

head(Node, Goal, Children, State) -->
    goal(Goal, bold),
    (   { Children == [] }
    ->  [ ansi(bold, '.', []) ]
    ;   [ ansi(bold, ' :-', []) ]
    ),
    notes(Node, State),
    [ nl ].

body(Goals, Children, Hidden, State) -->
    { length(Goals, Count0),
      Count is Count0+Hidden,
      source_locations(Children, Locations)
    },
    body_goals(Goals, Children, Locations, 1, Count, State),
    hidden(Hidden, goals, State).

body_goals([], _, _, _, _, _) -->
    [].
body_goals([Goal|T], [Node|NT], [Location|LT], Nth, Count, State) -->
    { dd_path_below(State.session, [Nth], Path),
      Nth1 is Nth+1
    },
    index('[~d]', Nth, at(Path,show), State),
    goal(Goal, code, Location),
    (   { Nth == Count }
    ->  [ ansi(code, '.', []) ]
    ;   [ ansi(code, ',', []) ]
    ),
    notes(Node, State),
    [ nl ],
    body_goals(T, NT, LT, Nth1, Count, State).

hidden(0, _, _) -->
    !.
hidden(Hidden, What, State) -->
    { dd_path(State.session, Path) },
    [ '~t~8|'-[] ],
    link(at(Path,more), State, comment, '... ~D more ~w (m)', [Hidden, What]),
    [ nl ].

%   Notes behind the goal: result of a call, verdict and other properties
%   that are relevant to the user.

notes(Node, State) -->
    { findall(ansi(Style, '~w', [Note]),
              note(Node, State, Style, Note),
              Notes)
    },
    (   { Notes == [] }
    ->  []
    ;   [ ansi(comment, '  % ', []) ],
        notes(Notes)
    ).

notes([Note]) -->
    !,
    [ Note ].
notes([Note|T]) -->
    [ Note, ansi(comment, ', ', []) ],
    notes(T).

note(Node, State, Style, Note) :-
    dd_verdict(State.session, Node, Verdict),
    verdict_style(Verdict, Style),
    verdict_note(Verdict, Node, Note).
note(Node, _, warning, undefined) :-
    is_undefined(Node).
note(Node, _, Style, Note) :-
    dd_kind(Node, call),
    dd_property(Node, status(Status)),
    dd_property(Node, answer_count(Count)),
    call_note(Status, Count, Style, Note).
note(Node, _, warning, Note) :-         % call with undefined answers
    dd_kind(Node, call),
    search_answers(Node, Answers),
    include(is_undefined, Answers, Undefined),
    length(Undefined, Count),
    (   Count == 0
    ->  fail
    ;   Undefined = Answers
    ->  Note = undefined
    ;   format(atom(Note), '~D undefined', [Count])
    ).
note(Node, _, comment, tabled) :-
    \+ \+ dd_property(Node, tabled).

is_undefined(Node) :-
    dd_property(Node, undefined).

verdict_style(correct, fg(green)).
verdict_style(wrong, fg(red)).
verdict_style(true, fg(red)).
verdict_style(inadmissible, fg(red)).

verdict_note(true, _, 'should be true') :-
    !.
verdict_note(wrong, Node, Note) :-
    is_undefined(Node),
    !,
    Note = 'should be false'.
verdict_note(Verdict, _, Verdict).

call_note(raised, _, warning, 'raised an exception').
call_note(Status, 0, warning, Note) :-
    !,
    Status \== raised,
    Note = failed.
call_note(Status, Count, comment, Note) :-
    (   Count == 1
    ->  Answers = '1 answer'
    ;   format(atom(Answers), '~D answers', [Count])
    ),
    (   Status == pruned
    ->  atom_concat(Answers, ', maybe more', Note)
    ;   Note = Answers
    ).

where([]) -->
    !.
where(Values) -->
    [ ansi(comment, '% where', []), nl ],
    values(Values).

values([]) -->
    [].
values([Var=Value|T]) -->
    [ ansi(code, '~t~p = ~10|', [Var]) ],
    goal(Value, code),
    [ nl ],
    values(T).

%   Unbound variables get their name.

named_value(Name=Value, '$VAR'(Name)=Value).

constraints([]) -->
    !.
constraints(Constraints) -->
    [ ansi(comment, '% with constraints', []), nl ],
    constraints_(Constraints).

constraints_([]) -->
    [].
constraints_([H|T]) -->
    [ '~t~10|'-[] ],
    goal(H, code),
    [ nl ],
    constraints_(T).

node_answers(Node, State) -->
    { dd_kind(Node, call),
      search_answers(Node, Answers),
      Answers = [_|_],
      !,
      limited(State.limit, Answers, Shown, Hidden),
      foldl(answer_step, Shown, Pairs, 1, _)
    },
    [ ansi(comment, '% Answers', []), nl ],
    goals(Pairs, State, '(~d)', 1),
    hidden(Hidden, answers, State).
node_answers(_, _) -->
    [].

answer_step(Answer, [Step]-Answer, I, I2) :-
    atom_concat(a, I, Step),
    I2 is I+1.

no_children(Session) -->
    { dd_no_children(Session, Text) },
    !,
    [ ansi(warning, '% ~s', [Text]), nl ].
no_children(_) -->
    [].

%   When judging, ask for a verdict if the current node has none.

question(State) -->
    { State.phase == judge,
      current_node(State, Node),
      \+ dd_verdict(State.session, Node, _),
      !,
      dd_question(Node, Question),
      dd_path(State.session, Path)
    },
    [ ansi(bold, '~w', [Question]), '  ' ],
    link(at(Path,correct), State, comment, '(c)orrect', []),
    [ ansi(comment, ', ', []) ],
    wrong_link(Node, Path, State),
    [ ansi(comment, ', ', []) ],
    link(at(Path,inadmissible), State, comment, '(i)nadmissible call', []),
    [ nl ].
question(_) -->
    [].

wrong_link(Node, Path, State) -->
    { is_undefined(Node) },
    !,
    [ ansi(comment, '(w)rong: should be ', []) ],
    link(at(Path,true), State, comment, 'true', []),
    [ ansi(comment, ' or ', []) ],
    link(at(Path,false), State, comment, 'false', []).
wrong_link(_, Path, State) -->
    link(at(Path,wrong), State, comment, '(w)rong', []).

%   Emit a list Steps-Node, where Steps start at the current node.

goals(Goals, State, Format, I) -->
    { pairs_values(Goals, Nodes),
      source_locations(Nodes, Locations)
    },
    goals(Goals, Locations, State, Format, I).

goals([], _, _, _, _) -->
    [].
goals([Steps-Node|T], [Location|LT], State, Format, I) -->
    { dd_path_below(State.session, Steps, Path),
      display_node(State.module, Node, Goal0),
      copy_term(Goal0, Goal, _),
      numbervars(Goal, 0, _, [singletons(true)]),
      I2 is I+1
    },
    index(Format, I, at(Path,show), State),
    goal(Goal, code, Location),
    (   { is_undefined(Node) }
    ->  [ ansi(comment, '  % ', []), ansi(warning, 'undefined', []) ]
    ;   []
    ),
    [ nl ],
    goals(T, LT, State, Format, I2).

index(Format, I, Command, State) -->
    { format(string(Label), Format, [I]),
      string_length(Label, Len),
      Pad is max(0, 7-Len)
    },
    [ '~t~*|'-[Pad] ],
    link(Command, State, comment, '~w', [Label]),
    [ ' ' ].

%!  goal(+Goal, +Style)// is det.
%!  goal(+Goal, +Style, +Location)// is det.
%
%   Emit Goal.  If Location is not `-`, make it a link to its source.

goal(Goal, Style) -->
    { current_prolog_flag(debugger_write_options, Options) },
    [ ansi(Style, '~W', [Goal, Options]) ].

goal(Goal, Style, Location) -->
    { Location = _:_,
      !,
      current_prolog_flag(debugger_write_options, Options)
    },
    [ url(Location, ansi(Style, '~W', [Goal, Options])) ].
goal(Goal, Style, _) -->
    goal(Goal, Style).

%!  link(+Command, +State, +Style, +Format, +Args)// is det.
%
%   Emit ansi(Style, Format, Args).  In Epilog, make this a link that runs
%   Command.

link(Command, State, Style, Format, Args) -->
    { in_epilog,
      !,
      link_text(Command, Text),
      format(atom(URL), 'ddebug:~w:~w', [State.id, Text])
    },
    [ url(URL, ansi(Style, Format, Args)) ].
link(_, _, Style, Format, Args) -->
    [ ansi(Style, Format, Args) ].

%   A line across the screen.

line -->
    { tty_width(Width) },
    [ '~`\u2015t~*|'-[Width], nl ].

tty_width(W) :-
    catch(tty_size(_, TtyW), error(_,_), fail),
    !,
    W is max(60, TtyW-8).
tty_width(60).
