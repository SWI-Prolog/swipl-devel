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


:- module(test_prolog_ddebug, [test_prolog_ddebug/0]).
:- use_module(library(plunit)).
:- use_module(library(prolog_proof)).
:- use_module(library(prolog_proof_search)).
:- use_module(library(prolog_diagnose)).
:- use_module(library(prolog_ddebug)).
:- use_module(library(debug), [assertion/1]).
:- autoload(library(apply), [exclude/3, maplist/3]).
:- autoload(library(aggregate), [aggregate_all/3]).
:- autoload(library(lists), [member/2, memberchk/2, numlist/3, reverse/2]).
:- autoload(library(wfs), [call_delays/2]).

/** <module> Test declarative debugging

Test finding bugs using an oracle and the navigator for the terminal.  The
latter reads commands from a string.
*/

test_prolog_ddebug :-
    run_tests([ diagnose,
                ddebug,
                ddebug_side_effects,
                ddebug_moded,
                ddebug_undefined
              ]).


:- if(current_predicate(system:'$search_new'/2)).

%   Predicates for testing dd_clauses/4.

c(1).
c(2).

cl(1) :- !, c(1).
cl(X) :- X > 1, c(X).
cl(_).

cl_bind(X, f(Y)) :- d(Y, Z), c(X), c(W), Z =:= W.
cl_or(X) :- ( d(1, X) ; d(2, X) ), X > 5.
d(1, 2).
d(2, 3).

cl2(a) :- c(1).
cl2(b) :- c(1).
cl2(_) :- c(1), c(3), c(1).
cl2(X) :- X = c.

cl_stop(X) :- c(Y), Y = f(X).

cl_ssu(f(_)) => true.
cl_ssu(_) => c(1).

cl_raise(X) :- c(1), _ is X+1.

:- table cl_tab/1.
cl_tab(X) :- c(X).
cl_tab(X) :- c(4), X = 4.
cl_tab(5).

:- table cl_undef/1.
cl_undef(1) :- tnot(cl_undef(1)).
cl_undef(2).

cl_dyn(1).
cl_dyn(2).
cl_dyn(3).
cl_dyn(X) :- c(X).

:- begin_tests(diagnose).

test(wrong, Bug == bug(insert2(4,[2,3],[2,4,3]))) :-
    wrong_answer(isort([4,1,2,3], _), full, [], Bug).
test(wrong_cut, Bug == bug(insert2(4,[2,3],[2,4,3]))) :- % goals are run again
    wrong_answer(isort([4,1,2,3], _), full, [max_nodes(4)], Bug).
test(wrong_maplist, Bug == bug(double(2,5))) :- % called by trusted goal
    wrong_answer(doubles([1,2,3], _), full, [], Bug).
test(inadmissible, Bug == bug_call(half_sum(1,2,1), half(3,1))) :-
    wrong_answer(half_sum(1, 2, _), full, [], Bug).
test(unknown, Bug == unknown(insert2(4,[2,3],[2,4,3]))) :-
    wrong_answer(isort([4,1,2,3], _), partial, [], Bug).
test(missing, Bug =@= bug(ins(1,[],_))) :-
    missing_answer(m([2,1], _), full, [], Bug).
test(missing_cut, Bug =@= bug(ins(1,[],_))) :-
    missing_answer(m([4,3,2,1], _), full, [max_nodes(6)], Bug).
test(hides, L == [true,true,true,false,false]) :-
    maplist(hides, [ choose(2,_), all(_), none(3),
                     isort([1],_), doubles([1],_)
                   ], L).
test(start, Goal == test_prolog_ddebug:choose(1,yes)) :-
    record_proof(choose(1,_), Proof),
    dd_start(Proof, Node),
    dd_goal(Node, Goal).
test(hides_var, true) :-                % do not bind the condition
    forall(member(Body, [_, (_;_), (_,_), _:_, \+ _]),
           ( copy_term(Body, Copy),
             ignore(prolog_diagnose:hidden_in_body(Body)),
             prolog_diagnose:unifications(Body),
             assertion(Body =@= Copy)
           )).
test(location, true) :-
    record_proof(doubles([1], _), Proof),
    !,
    dd_start(Proof, Node),
    dd_children(Node, [Maplist]),
    dd_location(Node, File:Line),
    dd_call_location(Maplist, File:CallLine),
    assertion(CallLine =:= Line+1).
test(locations, Lines == [2,1,-,2,3]) :-
    record_proof(located(_), Proof),
    !,
    dd_start(Proof, Node),
    dd_children(Node, [A,B,C]),
    dd_location(Node, File:Line),
    dd_call_locations([B,A,Proof,B,C], Locations),
    maplist(relative_line(File, Line), Locations, Lines).

relative_line(_, _, -, -).
relative_line(File, Line0, File:Line, Rel) :-
    Rel is Line-Line0.

test(clauses, L =@= [answers(1), match, match]) :-
    clauses(cl(1), L).
test(clauses, L =@= [no_match, answers(1), failed(c(3),b), no_match]) :-
    clauses(cl2(b), L).
test(clauses, L =@= [no_match, no_match, failed(c(3),z), no_match]) :-
    clauses(cl2(z), L).
test(clauses, L =@= [stopped(c(_),1)]) :-
    clauses(cl_stop(1), L).
test(clauses, L =@= [no_match, answers(1)]) :-
    clauses(cl_ssu(_), L).
test(clauses, L =@= [raised(_ is a+1,a)]) :-
    clauses(cl_raise(a), L).
test(clauses, [ cleanup(abolish_all_tables),
                L =@= [answers(2), failed(c(4),_), answers(1)] ]) :-
    clauses(cl_tab(_), L).
test(clauses, [ cleanup(abolish_all_tables),
                L =@= [undefined(1), answers(1)] ]) :-
    clauses(cl_undef(_), L).
test(clauses, L =@= [failed(c(7),7)]) :-
    clauses(cl_dyn(7), L, [max_clauses(2)]).
test(clause_bindings, B =@= ['X'=1,'Y'=2,'Z'=3,'W'=_]) :- % 2 answers for W
    clause_bindings(cl_bind(1, f(2)), B).
test(clause_bindings, B =@= ['X'=_]) :- % conflict
    clause_bindings(cl_or(_), B).
test(clauses, fail) :-
    clauses(atom_length(a, 2), _).

:- end_tests(diagnose).

%   clauses(:Goal, -Status, +Options)
%
%   Replace the PC by the goal called there and the argument of Goal.

clauses(Goal, Status) :-
    clauses(Goal, Status, []).

clauses(Goal, Status, Options) :-
    catch(record_search(Goal, Root), _, true),
    (   var(Root)
    ->  record_search(catch(Goal, _, true), Root)
    ;   true
    ),
    dd_children(Root, Calls),
    member(Call, Calls),
    find_call(Call, Goal, Node),
    !,
    dd_children(Node, Children),
    dd_clauses(Node, Children, Clauses, Options),
    maplist(clause_status(Goal, Children), Clauses, Status).

%   Bindings for the first clause of Goal, which must have no answers.

clause_bindings(Goal, Bindings) :-
    record_search(Goal, Root),
    dd_children(Root, Calls),
    member(Call, Calls),
    find_call(Call, Goal, Node),
    !,
    dd_children(Node, Children),
    assertion(dd_property(Node, answer_count(0))),
    dd_clauses(Node, Children, [clause(Clause,_)|_], []),
    dd_clause_bindings(Node, Children, Clause, Bindings).

find_call(Node, Goal, Node) :-
    dd_goal(Node, _:Goal1),
    Goal1 =@= Goal,
    !.
find_call(Node, Goal, Call) :-
    dd_children(Node, Children),
    member(Child, Children),
    find_call(Child, Goal, Call),
    !.

clause_status(Goal, Children, clause(Clause,Status0), Status) :-
    (   Status0 =.. [Type,PC],
        memberchk(Type, [failed,raised,stopped])
    ->  member(Child, Children),
        dd_call_site(Child, Clause, PC),
        !,
        dd_goal(Child, _:Called),
        arg(1, Goal, Arg),
        Status =.. [Type,Called,Arg]
    ;   Status = Status0
    ).

:- begin_tests(ddebug).

test(quit, X == 1) :-
    dd(ddebug(num(X)), "q", _).
test(next, X == 2) :-
    dd(ddebug(num(X)), "nq", _).
test(eof, X == 1) :-
    dd(ddebug(num(X)), "", _).
test(no_more, true) :-                  % see the search after last answer
    dd(\+ ddebug(num(_)), "nnq", Out),
    has(Out, "No more answers"),
    has(Out, "2 answers").
test(no_search, true) :-
    dd(\+ ddebug(num(3), [mode(proof)]), "", Out),
    has(Out, "No more answers"),
    assertion(\+ sub_string(Out, _, _, _, "Recording")).
test(exception, throws(oops)) :-
    dd(ddebug(raise), "q", _).
test(backtrace, E-Text =@= error(type_error(evaluable, a/0),
                                 context(prolog_stack([]), _))-
                           "Arithmetic: `a/0' is not a function") :-
    dd(catch_with_backtrace(ddebug(type_err(1)), E, true), "q", Out),
    '$messages':message_to_string(E, Text),         % does not print the stack
    has(Out, "Arithmetic: `a/0' is not a function"),
    has(Out, "type_err2(1) at "),
    has(Out, "Recording all calls").
test(abort, [ condition(current_prolog_flag(threads, true)),
              Status-Msgs == exception(unwind(abort))-[] ]) :- % do not search
    thread_self(Me),
    thread_create(dd_messages(ddebug(abort), Me), Id),
    thread_join(Id, Status),
    findall(Msg, thread_get_message(Me, dd_message(Msg), [timeout(0)]), Msgs).

dd_messages(Goal, Queue) :-
    asserta((user:thread_message_hook(Term, _, _) :-
                 thread_send_message(Queue, dd_message(Term)))),
    call(Goal).

test(messages, Lines == []) :-          % all output uses print_message/2
    setup_call_cleanup(
        asserta((user:thread_message_hook(ddebug(_), _, _) :- true), Ref),
        dd(ddebug(half_sum(1,2,_)), "wciVg?mutq", Out),
        erase(Ref)),
    split_string(Out, "\n", " ", Lines0),
    exclude(==(""), Lines0, Lines).
test(raised, true) :-
    dd(catch(ddebug(outer), oops, true), "wwcq", Out),
    has(Out, "Should this raise an exception?"),
    has(Out, "Found the bug"),
    assertion(\+ sub_string(Out, _, _, _, "exception, failed")).
test(wrong, true) :-
    dd(ddebug(isort([4,1,2,3], _)), "wcwwq", Out),
    has(Out, "Is this correct?"),
    has(Out, "Found the bug"),
    has(Out, "the goals it depends on are correct").
test(judged_once, Count == 1) :-        % same goal twice, asked once
    dd(ddebug(twice(1, _)), "wcq", Out),
    has(Out, "Found the bug"),
    aggregate_all(count, sub_string(Out, _, _, _, "Is this correct?"),
                  Count).
test(inadmissible, true) :-
    dd(ddebug(half_sum(1,2,_)), "wciq", Out),
    has(Out, "should not be called this way"),
    has(Out, "Called from").
test(missing, true) :-
    dd(\+ ddebug(m([2,1], _)), "wwcwq", Out),
    has(Out, "Should this fail?"),
    has(Out, "wrong or missing").
test(condition, true) :-                % from proof to search
    dd(ddebug(choose(2, _)), "wswq", Out),
    has(Out, "Use `s`"),
    has(Out, "Should this fail?"),
    has(Out, "A clause of this predicate is wrong or missing").
test(answers, true) :-
    dd(ddebug(all(_)), "1sv\x1b[A\x1b[Aq", Out),
    has(Out, "% Answers").
test(callers, true) :-                  % only show the nearest three
    dd(ddebug(isort([1,2,3,4,5], _)), "1111q", Out),
    has(Out, "<- [\u21913] isort([2, 3, 4, 5], [2, 3, 4, 5]) <- ... 1 more (g)\n"),
    has(Out, "<- [\u21913] isort([1, 2, 3, 4, 5], [1, 2, 3, 4, 5])\n"),
    assertion(\+ sub_string(Out, _, _, _, "[\u21914]")).
test(goals, true) :-
    dd(ddebug(isort([4,1,2,3], _)), "11gq", Out),
    has(Out, "[0] isort([2, 3], [2, 3])"),
    has(Out, "[\u21911] isort([1, 2, 3], [1, 2, 3])"),
    has(Out, "[\u21912] isort([4, 1, 2, 3], ").
test(goals_deep, true) :-               % skip goals before the query
    numlist(1, 40, L),
    length(Keys0, 30),
    maplist(=(0'1), Keys0),
    string_codes(Down, Keys0),
    string_concat(Down, "gq", Keys),
    dd(ddebug(isort(L, _)), Keys, Out),
    has(Out, "[\u219120] "),
    has(Out, "... 9 more goals"),
    has(Out, "[\u219130] "),
    assertion(\+ sub_string(Out, _, _, _, "[\u219121] isort([10,")).
test(goals_top, true) :-
    dd(ddebug(num(_)), "gq", Out),
    assertion(\+ sub_string(Out, _, _, _, "[0]")).
test(values, true) :-
    dd(ddebug(half_sum(1,2,_)), "Vq", Out),
    has(Out, "X = 1"),
    has(Out, "Y = 2").
test(click, true) :-                    % what Epilog sends for a link
    dd(ddebug(isort([4,1,2,3], _)), "\e_1:show\e\\q", Out),
    has(Out, "% Go to goal 1").
test(click_judge, true) :-              % judges the goal of the link
    dd(ddebug(half_sum(1,2,_)), "2\e_top:wrong\e\\q", Out),
    has(Out, "% the query: Wrong"),
    has(Out, "Is this correct?").
test(click_invalid, true) :-
    dd(ddebug(num(_)), "\e_top:abort\e\\q", Out),
    has(Out, "Unknown command").
test(click_no_goal, true) :-
    dd(ddebug(num(_)), "\e_7.1:show\e\\q", Out),
    has(Out, "There is no goal 7.1").
test(link, C == at('1.s.a2',show)) :-
    prolog_ddebug:parse_link('ddebug:3:1.s.a2:show', 3, C).
test(bad_link, fail) :-
    member(URL, [ 'ddebug:3:top:abort',
                  'ddebug:x:top:show',
                  'ddebug:3:1\e:show',
                  'ddebug:3:1 2:show',
                  'ddebug:3:top',
                  'file:/top:show'
                ]),
    prolog_ddebug:parse_link(URL, _, _).
test(undo, true) :-
    dd(ddebug(num(_)), "wutuq", Out),
    has(Out, "Not possible: Undo the last verdict").
test(move, true) :-
    dd(ddebug(isort([2,1], _)), "\x1b[B\x1b[Clhkjtd2\nq", Out),
    has(Out, "Not possible: Go to the next goal"),
    has(Out, "Callers: [\u21911] isort([2, 1], [1, 2])").
test(find, true) :-
    dd(ddebug(isort([4,1,2,3], _)), "/Insert2(4,[2\n/insert2(4,[2\nq", Out),
    has(Out, "No matching goals in the proof"), % upper case: match case
    has(Out, "Callers: [\u21911] insert(4").
test(find_pattern, true) :-
    dd(ddebug(isort([4,1,2,3], _)),
       "/= insert(_,L,_), length(L,3)\n/= foo(\nq", Out),
    has(Out, "Proof of goal 2."),
    has(Out, "Syntax error").
test(find_all_calls, true) :-
    dd(\+ ddebug(isort([4,1,2,3], _), [mode(search)]), "/nomatch\nq", Out),
    has(Out, "No matching goals"),
    lacks(Out, "in the proof").
test(find_many, true) :-
    dd(ddebug(isort([4,1,2,3], _)), "/insert\n1q", Out),
    has(Out, "goals").
test(replay_error, true) :-
    dd(ddebug(rd(_), [max_nodes(1)]), "11q", Out, "x. y."),
    has(Out, "Cannot run").
test(attvar, true) :-
    dd(ddebug(frozen_goal(_)), "q", Out),
    has(Out, "with constraints"),
    has(Out, "freeze(").
test(cyclic, true) :-
    dd(ddebug((X = f(X), same(X, _))), "q", _).
test(commands, true) :-
    dd(ddebug(num(_)), "?LF%q", Out),
    has(Out, "Correct: this is true"),
    lacks(Out, "Go to the caller"),     % we are at the top
    lacks(Out, "Undo"),
    has(Out, "Unknown command").

test(help_goal, true) :-
    dd(ddebug(isort([2,1], _)), "2?q", Out),
    has(Out, "\u2191, k "),
    has(Out, "Go to the caller"),
    lacks(Out, "Go to the next goal").  % is the last
test(help_call, true) :-
    dd(\+ ddebug(many(_), [mode(search)]), "?q", Out),
    has(Out, "Correct: the answers are true and none is missing"),
    has(Out, "Go to the proof of an answer"),
    lacks(Out, "Next answer"),
    lacks(Out, "Show all calls").
test(phase, true) :-
    dd(ddebug(isort([4,1,2,3], _)), "wcwwcq", Out),
    has(Out, "Browsing the query"),
    has(Out, "Judging goal 1"),
    has(Out, "Found the bug.  Browsing goal 2").
test(search_text, true) :-
    dd(ddebug(half_sum(1,2,_)), "sq", Out),
    has(Out, "% Show all calls made by this goal"),
    lacks(Out, "% search").
test(ctrl_d, true) :-
    dd(ddebug(num(_)), "\u0004", Out),
    has(Out, "% Quit").
test(more, true) :-
    dd(\+ ddebug(many(_), [mode(search)]), "m", Out),
    has(Out, "... 81 more goals (m)"),
    has(Out, "[100]"),
    has(Out, "... 30 more answers (m)").
test(more_none, true) :-
    dd(ddebug(num(_)), "mq", Out),
    has(Out, "Not possible: Show more").
test(find_more, true) :-
    dd(\+ ddebug(many(_), [mode(search)]), "/>\nm\n30\nq", Out),
    has(Out, "Found 50 goals"),
    has(Out, "... 30 more (`m`)"),
    has(Out, "[30] 30>0"),
    has(Out, "All calls and answers of goal 60").

:- end_tests(ddebug).

:- begin_tests(ddebug_side_effects).

%   Running a query again with side effects needs confirmation.  Runs are
%   counted using a global variable, which snapshot/1 does not undo.

se(X) :- count_run, member(X, [1,2]).
se_fail :- count_run, fail.
se_raise :- count_run, X = a, _ is X+1.
se_db(X) :- assertz(se_fact(1)), se_fact(X), retractall(se_fact(_)), X > 1.
se_plain :- fail.

:- dynamic se_fact/1.

count_run :-
    nb_getval(ddebug_runs, N0),
    N is N0+1,
    nb_setval(ddebug_runs, N).

runs(Goal, Commands, Out, Runs) :-
    nb_setval(ddebug_runs, 0),
    dd(ignore(catch(Goal, error(_,_), true)), Commands, Out),
    nb_getval(ddebug_runs, Runs).

test(no, Runs == 1) :-
    runs(ddebug(se_fail), "n", Out, Runs),
    has(Out, "we must run se_fail again"),
    has(Out, "changes global variables or flags"),
    lacks(Out, "Recording all calls").
test(yes, Runs == 2) :-
    runs(ddebug(se_fail), "yq", Out, Runs),
    has(Out, "Recording all calls").
test(eof, Runs == 1) :-
    runs(ddebug(se_fail), "", _, Runs).
test(other_key, Runs == 2) :-
    runs(ddebug(se_fail), "xyq", _, Runs).
test(after_answers, Runs == 1) :-
    runs(ddebug(se(_)), "nnn", Out, Runs),
    has(Out, "Run it again?").
test(raise, Runs == 1) :-
    runs(ddebug(se_raise), "n", Out, Runs),
    has(Out, "Run it again?").
test(raise, error(type_error(evaluable, a/0), _)) :- % also if we say no
    nb_setval(ddebug_runs, 0),
    dd(ddebug(se_raise), "n", _).
test(direct) :-                         % the query is the built-in
    dd(\+ ddebug((nb_setval(ddebug_runs, 0), fail)), "n", Out),
    has(Out, "Run it again?").
test(mode_proof, Runs == 1) :-
    runs(ddebug(se_fail, [mode(proof)]), "", Out, Runs),
    lacks(Out, "Run it again?").
test(allowed, Runs == 2) :-
    runs(ddebug(se_fail, [hazards([global])]), "q", Out, Runs),
    lacks(Out, "Run it again?").
test(undone) :-                         % snapshot/1 handles the database
    dd(\+ ddebug(se_db(_)), "q", Out),
    lacks(Out, "Run it again?").
test(plain) :-
    dd(\+ ddebug(se_plain), "q", Out),
    lacks(Out, "Run it again?").

test(navigator, Seen == [proof,confirm,call]) :- % use another interface
    nb_setval(ddebug_runs, 0),
    nb_setval(ddebug_seen, []),
    \+ ddebug(se1(_), [navigator(seen_node), confirm(seen_confirm)]),
    nb_getval(ddebug_seen, Seen0),
    reverse(Seen0, Seen).
test(navigator_quit, X-Seen == 1-[proof]) :-
    nb_setval(ddebug_runs, 0),
    nb_setval(ddebug_seen, [quit]),
    ddebug(se(X), [navigator(seen_node)]),
    nb_getval(ddebug_seen, Seen0),
    exclude(==(quit), Seen0, Seen).

se1(X) :- count_run, X = 1.

%   Navigator that asks for all answers or quits immediately.

seen_node(Node, _Options, Action) :-
    nb_getval(ddebug_seen, Seen),
    dd_kind(Node, Kind),
    nb_setval(ddebug_seen, [Kind|Seen]),
    (   memberchk(quit, Seen)
    ->  Action = quit
    ;   Action = next
    ).

seen_confirm(Message) :-
    message_to_string(Message, Text),
    sub_string(Text, _, _, _, "again"),
    nb_getval(ddebug_seen, Seen),
    nb_setval(ddebug_seen, [confirm|Seen]).

:- end_tests(ddebug_side_effects).

:- begin_tests(ddebug_moded, [cleanup(abolish_all_tables)]).

test(combined, true) :-
    dd(ddebug(total(x,_)), "2twcwq", Out),
    has(Out, "Results that are combined for the query"),
    has(Out, "[2] total(x, 5)"),
    has(Out, "Proof of goal 2"),
    has(Out, "All calls and answers of goal s.1").
test(combine, true) :-                  % all goals are correct
    dd(ddebug(total(x,_)), "wcq", Out),
    has(Out, "the way the table combines the results is wrong").

:- end_tests(ddebug_moded).

:- begin_tests(ddebug_undefined, [cleanup(abolish_all_tables)]).

%   move(2,1) is wrong: win(1) should be true and win(2) false.

test(false, true) :-
    dd_undefined(win(2), "wfwq", Out),
    has(Out, "win(2) :-  % undefined, tabled"),
    has(Out, "Should it be (t)rue or (f)alse"),
    has(Out, "Found the bug").
test(true, true) :-
    dd_undefined(win(1), "wtq", Out),
    has(Out, "Should it be (t)rue or (f)alse"),
    has(Out, "All calls and answers of goal s.1").
test(correct, true) :-
    dd_undefined(win(1), "cq", Out),
    has(Out, "win(1) :-  % correct, undefined, tabled"),
    lacks(Out, "Should it be").

dd_undefined(Goal, Commands, Out) :-
    abolish_all_tables,
    call_delays(dd(ddebug(Goal), Commands, Out), _).

:- end_tests(ddebug_undefined).

                /*******************************
                *            HELPERS           *
                *******************************/

:- meta_predicate
    dd(0, +, -),
    dd(0, +, -, +),
    wrong_answer(0, +, +, -),
    missing_answer(0, +, +, -),
    hides(0, -).

%   Run Goal, reading commands from a string

dd(Goal, Commands, Output) :-
    dd(Goal, Commands, Output, "").

%   Errors are expected.  We print them ourselves because printing an error
%   causes the test to fail.

dd(Goal, Commands, Output, Data) :-
    current_input(Old),
    setup_call_cleanup(
        ( open_string(Commands, In),
          open_string(Data, DataIn),
          nb_setval(ddebug_data, DataIn),
          asserta((user:thread_message_hook(_, error, Lines) :-
                       print_message_lines(user_error, kind(error), Lines)),
                  Ref)
        ),
        with_output_to(string(Output),
                       setup_call_cleanup(set_input(In),
                                          once(Goal),
                                          set_input(Old)),
                       [capture([user_output, user_error])]),
        ( erase(Ref),
          close(In),
          close(DataIn),
          nb_delete(ddebug_data)
        )).

has(Output, Text) :-
    assertion(sub_string(Output, _, _, _, Text)),
    !.

lacks(Output, Text) :-
    assertion(\+ sub_string(Output, _, _, _, Text)).

many(X) :-
    between(1, 50, X),
    X > 0,
    X < 100.

wrong_answer(Goal, Oracle, Options, Bug) :-
    once(record_proof(Goal, Proof, Options)),
    dd_start(Proof, Node),
    dd_diagnose(Node, oracle(Oracle), Bug0, Options),
    bug_goals(Bug0, Bug).

missing_answer(Goal, Oracle, Options, Bug) :-
    record_search(Goal, Search, Options),
    dd_start(Search, Node),
    dd_diagnose(Node, oracle(Oracle), Bug0, Options),
    bug_goals(Bug0, Bug).

bug_goals(Bug0, Bug) :-
    Bug0 =.. [Type|Nodes],
    maplist(plain_goal, Nodes, Goals),
    Bug =.. [Type|Goals].

plain_goal(Node, Goal) :-
    dd_goal(Node, _:Goal).

hides(Goal, Bool) :-
    once(record_proof(Goal, Proof)),
    dd_start(Proof, Node),
    (   dd_children(Node, Children),
        member(N, [Node|Children]),
        dd_hides_goals(N)
    ->  Bool = true
    ;   Bool = false
    ).

%   Judge a node by comparing it to the intended answer.

oracle(Which, Node, Verdict) :-
    plain_goal(Node, Goal),
    \+ ( Which == partial, functor(Goal, insert2, _) ),
    (   \+ admissible(Goal)
    ->  Verdict = inadmissible
    ;   dd_kind(Node, call)
    ->  findall(Goal, intended(Goal), Intended),
        search_answers(Node, Nodes),
        maplist(plain_goal, Nodes, Answers),
        (   Intended =@= Answers
        ->  Verdict = correct
        ;   Verdict = wrong
        )
    ;   intended(Goal)
    ->  Verdict = correct
    ;   Verdict = wrong
    ).

admissible(half(X,_)) :- !, X mod 2 =:= 0.
admissible(_).

intended(isort(L,S)) :- msort(L, S).
intended(m(L,S)) :- msort(L, S).
intended(insert(X,L,S)) :- msort([X|L], S).
intended(insert2(X,L,S)) :- msort([X|L], S).
intended(ins(X,L,S)) :- msort([X|L], S).
intended(double(X,Y)) :- Y is X*2.
intended(add(X,Y,Z)) :- Z is X+Y.

                /*******************************
                *           PROGRAMS           *
                *******************************/

isort([], []).
isort([H|T], S) :- isort(T, S0), insert(H, S0, S).

insert(X, [], [X]).
insert(X, [H|T], [X,H|T]) :- X =< H.
insert(X, [H|T], [H|R]) :- X > H, insert2(X, T, R).

insert2(X, [], [X]).
insert2(X, [H|T], [H,X|T]).             % bug

m([], []).                              % ins/3 has no clause for []
m([H|T], S) :- m(T, S0), ins(H, S0, S).

ins(X, [H|T], [X,H|T]) :- X =< H.
ins(X, [H|T], [H|R]) :- X > H, ins(X, T, R).

doubles(L1, L2) :-
    maplist(double, L1, L2).

double(X, Y) :- X =\= 2, Y is X*2.
double(2, 5).                           % bug

type_err(X) :- type_err2(X), true.
type_err2(X) :- E = X+a, Y is E, num(Y). % library(arithmetic) rejects X+a

located(S) :-
    isort([1], _),
    isort([2], _),
    isort([], S).

half_sum(X, Y, Z) :- add(X, Y, S), half(S, Z).

add(X, Y, Z) :- Z is X+Y.

half(X, Y) :- Y is X//2.

:- table total(_,sum).

total(X, C) :- item(X, C).

item(x, 1).
item(x, 5).

:- table win/1.

win(X) :- move(X, Y), tnot(win(Y)).

move(1, 2).
move(2, 1).                             % bug

choose(X, Y) :- ( ok(X) -> Y = yes ; Y = no ).

ok(1).

all(L) :- findall(X, ok(X), L).

none(X) :- \+ ok(X).

num(1).
num(2).

twice(X, Y) :- add(X, 1, _), add(X, 1, _), Y = X.

raise :- ok(1), throw(oops).

outer :- raise.

rd(X) :- rd2(X).
rd2(X) :- rd3(X).
rd3(X) :- nb_getval(ddebug_data, In), read(In, X).

frozen_goal(X) :- freeze(X, ok(X)), same(X, _).

same(X, X).

:- else.

test_prolog_ddebug.

:- endif.
