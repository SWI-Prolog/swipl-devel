/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2015-2023, University of Amsterdam
                              VU University Amsterdam
                              SWI-Prolog Solutions b.v.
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

:- module(test_reload,
          [ test_reload/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(readutil)).
:- use_module(library(lists)).
:- use_module(library(prolog_wrap)).

/** <module> Test reloading code

These tests test incremental  compilation   as  introduced in SWI-Prolog
7.3.12.
*/

test_reload :-
    run_tests([ reconsult
              ]).

%!  reload_and_gc(+File, +Version) is det.
%
%   Reload File and reclaim the old clauses.  The goals running the old
%   clauses must keep them.

reload_and_gc(File, Version) :-
    reload(File, Version),
    garbage_collect_clauses.

%!  reload(+File, +Version) is det.
%
%   Reload file in given Version, but  pretending we are loading the
%   same file, such that Prolog considers this a _reconsult_.

reload(File, Version) :-
    file_version_source(File, Version, Src),
    atomic_list_concat([File, '.pl'], FileID),
    setup_call_cleanup(
        open_string(Src, In),
        load_files(FileID, [stream(In)]),
        close(In)).

file_version_source(File, Version, Src) :-
    source_file(file_version_source(_, _, _), MyFile),
    file_directory_name(MyFile, MyDir),
    atomic_list_concat([MyDir, '/reload/', File, '.pl'], SrcFile),
    read_file_to_string(SrcFile, SrcString, []),
    split_string(SrcString, "%%%%", "%\n\r", Versions),
    nth1(Version, Versions, SrcContent),
    (   sub_string(SrcContent, _, _, _, ":- module(")
    ->  Src = SrcContent
    ;   format(string(Src),
               ":- module(~q, []).~n~n~s~n", [File, SrcContent])
    ).


                 /*******************************
                 *             TESTS            *
                 *******************************/

:- begin_tests(reconsult).

load_owner(Id, Text) :-
    setup_call_cleanup(open_string(Text, In),
                       load_files(test_source_owner:Id, [stream(In)]),
                       close(In)).

test(change_source, [forall(member(Remove, [unload, reconsult])),
                     cleanup((unload_file('owner_a.pl'), unload_file('owner_b.pl')))]) :-
    load_owner('owner_a.pl', "p(a)."),
    source_file(test_source_owner:p(_), Old),
    Old == 'owner_a.pl',
    (   Remove == unload
    ->  unload_file('owner_a.pl')
    ;   load_owner('owner_a.pl', "q(a).")
    ),
    load_owner('owner_b.pl', "p(b)."),
    test_source_owner:p(b),
    source_file(test_source_owner:p(_), New),
    New == 'owner_b.pl',
    unload_file('owner_b.pl'),
    \+ current_predicate(test_source_owner:p/1).

% Redefining a predicate from another file moves it to this file.
test(redefine_source,
     [ forall(member(Old, [unload, reconsult])),
       setup(asserta((user:thread_message_hook(redefined_procedure(static,_),
                                               warning, _) :- true), Ref)),
       cleanup(( erase(Ref),
                 unload_file('owner_a.pl'),
                 unload_file('owner_b.pl') )),
       [File,Count,Xs] == ['owner_b.pl',1,[b]]
     ]) :-
    load_owner('owner_a.pl', "p(a). q(a)."),
    load_owner('owner_b.pl', "p(b)."),
    source_file(test_source_owner:p(_), File),
    '$source_file_property'('owner_a.pl', number_of_clauses, Count),
    (   Old == unload                   % must not affect p/1
    ->  unload_file('owner_a.pl')
    ;   load_owner('owner_a.pl', "q(a).")
    ),
    findall(X, test_source_owner:p(X), Xs).

test(simple, Clauses0 =@= Clauses1) :-  % no changes
    reload(simple, 1),
    clauses(simple, Clauses0),
    reload(simple, 1),
    clauses(simple, Clauses1).
test(add_clause, all(X == [a,b,c])) :-
    reload(add_clause, 1),
    reload(add_clause, 2),
    add_clause:p1(X).
test(add_clause_running, Xs == [1,2]) :- % logical update view
    reload(add_clause_running, 1),
    findall(X, ( add_clause_running:p(X),
                 (   X == 1
                 ->  reload(add_clause_running, 2)
                 ;   true
                 )
               ), Xs).
test(running_clause_gc, L == [old,old,old,new,new]) :-
    reload(running_clause_gc, 1),               % loop2/2 runs its clause
    length(L, 5),                               % after it was reloaded,
    running_clause_gc:loop(5, L).               % selected by S_LIST
test(del_clause, all(X == [a,c])) :-
    reload(del_clause, 1),
    reload(del_clause, 2),
    del_clause:p1(X).
test(del_clause_a, all(X == [b,c])) :-
    reload(del_clause_a, 1),
    reload(del_clause_a, 2),
    del_clause_a:p1(X).
test(del_clause_z, all(X == [a,b])) :-
    reload(del_clause_z, 1),
    reload(del_clause_z, 2),
    del_clause_z:p1(X).
test(del_clause_indexed, [P == [], Q == []]) :-
    reload(del_clause_indexed, 1),
    forall(del_clause_indexed:p(b), true),      % create JIT indexes
    forall(del_clause_indexed:q([b]), true),
    reload(del_clause_indexed, 2),
    findall(x, del_clause_indexed:p(a), P),
    findall(x, del_clause_indexed:q([a]), Q).
test(del_clause_meta) :-                        % the supervisor embeds
    reload(del_clause_meta, 1),                 % the deleted clause
    assertion(del_clause_meta:p([a])),
    reload(del_clause_meta, 2),
    assertion(\+ del_clause_meta:p([a])),
    garbage_collect_clauses,
    assertion(\+ del_clause_meta:p([a])),
    assertion(del_clause_meta:p([])).
test(hidden_during_reload, RL-LS == []-[]) :- % reloading thread does not
    reload(hidden_during_reload, 1),            % see the old clauses, also
    hidden_during_reload:rl(c, _),              % not through S_TRUSTME and
    hidden_during_reload:ls([]),                % S_LIST created before
    reload(hidden_during_reload, 2),
    nb_getval(hidden_during_reload, RL-LS).
test(replace_clause, all(X == [b])) :-
    reload(replace_clause, 1),
    reload(replace_clause, 2),
    replace_clause:p(X).
test(add_pred, Clauses == [p1,p2]) :-
    reload(add_pred, 1),
    reload(add_pred, 2),
    clauses(add_pred, Clauses).
test(del_pred, Clauses == [p1]) :-
    reload(del_pred, 1),
    assertion(del_pred:p2),
    reload(del_pred, 2),
    clauses(del_pred, Clauses),
    catch(del_pred:p2, Error, true),
    assertion(subsumes_term(error(existence_error(_,_),_), Error)).
test(add_attr_end) :-
    reload(add_attr_end, 1),
    reload(add_attr_end, 2),
    assertion(predicate_property(add_attr_end:p, public)).
test(del_attr_end) :-
    reload(del_attr_end, 1),
    assertion(predicate_property(del_attr_end:p, public)),
    reload(del_attr_end, 2),
    assertion(\+ predicate_property(del_attr_end:p, public)).
test(del_dynamic) :-                            % dynamic remains
    reload(del_dynamic, 1),
    reload(del_dynamic, 2),
    assertion(predicate_property(del_dynamic:p(_), dynamic)).
test(keep_after_call, Refs == Refs0) :-
    % First call fuses clause VM code.  Reconsulting the same facts
    % must still recognise them as unchanged.  Compare the clause
    % references: replacing all clauses results in the same answers.
    reload(keep_after_call, 1),
    forall(keep_after_call:p(_), true),
    findall(Ref, clause(keep_after_call:p(_), true, Ref), Refs0),
    reload(keep_after_call, 1),
    findall(Ref, clause(keep_after_call:p(_), true, Ref), Refs).
test(keep_after_assert, N == 4) :-
    reload(keep_after_call, 1),
    findall(P, keep_after_call:p(P), Ps),
    retractall(keep_after_call:p(_)),
    forall(member(P, Ps), assertz(keep_after_call:p(P))),
    reload(keep_after_call, 1),
    aggregate_all(count, keep_after_call:p(_), N).
test(snapshot_unchanged) :-
    reload(snapshot_reload, 1),
    findall(X-Ref, clause(snapshot_reload:p(X), true, Ref), Before),
    snapshot((reload(snapshot_reload, 1),
              findall(X-Ref, clause(snapshot_reload:p(X), true, Ref), Inside))),
    garbage_collect_clauses,
    findall(X-Ref, clause(snapshot_reload:p(X), true, Ref), After),
    assertion(Inside == Before),
    assertion(After == Before).
test(snapshot_changed, [cleanup(nb_delete(snapshot_reload))]) :-
    reload(snapshot_reload, 1),
    module_property(snapshot_reload, file(File)),
    clause(snapshot_reload:p(c), true, Ref),
    clause_property(Ref, line_count(Line)),
    snapshot((reload(snapshot_reload, 2),
              findall(X, snapshot_reload:p(X), Inside),
              findall(X, snapshot_reload:q(X), Empty),
              '$source_file_property'(File, number_of_clauses, Count))),
    nb_getval(snapshot_reload, During),
    assertion(During == [a]),                   % directive during the reload
    assertion(Inside == [a,new,c]),
    assertion(Empty == []),
    assertion(Count == 3),
    assertion('$source_file_property'(File, number_of_clauses, 4)),
    assertion(clause_property(Ref, line_count(Line))),
    findall(X, snapshot_reload:p(X), After),
    assertion(After == [a,b,c]),
    assertion(snapshot_reload:q(old)).
test(snapshot_removed_predicate) :-
    reload(snapshot_reload, 1),
    snapshot((reload(snapshot_reload, 3),
              findall(X, snapshot_reload:p(X), Inside),
              findall(X, snapshot_reload:q(X), Removed))),
    assertion(Inside == [other]),
    assertion(Removed == []),
    assertion(snapshot_reload:q(old)),
    findall(X, snapshot_reload:p(X), After),
    assertion(After == [a,b,c]).
test(transaction_reload, [cleanup(nb_delete(snapshot_reload))]) :-
    reload(snapshot_reload, 1),
    \+ transaction((reload(snapshot_reload, 2), fail)),
    findall(X, snapshot_reload:p(X), Original),
    assertion(Original == [a,b,c]),
    transaction((reload(snapshot_reload, 2),
                 findall(X, snapshot_reload:p(X), Inside))),
    findall(X, snapshot_reload:p(X), Committed),
    assertion(Inside == [a,new,c]),
    assertion(Committed == Inside),
    assertion(\+ snapshot_reload:q(_)).
test(nested_snapshot_reload, [cleanup(nb_delete(snapshot_reload))]) :-
    reload(snapshot_reload, 1),
    snapshot((asserta(snapshot_reload:p(first)),
              assertz(snapshot_reload:p(last)),
              reload(snapshot_reload, 2),
              snapshot((reload(snapshot_reload, 1),
                        findall(X, snapshot_reload:p(X), Nested))),
              findall(X, snapshot_reload:p(X), Outer))),
    assertion(Nested == [first,a,b,c,last]),
    assertion(Outer == [first,a,new,c,last]),
    findall(X, snapshot_reload:p(X), After),
    assertion(After == [a,b,c]).
test(snapshot_reload_exception) :-
    reload(snapshot_reload, 1),
    catch(snapshot((asserta(snapshot_reload:p(first)),
                    assertz(snapshot_reload:p(last)),
                    reload(snapshot_reload, 4),
                    findall(X, snapshot_reload:p(X), L),
                    throw(seen(L)))),
          seen(Inside), true),
    assertion(Inside == [first,a,b,c,d,last]),
    findall(X, snapshot_reload:p(X), After),
    assertion(After == [a,b,c]).
% Rolling back a load that changed dynamic clauses marks the file as
% `outdated`, such that make/0 and if(changed) load it again.
test(rollback_outdated, [X-Xs] == [false-[a,new,c]]) :-
    reload(snapshot_reload, 1),
    module_property(snapshot_reload, file(File)),
    snapshot(reload(snapshot_reload, 1)),       % unchanged
    assertion('$source_file_property'(File, outdated, false)),
    transaction(snapshot(reload(snapshot_reload, 2))),
    assertion('$source_file_property'(File, outdated, true)),
    reload(snapshot_reload, 2),
    '$source_file_property'(File, outdated, X),
    findall(P, snapshot_reload:p(P), Xs),
    nb_delete(snapshot_reload).
test(rollback_outdated_nested, [X-Y] == [true-false]) :-
    reload(snapshot_reload, 1),
    module_property(snapshot_reload, file(File)),
    snapshot(transaction(reload(snapshot_reload, 3))),
    '$source_file_property'(File, outdated, X),
    transaction(transaction(reload(snapshot_reload, 3))),
    '$source_file_property'(File, outdated, Y).
test(snapshot_reload_isolation, [condition(current_prolog_flag(threads,true))]) :-
    reload(snapshot_reload, 1),
    snapshot((reload(snapshot_reload, 3),
              thread_create(( garbage_collect_clauses,
                              findall(X, snapshot_reload:p(X), Rows),
                              snapshot_reload:q(old),
                              thread_exit(Rows)
                            ), Id, []),
              thread_join(Id, Seen))),
    assertion(Seen == exited([a,b,c])).
test(del_det) :-                                % dynamic remains
    reload(del_det, 1),
    reload(del_det, 2),
    assertion(\+ predicate_property(del_det:p(_), det)),
    \+ del_det:p(1).                        % should silently fail
test(add_thread_local, [condition(current_prolog_flag(threads,true))]) :-
    reload(add_thread_local, 1),
    collect_messages(reload(add_thread_local, 2),
                     Messages),
    assertion(error_in_messages(
                  permission_error(modify,static_procedure,
                                   add_thread_local:p/1),
                  Messages)).
test(del_discontiguous) :-
    reload(del_discontiguous, 1),
    collect_messages(reload(del_discontiguous, 2),
                     Messages),
    assertion(memberchk(warning-discontiguous(_,_), Messages)).
test(add_meta_predicate) :-
    reload(add_meta_predicate, 1),
    assertion(\+ add_meta_predicate:p(x)),
    reload(add_meta_predicate, 2),
    assertion(add_meta_predicate:p(x)).
test(del_meta_predicate) :-
    reload(del_meta_predicate, 1),
    assertion(del_meta_predicate:p(x)),
    reload(del_meta_predicate, 2),
    assertion(\+ del_meta_predicate:p(x)).
test(new_declared,                      % declarations for new predicates
     [ forall(member(Old, [reconsult, unload])),
       cleanup(unload_file('new_declared.pl')),
       M == user
     ]) :-
    reload(new_declared, 1),
    (   Old == unload
    ->  unload_file('new_declared.pl')
    ;   true
    ),
    reload(new_declared, 2),
    assertion(\+ new_declared:q(x)),
    assertion(new_declared:q(y)),
    assertion(predicate_property(new_declared:q(_), meta_predicate(q(:)))),
    assertion(predicate_property(new_declared:s, public)),
    @(new_declared:r(M), user).
test(del_export, Exports == [p1/0]) :-
    reload(del_export, 1),
    reload(del_export, 2),
    module_property(del_export, exports(Exports)).
test(reload_maplist) :-
    reload(reload_maplist, 1),
    assertion(reload_maplist:square_list([1,2,3], [1,16,81])),
    reload(reload_maplist, 1),
    assertion(reload_maplist:square_list([1,2,3], [1,16,81])).
test(mod_dynamic) :-
    reload(mod_dynamic, 1),
    assertion(mod_dynamic:p(x)),
    reload(mod_dynamic, 2),
    assertion(forall(mod_dynamic:p(X), mod_dynamic:p(X))).
test(goal_expansion) :-
    reload(goal_expansion, 1),
    reload(goal_expansion, 1).
test(keep_tabling, [Name1, Wrapped1, Body1] =@= [Name2, Wrapped2, Body2]) :-
    reload(keep_tabling, 1),
    current_predicate_wrapper(keep_tabling:p(_,_), Name1, Wrapped1, Body1),
    reload(keep_tabling, 2),
    current_predicate_wrapper(keep_tabling:p(_,_), Name2, Wrapped2, Body2).

:- end_tests(reconsult).


                 /*******************************
                 *            UTIL              *
                 *******************************/

file_version_terms(File, Version, Terms) :-
    file_version_source(File, Version, Src),
    setup_call_cleanup(
        open_string(Src, In),
        read_stream_to_terms(In, Terms),
        close(In)).

read_stream_to_terms(In, Terms) :-
    read_term(In, Term0, []),
    read_stream_to_terms(Term0, In, Terms).

read_stream_to_terms(end_of_file, _, []) :- !.
read_stream_to_terms(Term0, In, [Term0|Terms]) :-
    read_term(In, Term1, []),
    read_stream_to_terms(Term1, In, Terms).

%!  clauses(+Module, -Clauses) is det.
%
%   True if Clauses is a sorted list of Clauses in Module.

clauses(Module, Clauses) :-
    findall(Clause, module_clause(Module, Clause), Clauses0),
    msort(Clauses0, Clauses).

module_clause(Module, Clause) :-
    Head = Module:Plain,
    predicate_property(Head, number_of_clauses(_)),
    \+ predicate_property(Head, imported_from(_)),
    Module:clause(Plain, Body),
    (   Body == true
    ->  Clause = Plain
    ;   Clause = (Plain :- Body)
    ).

:- thread_local message/2.
:- meta_predicate collect_messages(0,-).

collect_messages(Goal, Messages) :-
    setup_call_cleanup(
        asserta((user:thread_message_hook(Term, Level, _Lines) :-
                  assert(message(Level, Term))), Ref),
        call(Goal),
        erase(Ref)),
    findall(Level-Term, retract(message(Level, Term)), Messages).

error_in_messages(Error, Messages) :-
    memberchk(error-error(Error,_), Messages).

:- if(current_predicate(prolog_debug/1)).

debug :-
    prolog_debug(msg_reconsult),
    prolog_debug(msg_reconsult_pred),
    prolog_debug(msg_reconsult_clause),
    prolog_debug(msg_reconsult_module).

nodebug :-
    prolog_nodebug(msg_reconsult),
    prolog_nodebug(msg_reconsult_pred),
    prolog_nodebug(msg_reconsult_clause),
    prolog_nodebug(msg_reconsult_module).

:- endif.
