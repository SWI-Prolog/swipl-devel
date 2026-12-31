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

:- module(test_load_data,
          [ test_load_data/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(make)).
:- use_module(library(readutil)).
:- use_module(library(dialect/xsb), [load_dync/1, load_dync/2]).
:- use_module(library(prolog_load_data), []).

/** <module> Test load_files/2 with format(data)
*/

test_load_data :-
    findall(Unit, test_unit(Unit), Units),
    run_tests(Units).

test_unit(load_data).
test_unit(load_data_safe).
test_unit(load_data_assert).
test_unit(load_data_thread) :-
    current_prolog_flag(threads, true).

%!  with_file(+Text, -File, :Goal)
%
%   Run Goal with File bound to a Prolog file holding Text.

:- meta_predicate with_file(+, -, 0).

with_file(Text, File, Goal) :-
    setup_call_cleanup(
        ( tmp_file_stream(File, Out, [extension(pl), encoding(utf8)]),
          format(Out, '~s', [Text]),
          close(Out)
        ),
        Goal,
        ( unload_file(File),
          delete_file(File)
        )).

rewrite(File, Text) :-
    setup_call_cleanup(
        open(File, write, Out, [encoding(utf8)]),
        format(Out, '~s', [Text]),
        close(Out)),
    get_time(Now),
    Later is Now+10,
    set_time_file(File, [], [modified(Later)]).

%!  errors(:Goal, -Errors)
%
%   Run Goal silently, collecting the formal terms of the printed errors.

:- meta_predicate errors(0, -).

errors(Goal, Errors) :-
    nb_setval(load_data_errors, []),
    setup_call_cleanup(
        asserta((user:thread_message_hook(E, error, _) :-
                     test_load_data:add_error(E)), Ref),
        once(Goal),
        erase(Ref)),
    nb_getval(load_data_errors, Errors0),
    reverse(Errors0, Errors).

add_error(error(Formal, _)) :-
    nb_getval(load_data_errors, L),
    nb_setval(load_data_errors, [Formal|L]).

%!  messages(:Goal, -Messages)
%
%   Run Goal silently, collecting the printed errors and warnings.

:- meta_predicate messages(0, -).

messages(Goal, Messages) :-
    nb_setval(load_data_messages, []),
    setup_call_cleanup(
        asserta((user:thread_message_hook(Term, Kind, _) :-
                     test_load_data:add_message(Kind, Term)), Ref),
        once(Goal),
        erase(Ref)),
    nb_getval(load_data_messages, Messages).

add_message(Kind, Term) :-
    memberchk(Kind, [error,warning]),
    nb_getval(load_data_messages, L),
    nb_setval(load_data_messages, [Term|L]).

:- begin_tests(load_data).

test(static, Xs-Line == [1,2]-2) :-
    with_file("p(1).\np(2).\n", File,
              ( load_files(ld_static:File, [format(data)]),
                predicate_property(ld_static:p(_), dynamic),
                findall(X, ld_static:p(X), Xs),
                nth_clause(ld_static:p(_), 2, Ref),
                clause_property(Ref, line_count(Line)),
                clause_property(Ref, file(File))
              )).
test(dynamic, Xs == [1,2,3]) :-
    with_file("p(1).\nq(1).\np(2).\n:- dynamic r/1.\n", File,
              ( load_files(ld_dynamic:File,
                           [format(data), all_dynamic(true)]),
                predicate_property(ld_dynamic:q(_), dynamic),
                predicate_property(ld_dynamic:r(_), dynamic),
                assertz(ld_dynamic:p(3)),
                findall(X, ld_dynamic:p(X), Xs)
              )).
test(rules, Xs-Errors = [1]-[permission_error(load, rule, (p(_):-_>1))]) :-
    with_file("p(1).\np(X) :- X > 1.\np(2).\n", File,
              ( errors(load_files(ld_rules:File, [format(data)]), Errors),
                findall(X, ld_rules:p(X), Xs)
              )).
test(mixed, Xs-Ys-Zs == [1,2,3,4]-[a-b,c-d]-2) :-
    with_file("p(1).\np(2) :- true.\np(3).\nq(a,b).\nz.\nz.\np(4).\nq(c,d).\n", File,
              ( load_files(ld_mixed:File, [format(data)]),
                findall(X, ld_mixed:p(X), Xs),
                findall(X-Y, ld_mixed:q(X,Y), Ys),
                aggregate_all(count, ld_mixed:z, Zs)
              )).
test(rule_after_facts, Xs-Errors = [1,2]-[permission_error(load, rule, _)]) :-
    with_file("p(1).\np(2).\np(X) :- X > 1.\np(3).\n", File,
              ( errors(load_files(ld_rules2:File, [format(data)]), Errors),
                findall(X, ld_rules2:p(X), Xs)
              )).
test(system_predicate, Xs-Errors = [1]-[E1,E2]) :-
    E1 = permission_error(modify, static_procedure, _),
    E2 = permission_error(modify, static_procedure, _),
    with_file("atom_length(a,b).\natom_length(c,d).\np(1).\n", File,
              ( errors(load_files(ld_system:File,
                                  [format(data), all_dynamic(false)]),
                       Errors),
                findall(X, ld_system:p(X), Xs)
              )).
test(fact_true, Body == true) :-
    with_file("p(1) :- true.\n", File,
              ( load_files(ld_true:File, [format(data)]),
                clause(ld_true:p(1), Body)
              )).
test(no_expansion, X-Y == a-(1+2)) :-
    with_file("term(a).\np(1+2).\n", File,
              setup_call_cleanup(
                  asserta((user:term_expansion(term(_), term(expanded))), Ref),
                  ( load_files(ld_noexp:File, [format(data)]),
                    ld_noexp:term(X),
                    ld_noexp:p(Y)
                  ),
                  erase(Ref))).
test(make, L == [[1,2],[2,3]]) :-
    with_file("p(1).\np(2).\n", File,
              ( load_files(ld_make:File, [format(data), all_dynamic(true)]),
                findall(X, ld_make:p(X), L1),
                rewrite(File, "p(2).\np(3).\n:- foo.\n"),
                errors(make:make_no_trace, Errors),
                findall(X, ld_make:p(X), L2),
                assertion(memberchk(
                    permission_error(execute, data_directive, foo), Errors)),
                assertion(predicate_property(ld_make:p(_), dynamic)),
                L = [L1,L2]
              )).
test(flags, X-Y-Z == abc-"abc"-true) :-
    with_file(":- set_prolog_flag(double_quotes, atom).\n\c
               :- op(700, xfx, ===>).\n\c
               p(\"abc\").\nq(a ===> b).\n", File,
              load_files(ld_flags:File, [format(data)])),
    ld_flags_check(X, Y, Z).
test(encoding, X == '\u00e9') :-
    setup_call_cleanup(
        ( tmp_file_stream(File, Out, [extension(pl), encoding(octet)]),
          format(Out, ':- encoding(iso_latin_1).~np(\'~c\').~n', [0xe9]),
          close(Out)
        ),
        ( load_files(ld_enc:File, [format(data)]),
          ld_enc:p(X)
        ),
        ( unload_file(File),
          delete_file(File)
        )).
test(stream, Xs == [1,2]) :-
    setup_call_cleanup(
        open_string("p(1). p(2).", In),
        load_files(ld_stream:test_load_data_stream,
                   [format(data), stream(In)]),
        close(In)),
    findall(X, ld_stream:p(X), Xs),
    unload_file(test_load_data_stream).
test(syntax_error, Xs-N == [1,3]-1) :-
    with_file("p(1).\np(2) x.\np(3).\n", File,
              ( errors(load_files(ld_syntax:File, [format(data)]), Errors),
                findall(X, ld_syntax:p(X), Xs),
                length(Errors, N)
              )).

test(discontiguous, Xs-Msgs == [1,2]-[]) :-
    with_file(":- discontiguous p/1, r/1.\np(1).\nq(1).\np(2).\n", File,
              ( messages(load_files(ld_discont:File, [format(data)]), Msgs),
                findall(X, ld_discont:p(X), Xs)
              )).
test(multifile, L == [[1,2],[2,3],[2]]) :-
    with_file(":- multifile p/1.\np(1).\n", File1,
              with_file(":- multifile p/1.\np(2).\n", File2,
                        ( load_files(ld_multi:File1, [format(data)]),
                          load_files(ld_multi:File2, [format(data)]),
                          findall(X, ld_multi:p(X), L1),
                          rewrite(File1, ":- multifile p/1.\np(3).\n"),
                          load_files(ld_multi:File1,
                                     [format(data), if(changed)]),
                          findall(X, ld_multi:p(X), L2),
                          unload_file(File1),
                          findall(X, ld_multi:p(X), L3),
                          msort(L2, L2s),
                          L = [L1,L2s,L3]
                        ))).
test(multifile_dynamic, Xs == [1,2]) :-
    with_file(":- multifile p/1.\np(1).\np(2).\n", File,
              ( load_files(ld_multi_dyn:File,
                           [format(data), all_dynamic(true)]),
                assertion(predicate_property(ld_multi_dyn:p(_), dynamic)),
                assertion(predicate_property(ld_multi_dyn:p(_), multifile)),
                findall(X, ld_multi_dyn:p(X), Xs)
              )).
test(mode, M1-M2 == p(+,-)-q(?)) :-
    with_file(":- mode((p(+,-),q(?))).\np(1,a).\nq(1).\n", File,
              ( load_files(ld_mode:File, [format(data)]),
                predicate_property(ld_mode:p(_,_), mode(M1)),
                predicate_property(ld_mode:q(_), mode(M2))
              )).
test(mode_op, M == p(+)) :-
    with_file(":- op(1150, fx, mode).\n:- mode p(+).\np(1).\n", File,
              ( load_files(ld_mode_op:File, [format(data)]),
                predicate_property(ld_mode_op:p(_), mode(M))
              )).

%   The data is unloaded; syntax changes must not outlive the load.

ld_flags_check(abc, Y, Z) :-
    '$set_source_module'(Old, ld_flags),
    term_to_atom(Y, '"abc"'),
    '$set_source_module'(Old),
    (   current_op(_, _, user:(===>))
    ->  Z = false
    ;   Z = true
    ).

:- end_tests(load_data).

:- begin_tests(load_data_safe).

:- dynamic user:load_data_evil/0.

%   Try to run or hook something from a data file.  All of these must be
%   refused. EVIL is replaced by a goal that leaves a trace if it is run.

refused(":- initialization(EVIL).",             directive).
refused(":- EVIL.",                             directive).
refused(":- include(foo).",                     directive).
refused(":- use_module(library(lists)).",       directive).
refused(":- dynamic(user:evil/1).",             directive).
refused(":- dynamic([user:evil/1]).",           directive).
refused(":- dynamic([a/1,user:evil/1]).",       directive).
refused(":- dynamic((a/1,user:evil/1)).",       directive).
refused(":- dynamic([a/1|user:evil/1]).",       directive).
refused(":- dynamic((user:evil/1 as incremental)).", directive).
refused(":- dynamic(((a/1,user:evil/1) as incremental)).", directive).
refused(":- thread_local([user:evil/1]).",      directive).
refused(":- discontiguous(user:evil/1).",       directive).
refused(":- multifile(user:evil/1).",           directive).
refused(":- multifile((a/1,user:evil/1)).",     directive).
refused(":- mode(user:evil(+)).",               directive).
refused(":- mode((a(+),user:evil(+))).",        directive).
refused(":- multifile(term_expansion/2).\nterm_expansion(_, []).", hook).
refused(":- op(200, xfx, user:evil).",          directive).
refused(":- op(200, xfx, [a,user:evil]).",      directive).
refused(":- op(200, xfx, [user:evil]).",        directive).
refused(":- op(200, xfx, [a|_]).",              instantiation).
refused(":- set_prolog_flag(sandboxed_load, false).", directive).
refused(":- set_prolog_flag(_, false).",        directive).
refused(":- _.",                                instantiation).
refused(":- encoding(_).",                      instantiation).
refused("user:evil(1).",                        clause).
refused("user:evil(_) :- EVIL.",                rule).
refused("user:(evil(_) :- EVIL).",              clause).
refused("user:evil(_) => EVIL.",                rule).
refused("user:evil(_), true => EVIL.",          rule).
refused("?=>(evil(_), EVIL).",                  rule).
refused("evil --> [].",                         rule).
refused("_ :- EVIL.",                           rule).
refused("(user:evil(_) :- EVIL) :- true.",      rule).
refused("(evil(_) :- EVIL) :- true.",           rule).
refused("term_expansion(_, []).",               hook).
refused("goal_expansion(_, EVIL).",             hook).
refused("attr_unify_hook(_, _).",               hook).
refused("attribute_goals(_, _, _).",            hook).
refused("'$autoload'(evil, ld_safe, all).",     reserved).
refused("'$tabled'(evil, variant).",            reserved).
refused("_.",                                   instantiation).
refused("1.",                                   type).

expected(directive,     permission_error(execute, data_directive, _)).
expected(clause,        permission_error(load, data_clause, _)).
expected(instantiation, instantiation_error).
expected(type,          type_error(callable, _)).
expected(rule,          permission_error(load, rule, _)).
expected(hook,          permission_error(modify, hook, _)).
expected(reserved,      permission_error(modify, reserved_predicate, _)).

test(refuse, [forall(refused(Text, Type)), Errors = [Expected]]) :-
    expected(Type, Expected),
    retractall(user:load_data_evil),
    evil_text(Text, Text1),
    with_file(Text1, File,
              ( errors(load_files(ld_safe:File, [format(data)]), Errors),
                \+ user:load_data_evil,
                \+ catch(user:evil(_), _, fail),
                \+ current_predicate(user:evil/1),
                \+ predicate_property(user:evil(_), dynamic),
                \+ current_op(_, _, user:evil)
              )).
test(declare_list, true) :-
    with_file(":- dynamic([a/1,b/1]).\n\c
               :- dynamic((c/1,d/1)).\n\c
               :- op(700, xfx, [===>,<===]).\n", File,
              load_files(ld_decl:File, [format(data)])),
    forall(member(P, [a,b,c,d]),
           ( functor(H, P, 1),
             assertion(predicate_property(ld_decl:H, dynamic)))),
    assertion(current_op(700, xfx, ld_decl:(<===))).
test(redefine, Errors-Xs == []-[x]) :-  % directives are not the file's
    with_file("style_check(x).\n\c
               encoding(x).\n\c
               :- style_check(-singleton).\n\c
               :- encoding(utf8).\n", File,
              ( errors(load_files(ld_redef:File, [format(data)]), Errors),
                findall(X, ld_redef:style_check(X), Xs)
              )).

%   Hooks that are unqualified in current_prolog_hook/1 may be called in any
%   module.  Qualified ones only in their module.

prolog:hook(ld_hook:ld_test_hook(_)).

test(hook_module, Errors-Xs == [permission_error(modify, hook,
                                                 ld_hook:ld_test_hook/1)]-[]) :-
    with_file("ld_test_hook(1).\n", File,
              ( errors(load_files(ld_hook:File, [format(data)]), Errors),
                findall(X, catch(ld_hook:ld_test_hook(X), _, fail), Xs)
              )).
test(hook_other_module, Errors-Xs == []-[1]) :-
    with_file("ld_test_hook(1).\n", File,
              ( errors(load_files(ld_nohook:File, [format(data)]), Errors),
                findall(X, ld_nohook:ld_test_hook(X), Xs)
              )).
test(user_hook, Errors == [permission_error(modify, hook,
                                            user:portray/1)]) :-
    with_file("portray(load_data_test).\n", File,
              errors(load_files(user:File, [format(data)]), Errors)),
    \+ clause(user:portray(load_data_test), true).
test(user_hook_thread, Errors == [permission_error(modify, hook,
                                                   user:portray/1)]) :-
    with_file("portray(load_data_test).\n", File,
              errors(load_files(user:File,
                                [format(data), thread_local(true)]), Errors)),
    \+ clause(user:portray(load_data_test), true).
test(user_thread_hook,
     Errors == [permission_error(modify, hook, user:thread_message_hook/3)]) :-
    with_file("thread_message_hook(_, _, _).\n", File,
              errors(load_files(user:File, [format(data)]), Errors)).

%   Multifile predicates may be filled from multiple data files.

:- multifile ld_mf:p/1.

test(multifile, Xs == [1,2]) :-
    with_file("p(1).\n", File1,
              with_file("p(2).\n", File2,
                        ( load_files(ld_mf:File1, [format(data)]),
                          load_files(ld_mf:File2, [format(data)]),
                          findall(X, ld_mf:p(X), Xs)
                        ))).

%   Data cannot be loaded into system or library modules.

no_data_module(system).
no_data_module(prolog).
no_data_module('$bags').                % class system
no_data_module(lists).                  % class library

test(data_module, [ forall(no_data_module(M)),
                    error(permission_error(load, data_module, M))
                  ]) :-
    with_file("p(1).\n", File,
              load_files(M:File, [format(data)])).
test(data_module_thread, error(permission_error(load, data_module, lists))) :-
    with_file("p(1).\n", File,
              load_files(lists:File, [format(data), thread_local(true)])).
test(data_module_dync, error(permission_error(load, data_module, prolog))) :-
    with_file("p(1).\n", File,
              load_dync(prolog:File)).
test(qlf, X == 1) :-                    % do not load a .qlf file
    retractall(user:load_data_evil),
    with_file("p(1).\n", File,
              setup_call_cleanup(
                  ( file_name_extension(Base, _, File),
                    file_name_extension(Base, qlf, Qlf),
                    open(Qlf, write, Out), close(Out)
                  ),
                  ( load_files(ld_qlf:File, [format(data)]),
                    ld_qlf:p(X)
                  ),
                  delete_file(Qlf))).
test(explicit_qlf, error(_)) :-
    setup_call_cleanup(
        ( tmp_file_stream(File, Out, [extension(qlf), encoding(octet)]),
          close(Out)
        ),
        load_files(ld_qlf2:File, [format(data)]),
        delete_file(File)).

evil_text(Text, Evil) :-
    atomic_list_concat(Parts, 'EVIL', Text),
    atomic_list_concat(Parts, 'assertz(user:load_data_evil)', Evil).

:- end_tests(load_data_safe).

:- begin_tests(load_data_assert).

%   XSB load_dync/1,2 adds the clauses using assert, bypassing source
%   admin.

values(M, Xs) :-
    findall(X, M:p(X), Xs).

test(dync, L == [[0,1,2],[0,1,2,1,2]]) :-
    with_file("p(1).\np(2).\n", File,
              ( assertz(ld_dync:p(0)),
                load_dync(ld_dync:File),
                assertion(predicate_property(ld_dync:p(_), dynamic)),
                assertion(\+ source_file(File)),
                values(ld_dync, L1),
                load_dync(ld_dync:File, z),
                values(ld_dync, L2),
                L = [L1,L2]
              )).
test(dync_a, Xs == [2,1,0]) :-
    with_file("p(1).\np(2).\n", File,
              ( assertz(ld_dync_a:p(0)),
                load_dync(ld_dync_a:File, a),
                values(ld_dync_a, Xs)
              )).
test(dync_rules, Xs-Errors = [1]-[permission_error(load, rule, _)]) :-
    with_file("p(1).\np(X) :- X > 1.\np(2).\n", File,
              errors(load_dync(ld_dync_r:File), Errors)),
    values(ld_dync_r, Xs).
test(dync_directive,
     Xs-Errors == [1]-[permission_error(execute, data_directive, foo)]) :-
    with_file(":- dynamic q/1.\n:- foo.\np(1).\n", File,
              errors(load_dync(ld_dync_d:File), Errors)),
    assertion(predicate_property(ld_dync_d:q(_), dynamic)),
    values(ld_dync_d, Xs).
test(dync_dir, error(domain_error(_, x))) :-
    load_dync(ld_dync_e:'/no/such/file', x).
test(dync_exists, error(existence_error(source_sink, _))) :-
    load_dync(ld_dync_e:'/no/such/file').
test(dync_stream, Xs == [2,1]) :-
    setup_call_cleanup(
        open_string("p(1). p(2).", In),
        prolog_load_data:assert_data_file(test_load_data_dync, ld_dync_s,
                                          dynamic, a, [stream(In)]),
        close(In)),
    values(ld_dync_s, Xs).

:- end_tests(load_data_assert).

:- if(current_prolog_flag(threads, true)).

:- begin_tests(load_data_thread).

values(M, Xs) :-
    findall(X, M:p(X), Xs).

test(private, L == [[1,2],[],[1,2,1,2]]) :-
    with_file("p(1).\n:- dynamic q/1.\np(2).\n", File,
              ( load_files(ld_thr:File, [format(data), thread_local(true)]),
                assertion(predicate_property(ld_thr:p(_), thread_local)),
                assertion(predicate_property(ld_thr:q(_), thread_local)),
                assertion(\+ source_file(File)),
                values(ld_thr, L1),
                thread_create(values(ld_thr, L2), T2, []),
                thread_join(T2, true),
                thread_self(Me),
                thread_create(( values(ld_thr, L20),
                                thread_send_message(Me, l2(L20))), T3, []),
                thread_join(T3, true),
                thread_get_message(l2(L2x)),
                L2 = L2x,
                load_files(ld_thr:File, [format(data), thread_local(true)]),
                values(ld_thr, L3),
                L = [L1,L2,L3]
              )).
test(declarations, Xs-Msgs == [1,2]-[]) :-
    with_file(":- discontiguous p/1.\n:- multifile p/1.\n:- mode(p(+)).\n\c
               p(1).\nq(1).\np(2).\n", File,
              messages(load_files(ld_thr_decl:File,
                                  [format(data), thread_local(true)]),
                       Msgs)),
    assertion(predicate_property(ld_thr_decl:p(_), thread_local)),
    values(ld_thr_decl, Xs).
test(concurrent, Ls == [10000,10000,10000,10000]) :-
    numlist(1, 10000, Nums),
    with_output_to(string(Text), forall(member(X, Nums),
                                        format("p(~d).~nq(~d).~n", [X,X]))),
    with_file(Text, File,
              ( findall(Id,
                        ( between(1, 4, _),
                          thread_create(load_and_count(File), Id, [])
                        ), Ids),
                maplist([Id,N]>>thread_join(Id, exited(N)), Ids, Ls)
              )).
test(not_local, Errors = [permission_error(_,_,_)]) :-
    with_file("p(1).\n", File,
              ( load_files(ld_thr3:File, [format(data)]),
                errors(load_files(ld_thr3:File,
                                  [format(data), thread_local(true)]),
                       Errors)
              )).
test(no_data, error(permission_error(load, thread_local, _))) :-
    with_file("p(1).\n", File,
              load_files(ld_thr4:File, [thread_local(true)])).
test(exists, true) :-
    load_files(ld_thr5:'/no/such/file',
               [format(data), thread_local(true), if(exists)]).

load_and_count(File) :-
    load_files(ld_thr2:File, [format(data), thread_local(true)]),
    predicate_property(ld_thr2:p(_), number_of_clauses(N)),
    aggregate_all(count, ld_thr2:p(_), N),
    thread_exit(N).

:- end_tests(load_data_thread).

:- endif.
