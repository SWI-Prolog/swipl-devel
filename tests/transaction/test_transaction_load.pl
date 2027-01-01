/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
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

:- module(test_transaction_load, [test_transaction_load/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).

/** <module> Test loading files while transactions are active

Loading a file for the first time is not part of a transaction: the file
is loaded once and all threads see the same clauses, regardless of the
timing.
*/

test_transaction_load :-
    run_tests([transaction_load]).

:- dynamic
    u/1.                                % user data

lib_source(":- module(trl_lib, []).\n\c
            :- dynamic fact/1, dir/1, init/1.\n\c
            fact(1).\n\c
            :- assertz(dir(1)).\n\c
            :- initialization(assertz(init(1))).\n").

setup(File) :-
    lib_source(Source),
    setup(Source, File).

setup(Source, File) :-
    cleanup,
    tmp_file_stream(File, Out, [extension(pl), encoding(utf8)]),
    format(Out, '~s', [Source]),
    close(Out).

cleanup :-
    retractall(u(_)).

cleanup(File) :-
    unload_file(File),
    abolish_module_data,
    delete_file(File),
    file_name_extension(Base, _, File),
    file_name_extension(Base, qlf, Qlf),
    catch(delete_file(Qlf), _, true),
    cleanup.

abolish_module_data :-
    forall(member(P, [fact,dir,init]),
           ( Head =.. [P,_], retractall(trl_lib:Head) )).

load(File) :-
    load_files(File, [if(not_loaded), imports([]), silent(true)]).

view(Fact-Dir-Init) :-
    findall(X, trl_lib:fact(X), Fact),
    findall(X, trl_lib:dir(X), Dir),
    findall(X, trl_lib:init(X), Init).

add_u(X) :- assertz(u(X)).
all_u(L) :- findall(X, u(X), L).

%!  in_old_snapshot(:Goal, :After)
%
%   Run Goal while another thread has an active snapshot and, next,
%   After in this snapshot.

:- meta_predicate in_old_snapshot(0, 0).

in_old_snapshot(Goal, After) :-
    thread_self(Me),
    thread_create(snapshot(( thread_send_message(Me, started),
                             thread_get_message(go),
                             call(After),
                             thread_send_message(Me, result(After))
                           )), Id),
    call_cleanup(( thread_get_message(started),
                   call(Goal)
                 ),
                 ( thread_send_message(Id, go),
                   thread_join(Id, Status)
                 )),
    assertion(Status == true),
    thread_get_message(result(After)).

:- begin_tests(transaction_load).

test(inside, [ setup(setup(File)), cleanup(cleanup(File)),
               [V1,V2] == [[1]-[1]-[1], [1]-[1]-[1]]
             ]) :-
    snapshot((load(File), view(V1))),
    view(V2).
test(rollback, [ setup(setup(File)), cleanup(cleanup(File)),
                 V == [1]-[1]-[1]
               ]) :-
    \+ transaction((load(File), fail)),
    view(V).
test(once, [ setup(setup(File)), cleanup(cleanup(File)),
             Count-V == 1-([1]-[1]-[1])
           ]) :-
    snapshot(load(File)),
    load(File),
    snapshot((load(File), view(V))),
    source_file_property(File, load_count(Count)).
test(qlf, [ setup(setup(File)), cleanup(cleanup(File)),
            V-V2 == ([1]-[1]-[1])-([1]-[1]-[1])
          ]) :-
    qcompile(File, [imports([])]),
    unload_file(File),
    abolish_module_data,
    file_name_extension(Base, _, File),
    file_name_extension(Base, qlf, Qlf),
    snapshot((load(Qlf), view(V))),
    view(V2).
test(other_thread, [ condition(current_prolog_flag(threads, true)),
                     setup(setup(File)), cleanup(cleanup(File)),
                     V == [1]-[1]-[1]
                   ]) :-
    snapshot(( load(File),
               thread_self(Me),
               thread_create((view(V0), thread_send_message(Me, view(V0))),
                             Id),
               thread_join(Id)
             )),
    thread_get_message(view(V)).
test(old_snapshot, [ condition(current_prolog_flag(threads, true)),
                     setup(setup(File)), cleanup(cleanup(File)),
                     V == [1]-[1]-[1]
                   ]) :-
    in_old_snapshot(load(File), view(V)).
test(old_snapshot_isolated, [ condition(current_prolog_flag(threads, true)),
                              setup(setup(File)), cleanup(cleanup(File)),
                              V == [1]-[1]-[1]
                            ]) :-               % as of the end of the load
    in_old_snapshot(( load(File),
                      assertz(trl_lib:fact(2)),
                      retractall(trl_lib:dir(_)),
                      garbage_collect_clauses
                    ), view(V)).
test(existing_predicate, [ condition(current_prolog_flag(threads, true)),
                           setup(setup(":- multifile test_transaction_load:u/1.\n\c
                                        test_transaction_load:u(new).\n", File)),
                           cleanup(cleanup(File)),
                           L == [old]
                         ]) :-
    add_u(old),
    in_old_snapshot(load(File), all_u(L)).
test(keep_transaction, [ setup(setup(":- dynamic trl_lib:fact/1.\n\c
                                      :- forall(test_transaction_load:u(X),
                                                assertz(trl_lib:fact(X))).\n",
                                     File)),
                         cleanup(cleanup(File)),
                         [Loading,Inside,After] == [[old],[old,new],[old,new,last]]
                       ]) :-               % load doesn't see our changes
    add_u(old),
    transaction(( add_u(new),
                  load(File),
                  all_u(Inside),
                  add_u(last)
                )),
    findall(X, trl_lib:fact(X), Loading),
    all_u(After).
test(transaction_while_loading,
     [ setup(setup(":- dynamic trl_lib:fact/1.\n\c
                    :- snapshot(( assertz(test_transaction_load:u(tmp)),\n\c
                                  findall(X, test_transaction_load:u(X), Xs),\n\c
                                  nb_setval(trl_seen, Xs) )).\n\c
                    :- transaction(assertz(test_transaction_load:u(load))).\n",
                   File)),
       cleanup((cleanup(File), nb_delete(trl_seen))),
       [Seen,Inside,After] == [[old,tmp],[old,new],[load,new,old]]
     ]) :-
    add_u(old),
    transaction(( add_u(new),
                  load(File),
                  all_u(Inside)
                )),
    nb_getval(trl_seen, Seen),
    all_u(After0),
    msort(After0, After).
test(gc_while_loading, [ condition(current_prolog_flag(threads, true)),
                         setup(setup(":- garbage_collect_clauses.\n", File)),
                         cleanup(cleanup(File)),
                         L-After == [1,2,3]-[]
                       ]) :-               % keep clauses for our snapshot
    forall(between(1, 3, X), add_u(X)),
    snapshot(( thread_create(cleanup, Id),
               thread_join(Id),
               load(File),
               all_u(L)
             )),
    all_u(After).
test(nested, [ setup((setup(File1), file_name_extension(Base, _, File1),
                      atom_concat(Base, '_2.pl', File2),
                      setup_nested(File2, File1))),
               cleanup(( unload_file(File2), delete_file(File2),
                         cleanup(File1) )),
               V-L == ([1]-[1]-[1])-[outer]
             ]) :-
    transaction(( add_u(outer),
                  load(File2)
                )),
    view(V),
    all_u(L).
test(exception, [ cleanup(cleanup), L == [1,2] ]) :-
    transaction(( add_u(1),
                  catch('$suspend_transaction'(throw(oops)), oops, true),
                  add_u(2)
                )),
    all_u(L).

:- end_tests(transaction_load).

setup_nested(File, Load) :-
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, ':- snapshot(( assertz(test_transaction_load:u(inner)),~n\c
                                   load_files(~q, [imports([]),silent(true)]) )).~n',
               [Load]),
        close(Out)).
