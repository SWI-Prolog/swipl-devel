/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2019-2023, University of Amsterdam
                              VU University Amsterdam
		              CWI, Amsterdam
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

:- module(test_shared_units,
          [ test_shared_units/0
          ]).

:- if((exists_source(library(time)),
       current_prolog_flag(threads,true))).

:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(time)).

test_shared_units :-
    run_tests([ shared_reeval,
                shared_moded,
                shared_space,
                shared_subsumptive,
                shared_lookup
              ]).

:- begin_tests(shared_reeval,
               [ sto(rational_trees),
                 condition(current_prolog_flag(threads, true))
               ]).

:- table (p/1, q/1) as (incremental,shared).
:- dynamic d/1 as incremental.

p(X) :- q(X).
q(X) :- d(X), X < 10.

ps(Ok) :-
    findall(X, p(X), Xs0),
    sort(Xs0, Xs),
    assertion(Ok =@= Xs).

test(propagate_falsecount) :-
    retractall(d(_)),
    assert(d(1)),
    ps([1]),
    assert(d(11)),
    ps([1]),
    thread_create(call_with_time_limit(1, ps([1])), Id),
    thread_join(Id).

:- end_tests(shared_reeval).

:- begin_tests(shared_moded,
               [ condition(current_prolog_flag(threads, true)),
                 cleanup(abolish_all_tables)
               ]).

:- table mx(_,max) as shared.

mx(a, 1).
mx(a, 3).
mx(a, 2).

test(complete, Xs == [3]) :-              % 2nd call uses complete table
    findall(X, mx(a, X), _),
    findall(X, mx(a, X), Xs).
test(complete_thread, Xs == [3]) :-
    findall(X, mx(a, X), _),
    thread_create(findall(X, mx(a, X), Xs), Id),
    thread_join(Id, true),
    findall(X, mx(a, X), Xs).

:- end_tests(shared_moded).

:- begin_tests(shared_space,
               [ condition(current_prolog_flag(threads, true))
               ]).

%   Answers of a shared table are counted by the statistics key
%   shared_table_space_used, those of a private table by
%   table_space_used.

:- table shared_answers/1 as shared.

shared_answers(X) :- between(1, 1000, X).

test(shared_space_used, [true(Shared > 1000), true(Private == 0)]) :-
    abolish_all_tables,
    statistics(shared_table_space_used, S0),
    statistics(table_space_used, P0),
    forall(shared_answers(_), true),
    statistics(shared_table_space_used, S1),
    statistics(table_space_used, P1),
    Shared is S1-S0,
    Private is P1-P0.

:- end_tests(shared_space).

:- begin_tests(shared_lookup,
               [ condition(current_prolog_flag(threads, true)),
                 cleanup(abolish_all_tables)
               ]).

%   current_table/2 finds a shared table by a variant lookup as well
%   as by enumeration.

:- table shared_lookup/1 as shared.

shared_lookup(X) :- member(X, [a,b]).

test(variant, Count == 2) :-
    abolish_all_tables,
    forall(shared_lookup(_), true),
    current_table(shared_lookup(_), Trie),
    aggregate_all(count, trie_gen(Trie, _), Count).
test(enumerate, true) :-
    abolish_all_tables,
    forall(shared_lookup(_), true),
    current_table(_:shared_lookup(_), _).

:- end_tests(shared_lookup).

:- begin_tests(shared_subsumptive,
               [ condition(current_prolog_flag(threads, true)),
                 cleanup(abolish_all_tables)
               ]).

%   A call subsumed by a shared table that another thread is completing
%   waits for that thread, as a variant call does.  The general call
%   blocks inside its table until the subsumed call has had time to
%   reach the table.

:- table gen/2 as (subsumptive, shared).
:- dynamic gen_queue/2.

gen(X, Y) :-
    gen_queue(ToMain, Q),
    thread_send_message(ToMain, started),
    thread_get_message(Q, go, [timeout(10)]),
    member(X-Y, [a-1, a-2, b-3]).

test(wait_owner, [Specific, General] == [true, true]) :-
    abolish_all_tables,
    message_queue_create(ToMain),
    message_queue_create(Q),
    asserta(gen_queue(ToMain, Q), Ref),
    thread_create(findall(X-Y, gen(X, Y), _), A, []),
    thread_get_message(ToMain, started, [timeout(10)]),
    thread_create(( findall(Y, gen(a, Y), Ys), Ys == [1,2] ), B, []),
    sleep(0.1),                         % let B wait for gen(_,_)
    thread_send_message(Q, go),
    thread_join(A, General),
    thread_join(B, Specific),
    erase(Ref),
    message_queue_destroy(ToMain),
    message_queue_destroy(Q).

%   If the other thread abandons the table, the subsumed call evaluates
%   itself.

:- table gen_die/2 as (subsumptive, shared).

gen_die(X, Y) :-
    gen_queue(ToMain, Q),
    thread_send_message(ToMain, started),
    thread_get_message(Q, Msg, [timeout(10)]),
    (   Msg == die
    ->  throw(died)
    ;   member(X-Y, [a-1, a-2, b-3])
    ).

test(abandoned, [Specific, General] == [true, exception(died)]) :-
    abolish_all_tables,
    message_queue_create(ToMain),
    message_queue_create(Q),
    asserta(gen_queue(ToMain, Q), Ref),
    thread_create(findall(X-Y, gen_die(X, Y), _), A, []),
    thread_get_message(ToMain, started, [timeout(10)]),
    thread_create(( findall(Y, gen_die(a, Y), Ys), Ys == [1,2] ), B, []),
    sleep(0.1),                         % let B wait for gen_die(_,_)
    thread_send_message(Q, die),
    thread_get_message(ToMain, started, [timeout(10)]),
    thread_send_message(Q, go),
    thread_join(A, General),
    thread_join(B, Specific),
    erase(Ref),
    message_queue_destroy(ToMain),
    message_queue_destroy(Q).

%   Abolishing a shared table resets it to `fresh`, but keeps it.  Such
%   a fresh variant table of gen(a,_) must not stop the call gen(a,Y)
%   from waiting for gen(_,_) that another thread is completing.  If the
%   call does not wait, it evaluates gen(a,_) and sends `started`.

test(fresh_variant, Waited == true) :-
    abolish_all_tables,
    message_queue_create(ToMain),
    message_queue_create(Q),
    asserta(gen_queue(ToMain, Q), Ref),
    thread_create(findall(Y, gen(a, Y), _), C, []),
    thread_get_message(ToMain, started, [timeout(10)]),
    thread_send_message(Q, go),
    thread_join(C),
    abolish_all_tables,                 % gen(a,_) is now fresh
    thread_create(findall(X-Y, gen(X, Y), _), A, []),
    thread_get_message(ToMain, started, [timeout(10)]),
    thread_create(findall(Y, gen(a, Y), _), B, []),
    (   thread_get_message(ToMain, started, [timeout(0.5)])
    ->  Waited = false,
        thread_send_message(Q, go)
    ;   Waited = true
    ),
    thread_send_message(Q, go),
    thread_join(A),
    thread_join(B),
    erase(Ref),
    message_queue_destroy(ToMain),
    message_queue_destroy(Q).

:- end_tests(shared_subsumptive).

:- else.                                % no library(time) or no threads.

test_shared_units.

:- endif.
