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

:- module(test_incr_threads,
          [ test_incr_threads/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(yall)).
:- use_module(library(increval)).

/** <module> Private incremental tables over shared dynamic predicates

Updates of a shared incremental dynamic predicate must invalidate the
private tables of other threads.  The updates are logged and applied
by the other thread when it starts a tabled query.  See #1632.
*/

test_incr_threads :-
    run_tests([ incr_threads
              ]).

:- begin_tests(incr_threads,
               [ condition(current_prolog_flag(threads, true)),
                 setup(retractall(d(_))),
                 cleanup(retractall(d(_)))
               ]).

:- dynamic([d/1], [incremental(true)]).
:- dynamic a/2 as (incremental, abstract(0)).
:- table (p/1, q/1, r/1, ip/1) as incremental.

p(X) :- d(X).
q(X) :- p(X), X mod 2 =:= 0.
r(X) :- a(X, _).

ps(L) :- findall(X, p(X), L0), sort(L0, L).
qs(L) :- findall(X, q(X), L0), sort(L0, L).
rs(L) :- findall(X, r(X), L0), sort(L0, L).

test(assert, L == [1,2]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  assertz(d(2)),
                  in_worker(W, ps(L))
                )).
test(retract, L == [2]) :-
    with_worker(W,
                ( assertz(d(1)), assertz(d(2)),
                  in_worker(W, ps(_)),
                  retract(d(1)),
                  in_worker(W, ps(L))
                )).
test(indirect, L == [2,4]) :-                   % q/1 depends on p/1
    with_worker(W,
                ( assertz(d(1)), assertz(d(2)),
                  in_worker(W, qs(_)),
                  assertz(d(4)),
                  in_worker(W, qs(L))
                )).
test(abstract, L == [1,2]) :-
    with_worker(W,
                ( retractall(a(_,_)),
                  assertz(a(1, x)),
                  in_worker(W, rs(_)),
                  assertz(a(2, y)),
                  in_worker(W, rs(L)),
                  retractall(a(_,_))
                )).
test(updater_without_tables, L == [1,2]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  thread_create(assertz(d(2)), Id),
                  thread_join(Id),
                  in_worker(W, ps(L))
                )).
test(overflow, L == Expected) :-
    numlist(1, 20, Expected),
    current_prolog_flag(table_update_log_size, Size),
    setup_call_cleanup(
        set_prolog_flag(table_update_log_size, 4),
        with_worker(W,
                    ( assertz(d(1)),
                      in_worker(W, ps(_)),
                      forall(between(2, 20, X), assertz(d(X))),
                      in_worker(W, ps(L))
                    )),
        set_prolog_flag(table_update_log_size, Size)).
test(explicit_sync, L == [1,2]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  assertz(d(2)),
                  in_worker(W, sync_incremental_tables),
                  in_worker(W, ps(L))
                )).
test(own_updates, L == [1,2]) :-                % worker updates and reads
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, (ps(_), assertz(d(2)))),
                  in_worker(W, ps(L))
                )).
% Transactions of other threads are logged when they commit
test(commit, L == [2,3]) :-
    with_worker(W,
                ( assertz(d(1)), assertz(d(2)),
                  in_worker(W, ps(_)),
                  transaction((retract(d(1)), assertz(d(3)))),
                  in_worker(W, ps(L))
                )).
test(nested_commit, L == [1,3]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  transaction(( assertz(d(2)),
                                transaction(assertz(d(3))),
                                retract(d(2))
                              )),
                  in_worker(W, ps(L))
                )).
test(rollback, L == [1]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  \+ transaction((assertz(d(2)), retract(d(1)), fail)),
                  in_worker(W, ps(L))
                )).
test(own_commit, L == [1,2]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, (ps(_), transaction(assertz(d(2))))),
                  in_worker(W, ps(L))
                )).
% An update while the worker is in a transaction is invisible inside
% the transaction.  It must be applied after the transaction.
test(isolated, [In-After == [1]-[1,2]]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  update_in_transaction(W, assertz(d(2)), In),
                  in_worker(W, ps(After))
                )).
test(isolated_overflow, [In-After == [1]-Expected]) :-
    numlist(1, 20, Expected),
    current_prolog_flag(table_update_log_size, Size),
    setup_call_cleanup(
        set_prolog_flag(table_update_log_size, 4),
        with_worker(W,
                    ( assertz(d(1)),
                      in_worker(W, ps(_)),
                      update_in_transaction(
                          W, forall(between(2, 20, X), assertz(d(X))), In),
                      in_worker(W, ps(After))
                    )),
        set_prolog_flag(table_update_log_size, Size)).
% The constraint of transaction/3 sees the current database
test(constraint, [In-Con-After == [1]-[1,2]-[1,2]]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, ps(_)),
                  update_in_transaction(W, assertz(d(2)), In, Con),
                  in_worker(W, ps(After))
                )).
% The worker creates its first table inside a transaction, after we
% updated d/1.  Its tables reflect the start of the transaction and
% the update must be applied in its next transaction.  In the first
% test the update is not logged as nobody has tables.  In the second
% a second worker has tables and the update is logged.
test(subscribe_in_transaction, [In-Next-After == [1]-[1,2]-[1,2]]) :-
    with_worker(W,
                ( assertz(d(1)),
                  first_table_in_transaction(W, assertz(d(2)), ps(In)),
                  in_worker(W, transaction(ps(Next))),
                  in_worker(W, ps(After))
                )).
test(subscribe_in_transaction_logged,
     [In-Next-After == [1]-[1,2]-[1,2]]) :-
    with_worker(W2,
                ( assertz(d(1)),
                  in_worker(W2, ps(_)),
                  with_worker_keep(W,
                                   ( first_table_in_transaction(
                                         W, assertz(d(2)), ps(In)),
                                     in_worker(W, transaction(ps(Next))),
                                     in_worker(W, ps(After))
                                   ))
                )).
% As above, but the update is not logged as its writer is the only
% thread with tables.
test(subscribe_in_transaction_unlogged,
     [In-Next-After == [1]-[1,2]-[1,2]]) :-
    with_worker(W2,
                ( assertz(d(1)),
                  in_worker(W2, ps(_)),
                  with_worker_keep(W,
                                   ( first_table_in_transaction(
                                         W, in_worker(W2, assertz(d(2))),
                                         ps(In)),
                                     in_worker(W, transaction(ps(Next))),
                                     in_worker(W, ps(After))
                                   ))
                )).
% As above, but the update is logged and overwritten.  The remaining
% entries do not affect the table p(2).
test(subscribe_in_transaction_overflow,
     [In-Next-After == false-true-true]) :-
    current_prolog_flag(table_update_log_size, Size),
    setup_call_cleanup(
        set_prolog_flag(table_update_log_size, 4),
        with_worker(W2,
                    ( assertz(d(1)),
                      in_worker(W2, ps(_)),
                      with_worker_keep(
                          W,
                          ( first_table_in_transaction(
                                W, forall(between(2, 20, X), assertz(d(X))),
                                truth(p(2), In)),
                            in_worker(W, transaction(truth(p(2), Next))),
                            in_worker(W, truth(p(2), After))
                          ))
                    )),
        set_prolog_flag(table_update_log_size, Size)).
% Monotonic tables.  md/1 is incremental and monotonic, mo/1 only
% monotonic.  mp/1 and op/1 are eager, lp/1 and lo/1 are lazy, mp2/1
% depends on the monotonic table mp/1.  The tables over md/1 are also
% invalidated by the incremental update handler.
test(mono_assert, L == [1,2]) :-
    mono_update(mp, assertz(md(2)), L).
test(mono_retract, L == []) :-
    mono_update(mp, retract(md(1)), L).
test(mono_lazy_assert, L == [1,2]) :-
    mono_update(lp, assertz(md(2)), L).
test(mono_lazy_retract, L == []) :-
    mono_update(lp, retract(md(1)), L).
test(mono_chain, L == [10,20]) :-
    mono_update(mp2, assertz(md(2)), L).
test(mono_incr, L == [1,2]) :-                  % incremental table over md/1
    mono_update(ip, assertz(md(2)), L).
test(mono_only, L == [1,2]) :-
    mono_update(op, assertz(mo(2)), L).
test(mono_only_retract, L == []) :-
    mono_update(op, retract(mo(1)), L).
test(mono_only_lazy, L == [1,2]) :-
    mono_update(lo, assertz(mo(2)), L).
test(mono_only_lazy_retract, L == []) :-
    mono_update(lo, retract(mo(1)), L).
test(mono_commit, L == [2]) :-
    mono_update(lp, transaction((assertz(md(2)), retract(md(1)))), L).
test(mono_isolated, [In-After == [1]-[1,2]]) :-
    mono_update_worker(mp, mono_isolated(In), After).
% The worker applies a logged assert inside a snapshot.  The update is
% committed and must survive the rollback of the snapshot.
test(mono_snapshot, [In-After == [1,2]-[1,2]]) :-
    mono_update_worker(op, mono_snapshot(op, In), After).
test(mono_lazy_snapshot, [In-After == [1,2]-[1,2]]) :-
    mono_update_worker(lo, mono_snapshot(lo, In), After).
test(mono_overflow, L == Expected) :-
    numlist(1, 20, Expected),
    current_prolog_flag(table_update_log_size, Size),
    setup_call_cleanup(
        set_prolog_flag(table_update_log_size, 4),
        mono_update(op, forall(between(2, 20, X), assertz(mo(X))), L),
        set_prolog_flag(table_update_log_size, Size)).
% A commit with many updates of one predicate logs a single entry that
% invalidates all tables of the predicate.  Even with a tiny log, the
% log does not overflow and the unrelated table r/1 remains valid.
test(coalesce, [L-Invalid == Expected-false]) :-
    numlist(1, 100, Expected),
    current_prolog_flag(table_update_log_size, Size),
    setup_call_cleanup(
        set_prolog_flag(table_update_log_size, 4),
        with_worker(W,
                    ( retractall(a(_,_)),
                      assertz(a(1, x)),
                      in_worker(W, (ps(_), rs(_))),
                      transaction(forall(between(1, 100, X), assertz(d(X)))),
                      in_worker(W, ( sync_incremental_tables,
                                     truth(incr_is_invalid(r(_)), Invalid),
                                     ps(L)
                                   )),
                      retractall(a(_,_))
                    )),
        set_prolog_flag(table_update_log_size, Size)).
test(coalesce_variants, [T0-T1 == false-true]) :-
    with_worker(W,
                ( assertz(d(1)),
                  in_worker(W, truth(p(0), T0)),
                  transaction(forall(between(0, 100, X), assertz(d(X)))),
                  in_worker(W, truth(p(0), T1))
                )).
test(coalesce_mono, L == Expected) :-
    numlist(1, 100, Expected),
    mono_update(op, transaction(forall(between(2, 100, X), assertz(mo(X)))),
                L).
test(concurrent, Bad == []) :-
    current_prolog_flag(table_update_log_size, Size),
    setup_call_cleanup(
        set_prolog_flag(table_update_log_size, 8),
        concurrent_updates(3, 3, 1000, Bad),
        set_prolog_flag(table_update_log_size, Size)).

:- dynamic([md/1], [incremental(true), monotonic(true)]).
:- dynamic mo/1 as monotonic.
:- table (mp/1, mp2/1, op/1) as monotonic.
:- table (lp/1, lo/1) as (monotonic, lazy).

mp(X) :- md(X).
mp2(X) :- mp(Y), X is Y*10.
lp(X) :- md(X).
ip(X) :- md(X).
op(X) :- mo(X).
lo(X) :- mo(X).

answers(P, L) :- findall(X, call(P, X), L0), sort(L0, L).

%   mono_update(+Pred, :Update, -Answers)
%   mono_update_worker(+Pred, :Update, -Answers)
%
%   Worker tables Pred over md(1) and mo(1), we run Update and Worker
%   collects the Answers of Pred.  mono_update_worker/3 calls Update
%   with the worker as extra argument.

:- meta_predicate
    mono_update(+, 0, -),
    mono_update_worker(+, 1, -).

mono_update(P, Update, L) :-
    mono_update_worker(P, ignore_worker(Update), L).

ignore_worker(Goal, _Worker) :-
    call(Goal).

mono_update_worker(P, Update, L) :-
    with_worker(W,
                setup_call_cleanup(
                    ( assertz(md(1)), assertz(mo(1)) ),
                    ( in_worker(W, answers(P, _)),
                      call(Update, W),
                      in_worker(W, answers(P, L))
                    ),
                    ( retractall(md(_)), retractall(mo(_)) ))).

%   mono_snapshot(+Pred, -In, +Worker)
%
%   We assert mo(2) and Worker evaluates Pred(In) in a snapshot.

mono_snapshot(P, In, W) :-
    assertz(mo(2)),
    in_worker(W, snapshot(answers(P, In))).

%   mono_isolated(-In, +Worker)
%
%   Worker evaluates mp/1 in a transaction, we assert md(2) and Worker
%   evaluates mp(In) in the same transaction.

mono_isolated(In, W) :-
    thread_self(Me),
    G = transaction((answers(mp, _), handshake(Me), answers(mp, In))),
    run_update_in_transaction(W, G, assertz(md(2))).

%   concurrent_updates(+Writers, +Readers, +Updates, -Bad)
%
%   Writers toggle random d/1 facts while Readers query p/1 and q/1.
%   After the writers finish, the tables of all readers must agree
%   with the database.  Bad is a list of readers that disagree.

concurrent_updates(NW, NR, N, Bad) :-
    retractall(d(_)),
    findall(Id-Q, ( between(1, NR, _),
                    message_queue_create(Q),
                    thread_create(reader(Q), Id) ), Rs),
    findall(Id, ( between(1, NW, _),
                  thread_create(writer(N), Id) ), Ws),
    maplist(thread_join, Ws),
    forall(member(_-Q, Rs), thread_send_message(Q, done)),
    findall(Id, ( member(Id-Q, Rs),
                  thread_join(Id, S),
                  message_queue_destroy(Q),
                  S \== true ), Bad).

writer(N) :-
    forall(between(1, N, _),
           (   random_between(1, 30, X),
               (   retract(d(X)) -> true ; assertz(d(X)) )
           )).

reader(Q) :-
    (   thread_peek_message(Q, done)
    ->  ps(P), qs(Qs),
        findall(X, d(X), D0), sort(D0, D),
        include([X]>>(X mod 2 =:= 0), D, E),
        P == D, Qs == E
    ;   ps(_), qs(_),
        valgrind_yield,
        reader(Q)
    ).

%   valgrind_yield
%
%   Yield the CPU under valgrind.  Valgrind runs one thread at a time
%   and a thread that never blocks may starve the others.

valgrind_yield :-
    (   current_prolog_flag(valgrind, true)
    ->  sleep(0)
    ;   true
    ).


%   with_worker(-Worker, :Goal)
%   with_worker_keep(-Worker, :Goal)
%
%   Run Goal with a worker thread that keeps its tables between the
%   requests of in_worker/2.  with_worker/2 starts with an empty d/1.

:- meta_predicate
    with_worker(-, 0),
    with_worker_keep(-, 0).

with_worker(W, Goal) :-
    retractall(d(_)),
    with_worker_keep(W, Goal).

with_worker_keep(W, Goal) :-
    setup_call_cleanup(
        thread_create(worker, W),
        Goal,
        ( thread_send_message(W, stop),
          thread_join(W)
        )).

worker :-
    thread_get_message(Msg),
    (   Msg = run(Goal, From)
    ->  (   catch(Goal, E, true)
        ->  (   var(E)
            ->  thread_send_message(From, true(Goal))
            ;   thread_send_message(From, error(E))
            )
        ;   thread_send_message(From, false)
        ),
        worker
    ;   true
    ).

%   in_worker(+Worker, :Goal)
%
%   Run Goal in Worker and wait for it.  in_worker_async/2 only sends
%   Goal to Worker.  worker_done/1 waits for its completion.

:- meta_predicate
    in_worker(+, 0),
    in_worker_async(+, 0),
    worker_done(0).

in_worker(W, Goal) :-
    in_worker_async(W, Goal),
    worker_done(Goal).

in_worker_async(W, Goal) :-
    thread_self(Me),
    thread_send_message(W, run(Goal, Me)).

worker_done(Goal) :-
    thread_get_message(Reply),
    (   Reply = true(Goal)
    ->  true
    ;   Reply = error(E)
    ->  throw(E)
    ).

%   update_in_transaction(+Worker, :Update, -In)
%   update_in_transaction(+Worker, :Update, -In, -Con)
%
%   Worker evaluates ps/1 in a transaction, we run Update and Worker
%   evaluates ps(In) in the same transaction.  The /4 version uses
%   transaction/3 and evaluates ps(Con) in the constraint.

:- meta_predicate
    update_in_transaction(+, 0, -),
    update_in_transaction(+, 0, -, -).

update_in_transaction(W, Update, In) :-
    thread_self(Me),
    G = transaction((ps(_), handshake(Me), ps(In))),
    run_update_in_transaction(W, G, Update).

update_in_transaction(W, Update, In, Con) :-
    thread_self(Me),
    G = transaction((ps(_), handshake(Me), ps(In)),
                    ps(Con),
                    test_incr_threads_mutex),
    run_update_in_transaction(W, G, Update).

run_update_in_transaction(W, G, Update) :-
    in_worker_async(W, G),
    thread_get_message(inside),
    call(Update),
    thread_send_message(W, go),
    worker_done(G).

%   first_table_in_transaction(+Worker, :Update, :Goal)
%
%   Worker starts a transaction, we run Update and Worker runs Goal in
%   the transaction.

:- meta_predicate
    first_table_in_transaction(+, 0, 0).

first_table_in_transaction(W, Update, Goal) :-
    thread_self(Me),
    G = transaction((handshake(Me), Goal)),
    run_update_in_transaction(W, G, Update).

truth(Goal, Truth) :-
    (   call(Goal)
    ->  Truth = true
    ;   Truth = false
    ).

%   handshake(+Main)
%
%   Called by the worker: tell Main we are inside and wait for `go`.

handshake(Main) :-
    thread_send_message(Main, inside),
    thread_get_message(go).

:- end_tests(incr_threads).
