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

:- module(test_incr_shared,
          [ test_incr_shared/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Shared incremental and monotonic tables

A shared incremental or monotonic table reflects the committed
database.  Updates inside a transaction must not affect it before the
commit and must affect it after the commit.  A transaction uses private
tables for these predicates.  See #1632.
*/

test_incr_shared :-
    run_tests([ incr_shared
              ]).

:- begin_tests(incr_shared,
               [ condition(current_prolog_flag(threads, true)),
                 setup(cleanup),
                 cleanup(cleanup)
               ]).

:- dynamic([d/1, e/2], [incremental(true)]).
:- dynamic mo/1 as monotonic.
:- table (sp/1, sa/1, sb/1, sg/1) as (shared, incremental).
:- dynamic gate/1.                              % not incremental
:- table smp/1 as (shared, monotonic).
:- table slp/1 as (shared, monotonic, lazy).
:- table smc/1 as (shared, monotonic).
:- table (smg/1, smgc/1) as (shared, monotonic).
:- table (slg/1, slgc/1) as (shared, monotonic, lazy).

sp(X) :- d(X).
sa(X) :- e(a, X).
sb(X) :- e(b, X).
sg(X) :- d(X), gate_wait.
smp(X) :- mo(X).
slp(X) :- mo(X).
smc(X) :- smp(X).
smg(X) :- mo(X), gate_wait.
smgc(X) :- smg(X).
slg(X) :- mo(X), gate_wait.
slgc(X) :- slg(X).

test(worker_update, L == [1,2]) :-
    init(d, sp),
    in_thread(assertz(d(2))),
    answers(sp, L).
test(worker_retract, L == []) :-
    init(d, sp),
    in_thread(retract(d(1))),
    answers(sp, L).
test(worker_commit, L == [1,2]) :-
    init(d, sp),
    in_thread(transaction(assertz(d(2)))),
    answers(sp, L).
test(worker_large_commit, L == Expected) :-     % coalesced
    init(d, sp),
    in_thread(transaction(forall(between(2, 100, X), assertz(d(X))))),
    numlist(1, 100, Expected),
    answers(sp, L).
test(worker_large_commit_variants, [A-B == Expected-[1]]) :-
    cleanup,                                    % one entry must hit both
    answers(sa, []),
    answers(sb, []),
    in_thread(transaction(( forall(between(1, 99, X), assertz(e(a, X))),
                            assertz(e(b, 1)) ))),
    numlist(1, 99, Expected),
    answers(sa, A),
    answers(sb, B).
test(worker_bulk_commit, L == [1,2]) :-
    init(d, sp),
    in_thread(transaction(assertz(d(2)), [bulk(true)])),
    answers(sp, L).
test(worker_transaction, [Mid-After == [1]-[1]]) :-
    init(d, sp),
    pending_transaction(assertz(d(2)), sp, false, Mid, After).
test(worker_transaction_fresh, [Mid-After == [1]-[1]]) :-
    cleanup,
    assertz(d(1)),                              % no shared table yet
    pending_transaction(assertz(d(2)), sp, false, Mid, After).
test(worker_transaction_reeval, [Mid-After == [1]-[1,2]]) :-
    init(d, sp),
    pending_transaction(assertz(d(2)), sp, true, Mid, After).
test(own_rollback, [In-After-W == [1,2]-[1]-[1]]) :-
    init(d, sp),
    catch(transaction(( assertz(d(2)),          % throw/1 rolls back
                        answers(sp, In0),
                        throw(in(In0)) )),
          in(In), true),
    answers(sp, After),
    in_thread(W0, answers(sp, W0), W).
test(isolated, [In-W-After == [1]-[1,2]-[1,2]]) :-
    init(d, sp),
    transaction(( in_thread(W0, ( assertz(d(2)), answers(sp, W0) ), W),
                  answers(sp, In) )),
    answers(sp, After).
test(update_during_evaluation, [W-L == [1]-[1,2]]) :-
    cleanup,
    assertz(d(1)),
    during_evaluation(sg, assertz(d(2)), W),
    answers(sg, L).
test(update_during_reevaluation, L == [1,2,3]) :-
    cleanup,
    assertz(d(1)),
    answers(sg, _),
    assertz(d(2)),                              % invalidates sg/1
    during_evaluation(sg, assertz(d(3)), _),    % may see d(3)
    answers(sg, L).
test(mono_worker_update, L == [1,2]) :-
    init(mo, smp),
    in_thread(assertz(mo(2))),
    answers(smp, L).
test(mono_worker_commit, L == [1,2]) :-
    init(mo, smp),
    in_thread(transaction(assertz(mo(2)))),
    answers(smp, L).
test(mono_worker_transaction, [Mid-After == [1]-[1]]) :-
    init(mo, smp),
    pending_transaction(assertz(mo(2)), smp, false, Mid, After).
test(mono_worker_transaction_reeval, [Mid-After == [1]-[1,2]]) :-
    init(mo, smp),
    pending_transaction(assertz(mo(2)), smp, true, Mid, After).
test(mono_lazy_worker_transaction, [Mid-After == [1]-[1]]) :-
    init(mo, slp),
    pending_transaction(assertz(mo(2)), slp, false, Mid, After).
test(mono_complete_consumer, [L1-L2 == [1]-[1,2]]) :-
    init(mo, smp),                              % smp/1 is complete
    answers(smc, L1),
    assertz(mo(2)),
    answers(smc, L2).
test(mono_abolish_after_retract, [L1-L2 == [1]-[1,2]]) :-
    init(mo, smp),
    retract(mo(1)),                             % forces smp/1
    abolish_all_tables,                         % resets the shared table
    assertz(mo(1)),
    answers(smc, L1),                           % evaluates smp/1 too
    assertz(mo(2)),
    answers(smc, L2).
test(mono_assert_during_evaluation, [W-L == [1]-[1,2]]) :-
    cleanup,
    assertz(mo(1)),
    during_evaluation(smgc, assertz(mo(2)), W),
    answers(smgc, L).
test(mono_assert_during_forced_evaluation, [L == [2,3]]) :-
    cleanup,
    assertz(mo(1)),
    assertz(mo(3)),
    answers(smgc, _),
    retract(mo(1)),                             % forces smg/1 and smgc/1
    during_evaluation(smgc, assertz(mo(2)), _), % may see mo(2)
    answers(smgc, L).
test(mono_lazy_concurrent_reeval, L == [1,2]) :-
    cleanup,
    assertz(mo(1)),
    answers(slgc, _),
    assertz(mo(2)),                             % queued for slg/1
    during_evaluation(slgc, query_in_thread(slg, Id), _),
    thread_join(Id, Status),
    Status = exited(L).
test(mono_lazy_worker_commit, L == [1,2]) :-
    init(mo, slp),
    in_thread(transaction(assertz(mo(2)))),
    answers(slp, L).

cleanup :-
    retractall(gate(_)),
    retractall(d(_)),
    retractall(e(_,_)),
    retractall(mo(_)),
    abolish_all_tables.

%   init(+Dyn, +Table)
%
%   Start with Dyn(1) and a shared table Table over it.

init(Dyn, Table) :-
    cleanup,
    G =.. [Dyn, 1],
    assertz(G),
    answers(Table, _).

answers(P, L) :-
    findall(X, call(P, X), L0),
    sort(L0, L).

in_thread(Goal) :-
    in_thread(true, Goal, _).

%   in_thread(?Templ, :Goal, -Result)
%
%   Run Goal in a thread and unify Result with Templ after Goal.

in_thread(Templ, Goal, Result) :-
    thread_create(( Goal -> thread_exit(Templ) ), Id),
    thread_join(Id, Status),
    assertion(Status = exited(_)),
    Status = exited(Result).

%   during_evaluation(+Table, :Update, -Answers)
%
%   A worker evaluates Table, collecting Answers.  While the worker
%   evaluates, when it passes gate_wait/0, we run Update.

during_evaluation(Table, Update, Answers) :-
    thread_self(Me),
    assertz(gate(Me)),
    thread_create(( answers(Table, A) -> thread_exit(A) ), Id),
    thread_get_message(reading),
    call(Update),
    thread_send_message(Id, go),
    thread_join(Id, Status),
    assertion(Status = exited(_)),
    Status = exited(Answers).

%   query_in_thread(+Table, -Id)
%
%   Start a thread that collects the answers of Table and give it time
%   to run into the table.

query_in_thread(Table, Id) :-
    thread_create(( answers(Table, L) -> thread_exit(L) ), Id),
    sleep(0.2).

gate_wait :-
    (   retract(gate(Main))
    ->  thread_send_message(Main, reading),
        thread_get_message(go)
    ;   true
    ).

%   pending_transaction(:Update, +Table, +Commit, -Mid, -After)
%
%   A worker runs Update in a transaction.  Before the transaction
%   ends we collect the answers of Table in Mid.  Then the worker
%   commits (Commit is true) or rolls back and we collect the answers
%   in After.

pending_transaction(Update, Table, Commit, Mid, After) :-
    thread_self(Me),
    thread_create(
        transaction(( Update,
                      answers(Table, _),        % worker's own table
                      thread_send_message(Me, updated),
                      thread_get_message(go),
                      Commit == true
                    )),
        Id),
    thread_get_message(updated),
    answers(Table, Mid),
    thread_send_message(Id, go),
    thread_join(Id, _),
    answers(Table, After).

:- end_tests(incr_shared).
