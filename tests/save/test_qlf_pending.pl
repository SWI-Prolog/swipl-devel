/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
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

:- module(test_qlf_pending,
          [ test_qlf_pending/0
          ]).

has_foreign_lib(Lib) :-
    absolute_file_name(foreign(Lib), _,
                       [ file_type(executable),
                         file_errors(fail),
                         access(read)
                       ]).

:- if(has_foreign_lib(process)).

:- use_module(library(plunit)).
:- use_module(library(process)).
:- use_module(library(filesex)).
:- use_module(library(listing)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(aggregate)).
:- use_module(library(readutil)).

/** <module> Test loading clauses from .qlf files on the first call

The clauses of static predicates from a .qlf file are loaded if they are
first needed.  Each test loads a .qlf file  that is not yet known to this
process, verifies that the predicates are  pending and accesses them in a
different way.  The files are compiled by another process, as we load the
clauses immediately if the predicate already has (erased) clauses.
*/

test_qlf_pending :-
    setup_call_cleanup(
        create_files,
        run_tests([ qlf_pending ]),
        delete_files).

:- dynamic
    dir/1,                              % directory holding the files
    fact/1,
    copied/1.

file_count(70).
rounds(20).                             % for the thread tests

create_files :-
    tmp_file(qlf_pending, Dir),
    make_directory(Dir),
    asserta(dir(Dir)),
    flag(qlf_pending, _, 1),
    file_count(Count),
    forall(between(1, Count, I), create_file(Dir, I)),
    create_large_file(Dir),
    create_hook_file(Dir),
    create_loading_file(Dir),
    format(string(Goal),
           "forall(between(1,~d,I),\c
            (format(atom(F),'pending_~~d.pl',[I]),qcompile(F,[imports([])]))),\c
            qcompile('pending_large.pl',[imports([])]),\c
            qcompile('pending_hook.pl',[imports([])]),\c
            qcompile('pending_loading.pl',[imports([])])",
           [Count]),
    process_create(prolog(swipl),
                   ['-f', none, '--no-packs', '--no-pce', '-g', Goal,
                    '-t', halt],
                   [cwd(Dir)]).

create_file(Dir, I) :-
    format(atom(File), '~w/pending_~d.pl', [Dir, I]),
    setup_call_cleanup(
        open(File, write, Out),
        ( format(Out, ':- module(pending_~d, [p/1, q/2]).~n', [I]),
          forall(source_line(Line), format(Out, '~s~n', [Line]))
        ),
        close(Out)).

%   As create_file/2, holding two predicates that are large enough to have
%   their own block in the .qlf file.

large_count(8000).

create_large_file(Dir) :-
    large_count(Max),
    format(atom(File), '~w/pending_large.pl', [Dir]),
    setup_call_cleanup(
        open(File, write, Out),
        ( format(Out, ':- module(pending_large, []).~n', []),
          format(Out, 'before(1).~n', []),
          forall(between(1, Max, I), format(Out, 'f(~d, "s~d").~n', [I,I])),
          format(Out, 'between(1).~n', []),
          forall(between(1, Max, I), format(Out, 'g(~d, a~d).~n', [I,I])),
          format(Out, 'after(1).~n', [])
        ),
        close(Out)).

create_hook_file(Dir) :-
    format(atom(File), '~w/pending_hook.pl', [Dir]),
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, '~s',
               [`:- module(pending_hook, []).
                 :- '$clausable'(t/0).
                 t :- a, b.
                 a.
                 b.
                 prolog:break_hook(_, _, _, _, _, _, continue) :-
                     flag(pending_hook_called, N, N+1).
                `]),
        close(Out)).

%   A file with a directive that creates a thread that calls the predicates
%   before the directive, while we load the predicates after it.

create_loading_file(Dir) :-
    format(atom(File), '~w/pending_loading.pl', [Dir]),
    setup_call_cleanup(
        open(File, write, Out),
        ( format(Out, '~s',
                 [`:- module(pending_loading, []).
                   :- dynamic worker/1.
                   work(Me) :-
                       call_p(1),
                       thread_send_message(Me, pending_loading),
                       forall(between(2, 1000, I), call_p(I)).
                   call_p(I) :-
                       atom_concat(p, I, Name),
                       G =.. [Name,I,atom(A)],
                       call(G),
                       atom_concat(a, I, A).
                  `]),
          forall(between(1, 1000, I), loading_clause(Out, p, a, I)),
          format(Out, '~s',
                 [`
                   :- if(current_prolog_flag(threads, true)).
                   :- thread_self(Me),
                      thread_create(work(Me), Id),
                      assertz(worker(Id)),
                      thread_get_message(pending_loading).
                   :- endif.
                  `]),
          forall(between(1, 5000, I), loading_clause(Out, q, b, I))
        ),
        close(Out)).

loading_clause(Out, P, A, I) :-
    format(Out, '~w~d(X, atom(Y)) :- X = ~d, Y = ~w~d.~n', [P,I,I,A,I]).

source_line(`p(1).`).
source_line(`p(2).`).
source_line(`p(3).`).
source_line(`q(X, Y) :- p(X), Y is X*2.`).
source_line(`even(Max, X) :- between(1, Max, X), even(X).`).
source_line(`even(X) :- X mod 2 =:= 0.`).
source_line(`:- table t/1.`).
source_line(`t(X) :- p(X).`).

delete_files :-
    retract(dir(Dir)),
    delete_directory_and_contents(Dir).

%!  load(-Module) is det.
%
%   Load the next file and verify that its predicates are pending.

load(M) :-
    flag(qlf_pending, I, I+1),
    atom_concat(pending_, I, M),
    load_qlf(M),
    forall(member(Head, [p(_), q(_,_), even(_,_), even(_)]),
           must_be_pending(M:Head)).

load_qlf(M) :-
    dir(Dir),
    format(atom(File), '~w/~w.qlf', [Dir, M]),
    load_files(File, [imports([])]).

unload(M) :-
    dir(Dir),
    format(atom(File), '~w/~w.pl', [Dir, M]),
    unload_file(File).

must_be_pending(Head) :-
    '$get_predicate_attribute'(Head, qlf_pending, true),
    !.
must_be_pending(Head) :-
    throw(error(existence_error(pending_predicate, Head), _)).

:- meta_predicate
    all(?, 0, -).

all(Templ, Goal, List) :-
    findall(Templ, Goal, List).

has_break_hook :-
    predicate_property(prolog:break_hook(_,_,_,_,_,_,_),
                       number_of_clauses(Count)),
    Count > 0.

:- begin_tests(qlf_pending).

test(call, [setup(load(M)), cleanup(unload(M)), L == [1-2,2-4,3-6]]) :-
    all(X-Y, M:q(X,Y), L).
test(tabled, [setup(load(M)), cleanup(unload(M)), L == [1,2,3]]) :-
    all(X, M:t(X), L0),
    sort(L0, L).
test(wrapped, [ setup(load(M)),
                cleanup((unwrap_predicate(M:p/1, w), unload(M))),
                L == [1,2,3]
              ]) :-
    wrap_predicate(M:p(_), w, Wrapped, Wrapped),
    all(X, M:p(X), L).
test(large,
     [ setup(load_qlf(M)), cleanup(unload(M)),
       [Before,Between,After,Count,FI,GI] == [1,1,1,Max,"s4000",a4000],
       forall(M = pending_large)
     ]) :-
    large_count(Max),
    forall(member(Head, [before(_), f(_,_), between(_), g(_,_), after(_)]),
           must_be_pending(M:Head)),
    M:after(After),
    M:f(4000, FI),
    aggregate_all(count, M:f(_,_), Count),
    must_be_pending(M:g(_,_)),
    M:before(Before),
    M:between(Between),
    M:g(4000, GI).
test(large_corrupt, error(qlf_format_error(_, _))) :-
    dir(Dir),
    format(atom(File), '~w/pending_large.qlf', [Dir]),
    format(atom(Corrupt), '~w/corrupt_large.qlf', [Dir]),
    read_file_to_codes(File, Codes, [type(binary)]),
    append(Prefix, [Last], Codes),      % is in the last large body
    New is Last xor 0x10,
    append(Prefix, [New], NewCodes),
    setup_call_cleanup(
        open(Corrupt, write, Out, [type(binary)]),
        maplist(put_byte(Out), NewCodes),
        close(Out)),
    load_files(Corrupt, [imports([])]).
% The kernel must see that a pending hook is defined.  If another library
% defines the hook, loading adds our clauses immediately.
test(hook, [ condition(\+ has_break_hook),
             setup(load_qlf(M)), cleanup(unload(M)), Calls == 1,
             forall(M = pending_hook)
           ]) :-
    must_be_pending(prolog:break_hook(_,_,_,_,_,_,_)),
    flag(pending_hook_called, _, 0),
    clause(M:t, _, Clause),
    '$break_pc'(Clause, PC, _),
    '$fetch_vm'(Clause, PC, _, i_call(_)),
    !,
    setup_call_cleanup(
        '$break_at'(Clause, PC, true),
        M:t,
        '$break_at'(Clause, PC, false)),
    flag(pending_hook_called, Calls, Calls).
test(number_of_clauses, [setup(load(M)), cleanup(unload(M)), N == 3]) :-
    predicate_property(M:p(_), number_of_clauses(N)),
    must_be_pending(M:p(_)).
test(number_of_rules, [setup(load(M)), cleanup(unload(M)), N == 1]) :-
    predicate_property(M:q(_,_), number_of_rules(N)).
test(source, [setup(load(M)), cleanup(unload(M)), L-N == 5-9]) :-
    predicate_property(M:q(_,_), line_count(L)),
    source_file(M:q(_,_), File),
    source_file_property(File, number_of_clauses(N)). % 2 for table/1
test(defined, [setup(load(M)), cleanup(unload(M))]) :-
    predicate_property(M:even(_), defined),
    current_predicate(M:even/1),
    must_be_pending(M:even(_)).
test(clause, [setup(load(M)), cleanup(unload(M)), L == [1,2,3]]) :-
    all(X, clause(M:p(X), true), L).
test(nth_clause, [setup(load(M)), cleanup(unload(M)), X == 2]) :-
    nth_clause(M:p(_), 2, Ref),
    clause(M:p(X), true, Ref).
test(listing, [setup(load(M)), cleanup(unload(M))]) :-
    with_output_to(string(S), listing(M:q/2)),
    sub_string(S, _, _, _, "Y is X*2"),
    !.
test(copy, [setup(load(M)), cleanup(unload(M)), L == [1,2,3]]) :-
    retractall(copied(_)),
    copy_predicate_clauses(M:p/1, copied/1),
    all(X, copied(X), L).
test(gc, [setup(load(M)), cleanup(unload(M)), L == [1-2,2-4,3-6]]) :-
    garbage_collect_atoms,
    garbage_collect_clauses,
    all(X-Y, M:q(X,Y), L).
test(snapshot, [setup(load(M)), cleanup(unload(M)), L0-L == [1,2,3]-[1,2,3]]) :-
    snapshot(( assertz(fact(1)), all(X, M:p(X), L0) )),
    all(X, M:p(X), L).
test(rollback, [setup(load(M)), cleanup(unload(M)), L == [1,2,3]]) :-
    catch(transaction((M:p(_), throw(rollback))), rollback, true),
    all(X, M:p(X), L).
test(reload, [setup(load(M)), cleanup(unload(M)), L == [1,2,3]]) :-
    load_qlf(M),
    all(X, M:p(X), L).
test(reload_while_running,
     [setup(load(M)), cleanup(unload(M)), L == [1,2,3]]) :-
    all(X, (M:p(X), (X == 1 -> load_qlf(M) ; true)), L).
test(unload, [setup(load(M)), error(existence_error(procedure, _))]) :-
    unload(M),
    M:p(_).

:- if(current_prolog_flag(threads, true)).

% Several threads make the first call at the same time
test(threads, true(Errors == [])) :-
    rounds(Count),
    findall(Error, first_call_round(Count, call_all, Error), Errors).
% Another thread calls the predicates while we are loading the file
test(while_loading, [ setup(load_qlf(M)), cleanup(unload(M)),
                      Status-Count == true-5000,
                      forall(M = pending_loading)
                    ]) :-
    retract(M:worker(Id)),
    !,
    thread_join(Id, Status),
    aggregate_all(count,
                  ( between(1, 5000, I),
                    atom_concat(q, I, Name),
                    Goal =.. [Name,I,atom(A)],
                    call(M:Goal),
                    atom_concat(b, I, A)
                  ), Count).
% As `threads`, while we unload the file
test(threads_unload, true(Errors == [])) :-
    rounds(Count),
    findall(Error, first_call_round(Count, unload, Error), Errors).

first_call_round(Count, Mode, Error) :-
    between(1, Count, _),
    load(M),
    findall(Id,
            ( between(1, 8, _),
              thread_create(first_call(Mode, M), Id)
            ), Ids),
    (   Mode == unload
    ->  unload(M)
    ;   true
    ),
    maplist(thread_join, Ids, Results),
    (   Mode == unload
    ->  true
    ;   unload(M)
    ),
    member(Error, Results),
    Error \== true.

first_call(call_all, M) :-
    findall(X, M:even(20,X), L),
    length(L, 10).
first_call(unload, M) :-
    catch(ignore(M:even(20,_)),
          error(existence_error(procedure, _), _),
          true).

:- endif.

:- end_tests(qlf_pending).

:- else.                                % no process library

test_qlf_pending.

:- endif.
