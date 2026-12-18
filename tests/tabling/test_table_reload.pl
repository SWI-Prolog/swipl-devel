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


:- module(test_table_reload,
          [ test_table_reload/0
          ]).
:- use_module(library(plunit)).
:- if(exists_source(library(process))).
:- use_module(library(process)).
:- endif.

/** <module> Test abolishing tables when reloading a file

Reloading a file abolishes the tables  of tabled predicates that depend
on a predicate the reload changed, also in other files.
*/

test_table_reload :-
    run_tests([ table_reload
              ]).

:- begin_tests(table_reload, [cleanup(abolish_all_tables)]).

write_file(File, Content) :-
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, '~s', [Content]),
        close(Out)).

reload(File, Content) :-
    write_file(File, Content),
    load_files(File, [module(test_table_reload), if(true), silent(true)]).

program(Fact, Program) :-
    format(string(Program),
           ":- table trl_p/1, trl_q/1, trl_other/1.~n\c
            trl_p(X) :- trl_fact(X).~n\c
            trl_q(X) :- trl_p(X).~n\c
            trl_other(z).~n\c
            trl_fact(~w).~n", [Fact]).

test(reload, [Before, After, Kept] == [[1], [2], true]) :-
    tmp_file(reload, Tmp),
    file_name_extension(Tmp, pl, File),
    program(1, P1),
    reload(File, P1),
    findall(X, trl_q(X), Before),
    forall(trl_other(_), true),
    program(2, P2),
    reload(File, P2),
    (   current_table(trl_other(_), _)
    ->  Kept = true
    ;   Kept = false
    ),
    findall(X, trl_q(X), After),
    delete_file(File).

%   A reload nested in another load and a batch of reloads, as run by
%   make/0, abolish the affected tables once, when the outermost load
%   completes.

:- dynamic abolish_count/1.

count_abolish :-
    retract(abolish_count(N0)),
    N is N0+1,
    assertz(abolish_count(N)).

:- multifile user:message_hook/3.
user:message_hook(table_reload(_), silent, _) :-
    abolish_count(_),
    count_abolish,
    fail.

start_count :-
    retractall(abolish_count(_)),
    assertz(abolish_count(0)).

stop_count(N) :-
    retract(abolish_count(N)).

tmp_pl(File) :-
    tmp_file(reload, Tmp),
    file_name_extension(Tmp, pl, File).

outer(Inner, Fact, Program) :-
    format(string(Program),
           ":- load_files(~q, [if(true), silent(true)]).~n\c
            :- table trl_o/1.~n\c
            trl_o(X) :- trl_of(X).~n\c
            trl_of(~w).~n", [Inner, Fact]).

nested_program(Fact, Program) :-
    format(string(Program),
           ":- table trl_n/1.~n\c
            trl_n(X) :- trl_nf(X).~n\c
            trl_nf(~w).~n", [Fact]).

test(nested, [Before, After, Count] == [[1-a], [2-b], 1]) :-
    tmp_pl(Inner),
    tmp_pl(Outer),
    nested_program(1, P1),
    write_file(Inner, P1),
    outer(Inner, a, O1),
    reload(Outer, O1),
    findall(X-Y, (trl_n(X), trl_o(Y)), Before),
    nested_program(2, P2),
    write_file(Inner, P2),
    outer(Inner, b, O2),
    setup_call_cleanup(
        start_count,
        reload(Outer, O2),
        stop_count(Count)),
    findall(X-Y, (trl_n(X), trl_o(Y)), After),
    delete_file(Inner),
    delete_file(Outer).

batch_program(Id, Fact, Program) :-
    format(string(Program),
           ":- table trl_b~w/1.~n\c
            trl_b~w(X) :- trl_bf~w(X).~n\c
            trl_bf~w(~w).~n", [Id, Id, Id, Id, Fact]).

test(batch, [Before, After, Count] == [[1-1], [2-2], 1]) :-
    tmp_pl(F1),
    tmp_pl(F2),
    batch_program(1, 1, P11),
    batch_program(2, 1, P21),
    reload(F1, P11),
    reload(F2, P21),
    findall(X-Y, (trl_b1(X), trl_b2(Y)), Before),
    batch_program(1, 2, P12),
    batch_program(2, 2, P22),
    setup_call_cleanup(
        start_count,
        '$reload_tables'(-, ( reload(F1, P12),
                              reload(F2, P22)
                            )),
        stop_count(Count)),
    findall(X-Y, (trl_b1(X), trl_b2(Y)), After),
    delete_file(F1),
    delete_file(F2).

%   Loading a library while tables exist must not autoload a library
%   into module `system`.  Reloading used call_cleanup/3 from
%   library(backcomp), so autoloading backcomp itself raised a
%   permission error.  Runs in a fresh process: backcomp may already
%   be loaded here.

:- if(current_predicate(process_create/3)).

test(autoload_backcomp, Status-Err == exit(0)-"") :-
    tmp_pl(File),
    write_file(File,
               ":- module(trl_autoload, [run/0]).\n\c
                :- autoload(library(backcomp), [thread_at_exit/1]).\n\c
                :- table t/1.\n\c
                t(1).\n\c
                run :- t(_), thread_at_exit(true).\n"),
    process_create(
        prolog(swipl),
        [ '-f', 'none', '--no-packs', '-q',
          '-g', 'trl_autoload:run',
          '-t', 'halt',
          file(File)
        ],
        [ process(Pid),
          stderr(pipe(ErrStream))
        ]),
    read_string(ErrStream, _, Err),
    close(ErrStream),
    process_wait(Pid, Status),
    delete_file(File).

:- endif.

:- end_tests(table_reload).
