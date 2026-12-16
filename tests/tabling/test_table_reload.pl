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

:- end_tests(table_reload).
