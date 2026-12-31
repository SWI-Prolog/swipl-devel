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

:- module(test_xsb_load,
          [ test_xsb_load/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(filesex)).
:- use_module(library(dialect/xsb/source)).
:- if(exists_source(library(process))).
:- use_module(library(process)).
:- endif.

/** <module> Test loading XSB .P files

XSB directives apply to the whole file, regardless  of where they appear
in the file.
*/

test_xsb_load :-
    run_tests([ xsb_load
              ]).

load_data :-
    prolog_load_context(directory, Dir0),
    directory_file_path(Dir0, xsb_load, Dir),
    forall(member(File, ['xsb_late.P', 'xsb_no_module.P']),
           ( directory_file_path(Dir, File, Path),
             load_files(xsb_load_data:Path, [if(not_loaded), silent(true)])
           )).

:- initialization(load_data, now).

:- begin_tests(xsb_load).

test(exports, Exports == [ xsb_late_conn/2, xsb_late_ith/1, xsb_late_p/1,
                           xsb_late_q/1 ]) :-
    module_property(xsb_late, exports(Exports0)),
    sort(Exports0, Exports).
test(late_table, Ys == [1,2]) :-
    findall(Y, xsb_late:xsb_late_conn(1, Y), Ys0),
    sort(Ys0, Ys).
test(late_table_options) :-
    predicate_property(xsb_late:xsb_late_conn(_,_), tabled(subsumptive)).
test(conditional_table, fail) :-
    predicate_property(xsb_late:xsb_late_plain(_), tabled).
test(late_import, X == b) :-
    xsb_late:xsb_late_ith(X).
test(circular_import, X == 1) :-
    xsb_late:xsb_late_q(X).
test(no_module, Xs == [1]) :-
    \+ current_module(xsb_no_module),
    findall(X, xsb_load_data:xsb_no_module_p(X), Xs).

test(export_directive, PIs == [p/1,q/2,r/0]) :-
    xsb_source:text_exports(":- export p/1.\nt('all exports').\n\c
                             :-\n\t export q/2, r/0.\nt(export).\n",
                            PIs, []).
test(export_in_data, Starts == []) :-
    findall(S, xsb_source:export_position(
                              "export(1).\nt('- export').\nt(-export).\n", S),
            Starts).

:- if(current_predicate(process_create/3)).
% `swipl file.P args` must activate the XSB dialect

test(command_line, Out == "[1]-xsb-[a]") :-
    module_property(test_xsb_load, file(Here)),
    file_directory_name(Here, Dir),
    directory_file_path(Dir, 'xsb_load/xsb_command_line.P', File),
    process_create(prolog(swipl),
                   [ '-f', none, '--no-packs', '-g', xsb_command_line,
                     '-t', halt, file(File), a
                   ],
                   [ stdin(null),
                     stdout(pipe(Stream))
                   ]),
    call_cleanup(read_string(Stream, _, Out), close(Stream)).
:- endif.

:- end_tests(xsb_load).
