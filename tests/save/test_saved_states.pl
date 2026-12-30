/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2013-2025, University of Amsterdam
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

:- module(test_saved_states,
          [ test_saved_states/0
          ]).

has_foreign_lib(Lib) :-
    absolute_file_name(foreign(Lib), _,
                       [ file_type(executable),
                         file_errors(fail),
                         access(read)
                       ]).

:- if(has_foreign_lib(process)).

:- use_module(library(qsave), []).
:- use_module(library(plunit)).
:- use_module(library(process)).
:- use_module(library(filesex)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(yall)).
:- use_module(library(readutil)).
:- use_module(library(debug)).
:- if(has_foreign_lib(rlimit)).
:- use_module(library(rlimit)).
:- endif.

% keep debug statements
:- set_prolog_flag(optimise_debug, false).

:- debug(save).

/** <module> Test saved states

This module tests the saved state generation capabilities.
*/

test_saved_states :-
    \+ enough_files,
    !,
    format(user_error,
           'Skipped saved state files because the system does\n\c
        not offer us enough open files~n', []).
test_saved_states :-
    run_tests([ saved_state
              ]).

:- dynamic
    test_dir/1.

:- prolog_load_context(directory, Dir),
   retractall(test_dir(_)),
   asserta(test_dir(Dir)).

%!  enough_files
%
%   This test uses quite a  few   file  descriptors, apparently more
%   than some confined build and test  environments offer. Hence, we
%   test for this and try to enlarge the number.

:- if(current_predicate(rlimit/3)).
enough_files :-
    catch(rlimit(nofile, Limit, Limit), E,
          print_message(warning, E)),
    (   subsumes_term(error(domain_error(resource, nofile), _), E)
    ->  debug(save(max_files), 'Unknown max open files', [])
    ;   Limit > 16,
        debug(save(max_files), 'Reported ~D max open files', [Limit])
    ),
    !.
enough_files :-
    MaxOpen = 16,
    catch(rlimit(nofile, _, MaxOpen), E,
          ( print_message(warning, E),
            fail
          )),
    debug(save(max_files), 'Raised max open files to ~d', [MaxOpen]).
:- else.
enough_files :-
    debug(save(max_files), 'No info on max open files; assuming ok', []).
:- endif.

%!  state_output(+Id, -FileName)
%
%   Name of the file we use for temporary output of the state.

state_output(Id, State) :-
    working_directory(Dir, Dir),
    current_prolog_flag(pid, Pid),
    format(atom(File), 'test_state_~w_~w.exe', [Id, Pid]),
    directory_file_path(Dir, File, State).

:- dynamic
    win_path_set/0.

set_windows_path :-
    \+ win_path_set,
    current_prolog_flag(windows, true),
    !,
    current_prolog_flag(executable, WinExeOS),
    prolog_to_os_filename(WinExe, WinExeOS),
    file_directory_name(WinExe, PlWinDir),
    prolog_to_os_filename(PlWinDir, WinDir),
    getenv('PATH', Path0),
    atomic_list_concat([WinDir, Path0], ';', Path),
    setenv('PATH', Path),
    asserta(win_path_set).
set_windows_path.

create_state(File, Output, Args) :-
    test_dir(TestDir),
    append(Args, [ '-o', Output, '-c', File,
                   '-f', none, '--no-packs'
                 ],
           AllArgs),
    debug(save, 'Creating state in ~q using prolog(swipl) ~q', [TestDir, AllArgs]),
    process_create(prolog(swipl), AllArgs,
                   [ cwd(TestDir),
                     stderr(pipe(Err))
                   ]),
    read_stream_to_codes(Err, ErrOutput),
    close(Err),
    debug(save, 'Saved state', []),
    assertion(no_error(ErrOutput)).

:- multifile prolog:prolog_tool/4.
:- dynamic   prolog:prolog_tool/4.

%!  run_state(+State, +Args, -Result:list) is det.
%
%   Run the created saved State. There  are two scenarios. Normally, the
%   State should be an  executable,  so  we   can  directly  run  it. If
%   SWI-Prolog is embedded though, this may not   work.  In that case we
%   must run the equivalent of  ``swipl   -x  State  <args>``. This code
%   assumes    that    if    prolog:prolog_tool/4      succeeds.     See
%   prolog:prolog_tool/4 for details.

run_state(State, Args, Result) :-
    prolog:prolog_tool(swipl, _Prog, Args, _Args1),
    !,
    run_state1(prolog(swipl), ['-x',State|Args], Result).
run_state(Exe, Args, Result) :-
    run_state1(Exe, Args, Result).

run_state1(Exe, Args, Result) :-
    debug(save, 'Running state ~q ~q', [Exe, Args]),
    set_windows_path,
    current_prolog_flag(home, HOME), % needed for MSYS2
    process_create(Exe, Args,
                   [ stdout(pipe(Out)),
                     stderr(pipe(Err)),
                     environment(['SWI_HOME_DIR'=HOME])
                   ]),
    call_cleanup(
        ( read_terms(Out, Result),
          read_stream_to_codes(Err, ErrOutput)
        ),
        ( close(Out),
          close(Err)
        )),
    assertion(no_error(ErrOutput)).

remove_state(State) :-
    debugging(save(keep)),
    !,
    print_message(information, format('Created state in "~w"', [State])).
remove_state(State) :-
    catch(delete_file(State), _, true).

%!  read_terms(+In:stream, -Data:list)
%
%   True when Data are the Prolog  terms  on   In.  We  use a 60 seconds
%   timeout to avoid this test  from   hanging  indefinitely in case the
%   saved state does not terminate.

read_terms(In, List) :-
    (   current_prolog_flag(windows, true)
    ->  true
    ;   set_stream(In, timeout(60))
    ),
    read_term(In, T0, []),
    read_terms(T0, In, List).
read_terms(end_of_file, _, []) :- !.
read_terms(H, In, [H|T]) :-
    read_term(In, H2, []),
    read_terms(H2, In, T).


no_error(Codes0) :-
    remove_patchelf_warning(Codes0, Codes),
    \+ phrase((..., "ERROR:"), Codes),
    \+ phrase((..., "error:"), Codes),
    \+ phrase((..., "Warning:"), Codes).

... --> [] | [_], ... .

%   `patchelf` is optional, but we get a warning if it is missing.

remove_patchelf_warning(Codes0, Codes) :-
    split_string(Codes0, "\n", "", Lines0),
    exclude([Line]>>sub_string(Line, _, _, _, "Could not find `patchelf`"),
            Lines0, Lines),
    atomics_to_string(Lines, "\n", String),
    string_codes(String, Codes).


                 /*******************************
                 *             TESTS            *
                 *******************************/

:- begin_tests(saved_state).

test(true, Result == [true]) :-
    state_output(1, Exe),
    call_cleanup(
        ( create_state('input/plain.pl', Exe, ['-g', echo_true]),
          run_state(Exe, [], Result)
        ),
        remove_state(Exe)).
test(argv, Result == [[aap,noot,mies]]) :-
    state_output(2, Exe),
    call_cleanup(
        ( create_state('input/plain.pl', Exe, ['-g', echo_argv]),
          run_state(Exe, [aap, noot, mies], Result)
        ),
        remove_state(Exe)).
test(true, Result == [true]) :-
    state_output(3, Exe),
    call_cleanup(
        ( create_state('input/data.pl', Exe, ['-g', test]),
          run_state(Exe, [], Result)
        ),
        remove_state(Exe)).
test(runtime_options, Result == [true]) :-
    state_output(4, Exe),
    call_cleanup(
        ( create_state('input/plain.pl', Exe,
                       [ '--sigalert=0', '--no-tty', '--quiet',
                         '-g', echo_true
                       ]),
          run_state(Exe, [], Result)
        ),
        remove_state(Exe)).
test(foreign_copy,
     [ condition(current_prolog_flag(windows, true)),
       true(Result-Files == [true]-['libswipl.dll'])
     ]) :-
    state_output(5, Dir),
    directory_file_path(Dir, 'plain.exe', Exe),
    prolog_to_os_filename(Exe, OsExe),          % `-o` using backslashes
    setup_call_cleanup(
        make_directory(Dir),
        ( create_state('input/plain.pl', OsExe,
                       ['--foreign=copy', '-g', echo_true]),
          run_state(Exe, [], Result),
          directory_files(Dir, All),
          % Must copy the DLLs, but not the running executable
          include([F]>>memberchk(F, ['libswipl.dll', 'swipl.exe']),
                  All, Files)
        ),
        delete_directory_and_contents(Dir)).
test(application,
     [ condition(can_create_application),
       Result == [[aap,'noot mies']]
     ]) :-
    state_output('6 app', Dir),                 % name with a space
    prolog_to_os_filename(Dir, OsDir),
    atom_concat('--directory=', OsDir, DirOption),
    call_cleanup(
        ( create_state('input/plain.pl', 'my app',
                       [DirOption, '-g', echo_argv]),
          application_file('my app', File),
          directory_file_path(Dir, File, Exe),
          run_application(Exe, [aap, 'noot mies'], Result)
        ),
        delete_directory_and_contents(Dir)).
test(system_library, Libs == ['libgmp.so.10']) :- % name may be a path
    findall(Name,
            ( member(Line,
                     [ "\tlinux-vdso.so.1 (0x00007f597ba8f000)",
                       "\tlibgmp.so.10 => /lib64/libgmp.so.10 (0x00007f597b345000)",
                       "\tlibc.so.6 => /lib64/libc.so.6 (0x00007f597b000000)",
                       "\t/lib64/ld-linux-x86-64.so.2 => \c
                        /usr/lib64/ld-linux-x86-64.so.2 (0x00007f597ba91000)"
                     ]),
              qsave:dependency(exe, Line, Lib),
              \+ qsave:system_library(Lib),
              Lib = lib(Name, _)
            ), Libs).
test(application_tool_error,                    % must not ignore failing tools
     [ condition(( can_create_application,
                   dependency_tool(_)
                 )),
       setup(( state_output(7, Dir),
               make_directory(Dir)
             )),
       cleanup(delete_directory_and_contents(Dir)),
       true(Status-Exists == exit(1)-false)
     ]) :-
    dependency_tool(Tool),
    directory_file_path(Dir, Tool, Script),
    setup_call_cleanup(
        open(Script, write, Out),
        format(Out, '#!/bin/sh~necho broken~nexit 1~n', []),
        close(Out)),
    '$mark_executable'(Script),
    directory_file_path(Dir, app, AppDir),
    atom_concat('--directory=', AppDir, DirOption),
    getenv('PATH', Path0),
    atomic_list_concat([Dir, Path0], :, Path),
    test_dir(TestDir),
    process_create(prolog(swipl),
                   [ '-f', none, '--no-packs', '-o', app, DirOption,
                     '-g', echo_argv, '-c', 'input/plain.pl'
                   ],
                   [ cwd(TestDir),
                     environment(['PATH'=Path]),
                     stderr(null),
                     process(Pid)
                   ]),
    process_wait(Pid, Status),
    (   exists_directory(AppDir)
    ->  Exists = true
    ;   Exists = false
    ).

:- end_tests(saved_state).

%   Program that is used to find the dependencies

dependency_tool(Tool) :-
    current_prolog_flag(executable_format, Format),
    application_tools(Format, [Tool|_]).

can_create_application :-
    \+ prolog:prolog_tool(swipl, _, [], _),
    (   current_prolog_flag(windows, true)
    ->  true
    ;   current_prolog_flag(executable_format, Format),
        application_tools(Format, Tools),
        forall(member(Tool, Tools),
               absolute_file_name(path(Tool), _,
                                  [ access(execute),
                                    file_errors(fail)
                                  ]))
    ).

application_tools(elf,   [ldd]).
application_tools(macho, [otool, install_name_tool, codesign]).

application_file(Name, File) :-
    current_prolog_flag(windows, true),
    !,
    file_name_extension(Name, exe, File).
application_file(Name, Name).

%   As run_state/3, but without helping the process to find Prolog.

run_application(Exe, Args, Result) :-
    process_create(Exe, Args, [stdout(pipe(Out))]),
    call_cleanup(read_terms(Out, Result), close(Out)).

:- else.                                % No library(process) found

test_saved_states :-
    format(user_error, 'Skipped saved state tests; requires clib~n', []).

:- endif.
