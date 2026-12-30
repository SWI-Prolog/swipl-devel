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


:- module(test_load_context,
          [ test_load_context/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(filesex),
              [directory_file_path/3, delete_directory_and_contents/1]).
:- use_module(library(lists), [member/2]).

/** <module> Loading a file records the module it was loaded from

source_file_property(File, load_context(Module, Location, Options)) is
what make/0 uses to reload a file the way it was loaded, and what
prolog:qlf_dependency/2 of library(pce_expansion) walks to find the .qlf
file a class template was copied into.  Recording it was left to the
loader of the multi-threaded system, so a single threaded system had no
load context for any file at all.

Run with:

    swipl -g test_load_context -t halt tests/compile/test_load_context.pl
*/

test_load_context :-
    call_cleanup(
        run_tests([ load_context,
                    non_module
                  ]),
        delete_private_dir).

%!  private_dir(-Dir) is det.
%
%   Directory for our files.  This must be private to this process as
%   tests of different builds may run concurrently.

:- dynamic
    private_dir_store/1.

private_dir(Dir) :-
    private_dir_store(Dir),
    !.
private_dir(Dir) :-
    tmp_directory(test_load_context, Dir),
    asserta(private_dir_store(Dir)).

delete_private_dir :-
    forall(retract(private_dir_store(Dir)),
           delete_directory_and_contents(Dir)).

:- begin_tests(load_context).

test(a_consulted_file_is_loaded_from_the_module_that_consults_it,
     [ setup(write_files(Parent, Part)),
       cleanup(remove_files([Parent, Part]))
     ]) :-
    ensure_loaded(user:Parent),
    once(source_file_property(Part, load_context(Module, Location, _Options))),
    unload_file(Parent),
    unload_file(Part),
    assertion(Module == test_load_context_parent),
    assertion(Location = Parent:_).

:- end_tests(load_context).

%   Loading a file into a second module is refused if the file is not a
%   module file.  A file only becomes a module file when its module
%   header is processed, so the message must tell a real non-module
%   file from a circular load and from a header added later.

:- begin_tests(non_module).

test(non_module,
     [ Reason == non_module,
       setup(write_file_named('tlc_non_module.pl', "tlc_nm.\n", File)),
       cleanup(remove_files([File]))
     ]) :-
    load_files(tlc_a:File, [silent(true)]),
    refused_reason(load_files(tlc_b:File, [silent(true)]), Reason),
    unload_file(File).

test(header_added,
     [ Reason == module,
       setup(write_file_named('tlc_header.pl', "tlc_h.\n", File)),
       cleanup(remove_files([File]))
     ]) :-
    load_files(tlc_a:File, [silent(true)]),
    write_file(File, ":- module(tlc_header, []).\ntlc_h.\n"),
    refused_reason(load_files(tlc_b:File, [if(not_loaded), silent(true)]),
                   Reason),
    unload_file(File).

test(circular,
     [ Reason == loading,
       setup(write_file_named('tlc_circular.pl',
                              ":- module(tlc_circular, []).\n", File)),
       cleanup(( end_circular,
                 remove_files([File])
               ))
     ]) :-
    start_circular(File),
    file_name_extension(Spec, pl, File),  % not the absolute file name
    load_files(tlc_a:Spec, [silent(true)]),
    circular_reason(Reason),
    unload_file(File).

:- end_tests(non_module).

%   Load the file again, into another module, before its module header
%   is processed.

:- dynamic circular_file/1, circular_reason/1.

start_circular(File) :-
    assertz(circular_file(File)).

end_circular :-
    retractall(circular_file(_)),
    retractall(circular_reason(_)).

:- multifile user:term_expansion/2.
user:term_expansion(begin_of_file, _) :-
    prolog_load_context(source, File),
    retract(circular_file(File)),
    file_name_extension(Spec, pl, File),
    refused_reason(load_files(tlc_b:Spec, [if(not_loaded), silent(true)]),
                   Reason),
    assertz(circular_reason(Reason)),
    fail.

%!  refused_reason(:Load, -Reason) is det.
%
%   Run Load, which must raise the permission error, and tell from its
%   message which case was detected.

refused_reason(Load, Reason) :-
    catch(Load, error(permission_error(load, source, _),
                      context(_, Msg)), true),
    (   var(Msg)
    ->  Reason = loaded
    ;   sub_atom(Msg, _, _, _, 'circular load')
    ->  Reason = loading
    ;   sub_atom(Msg, _, _, _, 'starts with a module header')
    ->  Reason = module
    ;   sub_atom(Msg, 0, _, _, 'Non-module file')
    ->  Reason = non_module
    ;   Reason = unknown(Msg)
    ).

write_file_named(Base, Text, Path) :-
    tmp_file_name(Base, Path),
    write_file(Path, Text).

%!  write_files(-Parent, -Part) is det.
%
%   A module file that consults a file which is not one.  Both are in the
%   temporary directory: the test loads them.

write_files(Parent, Part) :-
    tmp_file_name('test_load_context_parent.pl', Parent),
    tmp_file_name('test_load_context_part.pl', Part),
    write_file(Part, "part_of_the_context(true).\n"),
    format(string(ParentText),
           ":- module(test_load_context_parent, []).~n\c
            :- consult('~w').~n", [Part]),
    write_file(Parent, ParentText).

tmp_file_name(Base, Path) :-
    private_dir(Tmp),
    directory_file_path(Tmp, Base, Path).

write_file(File, Text) :-
    setup_call_cleanup(
        open(File, write, Out),
        write(Out, Text),
        close(Out)).

remove_files(Files) :-
    forall(member(File, Files),
           catch(delete_file(File), _, true)).
