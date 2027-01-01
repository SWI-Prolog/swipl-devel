/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2023-2024, University of Amsterdam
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

:- module(test_qlf,
          [ test_qlf/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(filesex),
              [directory_file_path/3, delete_directory_and_contents/1]).
:- use_module(library(debug), [assertion/1, debug/3]).
:- use_module(library(apply), [maplist/3, maplist/2]).
:- use_module(library(prolog_code), [pi_head/2]).
:- use_module(library(lists), [append/3, memberchk/2, member/2]).
:- use_module(library(prolog_qlfmake), []).

test_qlf :-
    call_cleanup(
        run_tests([ qlf,
                    qlf_staleness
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
    tmp_directory(test_qlf, Dir),
    asserta(private_dir_store(Dir)).

delete_private_dir :-
    forall(retract(private_dir_store(Dir)),
           delete_directory_and_contents(Dir)).

find_me.
file_path(File, Path) :-
    source_file(find_me, Here),
    file_directory_name(Here, Dir),
    directory_file_path(Dir, File, Path).

:- begin_tests(qlf).

test(module_conflict_output,
     [ setup((tmp_file(qlf_current, A), file_name_extension(A, pl, Pl),
              tmp_file(qlf_other, B), file_name_extension(B, pl, Other),
              file_name_extension(B, qlf, Qlf))),
       cleanup((unload_file(Pl), unload_file(Other), remove_files([Pl,Other,Qlf])))
     ]) :-
    write_source(Other, ":- module(qlf_conflict, [other/0]).\nother.\n"),
    qcompile(Other, [imports([])]),
    unload_file(Other),
    write_source(Pl, ":- module(qlf_conflict, []).\noriginal.\n"),
    load_files(Pl, [imports([])]),
    current_prolog_flag(debug_on_error, Debug),
    setup_call_cleanup(
        ( set_prolog_flag(debug_on_error, false),
          asserta(user:thread_message_hook(qlf(module_conflict(_,qlf_conflict,_)), error, _), R1),
          asserta(user:thread_message_hook(qlf(missing_export(_,qlf_conflict,other/0)), error, _), R2)
        ),
        with_output_to(string(Out),
                       (write(before), load_files(Qlf, [imports([])]), write(after))),
        (erase(R2), erase(R1), set_prolog_flag(debug_on_error, Debug))),
    Out == "beforeafter",
    qlf_conflict:original.

test(unicode,
     [ Found =@= Expected,
       setup(test_files(unicode, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [data(_)],
             Expected, Found),
    debug(qlf(result), '~q~n~q', [Expected, Found]).
% Strings with code points above 0xffff.  These are surrogate pairs if
% wchar_t is 16 bits (Windows).  Use various lengths to get different
% padding and mix with characters that need a single wchar_t.
test(non_bmp_string,
     [ Found == Expected,
       setup((tmp_file(qlf_non_bmp, Base),
              file_name_extension(Base, pl, Pl),
              file_name_extension(Base, qlf, Qlf))),
       cleanup((unload_file(Pl), remove_files([Pl,Qlf])))
     ]) :-
    findall(S, non_bmp_string(S), Strings),
    setup_call_cleanup(
        open(Pl, write, Out, [encoding(utf8)]),
        ( format(Out, ':- module(qlf_non_bmp, []).~n', []),
          forall(member(S, Strings),
                 format(Out, 'h(~q, x).~nb(X) :- X = ~q.~n', [S,S]))
        ),
        close(Out)),
    findall(S-x, member(S, Strings), Heads),
    Expected = Heads/Strings,
    qcompile(Pl, [imports([])]),
    unload_file(Pl),
    load_files(Qlf, [imports([])]),
    findall(H-X, qlf_non_bmp:h(H,X), FoundH),
    findall(B, qlf_non_bmp:b(B), FoundB),
    Found = FoundH/FoundB.
test(h_integer,
     [ Found =@= Expected,
       setup(test_files(integers, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [head(_)],
             Expected, Found),
    debug(qlf(result), '~q~n~q', [Expected, Found]).
test(b_integer,
     [ Found =@= Expected,
       setup(test_files(integers, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [body(_)],
             Expected, Found),
    debug(qlf(result), '~q~n~q', [Expected, Found]).

% A short read must return to the caller, not terminate Prolog. Exercise
% the stream reader directly, independently of the file loader's policy.
test(short_read,
     [ forall(member(Part, [atom, string, terminator])),
       setup((tmp_file(qlf_short, Base),
              file_name_extension(Base, pl, Pl),
              file_name_extension(Base, qlf, Qlf))),
       cleanup((unload_file(Pl), remove_files([Pl,Qlf])))
     ]) :-
    write_source(Pl, ":- module(qlf_short, []).\n\c
                      p(short_read_atom_marker).\n\c
                      q(\"short_read_string_marker\").\n"),
    qcompile(Pl, [imports([])]),
    unload_file(Pl),
    read_file_to_codes(Qlf, Bytes, [type(binary)]),
    (   Part == terminator
    ->  once(append(Prefix, [0'X,_,_,_,_,0,0,0,1], Bytes))
    ;   ( Part == atom -> S = "atom_marker" ; S = "string_marker" ),
        string_codes(S, Match),
        append(Match, _, Tail),
        once(append(Prefix, Tail, Bytes))
    ),
    setup_call_cleanup(open(Qlf, write, Out, [type(binary)]),
                       maplist(put_byte(Out), Prefix), close(Out)),
    setup_call_cleanup(open(Qlf, read, In, [type(binary)]),
                       catch('$qlf_load'(test_qlf:In, _), E, true), close(In)),
    nonvar(E), E = error(qlf_format_error(_,_),_),
    \+ '$source_file_property'(Pl, reloading, true).

test(expr,
     [ Found =@= Expected,
       setup(test_files(integers, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [expr(_)],
             Expected, Found,
             [ optimise(true) ]),
    debug(qlf(result), '~q~n~q', [Expected, Found]).
test(cmp,
     [ Found =@= Expected,
       setup(test_files(integers, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [cmp(_)],
             Expected, Found,
             [ optimise(true) ]),
    assertion((Expected = [List], maplist(==(0), List))),
    debug(qlf(result), '~q~n~q', [Expected, Found]).
test(skipped_module_keeps_definition,
     [ setup((tmp_file(qlf_original, A), file_name_extension(A, pl, Pl),
              tmp_file(qlf_skipped, B), file_name_extension(B, pl, Other),
              file_name_extension(B, qlf, Qlf))),
       cleanup((unload_file(Pl), unload_file(Other), remove_files([Pl,Other,Qlf])))
     ]) :-
    write_source(Other, ":- module(qlf_skip, []).\np(other).\n"),
    qcompile(Other),
    unload_file(Other),
    write_source(Pl, ":- module(qlf_skip, []).\np(original).\n"),
    load_files(Pl, [imports([])]),
    qlf_skip:p(original),
    % The ordinary conflict diagnostic may close a string output stream.
    current_output(Out),
    current_prolog_flag(debug_on_error, Debug),
    setup_call_cleanup(
        ( open_null_stream(Null), set_output(Null),
          set_prolog_flag(debug_on_error, false),
          asserta(user:thread_message_hook(_,error,_), Ref)
        ),
        load_files(Qlf, [imports([])]),
        ( erase(Ref), set_prolog_flag(debug_on_error, Debug),
          set_output(Out), close(Null)
        )),
    findall(X, qlf_skip:p(X), [original]).
test(add_fc,
     [ Found =@= Expected,
       setup(test_files(integers, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [add(_)],
             Expected, Found,
             [ optimise(true) ]),
    debug(qlf(result), '~q~n~q', [Expected, Found]).
test(rat,
     [ Found =@= Expected,
       setup(test_files(integers, Prolog, Qlf)),
       cleanup(catch(delete_file(Qlf), _, true))
     ]) :-
    qlf_trip(Prolog,
             Qlf,
             [rat(_)],
             Expected, Found,
             [ optimise(true) ]),
    debug(qlf(result), '~q~n~q', [Expected, Found]).
test(dynamic_transaction_flags,
     [ setup((tmp_file(qlf_flags, Base),
              file_name_extension(Base, pl, Pl),
              file_name_extension(Base, qlf, Qlf))),
       cleanup((unload_file(Pl), remove_files([Pl,Qlf])))
     ]) :-
    write_source(Pl, ":- module(qlf_flags, []).\n\c
                      :- dynamic local/1, shared/1.\n\c
                      :- '$notransact'(shared/1).\n\c
                      local(1).\nshared(1).\n"),
    qcompile(Pl),
    unload_file(Pl),
    load_files(Qlf, [imports([])]),
    snapshot((assertz(qlf_flags:local(2)), assertz(qlf_flags:shared(2)))),
    retract(qlf_flags:shared(2)),
    \+ qlf_flags:local(2).
test(many_vars,
     [ Len == 70000,
       setup(many_vars_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    qcompile(Pl),
    unload_file(Pl),
    load_files(Qlf, []),
    test_qlf_many_vars:many_vars(L),
    length(L, Len).

% An aux clause compiled while expanding M:Goal is defined in M
test(expansion_aux,
     [ X == 42,
       setup(expansion_aux_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    qcompile(Pl),
    unload_file(Pl),
    load_files(Qlf, []),
    test_qlf_expansion_aux:t(X).

test(snapshot_reconsult,
     [ setup(qcompile_after_call_file(Pl, Qlf)),
       cleanup((unload_file(Pl), remove_files([Pl, Qlf])))
     ]) :-
    qcompile(Pl),
    unload_file(Pl),
    load_files(Qlf, [imports([])]),
    snapshot(( load_files(Qlf, [if(true), imports([])]),
               findall(X, test_qlf_keep:p(X), Inside),
               retractall(test_qlf_keep:p(_)) )),
    garbage_collect_clauses,
    findall(X, test_qlf_keep:p(X), After),
    Inside == [a,foo,bar(1),baz],
    After == Inside.

% qcompile/1 reconsults the source.  After the predicate has been
% called, fusion rewrites clause opcodes; unchanged facts must still
% be kept rather than replaced (same clause references) or duplicated.
test(qcompile_after_call,
     [ Refs == Refs0,
       setup(qcompile_after_call_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    consult(Pl),
    forall(test_qlf_keep:p(_), true),
    findall(Ref, clause(test_qlf_keep:p(_), true, Ref), Refs0),
    qcompile(Pl),
    findall(Ref, clause(test_qlf_keep:p(_), true, Ref), Refs).
test(qcompile_after_assert,
     [ N == 4,
       setup(qcompile_after_call_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    consult(Pl),
    findall(P, test_qlf_keep:p(P), Ps),
    retractall(test_qlf_keep:p(_)),
    forall(member(P, Ps), assertz(test_qlf_keep:p(P))),
    qcompile(Pl),
    aggregate_all(count, test_qlf_keep:p(_), N).

test(program_size,
     [ setup((tmp_file(qlf_size, Base),
              file_name_extension(Base, pl, Pl),
              file_name_extension(Base, qlf, Qlf))),
       cleanup((unload_file(Pl), remove_files([Pl,Qlf])))
     ]) :-
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(qlf_size, []).~n', []),
          forall(between(1,128,I), format(Out,'p(~d).~n',[I]))
        ), close(Out)),
    qcompile(Pl),
    module_property(qlf_size, program_size(Compiled)),
    load_files(Pl, [if(true), imports([])]),
    module_property(qlf_size, program_size(Compiled)),
    unload_file(Pl),
    module_property(qlf_size, program_size(Empty)),
    Compiled > Empty,
    load_files(Qlf, [imports([])]),
    module_property(qlf_size, program_size(Compiled)),
    load_files(Qlf, [if(true), imports([])]),
    module_property(qlf_size, program_size(Compiled)),
    unload_file(Pl),
    module_property(qlf_size, program_size(Empty)).

non_bmp_string(S) :-
    between(1, 5, Len),
    length(Codes, Len),
    maplist(=(0x2A88C), Codes),
    member(Extra, [[], [0'a], [0x4e00, 0'a]]),
    append(Codes, Extra, AllCodes),
    string_codes(S, AllCodes).

:- end_tests(qlf).

%!  qcompile_after_call_file(-PlFile, -QlfFile) is det.
%
%   Dynamic facts whose VM code is fused on the first call.

qcompile_after_call_file(Pl, Qlf) :-
    private_dir(Tmp),
    directory_file_path(Tmp, 'test_qlf_keep.pl', Pl),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, Qlf),
    write_source(Pl,
                 ':- module(test_qlf_keep, []).\n:- dynamic p/1.\np(a).\np(foo).\np(bar(1)).\np(baz).\n').

%!  expansion_aux_file(-PlFile, -QlfFile) is det.
%
%   A source where goal expansion in another module compiles an
%   auxiliary clause.

expansion_aux_file(Pl, Qlf) :-
    private_dir(Tmp),
    directory_file_path(Tmp, 'test_qlf_expansion_aux.pl', Pl),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, Qlf),
    remove_files([Qlf]),
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(test_qlf_expansion_aux, [t/1]).~n', []),
          portray_clause(Out,
                         ( test_qlf_aux_other:goal_expansion(aux_goal(X),
                                                             aux(X)) :-
                             compile_aux_clauses([aux(42)])
                         )),
          portray_clause(Out, (t(X) :- test_qlf_aux_other:aux_goal(X)))
        ),
        close(Out)).

%!  many_vars_file(-PlFile, -QlfFile) is det.
%
%   A source with a clause that has more than 65535 variables.

many_vars_file(Pl, Qlf) :-
    private_dir(Tmp),
    directory_file_path(Tmp, 'test_qlf_many_vars.pl', Pl),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, Qlf),
    remove_files([Qlf]),
    length(Vars, 70000),
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(test_qlf_many_vars, [many_vars/1]).~n', []),
          portray_clause(Out, (many_vars(L) :- vars(Vars), L = Vars)),
          portray_clause(Out, vars(_))
        ),
        close(Out)).


                /*******************************
                *      IS IT OUT OF DATE?      *
                *******************************/

/* A .qlf file records a hash of the content of every source that went
   into it.  Modification times alone cannot say whether a source
   changed: a tree that arrives by checkout, copy, unpack or install
   carries times of its own, in either direction and at the resolution
   of the file system it landed on.  The time says cheaply that a file
   *may* have changed; the hash settles it.
*/

:- begin_tests(qlf_staleness).

test(the_hash_recorded_for_a_source_is_the_hash_of_the_file,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    '$qlf_sources'(Qlf, Sources),
    memberchk(source(Pl, Hash), Sources),
    Hash =\= 0,
    '$file_hash'(Pl, Hash).

%       Reinstalling a tree, or checking it out again, gives every source
%       a time of its own.  Nothing changed, so nothing is recompiled.

test(a_source_that_is_newer_but_unchanged_is_not_out_of_date,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    touch(Pl, Qlf, 10),
    \+ '$qlf_out_of_date'(Pl, Qlf, _).

test(and_one_whose_content_changed_is,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf])),
       true(Why == old)
     ]) :-
    write_source(Pl, "answer(43).\n"),
    touch(Pl, Qlf, 10),
    '$qlf_out_of_date'(Pl, Qlf, Why).

%       prolog_qlfmake allowed a second of slack, to keep a tree that was
%       copied file by file from recompiling itself.  An edit made in the
%       second the .qlf file was written went unnoticed with it.

test(a_change_within_a_second_of_the_qlf_needs_a_rebuild,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    write_source(Pl, "answer(43).\n"),
    touch(Pl, Qlf, 1),
    prolog_qlfmake:qlf_needs_rebuild(Pl).

%       The time of a file edited in the second its .qlf file was written
%       is the time of that .qlf file, at the one second many file systems
%       record.  Which is why the build asks the content and not the time.

test(and_so_does_a_change_made_in_the_same_second,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    write_source(Pl, "answer(43).\n"),
    touch(Pl, Qlf, 0),
    prolog_qlfmake:qlf_needs_rebuild(Pl).

test(and_a_touch_within_it_does_not,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf]))
     ]) :-
    touch(Pl, Qlf, 1),
    \+ prolog_qlfmake:qlf_needs_rebuild(Pl).

%       A library that copies code into the file it is compiling -- XPCE
%       puts the methods of a class template in every class that uses one
%       -- says so through prolog:qlf_dependency/2, and the .qlf file is
%       then rebuilt when that other file changes.

test(a_dependency_the_hook_declares_is_recorded,
     [ setup(compiled_with_dependency(Pl, Qlf, Dep)),
       cleanup(remove_files([Pl, Qlf, Dep]))
     ]) :-
    '$qlf_sources'(Qlf, Sources),
    memberchk(dependency(Dep, Hash), Sources),
    Hash =\= 0,
    '$file_hash'(Dep, Hash).

% Move the last dependency record past the signed 32-bit boundary.
% Use a sparse hole after the end of the part, not a 2 GiB program.
test(unsigned_source_mark,
     [ condition((current_prolog_flag(unix,true), current_prolog_flag(address_bits,64))),
       setup(compiled_with_dependency(Pl, Qlf, Dep)),
       cleanup(remove_files([Pl, Qlf, Dep]))
     ]) :-
    '$qlf_sources'(Qlf, Original),
    read_file_to_codes(Qlf, Bytes, [type(binary)]),
    once(append(Body, [M1,M2,M3,M4,A,B,C,D,0,0,0,2], Bytes)),
    Offset is (A<<24)+(B<<16)+(C<<8)+D,
    length(Prefix, Offset),
    append(Prefix, [0'D|Record], Body),
    setup_call_cleanup(
        open(Qlf, write, Out, [type(binary)]),
        ( maplist(put_byte(Out), Prefix),
          seek(Out, 0x80000000, bof, 0x80000000),
          maplist(put_byte(Out), [0'D|Record]),
          maplist(put_byte(Out), [M1,M2,M3,M4,128,0,0,0,0,0,0,2])
        ),
        close(Out)),
    '$qlf_sources'(Qlf, Original).

test(and_a_change_to_it_needs_a_rebuild,
     [ setup(compiled_with_dependency(Pl, Qlf, Dep)),
       cleanup(remove_files([Pl, Qlf, Dep]))
     ]) :-
    \+ prolog_qlfmake:qlf_needs_rebuild(Pl),
    write_source(Dep, "% a change to what was copied\n"),
    touch(Dep, Qlf, 1),
    prolog_qlfmake:qlf_needs_rebuild(Pl).

%       Loading asks the same as the build.  A .qlf file holds more than
%       its own source: the files it consults (as library(pce) and
%       library(emacs/emacs) do), the files it includes and the files a
%       dependency was copied from.  A change to any of them makes the
%       .qlf file out of date.

test(loading_finds_a_changed_dependency,
     [ setup(compiled_with_dependency(Pl, Qlf, Dep)),
       cleanup(remove_files([Pl, Qlf, Dep])),
       true(Why == old)
     ]) :-
    \+ '$qlf_out_of_date'(Pl, Qlf, _),
    write_source(Dep, "% a change to what was copied\n"),
    touch(Dep, Qlf, 1),
    '$qlf_out_of_date'(Pl, Qlf, Why).

test(loading_finds_a_changed_consulted_file,
     [ setup(compiled_with_part(consult, Pl, Qlf, Part)),
       cleanup(remove_files([Pl, Qlf, Part])),
       true(Why == old)
     ]) :-
    \+ '$qlf_out_of_date'(Pl, Qlf, _),
    write_source(Part, "part(2).\n"),
    touch(Part, Qlf, 1),
    '$qlf_out_of_date'(Pl, Qlf, Why).

test(loading_finds_a_changed_included_file,
     [ setup(compiled_with_part(include, Pl, Qlf, Part)),
       cleanup(remove_files([Pl, Qlf, Part])),
       true(Why == old)
     ]) :-
    \+ '$qlf_out_of_date'(Pl, Qlf, _),
    write_source(Part, "part(2).\n"),
    touch(Part, Qlf, 1),
    '$qlf_out_of_date'(Pl, Qlf, Why).

test(but_not_one_that_was_only_touched,
     [ setup(compiled_with_part(consult, Pl, Qlf, Part)),
       cleanup(remove_files([Pl, Qlf, Part]))
     ]) :-
    touch(Part, Qlf, 10),
    \+ '$qlf_out_of_date'(Pl, Qlf, _).

%       A .qlf file written by another VM cannot be loaded.  If its
%       source changed as well, it is still reported as incompatible,
%       as that is the more serious problem.

test(a_qlf_file_of_another_vm_is_incompatible,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf])),
       Why = error(qlf_format_error(_, _), _)
     ]) :-
    change_vm_signature(Qlf),
    '$qlf_out_of_date'(Pl, Qlf, Why).

test(also_if_its_source_changed,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf])),
       Why = error(qlf_format_error(_, _), _)
     ]) :-
    change_vm_signature(Qlf),
    write_source(Pl, "answer(43).\n"),
    touch(Pl, Qlf, 10),
    '$qlf_out_of_date'(Pl, Qlf, Why).

test(a_file_that_is_no_qlf_file_is_out_of_date,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf])),
       Why = error(qlf_format_error(_, _), _)
     ]) :-
    write_source(Qlf, "not a qlf file\n"),
    '$qlf_out_of_date'(Pl, Qlf, Why).

test(load_list_incompatible,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl,Qlf])),
       error(qlf_format_error(_,_))
     ]) :-
    change_vm_signature(Qlf),
    load_files([Qlf], [imports([])]).

test(stream_error_restores_flags,
     [ setup((compiled_file(Pl, Qlf), current_prolog_flag(optimise, Old))),
       cleanup((set_prolog_flag(optimise, Old), unload_file(Pl), remove_files([Pl,Qlf])))
     ]) :-
    change_vm_signature(Qlf),
    ( Old == true -> New = false ; New = true ),
    setup_call_cleanup(
        open(Qlf, read, In, [type(binary)]),
        catch(load_files(test_qlf:Pl, [stream(In),format(qlf),optimise(New)]), E, true),
        close(In)),
    nonvar(E), E = error(qlf_format_error(_,_),_),
    current_prolog_flag(optimise, Old).

test(rejected_qlf_can_be_retried,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup((unload_file(Pl), remove_files([Pl,Qlf])))
     ]) :-
    catch(load_files(test_qlf:Qlf, [must_be_module(true)]), E, true),
    nonvar(E), E = error(domain_error(module_file,_),_),
    \+ current_stream(Qlf, read, _),
    \+ current_predicate(test_qlf:answer/1),
    load_files(test_qlf:Qlf, [if(not_loaded)]),
    findall(X, test_qlf:answer(X), [42]).

%       An out-of-date .qlf file is recompiled when loaded, but not in
%       system mode: the .qlf file would record the predicates as system
%       predicates, also for later loads in user mode.  This happened
%       when the boot compilation loaded libraries.

test(an_outdated_qlf_is_recompiled_in_user_mode,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf])),
       Mode == qcompile
     ]) :-
    write_source(Pl, "answer(43).\n"),
    touch(Pl, Qlf, 10),
    file_name_extension(Spec, pl, Pl),
    '$qlf_file'(Spec, Pl, _, Mode, []).
test(but_loaded_from_source_in_system_mode,
     [ setup(compiled_file(Pl, Qlf)),
       cleanup(remove_files([Pl, Qlf])),
       Mode-Load == compile-Pl
     ]) :-
    write_source(Pl, "answer(43).\n"),
    touch(Pl, Qlf, 10),
    file_name_extension(Spec, pl, Pl),
    current_prolog_flag(access_level, Old),
    setup_call_cleanup(
        set_prolog_flag(access_level, system),
        '$qlf_file'(Spec, Pl, Load, Mode, []),
        set_prolog_flag(access_level, Old)).

:- end_tests(qlf_staleness).

%!  compiled_file(-PlFile, -QlfFile) is det.
%
%   A source of our own in the temporary directory and the .qlf file
%   compiled from it, so that the times of both are ours to set.

compiled_file(Pl, Qlf) :-
    private_dir(Tmp),
    directory_file_path(Tmp, 'test_qlf_staleness.pl', Pl),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, Qlf),
    write_source(Pl, "answer(42).\n"),
    remove_files([Qlf]),
    qcompile(Pl),
    unload_file(Pl).

%!  compiled_with_dependency(-PlFile, -QlfFile, -Dependency) is det.
%
%   As compiled_file/2, with a file the hook below says PlFile takes a
%   copy of something from.

:- dynamic
    hook_dependency/2.

:- multifile
    prolog:qlf_dependency/2.

prolog:qlf_dependency(File, Dependency) :-
    hook_dependency(File, Dependency).

compiled_with_dependency(Pl, Qlf, Dep) :-
    private_dir(Tmp),
    directory_file_path(Tmp, 'test_qlf_dependency.pl', Dep),
    write_source(Dep, "% what the compiled file copied\n"),
    retractall(hook_dependency(_, _)),
    setup_call_cleanup(
        assertz(hook_dependency(Pl, Dep)),
        compiled_file(Pl, Qlf),
        retractall(hook_dependency(_, _))).

%!  compiled_with_part(+How, -PlFile, -QlfFile, -Part) is det.
%
%   As compiled_file/2, where PlFile loads Part using How, which is one
%   of `consult` or `include`.  Either way Part is compiled into QlfFile.

compiled_with_part(How, Pl, Qlf, Part) :-
    private_dir(Tmp),
    directory_file_path(Tmp, 'test_qlf_part.pl', Part),
    directory_file_path(Tmp, 'test_qlf_whole.pl', Pl),
    file_name_extension(Base, pl, Pl),
    file_name_extension(Base, qlf, Qlf),
    write_source(Part, "part(1).\n"),
    format(string(Text), ":- ~w(test_qlf_part).\n", [How]),
    write_source(Pl, Text),
    remove_files([Qlf]),
    qcompile(Pl),
    unload_file(Part),
    unload_file(Pl).

%!  change_vm_signature(+QlfFile) is det.
%
%   Make QlfFile look as if it was written by another VM.  The header is
%   a 0-terminated magic string, followed by the version and the VM
%   signature as variable length integers whose last byte has bit 7
%   set.  Flipping bit 0 of that byte of the signature changes it,
%   leaving its length and thus the rest of the file intact.

change_vm_signature(Qlf) :-
    read_file_to_codes(Qlf, Bytes0, [type(binary)]),
    append(Magic, [0|Rest0], Bytes0),
    \+ memberchk(0, Magic),
    !,
    varint(Rest0, Version, Rest1),
    varint(Rest1, Sig0, Rest),
    once(append(SigPrefix, [Last0], Sig0)),
    Last is Last0 xor 0x01,
    append(SigPrefix, [Last], Sig),
    append([Magic, [0|Version], Sig, Rest], Bytes),
    setup_call_cleanup(
        open(Qlf, write, Out, [type(binary)]),
        maplist(put_byte(Out), Bytes),
        close(Out)).

varint([H|T], [H], T) :-
    H /\ 0x80 =\= 0,
    !.
varint([H|T0], [H|V], T) :-
    varint(T0, V, T).

write_source(File, Text) :-
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, '~s', [Text]),
        close(Out)).

%!  touch(+File, +Reference, +Delay) is det.
%
%   Give File a modification time Delay seconds after that of Reference,
%   so that a test does not have to wait for the clock.

touch(File, Reference, Delay) :-
    time_file(Reference, Time),
    New is Time+Delay,
    set_time_file(File, _, [modified(New)]).

remove_files(Files) :-
    forall(member(File, Files),
           catch(delete_file(File), _, true)).

test_files(Spec, Prolog, Qlf) :-
    atomic_list_concat([input,Spec], /, RelFile),
    file_path(RelFile, Prolog),
    file_base_name(Prolog, Base),
    file_name_extension(Base, qlf, QlfFile),
    private_dir(Tmp),
    directory_file_path(Tmp, QlfFile, Qlf).

%!  qlf_trip(+Prolog, +Qlf, :Goals, -Expected, -Found) is det.
%!  qlf_trip(+Prolog, +Qlf, :Goals, -Expected, -Found, +Options) is det.
%
%   Load and qcompile the file  Input   from  the directory `input`, run
%   call(Goal, Expected) to get the expected data, unload the file, load
%   the generated `.qlf` file and call call(Goal, Found.
%
%   Note that ['$qlf'(Qlf)] is an undocumented way   to save the file in
%   an explicit location.

qlf_trip(Prolog, Qlf, Goals, Expected, Found) :-
    qlf_trip(Prolog, Qlf, Goals, Expected, Found, []).

qlf_trip(Prolog, Qlf, Goals, Expected, Found, Options) :-
    catch(delete_file(Qlf), _, true),
    load_files(Prolog, ['$qlf'(Qlf)|Options]),
    run(Goals, Expected),
    unload_file(Prolog),
    assert_unloaded(Goals),
    consult(Qlf),
    run(Goals, Found).

run(Goals, Result) :-
    maplist(run1, Goals, Result).

run1(Goal, Result) :-
    term_variables(Goal, Vars),
    (   Vars = [Templ]
    ->  true
    ;   Templ =.. [v|Vars]
    ),
    findall(Templ, Goal, Result).

assert_unloaded(Goals) :-
    maplist(assert_unloaded1, Goals).

assert_unloaded1(Head) :-
    pi_head(PI, Head),
    assertion(\+ current_predicate(PI)).
