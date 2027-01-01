/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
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

:- module(test_qlf_map, [test_qlf_map/0]).

has_foreign_lib(Name) :-
    exists_source(library(Name)),
    catch(load_files(library(Name), [if(not_loaded), imports([])]), _, fail).

:- if(has_foreign_lib(process)).

:- use_module(library(plunit)).
:- use_module(library(process)).
:- use_module(library(aggregate)).
:- use_module(library(apply)).
:- use_module(library(filesex)).
:- use_module(library(lists)).

/** <module> Test mapping .qlf files and verifying their checksums

Files are mapped if their size is at least the flag `qlf_map_threshold`.
If mapping is not supported, files are read and the tests must pass too.
Each test uses its own file, compiled by another process, because loading a
file again loads all clauses immediately.
*/

test_qlf_map :-
    run_tests([ qlf_map ]).

:- dynamic
    dir/1,                              % directory holding the files
    gc_thread/1.                        % old flag

rows(4000).                             % makes a block of over 16Kb

%   Stop the gc thread: garbage_collect_clauses/0 does nothing if this
%   thread is collecting clauses.

create :-
    current_prolog_flag(gc_thread, GCThread),
    asserta(gc_thread(GCThread)),
    set_prolog_gc_thread(false),
    tmp_file(qlf_map, Dir),
    asserta(dir(Dir)),
    directory_file_path(Dir, new, New),
    make_directory_path(New),
    findall(Name, module(Name), Names),
    forall(member(Name, Names), create(Name)),
    format(string(Goal),
           "forall(member(F, ~q),\c
                   (qcompile(F, [imports([])]), unload_file(F)))",
           [Names]),
    process_create(prolog(swipl),
                   ['-f', none, '--no-packs', '--no-pce', '-g', Goal,
                    '-t', halt],
                   [cwd(Dir)]).

cleanup :-
    retract(gc_thread(GCThread)),
    set_prolog_gc_thread(GCThread),
    retract(dir(Dir)),
    delete_directory_and_contents(Dir).

module(call_true).
module(call_false).
module(is_mapped_true).
module(is_mapped_false).
module(unload_running).
module(convert_release).
module(replace).
module('new/replace').
module(verify_ok).
module(verify_table).
module(verify_symbol).
module(load_damaged).
module(read_damaged).
module(call_damaged).
module(never).
module(never_symbol).
module(truncated).
module(null_hash).
module(large_true).
module(large_false).

%!  create(+Name)
%
%   Create  a  module  with  a  large table  f/2,  a  predicate  g/1  and
%   predicate with many clauses h/2.

create(null_hash) :-
    !,
    dir(Dir),
    format(atom(Pl), '~w/null_hash.pl', [Dir]),
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(null_hash, []).~n', []),
          forall(( between(1, 200, I), null_hash_row(I, K) ),
                 format(Out, 'f(~q, ~d).~n', [K, I]))
        ),
        close(Out)).
create(Name) :-
    atom_concat(large_, _, Name),
    !,
    dir(Dir),
    large_rows(Rows),
    format(atom(Pl), '~w/~w.pl', [Dir, Name]),
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(~q, []).~n', [Name]),
          forall(between(1, Rows, I),
                 ( large_row(I, K, A, N),
                   format(Out, 'f(~d, ~q, ~d).~n', [K, A, N])
                 ))
        ),
        close(Out)).
create(Name) :-
    dir(Dir),
    rows(Rows),
    format(atom(Pl), '~w/~w.pl', [Dir, Name]),
    file_base_name(Name, Module),
    (   Module == Name
    ->  Offset = 0
    ;   Offset = 10
    ),
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(~q, []).~n', [Module]),
          format(Out, 'g(X) :- f(1, X).~n', []),
          forall(between(1, Rows, I),
                 ( J is I+Offset,
                   format(Out, 'f(~d, text_~d).~n', [I, J])
                 )),
          forall(between(1, 1000, I),
                 format(Out, 'h(~d, X) :- X = ~d.~n', [I, I]))
        ),
        close(Out)).

%!  null_hash_row(+I, -Key)
%
%   Integers with one constant.  The large integer is NULL_HASH, so it has
%   the same hash as `null`.

null_hash_row(I, K) :-
    (   I mod 50 =:= 0
    ->  K = null
    ;   I mod 50 =:= 1
    ->  K = 0x5bd1e995
    ;   K = I
    ).

%!  large_row(+I, -Key, -Atom, -N)
%
%   Rows of a table that is large enough to store  the index on the first
%   argument in the file (FACTS_STORE_INDEX). Most keys have one row, some
%   have two that are far apart and key 0 has many.

large_rows(100100).

large_row(I, K, A, N) :-
    (   I mod 1000 =:= 0
    ->  K = 0
    ;   I > 99000
    ->  K is I-90000
    ;   K = I
    ),
    AN is I mod 5000,
    atom_concat(a, AN, A),
    N is (I*7919) mod 50021.

qlf(Name, Qlf) :-
    dir(Dir),
    format(atom(Qlf), '~w/~w.qlf', [Dir, Name]).

unload(Qlf) :-                          % loaded as the source
    file_name_extension(Base, qlf, Qlf),
    file_name_extension(Base, pl, Pl),
    unload_file(Pl).

load(Qlf) :-
    load_files(Qlf, [imports([])]).

%!  damage(+Name, +Text)
%
%   Change the last character of the last Text in the .qlf file to `#`.

damage(Name, Text) :-
    qlf(Name, File),
    read_bytes(File, Content),
    atom_length(Text, Len),
    (   aggregate_all(max(S), sub_string(Content, S, _, _, Text), Start)
    ->  Skip is Start+Len-1,
        sub_string(Content, 0, Skip, After1, Pre),
        After is After1-1,
        sub_string(Content, _, After, 0, Post),
        string_concat(Pre, "#", Pre1),
        string_concat(Pre1, Post, New),
        write_bytes(File, New)
    ;   true                            % already done
    ).

truncate(Name, Size) :-
    qlf(Name, File),
    read_bytes(File, Content),
    sub_string(Content, 0, Size, _, New),
    write_bytes(File, New).

read_bytes(File, Content) :-
    setup_call_cleanup(
        open(File, read, In, [type(binary)]),
        read_string(In, _, Content),
        close(In)).

write_bytes(File, Content) :-
    setup_call_cleanup(
        open(File, write, Out, [type(binary)]),
        format(Out, '~s', [Content]),
        close(Out)).

with_flags(Flags, Goal) :-
    maplist(old_flag, Flags, Old),
    setup_call_cleanup(
        maplist(set_flag, Flags),
        Goal,
        maplist(set_flag, Old)).

old_flag(Name=_, Name=Value) :-
    current_prolog_flag(Name, Value).

set_flag(Name=Value) :-
    set_prolog_flag(Name, Value).

map(true,  qlf_map_threshold=0).
map(false, qlf_map_threshold=1000000000).

%!  can_map
%
%   True when we can test whether a file is mapped.  Wine shows the Linux
%   /proc, but we do not map files on Windows.

can_map :-
    \+ current_prolog_flag(windows, true),
    exists_file('/proc/self/maps').

is_mapped(Name, IsMapped) :-            % Linux
    atom_concat(Name, '.qlf', File),
    (   mapped(File)
    ->  IsMapped = true
    ;   IsMapped = false
    ).

mapped(File) :-
    setup_call_cleanup(
        open('/proc/self/maps', read, In, [encoding(octet)]),
        read_string(In, _, Maps),
        close(In)),
    sub_string(Maps, _, _, _, File),
    !.

:- begin_tests(qlf_map, [setup(create), cleanup(cleanup)]).

test(call, [ forall(map(Map, Flag)),
             cleanup(unload(Qlf)),
             [X,Y,Count,Z] == [text_1,text_77,Rows,500]
           ]) :-
    rows(Rows),
    atom_concat(call_, Map, M),
    qlf(M, Qlf),
    with_flags([Flag], load(Qlf)),
    M:g(X),
    M:f(77, Y),
    M:h(500, Z),
    aggregate_all(count, M:f(_,_), Count).
test(is_mapped, [ forall(map(Map, Flag)),
                  condition(can_map),
                  [Before,After] == [Map,false]
                ]) :-
    atom_concat(is_mapped_, Map, M),
    qlf(M, Qlf),
    with_flags([Flag], load(Qlf)),
    M:f(1, _),
    is_mapped(M, Before),
    unload(Qlf),
    garbage_collect_clauses,
    is_mapped(M, After).
test(unload_running,                    % must not free it too early
     [ condition(can_map),
       [Count,Running,After] == [Rows,true,false]
     ]) :-
    rows(Rows),
    M = unload_running,
    qlf(M, Qlf),
    with_flags([qlf_map_threshold=0], load(Qlf)),
    State = state(0, x),
    (   M:f(I, T),
        (   I =:= 10
        ->  unload(Qlf),
            garbage_collect_clauses,
            is_mapped(M, Running0),
            nb_setarg(2, State, Running0)
        ;   true
        ),
        atom_concat(text_, I, T),
        arg(1, State, C0),
        C is C0+1,
        nb_setarg(1, State, C),
        fail
    ;   true
    ),
    State = state(Count, Running),
    garbage_collect_clauses,
    is_mapped(M, After).
test(convert_release,                   % converted to clauses
     [ condition(can_map),
       cleanup(unload(Qlf)),
       [X,After] == [text_77,false]
     ]) :-
    M = convert_release,
    qlf(M, Qlf),
    with_flags([qlf_map_threshold=0], load(Qlf)),
    M:f(1, _),
    M:g(_),
    M:h(1, _),
    forall('$clause'(M:f(_,_), _, _, _), true),
    M:f(77, X),
    garbage_collect_clauses,
    is_mapped(M, After).
test(replace, [ cleanup(unload(Qlf)),
                [X,Y,Count,Z] == [text_1,text_2,Rows,text_11]
              ]) :-                     % the old file remains in use
    rows(Rows),
    qlf(replace, Qlf),
    qlf('new/replace', New),
    with_flags([qlf_map_threshold=0], load(Qlf)),
    replace:f(1, X),
    delete_file(Qlf),
    rename_file(New, Qlf),
    replace:f(2, Y),
    aggregate_all(count, replace:f(_,_), Count),
    load(Qlf),
    replace:f(1, Z).
test(verify_ok, [ forall(map(_, Flag)) ]) :-
    qlf(verify_ok, Qlf),
    with_flags([Flag], qlf_verify(Qlf)).
test(verify_table, [ forall(map(_, Flag)),
                     setup(damage(verify_table, text_1234)),
                     error(qlf_format_error(_,_))
                   ]) :-
    qlf(verify_table, Qlf),
    with_flags([Flag], qlf_verify(Qlf)).
test(verify_symbol, [ forall(map(_, Flag)),
                      setup(damage(verify_symbol, verify_symbol)),
                      error(qlf_format_error(_,_))
                    ]) :-
    qlf(verify_symbol, Qlf),
    with_flags([Flag], qlf_verify(Qlf)).
test(load_damaged, [ setup(damage(load_damaged, text_1234)),
                     error(qlf_format_error(_,_))
                   ]) :-
    qlf(load_damaged, Qlf),
    with_flags([qlf_map_threshold=0, qlf_verify=load], load(Qlf)).
test(read_damaged, [ setup(damage(read_damaged, text_1234)),
                     error(qlf_format_error(_,_))
                   ]) :-
    qlf(read_damaged, Qlf),
    with_flags([qlf_map_threshold=1000000000], load(Qlf)).
test(call_damaged,
     [ condition(mmap),
       setup(damage(call_damaged, text_1234)),
       cleanup(unload(Qlf)),
       [X,E] =@= [500,qlf_format_error(_,_)]
     ]) :-
    qlf(call_damaged, Qlf),
    with_flags([qlf_map_threshold=0], load(Qlf)),
    call_damaged:h(500, X),             % is in another block
    catch(call_damaged:f(1, _), error(E0,_), true),
    functor(E0, Name, Arity),
    functor(E, Name, Arity).
test(never,
     [ setup(damage(never, text_1234)),
       cleanup(unload(Qlf)),
       [X,Y] == [text_1,'text_123#']
     ]) :-
    qlf(never, Qlf),
    with_flags([qlf_map_threshold=0, qlf_verify=never], load(Qlf)),
    never:f(1, X),
    never:f(1234, Y).
test(never_symbol, [ setup(damage(never_symbol, never_symbol)),
                     error(qlf_format_error(_,_))
                   ]) :-                % always verified
    qlf(never_symbol, Qlf),
    with_flags([qlf_map_threshold=0, qlf_verify=never], load(Qlf)).
test(truncated, [ setup(truncate(truncated, 20000)),
                  error(qlf_format_error(_,_))
                ]) :-
    qlf(truncated, Qlf),
    with_flags([qlf_map_threshold=0], load(Qlf)).
test(null_hash, [ cleanup(unload(Qlf)),
                  [Nulls,Ints] == [[50,100,150,200],[1,51,101,151]]
                ]) :-
    M = null_hash,
    qlf(M, Qlf),
    with_flags([qlf_map_threshold=0], load(Qlf)),
    findall(I, M:f(null, I), Nulls),
    findall(I, M:f(0x5bd1e995, I), Ints).
test(large, [ forall(map(Map, Flag)),   % index from the file or created
              cleanup(unload(Qlf)),
              Wrong == []
            ]) :-
    atom_concat(large_, Map, M),
    qlf(M, Qlf),
    with_flags([Flag], load(Qlf)),
    large_rows(Rows),
    findall(r(K,A,N),
            ( between(1, Rows, I), large_row(I, K, A, N) ),
            All),
    findall(r(K,A,N), M:f(K,A,N), Scan),
    (   Scan == All
    ->  true
    ;   throw(scan_differs)
    ),
    findall(Call,
            ( large_call(Call),
              findall(Call, member(Call, All), Expected),
              Call = r(K,A,N),
              findall(Call, M:f(K,A,N), Answers),
              Answers \== Expected
            ),
            Wrong).
test(flag, error(domain_error(qlf_verify, always))) :-
    set_prolog_flag(qlf_verify, always).
test(flag, error(domain_error(not_less_than_zero, -1))) :-
    set_prolog_flag(qlf_map_threshold, -1).

:- end_tests(qlf_map).

large_call(r(K,_,_)) :-
    member(K, [0, 1, 77, 9001, 9999, 10050, 99000, 100100, -1]).
large_call(r(_,A,_)) :-
    member(A, [a0, a17, a4999, a5000]).
large_call(r(_,_,N)) :-
    member(N, [7919, 0, 50021]).
large_call(r(K,A,_)) :-
    member(K-A, [0-a0, 0-a1000, 9001-a4001, 9001-a1, 77-a78]).
large_call(r(0,_,N)) :-
    large_row(5000, _, _, N).

mmap :-
    \+ current_prolog_flag(windows, true),
    \+ current_prolog_flag(emscripten, true).

:- else.

test_qlf_map.

:- endif.
