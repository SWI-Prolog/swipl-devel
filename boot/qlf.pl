/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1995-2016, University of Amsterdam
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

:- module('$qlf',
          [ qcompile/1,         % :Files
            qcompile/2,         % :Files, +Options
            materialize_module/1, % +Module
            '$qload_file'/5,    % +Path, +Module, -Ac, -LM, +Options
            '$qload_stream'/5   % +Stream, +Module, -Ac, -LM, +Options
          ]).


                 /*******************************
                 *         COMPILATION          *
                 *******************************/

:- meta_predicate
    qcompile(:),
    qcompile(:, +).

:- thread_local
    qinclude/1.

%!  qcompile(:Files) is det.
%!  qcompile(:Files, +Options) is det.
%
%   Compile Files as consult/1 and generate   a  Quick Load File for
%   each compiled file. Use directory(true) to request a directory
%   for loading predicates on demand. The default is directory(false).

qcompile(M:Files) :-
    qcompile_(Files, M, []).
qcompile(M:Files, Options) :-
    '$option'(directory(Directory), Options, false),
    '$must_be'(boolean, Directory),
    (   '$option'(include(Incl), Options)
    ->  '$must_be'(oneof(atom, include, [user]), Incl),
        setup_call_cleanup(
            asserta(qinclude(Incl), Ref),
            qcompile_(Files, M, Options),
            erase(Ref))
    ;   qcompile_(Files, M, Options)
    ).

qcompile_([], _, _) :- !.
qcompile_([H|T], M, Options) :-
    !,
    qcompile_(H, M, Options),
    qcompile_(T, M, Options).
qcompile_(FileName, Module, Options) :-
    absolute_file_name(FileName, Absolute,
                       [ file_type(source),
                         access(read),
                         file_errors(fail),
                         solutions(all)
                       ]),
    file_name_extension(ABase, PlExt, Absolute),
    \+ user:prolog_file_type(PlExt, qlf),
    !,
    once(user:prolog_file_type(QlfExt, qlf)),
    file_name_extension(ABase, QlfExt, Qlf),
    load_files(Module:Absolute, ['$qlf'(Qlf)|Options]).
qcompile_(FileName, _Module, _Options) :-
    absolute_file_name(FileName, Absolute,
                       [ file_type(prolog),
                         access(read)
                       ]),
    file_name_extension(_ABase, PlExt, Absolute),
    user:prolog_file_type(PlExt, qlf),
    throw(error(permission_error(compile, qlf, Absolute),
                context(qcompile/1, 'No Prolog source file'))).

% An import may call back through initialization, so keep the prefix
% eager (reset). Unknown immediate goals require ordinary loading of
% the entire file. The writer only needs the resulting action.
'$write_directive'(Qualified) :-
    strip_module(Qualified, _, Goal),
    (   nonvar(Goal), directive_action(Goal, Action)
    ->  '$add_directive_wic'(Qualified, Action)
    ;   '$add_directive_wic'(Qualified)
    ).

directive_action(use_module(_), reset).
directive_action(use_module(_,_), reset).
directive_action(set_prolog_flag(_,_), begin).
directive_action(dynamic(_), keep).
directive_action(public(_), keep).
directive_action(discontiguous(_), keep).
directive_action(multifile(_), keep).
directive_action(volatile(_), keep).
directive_action(thread_local(_), keep).
directive_action(meta_predicate(_), keep).
directive_action(module_transparent(_), keep).
directive_action(det(_), keep).
directive_action(style_check(_), keep).
directive_action(op(_,_,_), keep).
directive_action(initialization(_), keep).
directive_action(initialization(Goal, When), keep) :-
    (   When == after_load
    ;   When == now, nonvar(Goal),
        % table/1 installs a wrapper. The tabled predicate stays eager.
        ( Goal = '$wrap_tabled'(_,_) ; Goal = '$moded_wrap_tabled'(_,_,_,_,_) )
    ).

%!  '$qload_file'(+File, +Module, -Action, -LoadedModule, +Options)
%
%   Load predicate for .qlf files.  See init.pl

'$qload_file'(File, Module, Action, LoadedModule, Options) :-
    setup_call_cleanup(
        qopen(File, In, Ref),
        setup_call_cleanup(
            '$save_lex_state'(LexState, Options),
            qload_file(In, File, Module, Action, LoadedModule, Options),
            '$restore_lex_state'(LexState)),
        qclose(In, Ref)).

% Only a file opened here may transfer its stream to the lazy loader.
% In particular, a stream supplied by the caller remains caller-owned.
qload_file(In, File, Module, loaded, LoadedModule, Options) :-
    '$option'(loading(lazy), Options),
    % A load started inside a transaction or snapshot uses the ordinary
    % reader. A first load suspends the transaction, so also refuse lazy
    % loading while that suspended load is in progress.
    \+ current_transaction(_),
    \+ system:'$qlf_suspended_load',
    stream_property(In, reposition(true)),
    '$qlf_directory'(In, Directory),
    !,
    lazy_library,
    once(qlf_lazy:mount(File, In, Directory, Module, LoadedModule)).
qload_file(In, _, Module, Action, LoadedModule, Options) :-
    '$qload_stream'(In, Module, Action, LoadedModule, Options).

lazy_library :-
    current_predicate(qlf_lazy:mount/5),
    !.
lazy_library :-
    load_files(library(qlf_lazy), [if(not_loaded), silent(true), imports([])]).

'$save_page_directory'(Module, BufferBytes, Marks) :-
    lazy_library,
    qlf_lazy:save_directory(Module, BufferBytes, Marks).

%!  materialize_module(+Module) is det.
%
%   Complete a lazy QLF load. No-op for an ordinary loaded module.

materialize_module(Module) :-
    '$must_be'(atom, Module),
    (   current_predicate(qlf_lazy:materialize/1)
    ->  qlf_lazy:materialize(Module)
    ;   true
    ).

%!  qopen(+File, -Stream, -Ref) is det.
%
%   Open  a  .qlf  file  and   push    '$load_input'/2   to   make  sure
%   prolog_load_context(file, File) works correctly.

qopen(File, In, Ref) :-
    open(File, read, In, [type(binary)]),
    set_stream(In, record_position(false)), % makes Sfread() use memcpy()
    asserta(system:'$load_input'(File, In), Ref).

qclose(In, Ref) :-
    erase(Ref),
    (   \+ is_stream(In)               % already promoted by another thread
    ->  true
    ;   current_predicate(qlf_lazy:owns_stream/1),
        qlf_lazy:owns_stream(In)
    ->  true
    ;   close(In)
    ).

'$qload_stream'(In, Module, loaded, LoadedModule, Options) :-
    '$qlf_load'(Module:In, LM),
    check_is_module(LM, In, Options),
    (   atom(LM)
    ->  LoadedModule = LM
    ;   LoadedModule = Module
    ).

check_is_module(LM, In, Options) :-
    \+ atom(LM),
    '$option'(must_be_module(true), Options, false),
    !,
    stream_property(In, file_name(File)),
    throw(error(domain_error(module_file, File), _)).
check_is_module(_, _, _).
