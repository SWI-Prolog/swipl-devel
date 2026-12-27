/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2019-2020, VU University Amsterdam
                              CWI, Amsterdam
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

:- module(xsb_source, []).
:- use_module(library(debug),  [debug/3]).
:- autoload(library(error),  [instantiation_error/1]).

/** <module> Support XSB source .P files

This module is a lightweight module that  allows loading .P files as XSB
source  files.  This   module   is   intended    to   be   loaded   from
``<config>/init.pl``, providing transparent usage  of   XSB  files  with
neglectable impact impact if no XSB sources are used.

XSB files are loaded in  a  single   pass.  The  only  thing we must know
before loading the first term is whether the file is a module and, if so,
what it exports: an XSB  file  is  a  module   if  it  has  an  export/1
directive, which may appear anywhere in the  file. See xsb_exports/2. All
other directives are handled where they   appear by the term expansion of
library(dialect/xsb).
*/

% xsb_max_file_size is used for buffering  the   source  in  memory when
% reading a source file through the gpp preprocessor.

:- create_prolog_flag(xsb_max_file_size, 100 000 000,
                      [ keep(true)
                      ]).

:- multifile
    user:prolog_file_type/2,
    user:term_expansion/2.

user:prolog_file_type('P', prolog).

user:term_expansion(begin_of_file, Out) :-
    prolog_load_context(file, File),
    file_name_extension(Path, 'P', File),
    include_options(File, Include),
    compiler_options(COptions),
    '$append'(Include, COptions, Extra),
    Header = [ (:- expects_dialect(xsb)),
               (:- use_module(library(tables)))
             | Extra
             ],
    xsb_exports(File, Public),
    debug(xsb(header), '~p: exports: ~p', [File, Public]),
    (   Public == []
    ->  Out = Header
    ;   file_base_name(Path, Module),
        Out = [ (:- module(Module, Public))
              | Header
              ]
    ).

include_options(File, Option) :-
    (   xsb_header_file(File, FileH)
    ->  Option = [(:- include(FileH))]
    ;   Option = []
    ).

:- multifile xsb:xsb_compiler_option/1.
:- dynamic   xsb:xsb_compiler_option/1.

compiler_options(Directives) :-
    findall(D, mapped_xsb_option(D), Directives).

mapped_xsb_option((:- D)) :-
    xsb:xsb_compiler_option(O),
    map_compiler_option(O, D).

map_compiler_option(singleton_warnings_off, style_check(-singleton)).
map_compiler_option(optimize,               set_prolog_flag(optimise, true)).

xsb_header_file(File, FileH) :-
    file_name_extension(Base, _, File),
    file_name_extension(Base, 'H', FileH),
    exists_file(FileH).

%!  xsb_exports(+File, -Exports:list) is det.
%
%   Exports is a list of  all  predicate   indicators  that  appear in an
%   export/1 directive in File or its header.   File  is being loaded and
%   its input is left at the current position.
%
%   We need all exports before we start loading   because (1) if there is
%   one, all clauses must be added to  the module, including those before
%   the first export/1 directive and (2)  files   that  are loaded from
%   File may import from File.

xsb_exports(File, Exports) :-
    (   xsb_header_file(File, FileH)
    ->  setup_call_cleanup(
            open(FileH, read, In),
            read_string(In, _, HeaderText),
            close(In)),
        text_exports(HeaderText, Exports, Exports1)
    ;   Exports = Exports1
    ),
    prolog_load_context(stream, Stream),
    peek_source(Stream, Text),
    text_exports(Text, Exports1, []).

%!  peek_source(+Stream, -Text:string) is det.
%
%   Text is the remaining content of Stream.  Does not consume input.

peek_source(In, Text) :-
    stream_property(In, reposition(true)),
    !,
    setup_call_cleanup(
        stream_property(In, position(Pos)),
        read_string(In, _, Text),
        set_stream_position(In, Pos)).
peek_source(In, Text) :-
    current_prolog_flag(xsb_max_file_size, MaxSize),
    peek_string(In, MaxSize, Text).

%!  text_exports(+Text:string, -Exports:list, ?Tail) is det.
%
%   Exports is a difference list holding  the   exports  from  Text. Most
%   files either have no exports or  have   them  at the start. Therefore,
%   we do not read Text if it does not contain `:- export` and stop reading
%   after the last one.  Merely looking for "export" is not enough: it may
%   appear in the data of large files, causing us to read these twice.
%
%   @bug: Does not find `:- export` with a comment between `:-` and `export`
%   if this is the last export/1 directive.
%   @bug: Does not track :- op/3 declarations to update the syntax.

text_exports(Text, Exports, Tail) :-
    findall(Start, export_position(Text, Start), Starts),
    (   '$last'(Starts, Last)
    ->  setup_call_cleanup(
            '$push_input_context'(xsb_exports),
            read_exports(Text, Last, Specs),
            '$pop_input_context'),
        phrase(exports(Specs), Exports, Tail)
    ;   Exports = Tail
    ).

%!  export_position(+Text, -Start) is nondet.
%
%   True when "export" appears at Start in  Text and follows `:-` and
%   optional white space.

export_position(Text, Start) :-
    sub_string(Text, Start, _, _, "export"),
    follows_neck(Text, Start).

follows_neck(Text, End) :-
    Last is End-1,
    Last > 0,
    sub_string(Text, Last, 1, _, Char),
    (   char_type(Char, space)
    ->  follows_neck(Text, Last)
    ;   Start is Last-1,
        sub_string(Text, Start, 2, _, ":-")
    ).

read_exports(Text, Last, Specs) :-
    setup_call_cleanup(
        open_string(Text, In),
        findall(Spec, export_directive(In, Last, Spec), Specs),
        close(In)).

export_directive(In, Last, Spec) :-
    repeat,
        (   character_count(In, Here),
            Here > Last
        ->  !, fail
        ;   read_term(In, Term,
                      [ syntax_errors(quiet),
                        module(xsb_source)
                      ]),
            (   Term == end_of_file         % explicit end_of_file.
            ->  !, fail
            ;   subsumes_term((:- export(_)), Term),
                Term = (:- export(Spec))
            )
        ).

exports([]) -->
    [].
exports([H|T]) -->
    export_decl(H),
    exports(T).

export_decl(Var) -->
    { var(Var),
      !,
      instantiation_error(Var)
    }.
export_decl((A,B)) -->
    !,
    export_decl(A),
    export_decl(B).
export_decl(PI) -->
    [PI].

% define the typical XSB operators to limit syntax errors while
% scanning for :- export(_).
:- op(1050,  fy, import).
:- op(1100,  fx, export).
:- op(1100,  fx, mode).
:- op(1040, xfx, from).
:- op(1100,  fy, index).
:- op(1100,  fy, ti).
:- op(1045, xfx, as).
:- op(900,   fy, tnot).
