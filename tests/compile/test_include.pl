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

:- module(test_include, [test_include/0]).
:- use_module(library(plunit)).

/** <module> Test include/1

*/

test_include :-
    run_tests([ include
              ]).

:- begin_tests(include).

mk_include(Include, Included) :-
    tmp_file(test_include, Base),
    file_name_extension(Base, pl, Included),
    tmp_file(test_include, IncludeBase),
    file_name_extension(IncludeBase, pl, Include),
    setup_call_cleanup(
        open(Included, write, Out1),
        format(Out1, ':- dynamic foo/1.\n', []),
        close(Out1)),
    setup_call_cleanup(
        open(Include, write, Out2),
        ( format(Out2, ':- include(~q).\n', [Base]),
          format(Out2, 'foo(a).\n', [])
        ),
        close(Out2)).

test(include, Xs == [a,b]) :-
    mk_include(Include, Included),
    context_module(M),
    abolish(foo/1),
    load_files(M:Include, [silent(true)]),
    assert(foo(b)),
    findall(X, retract(foo(X)), Xs),
    delete_file(Included),
    delete_file(Include).

:- end_tests(include).
