/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2016, University of Amsterdam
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

:- module(test_env, [test_env/0]).
:- use_module(library(plunit)).

/** <module> Text environment handling

@author	Jan Wielemaker
*/

test_env :-
	run_tests([ env
		  ]).

:- begin_tests(env).

test(long, Got == Set) :-
	length(Chars, 1100),
	maplist(=(.), Chars),
	atom_chars(Set, Chars),
	setenv(tv, Set),
	getenv(tv, Got).

test(getenv) :-
	(   current_prolog_flag(wine_version, _)
	->  getenv('WINEPREFIX', _)
	;   getenv('PATH', _)
	).
test(setenv, X == yes) :-
	setenv(pltestsetenv, yes),
	getenv(pltestsetenv, X).
test(unsetenv, fail) :-
	setenv(pltestsetenv, yes),
	unsetenv(pltestsetenv),
	getenv(pltestsetenv, _).

:- end_tests(env).
