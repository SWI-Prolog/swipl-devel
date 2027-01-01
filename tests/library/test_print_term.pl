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

:- module(test_print_term, [test_print_term/0]).
:- use_module(library(plunit)).
:- use_module(library(pprint)).

test_print_term :-
    run_tests([ print_term
              ]).

:- begin_tests(print_term).

test(ellipsis, X == "f(a,g(\u2026))") :-
    text(f(a,g(h(i))), X, [write_options([max_depth(2)])]).
test(ellipsis_ascii, X == `f(a,g(...))`) :-
    tmp_file_stream(File, Out, [encoding(ascii)]),
    print_term(f(a,g(h(i))), [output(Out), write_options([max_depth(2)])]),
    close(Out),
    read_file_to_codes(File, X, []),
    delete_file(File).
test(portray_goal, X == "[ aaaaaaaa,\n  <1>,\n  cccccccc\n| <2>\n]") :-
    text([aaaaaaaa,'$hidden'(1),cccccccc|'$hidden'(2)], X,
         [ right_margin(10),
           write_options([portray_goal(test_print_term:portray_hidden)])
         ]).
%   Variables are named and cycles are removed before calling the goal.
test(abbreviate, X == "f(A,_,<0>), % where\n    _S1=s(<1>)") :-
    S = s(h(S)),
    text(f(V,_,h(V,S)), X,
         [ abbreviate(hide),
           tab_width(0),
           write_options([portray_goal(test_print_term:portray_hidden)])
         ]).

text(Term, Text, Options) :-
    with_output_to(string(Text),
                   print_term(Term, [output(current_output)|Options])).

hide(I, h(_), T)   => T = '$hidden'(I).
hide(I, h(_,_), T) => T = '$hidden'(I).
hide(I, T0, T), compound(T0), T0 \= '$VAR'(_) =>
    mapargs(hide(I), T0, T).
hide(_, T0, T)     => T = T0.

:- end_tests(print_term).

:- public portray_hidden/2.

portray_hidden('$hidden'(I), _Options) :-
    format('<~w>', [I]).
