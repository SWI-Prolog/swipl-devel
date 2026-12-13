/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  1996-2026, University of Amsterdam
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

:- module(test_control, [test_control/0]).
:- use_module(library(plunit)).

% not6/3 and not7/3 are compiled with optimise=true
:- set_test_options([load(always)]).

/** <module> Test control structures

Tests for the compilation and execution of control structures:  cut,
if-then-else, soft-cut and negation.
*/

test_control :-
    run_tests([ control
              ]).

:- begin_tests(control).

softcut1(A) :-
    (   between(1, 2, A)
    *-> true
    ;   A = 3
    ).
softcut2(A) :-
    (   between(3, 2, A)
    *-> true
    ;   A = 1
    ).

% c*: tests for handling !

c1 :-
    \+ ( true, !, fail ).

c2 :-
    (   true
    ->  !, fail
    ;   true
    ).
c2.

c3 :-
    \+ (true, !, fail).

c4 :-                                   % ! in (A, ! -> B) must cut A
    \+ c4_body,
    flag(c4, 1, 0).
c4_body :-
    flag(c4, _, 0),
    (   c4(_),
        !,
        flag(c4, X, X+1),
        fail
    ->  writeln('OOPS')
    ).

c4(1).
c4(2).
c4(3).

% test data for variable allocation in control-structures

p(f(a,d)).
p(f(b,c)).

% ==/2 and \==/2 on a fresh variable inside \+ in a branch of ;/2.
% fill4/4 leaves garbage in the local stack slots reused by notN/3.

:- style_check(-singleton).
fill4(_, _, _, _).
not3(A, B, C) :-
    (   fail -> true
    ;   \+ ( nonvar(A), D == 1 )
    ),
    C = f(D).
not4(A, B, C) :-
    (   fail
    ;   \+ ( nonvar(A), D \== 1 )
    ),
    C = f(D).
not5(A, B, C) :-
    (   nonvar(A), D \== 1
    ;   \+ ( nonvar(A), D == 2 )
    ),
    C = f(D).

% Same for var/1 and nonvar/1 on a fresh variable, which the optimiser
% replaces by true or fail.

:- push_prolog_flag(optimise, true).
:- style_check(-no_effect).
not6(A, B, C) :-
    (   nonvar(A), A == xyz
    ;   \+ ( nonvar(A), var(D) )
    ),
    C = f(D).
not7(A, B, C) :-
    (   nonvar(A), A == xyz
    ;   \+ ( nonvar(A), nonvar(D) )
    ),
    C = f(D).
:- style_check(+no_effect).
:- pop_prolog_flag(optimise).

not_1(_) :-                             % 2-nd call must generate FIRSTVAR
    ( fail ; \+ \+ p(f(X,Y)) ), p(f(X,Y)).
:- style_check(+singleton).

% The frame layout matters: argument(4) is the slot of A, which must be
% reset.  See comments with compileBody()

not_2(_) :-
    garbage_collect,                    % may crash if wrong
    prolog_current_frame(F),
    prolog_frame_attribute(F, argument(4), Y),
    var(Y),                             % additional test whether it is reset
    (   fail
    ;   \+ A\=A
    ).

ifthen_1(_) :-                          % Must be the same
    ( fail
    ; ((p(f(X,Y))->fail;true)->fail;true)
    ),
    p(f(X,Y)).

test(softcut_1, L == [1,2]) :-
    findall(A, softcut1(A), L).
test(softcut_2, L == [1]) :-
    findall(A, softcut2(A), L).
test(cut_1) :-
    c1.
test(cut_2, fail) :-
    c2.
test(cut_3) :-
    c3.
test(cut_4) :-
    c4.
test(not_1, nondet) :-
    not_1(x).
test(not_2) :-
    not_2(x).
test(not_3, true(var(V))) :-            % ==/2 inside \+ in branch of ;
    fill4(a, b, c, garbage),
    not3(_, _, C),
    C = f(V).
test(not_4, true(var(V))) :-            % idem for \==/2
    fill4(a, b, c, garbage),
    not4(_, _, C),
    C = f(V).
test(not_5, true(var(V))) :-
    fill4(a, b, c, garbage),
    not5(_, _, C),
    C = f(V).
test(not_6, true(var(V))) :-            % optimised var/1 inside \+
    fill4(a, b, c, garbage),
    not6(_, _, C),
    C = f(V).
test(not_7, true(var(V))) :-            % optimised nonvar/1 inside \+
    fill4(a, b, c, garbage),
    not7(_, _, C),
    C = f(V).
test(ifthen_1, nondet) :-
    ifthen_1(x).

:- end_tests(control).
