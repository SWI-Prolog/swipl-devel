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

:- module(test_dwim, [test_dwim/0]).
:- use_module(library(plunit)).

/** <module> Test DWIM goal correction as used by the toplevel
*/

test_dwim :-
    run_tests([ dwim_correct_goal
              ]).

:- multifile prolog:confirm/2.
:- dynamic   prolog:confirm/2.

:- begin_tests(dwim_correct_goal).

% Note that the unit module has no predicate with the same name as the
% module.  If it has, mistaking the module qualifier for a goal goes
% unnoticed.

%!  correct(:Goal, -Corrected)
%
%   Correct Goal, accepting all corrections.

:- meta_predicate correct(:, -).

correct(Goal, Corrected) :-
    setup_call_cleanup(
        asserta(prolog:confirm(dwim_correct(_), true), Ref),
        '$dwim_correct_goal'(Goal, [], Corrected),
        erase(Ref)).

dwim_target(_).

:- meta_predicate dwim_meta(0, ?).

dwim_meta(G, _) :- call(G).

test(plain, G == M:dwim_target(1)) :-
    context_module(M),
    correct(dwim_targt(1), G).
test(call, G == M:call(true)) :-
    context_module(M),
    correct(callx(true), G).
test(meta, G == M:dwim_meta(dwim_target(1), x)) :-
    context_module(M),
    correct(dwim_mta(dwim_target(1), x), G).
test(meta_arg, G == M:dwim_meta(dwim_target(1), x)) :-
    context_module(M),
    correct(dwim_meta(dwim_targt(1), x), G).
test(meta_both, G == M:dwim_meta(dwim_target(1), x)) :-
    context_module(M),
    correct(dwim_mta(dwim_targt(1), x), G).

:- end_tests(dwim_correct_goal).
