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

:- module(test_listing,
          [ test_listing/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(listing)).

/** <module> Test library(listing)
*/

test_listing :-
    run_tests([ listing_source
              ]).

:- begin_tests(listing_source, [cleanup(retractall(fact(_)))]).

:- dynamic fact/1.

:- table moded(_,min).

moded(1, 2).

% Clauses that have no source are decompiled after a comment.

test(decompiled_clause, Lines == ["% From database (decompiled)",
                                  "fact(1)."]) :-
    retractall(fact(_)),
    assertz(fact(1), Ref),
    listed_lines(Ref, [source(true)], Lines).
test(decompiled_once, Lines == [ ":- dynamic fact/1.",
                                 "% From database (decompiled)",
                                 "fact(1).",
                                 "fact(2)."
                               ]) :-
    retractall(fact(_)),
    assertz(fact(1)),
    assertz(fact(2)),
    listed_lines(fact/1, [source(true)], Lines).
test(answer_subsumption, Lines == [ "% tabled using answer subsumption",
                                    "moded(1, 2)."
                                  ]) :-
    listed_lines(moded/2, [], Lines).

%   Non-empty lines written by listing/2.

listed_lines(Spec, Options, Lines) :-
    with_output_to(string(String), listing(Spec, Options)),
    split_string(String, "\n", " ", Lines0),
    exclude(==(""), Lines0, Lines).

:- end_tests(listing_source).
