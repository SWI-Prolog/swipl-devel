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

:- module(test_tabling_cut,
          [ test_tabling_cut/0
          ]).
:- use_module(library(plunit)).

/** <module> Test cuts that prune calls to incomplete tables

Like XSB, a cut that prunes a call to an incomplete table raises an
error.  Such a cut cannot be executed correctly: the call is suspended
and its continuation, which contains the cut, is resumed for each new
answer.
*/

test_tabling_cut :-
    run_tests([ tabling_cut
              ]).

:- table p/1, q/1.
p(X) :- q(X), !.                        % cut in the clause
q(1).
q(X) :- p(Y), X is Y+1, X < 5.

:- table ite/1, iq/1.
ite(X) :- ( iq(X) -> true ; fail ).     % if-then-else condition
iq(1).
iq(X) :- ite(Y), X is Y+1, X < 5.

:- table neg/1, nq/1.
neg(X) :- nq(X), \+ nq(2).              % \+ over an incomplete table
nq(1).
nq(X) :- neg(Y), X is Y+1, X < 3.

:- table r/1, e/1.
r(X) :- e(X), !.                        % e/1 is complete before the cut
e(1).
e(2).

:- table mfirst/1 as monotonic.
:- dynamic mfact/1 as monotonic.
mfirst(X) :- mfact(X), !.               % mfact/1 is resumed on new answers
mfact(1).
mfact(2).

:- begin_tests(tabling_cut, [cleanup(abolish_all_tables)]).

test(clause, error(permission_error(cut, incomplete_table, test_tabling_cut:p/1))) :-
    p(_).
test(if_then_else, error(permission_error(cut, incomplete_table,
                                                test_tabling_cut:ite/1))) :-
    ite(_).
test(negation, error(permission_error(cut, incomplete_table,
                                            test_tabling_cut:neg/1))) :-
    neg(_).
test(complete, Xs == [1]) :-
    findall(X, r(X), Xs).
test(monotonic, error(permission_error(cut, incomplete_table,
                                             test_tabling_cut:mfirst/1))) :-
    mfirst(_).
test(monotonic_message, true(sub_string(Msg, _, _, _, monotonic))) :-
    catch(mfirst(_), E, true),
    message_to_string(E, Msg).

message_to_string(Term, String) :-
    '$messages':translate_message(Term, Lines, []),
    with_output_to(string(String),
                   print_message_lines(current_output, '', Lines)).

:- end_tests(tabling_cut).
