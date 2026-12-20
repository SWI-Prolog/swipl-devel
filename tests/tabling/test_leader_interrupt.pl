/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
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

:- module(test_leader_interrupt,
          [ test_leader_interrupt/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).

/** <module> Test exceptions before the leader of a new table runs

Issue #1670: '$tbl_variant_table'/6 and  friends create the component and
worklist of a new table before '$tbl_leader'/5 installs the cleanup that
discards them if the leader raises an  exception.  An exception that is
raised at one of the  call ports in between  left an incomplete table
that is owned by the thread for good.   call_with_inference_limit/3
raises its exception at a call port, so we can hit each of these call
ports by increasing the limit.
*/

test_leader_interrupt :-
    run_tests([ leader_interrupt
              ]).

:- begin_tests(leader_interrupt, [cleanup(abolish_all_tables)]).

:- table p/1.
p(X) :- between(1, 3, X).

:- table m(_,max).
m(a, X) :- between(1, 3, X).

:- table s/1 as subsumptive.
s(X) :- between(1, 3, X).

:- table ab/1 as subgoal_abstract(1).
ab(f(X)) :- between(1, 3, X).

:- table sh/1 as shared.
sh(X) :- between(1, 3, X).

test(variant, Broken == []) :-
    broken(p(_), Broken).
test(moded, Broken == []) :-
    broken(m(a,_), Broken).
test(subsumptive, Broken == []) :-
    broken(s(_), Broken).
test(abstract, Broken == []) :-
    broken(ab(f(_)), Broken).
test(shared, [condition(current_prolog_flag(threads, true)), Broken == []]) :-
    broken(sh(_), Broken).
test(signal, [condition(current_prolog_flag(threads, true)), Bad == []]) :-
    thread_self(Me),
    findall(R,
            ( between(1, 200, I),
              signal_round(Me, I, R),
              R \== ok
            ), Bad).

%!  broken(:Goal, -Limits) is det.
%
%   Limits is the list of inference limits for which computing the
%   answers of Goal under that limit leaves Goal broken.

broken(G, Limits) :-
    abolish_all_tables,
    findall(G, G, Expected),
    findall(N,
            ( between(1, 100, N),
              abolish_all_tables,
              catch(call_with_inference_limit(findall(G, G, _), N, _),
                    _, true),
              \+ catch(findall(G, G, Expected), _, fail)
            ), Limits).

%   Interrupt computing p/1 by a signal from another thread, after a
%   number of spins that varies with I.  The thread waits for `go`,
%   which we send inside catch/3, so the signal cannot arrive before
%   we are ready to catch it.

signal_round(Me, I, R) :-
    abolish_private_tables,
    Spins is I*10,
    thread_create(( thread_get_message(go),
                    spin(Spins),
                    thread_signal(Me, throw(cut_off))
                  ),
                  Id, []),
    catch(( thread_send_message(Id, go),
            findall(X, p(X), _),
            thread_get_message(no_such_message) % wait for the signal
          ), cut_off, true),
    thread_join(Id, _),
    (   catch(findall(X, p(X), [1,2,3]), E, true)
    ->  (   var(E)
        ->  R = ok
        ;   R = error(I, E)
        )
    ;   R = failed(I)
    ).

spin(0) :- !.
spin(N) :- N1 is N-1, spin(N1).

:- end_tests(leader_interrupt).
