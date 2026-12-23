/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2017-2019, University of Amsterdam
                              VU University Amsterdam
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

:- module(test_wfs,
	  [ test_wfs/0
	  ]).
:- use_module(library(plunit)).
:- use_module(library(wfs)).

test_wfs :-
    run_tests([ wfs_delays,
		wfs_dwin,
		wfs_moded,
		wfs_order,
		wfs_discard
	      ]).

:- begin_tests(wfs_delays).
:- use_module(library(dialect/xsb)).

:- table p/0, q/0, a/1.

x :- q.

p :- tnot(q).
q :- tnot(p).

a(true).

:- table puas(_,lattice(join(_X,_Y,_Z))).
join(X,Y,Z) :- Z is max(X,Y).

puas(1,X) :-
    not_exists(puas(1,X)).

:- table ng/0, ns/1, nr/0, np/1.

ng :- tnot(ns(_)).				% tnot/1 on a non-ground goal
ns(1) :- tnot(ns(1)).
ns(2) :- tnot(ns(2)).

nr :- np(_).					% delays are answers of np(_)
np(1) :- tnot(np(1)).
np(2) :- tnot(nr).

test(delays, D == q) :-
    call_delays(q, D).
test(delays, D == q) :-
    call_delays(x, D).
test(delays, D == tnot(q)) :-
    call_delays(tnot(q), D).
test(delays, D == true) :-
    call_delays(a(_), D).
test(delays, D == test_wfs:mp) :-
    call_delays(mp, D).
test(residual, D == [(q:-tnot(p)),(p:-tnot(q))]) :-
    call_residual_program(q, D).
test(as, D =@= [(puas(1,_) :- tnot(tabled_call(plunit_wfs_delays:puas(1,B)))),
		(tabled_call(plunit_wfs_delays:puas(1,B)):-puas(1,B))]) :-
    call_residual_program(puas(1,_), D).
test(residual_nonground, D =@= [ (ng:-tnot(ns(_))),
				  (ns(1):-tnot(ns(1))),
				  (ns(2):-tnot(ns(2)))
				]) :-
    call_delays(ng, Delays),
    delays_residual_program(Delays, D).
test(answer_residual_enum, Gs == [ng, np(1)]) :-
    abolish_all_tables,
    ignore(ng), ignore(np(_)),
    findall(G, ( answer_residual(G, _),
                 memberchk(G, [ng, np(1)]) ), Gs0),
    sort(Gs0, Gs).
test(residual_instance, D == [ (nr:-(np(2);np(1))),
			       (np(2):-tnot(nr)),
			       (np(1):-tnot(np(1)))
			     ]) :-
    call_residual_program(nr, D).

:- end_tests(wfs_delays).

:- begin_tests(wfs_dwin).

test(dwin) :-
    call_delays(dwin(0), C),
    C \== true.

:- table dwin/1.
dwin(X) :- win_cnt(X,Cnt), Cnt >= 2.

:- table win_cnt(_,lattice(sum/3)).
sum(X,Y,Z) :- Z is X+Y.

win_cnt(X,1) :- move(X,Y), tnot(dwin(Y)).

move(0,1).
move(0,0).

:- end_tests(wfs_dwin).


:- begin_tests(wfs_moded).

%   Undefined answers of a moded table that are not ground

:- table ma/2, mm(_,min), mq/1.

ma(X,Y) :- member(X-Y, [1-3,f(_)-4]), undefined.
mm(X,Y) :- ma(X,Y).
mq(X)   :- mm(X,_).

test(not_ground, Xs =@= [1-false,f(_)-false]) :-
    findall(X-B, ( call_delays(mq(X), D),
                   (D == true -> B = true ; B = false) ), Xs0),
    sort(Xs0, Xs).
test(residual, C =@= [ (mq(f(X)):-mm(f(X),4)),
                       (mm(f(X),4):-ma(f(X),4)),
                       (ma(f(X),4):-undefined)
                     ]) :-
    findall(X0-C0, call_residual_program(mq(X0), C0), Pairs),
    member(X1-C, Pairs),
    X1 = f(_),
    !.

:- end_tests(wfs_moded).


:- begin_tests(wfs_order).

%   The truth of a goal may not depend on the goals called before it.
%   Here, om(5) is undefined when on(1) delays on tnot(om(5)) and true
%   before on(1) gets its (conditional) answer.

:- table ow/1, om/1, on/1.

mv(5,4).
mv(4,4).
mv(1,5).
mv(5,2).
mv(1,3).
mv(5,1).

ow(X) :- mv(X,Y), tnot(ow(Y)).
om(X) :- mv(X,Y), on(Y), tnot(om(Y)).
om(X) :- mv(X,Y), tnot(on(Y)).
on(X) :- mv(X,Y), om(Y), tnot(ow(X)).
on(X) :- on(X).
on(X) :- mv(X,Y), tnot(om(Y)), on(Y).

test(decided_delay, [ forall(member(First, [true,om(5),om(1),om(_),on(_)])),
                      cleanup(abolish_all_tables),
                      Delays == []
                    ]) :-
    abolish_all_tables,
    forall(First, true),
    findall(D, call_delays(on(1), D), Delays).

:- end_tests(wfs_order).

%   Answers of dq/1 are conditional until dz/0 is complete.  Then they are
%   true, dq/1 is compiled if we call it again and its answer nodes are
%   discarded.  The condition of dp/1 may no longer refer to these nodes.
%   Reading them is only reliably detected using ASAN or valgrind.

:- begin_tests(wfs_discard).

:- table dp/1, dq/1, dz/0, dr/0, ds/0.

dr :- tnot(ds).
ds :- tnot(dr).
dp(X) :- dq(X), dr.
dq(X) :- member(X,[1,2,3]), tnot(dz).
dz :- dp(X), X == 9.

test(condition, [ cleanup(abolish_all_tables),
                  Pairs == [1-dr,2-dr,3-dr]
                ]) :-
    abolish_all_tables,
    forall(dp(_), true),
    forall(between(1, 10, _), forall(dq(_), true)),
    findall(X-Condition,                % use the table for dp(_)
            ( call_residual_program(dp(X), Program),
              memberchk((dp(X):-Condition), Program)
            ),
            Pairs0),
    sort(Pairs0, Pairs).

:- end_tests(wfs_discard).


% Use imported definitions to test qualification

:- table mp/0, mq/0.

mp :- tnot(mq).
mq :- tnot(mp).
