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

:- module(test_table_links, [test_table_links/0]).
:- use_module(library(plunit)).
:- use_module(library(aggregate)).
:- use_module(library(lists)).
:- use_module(library(random)).

/** <module> Test the links and serial numbers of answers

See `'$tbl_links'/2` in pl-tabling.c.  We verify that the truth of a goal can
be explained from goals whose truth was known before:

  - A true goal has a clause where all goals are true and have a lower
    serial number.
  - A goal that is false has no clause without a goal that is false and has
    the same or a lower number.  Goals that are false together may depend on
    each other.  tnot(G) must be false because G has a lower number.
*/

test_table_links :-
    run_tests([ table_links ]).

:- dynamic mv/2, true/2, false/2, bad/1.
:- table w/1, rch/2, nr/2, a/1, b/1.

w(X) :- mv(X,Y), tnot(w(Y)).

rch(X,Y) :- rch(X,Z), mv(Z,Y).
rch(X,Y) :- mv(X,Y).

nr(X,Y) :- mv(X,Z), mv(Y,Z), tnot(rch(X,Y)), tnot(w(Y)).
nr(X,Y) :- nr(Y,Z), mv(X,Z), tnot(nr(Z,Z)).

a(X) :- mv(X,Y), b(Y), tnot(a(Y)).
a(X) :- mv(X,Y), tnot(b(Y)).

b(X) :- mv(X,Y), a(Y), tnot(w(X)).
b(X) :- b(X).
b(X) :- mv(X,Y), tnot(a(Y)), b(Y).

%   evaluate(+Order) evaluates all goals and finds the numbers.

evaluate(Order) :-
    abolish_all_tables,
    numlist(1, 6, Args),
    forall(( member(Name, Order),
             member(X, Args),
             (   Name == nr
             ->  Goal = nr(X,X)
             ;   Goal =.. [Name,X]
             )
           ),
           forall(Goal, true)),
    retractall(true(_,_)),
    retractall(false(_,_)),
    forall(current_table(_:Goal, Table), load_table(Goal, Table)).

load_table(Goal, Table) :-
    '$tbl_table_status'(Table, complete, _:Goal, Skeleton),
    forall('$tbl_answer'(Table, Skeleton, true),
           (   '$tbl_answer_link'(Table, Skeleton, Serial, _)
           ->  assertz(true(Goal, Serial))
           ;   assertz(bad(no_number(Goal)))
           )),
    (   '$tbl_answer'(Table, Skeleton, _)
    ->  (   '$tbl_false_serial'(Table, _)
        ->  assertz(bad(not_false(Goal)))
        ;   true
        )
    ;   '$tbl_false_serial'(Table, Serial)
    ->  assertz(false(Goal, Serial))
    ;   assertz(bad(no_number(Goal)))
    ).

%   Several tables may have the same answer

true_since(Goal, Serial) :-
    aggregate_all(min(S), (true(G, S), G =@= Goal), Serial),
    integer(Serial).

check :-
    forall(true(Goal, _),
           (   true_since(Goal, Serial),
               clause(Goal, Body),
               explains_true(Body, Serial)
           ->  true
           ;   assertz(bad(true(Goal)))
           )),
    forall(( false(Goal, Serial), ground(Goal),
             clause(Goal, Body),
             instance(Body, Goals),
             ground(Goals)
           ),
           (   conjunct(Goals, G),
               explains_false(G, Serial)
           ->  true
           ;   assertz(bad(false(Goal)))
           )).

explains_true((A,B), Serial) =>
    explains_true(A, Serial),
    explains_true(B, Serial).
explains_true(mv(X,Y), _) =>
    mv(X, Y).
explains_true(tnot(Goal), Serial) =>
    false(Goal, Older),
    Older < Serial.
explains_true(Goal, Serial) =>
    true(Goal, _),
    true_since(Goal, Older),
    Older < Serial.

%   All ways to satisfy the facts at the start of the body

instance((mv(X,Y),Body), Goals) =>
    mv(X, Y),
    instance(Body, Goals).
instance(Body, Goals) =>
    Goals = Body.

conjunct((A,B), Goal) :-
    !,
    (   Goal = A
    ;   conjunct(B, Goal)
    ).
conjunct(Goal, Goal).

explains_false(mv(X,Y), _) =>
    \+ mv(X, Y).
explains_false(tnot(Goal), Serial) =>
    true_since(Goal, Older),
    Older < Serial.
explains_false(Goal, Serial), false(Goal, Same) =>
    Same =< Serial.
explains_false(Goal, _) =>              % table for a more general goal
    \+ true(Goal, _),
    \+ ( current_table(_:General, Table),
         subsumes_term(General, Goal),
         General = Goal,
         '$tbl_table_status'(Table, _, _:Goal, Skeleton),
         '$tbl_answer'(Table, Skeleton, _)
       ).

program(Moves, Order) :-
    retractall(mv(_,_)),
    forall(member(X-Y, Moves), assertz(mv(X,Y))),
    evaluate(Order),
    check.

random_program(Moves, Order) :-
    findall(X-Y, ( between(1, 8, _),
                   random_between(1, 6, X),
                   random_between(1, 6, Y)
                 ), Moves0),
    sort(Moves0, Moves),
    random_permutation([w,a,b,nr], Order).

links(Goal) :-
    retractall(bad(_)),
    '$tbl_links'(Old, true),
    call_cleanup(Goal, '$tbl_links'(_, Old)).

:- begin_tests(table_links, [cleanup(abolish_all_tables)]).

test(removed_answer, Bad == []) :-      % w(4) loses its last conditional answer
    links(program([4-3,6-4,3-3,5-4,3-2,2-6,3-5,6-1], [b,nr,w,a])),
    findall(B, bad(B), Bad).
test(random, Bad == []) :-
    links(\+ ( between(1, 40, _),
               random_program(Moves, Order),
               program(Moves, Order),
               bad(_),
               assertz(bad(program(Moves, Order)))
             )),
    findall(B, bad(B), Bad).

:- end_tests(table_links).
