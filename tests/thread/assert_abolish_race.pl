/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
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

:- module(assert_abolish_race,
	  [ assert_abolish_race/0
	  ]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(lists)).

/** <module> Assert clauses while the predicate is abolished

abolish/1 could erase a clause that assert/1 was adding such that it
remained visible and was never reclaimed.  Also, assert/1 could add its
clause to a predicate that abolish/1 made static, after which assert/1
raised a permission error.  Finally, assert/1, retract/1 and
retractall/1 could raise a permission error if they found the predicate
static and another thread made it dynamic or abolished it.  Under ASAN,
the retract test also found assert/1 and retract/1 accessing clauses
that were reclaimed by clause GC.
*/

assert_abolish_race :-
	run_tests([ assert_abolish_race
		  ]).

:- begin_tests(assert_abolish_race,
               [ setup((current_prolog_flag(gc_code, Old),
                        set_prolog_flag(gc_code, module))),
                 cleanup(set_prolog_flag(gc_code, Old))
               ]).

test(erased, fail) :-
	race(q, true),
	predicate_property(assert_abolish_race:q(_), defined).
test(dynamic, Status == true) :-
	race(p, false),
	thread_create(assert_n(p, 1000, false), T, []),
	thread_join(T, Status).
test(retract, Status == [true,true,true,true]) :-
	retract_race(r, Status).
test(import, L == [a,b]) :-		% two threads abolish an import
	M = assert_abolish_race_import,
	import_race(M, 1000),
	M:import(lists:append/3),
	M:append([a], [b], L).

:- end_tests(assert_abolish_race).

%   race(+Name, +Catch)
%
%   Assert clauses for Name/1 while another thread abolishes it.  If
%   Catch is true, ignore errors from assert/1.

race(Name, Catch) :-
	forall(between(1, 10, _),
	       ( thread_create(assert_n(Name, 10000, Catch), A, []),
		 thread_create(abolish_n(Name, 10000), B, []),
		 thread_join(A, SA),
		 thread_join(B, SB),
		 assertion(SA-SB == true-true),
		 abolish(Name/1)
	       )).

assert_n(Name, N, Catch) :-
	forall(between(1, N, I),
	       ( G =.. [Name, I],
		 (   Catch == true
		 ->  catch(assertz(G), _, true)
		 ;   assertz(G)
		 )
	       )).

abolish_n(Name, N) :-
	forall(between(1, N, _), abolish(Name/1)).

%   retract_race(+Name, -Status)
%
%   Run assert/1, abolish/1, retract/1 and retractall/1 concurrently on
%   Name/1.  None of these may raise an error.

retract_race(Name, Status) :-
	N = 20000,
	thread_create(assert_n(Name, N, false), A, []),
	thread_create(abolish_n(Name, N), B, []),
	thread_create(retract_n(Name, N), C, []),
	thread_create(retractall_n(Name, N), D, []),
	maplist(thread_join, [A,B,C,D], Status).

retract_n(Name, N) :-
	G =.. [Name, _],
	forall(between(1, N, _), ignore(retract(G))).

retractall_n(Name, N) :-
	G =.. [Name, _],
	forall(between(1, N, I),
	       (   I mod 10 =:= 0
	       ->  retractall(G)
	       ;   true
	       )).

%   import_race(+Module, +Rounds)
%
%   In each round, import lists:append/3 into Module and let two
%   threads abolish it at the same time.

import_race(M, N) :-
	flag(aar_go, _, 0),
	flag(aar_done, _, 0),
	thread_create(abolish_import_n(M, N), A, []),
	thread_create(abolish_import_n(M, N), B, []),
	(   catch(forall(between(1, N, I),
			 ( M:import(lists:append/3),
			   flag(aar_go, _, I),
			   wait_flag(aar_done, 2*I)
			 )),
		  E, true)
	->  true
	;   true
	),
	flag(aar_go, _, -1),		% stop waiting workers
	thread_join(A, SA),
	thread_join(B, SB),
	assertion(var(E)),
	assertion(SA-SB == true-true).

abolish_import_n(M, N) :-
	forall(between(1, N, I),
	       ( wait_flag(aar_go, I),
		 abolish(M:append/3),
		 flag(aar_done, D, D+1)
	       )).

%   wait_flag(+Flag, +Min)
%
%   Busy wait until Flag reaches Min, such that both threads start to
%   abolish at the same time.  Raises an exception if Flag is negative
%   (the test is stopped) or after 10 seconds.  sleep(0) yields the
%   CPU: valgrind runs one thread at a time and a spinning thread may
%   otherwise starve the others.

wait_flag(Flag, Min) :-
	get_time(T0),
	Deadline is T0+10,
	repeat,
	  flag(Flag, V, V),
	  (   V >= Min
	  ->  !
	  ;   V < 0
	  ->  throw(stopped)
	  ;   get_time(Now),
	      Now > Deadline
	  ->  throw(timeout(Flag, Min))
	  ;   sleep(0),
	      fail
	  ).
