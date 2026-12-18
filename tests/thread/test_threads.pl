/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2007-2016, University of Amsterdam
                              VU University Amsterdam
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

:- module(test_threads, [test_threads/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(gensym)).

/** <module> Test basic threading predicates

This module is a Unit test for Prolog built-ins that process threads.

@author	Jan Wielemaker
*/


test_threads :-
	run_tests([ thread_create,
		    thread_basics,
		    thread_output,
		    thread_errors,
		    thread_property,
		    mutex,
		    mutex_property,
		    message_queue
		  ]).


:- begin_tests(thread_create).

test(alias, Id == a_thread_name) :-
	thread_create(true, Id, [alias(a_thread_name)]),
	thread_join(Id, Status),
	assertion(Status == true).
test(anonymous) :-
	thread_create(true, Id, []),
	assertion(current_blob(Id, thread)),
	thread_join(Id, Status),
	assertion(Status == true).

:- end_tests(thread_create).

:- begin_tests(thread_basics).

:- dynamic
	th_data/1,
	at_exit_called/0.

at_exit_work :-
	thread_at_exit(assert(at_exit_called)),
	thread_exit(true).

th_do_something :-
	forall(between(1, 5, X),
	       assert(th_data(X))).
th_check_done :-
	findall(X, retract(th_data(X)), [1,2,3,4,5]).

test(queue_property) :-			% crash if no queue exists?
	findall(Q, message_queue_property(Q,_), _).
test(join, Exit == true) :-
	thread_create(th_do_something, Id, []),
	thread_join(Id, Exit),
	th_check_done.
test(message) :-
	thread_self(Me),
	thread_create(thread_send_message(Me, hello), Id, []),
	thread_get_message(hello),
	thread_join(Id, true).
test(signal, Exit == exception(stopit)) :-
	thread_create((repeat, fail), Id, []),
	thread_signal(Id, throw(stopit)),
	thread_join(Id, Exit).
test(at_exit, [ condition(current_predicate(system:thread_exit/1)) ]) :-
	retractall(at_exit_called),
	thread_create(at_exit_work, Id, []),
	thread_join(Id, exited(true)),
	retract(at_exit_called).
test(detached_exit_status, Status == exited(done)) :-
	detached_exit_status(thread_exit(done), Status).
test(detached_exception_status, Status == exception(stopit)) :-
	detached_exit_status(throw(stopit), Status).
test(unalias_self, Alias == none) :-
	thread_self(Me),
	thread_create(( set_thread(self, alias([])),
			thread_self(Self),
			(   thread_property(Self, alias(A))
			->  thread_send_message(Me, alias(Self, A))
			;   thread_send_message(Me, alias(Self, none))
			)
		      ), _, [alias(unalias_self_test)]),
	thread_get_message(Me, alias(Handle, Alias), [timeout(10)]),
	thread_join(Handle).
test(unalias_at_exit, Status == true) :-
	thread_self(Me),
	thread_create(true, _,
		      [ alias(unalias_restart_test),
			detached(true),
			at_exit(( set_thread(self, alias([])),
				  thread_create(true, New,
						[alias(unalias_restart_test)]),
				  thread_send_message(Me, new(New))
				))
		      ]),
	thread_get_message(Me, new(New), [timeout(10)]),
	thread_join(New, Status).
test(unalias_other, error(permission_error(unalias, thread, _))) :-
	thread_self(Me),
	thread_create(thread_get_message(Me, done), Id,
		      [alias(unalias_other_test)]),
	call_cleanup(set_thread(Id, alias([])),
		     ( thread_send_message(Me, done),
		       thread_join(Id)
		     )).
test(unalias_main, error(permission_error(unalias, thread, main))) :-
	thread_create(set_thread(main, alias([])), Id, []),
	thread_join(Id, exception(E)),
	throw(E).
test(status) :-
	thread_create(true, Id, []),
	between(0, 100, _),
	sleep(0.01),
	thread_property(Id2, status(Status)),
	Id2 == Id,
	Status == true,
	!,
	thread_join(Id2, _).

:- end_tests(thread_basics).

%   The at_exit goal of a detached thread sees its status, also if the
%   thread ended with an exception.  The status was exception(_).

detached_exit_status(Goal, Status) :-
	thread_self(Me),
	thread_create(Goal, _,
		      [ detached(true),
			at_exit(send_status(Me))
		      ]),
	thread_get_message(Me, exit_status(Status), [timeout(10)]).

send_status(To) :-
	thread_self(Me),
	thread_property(Me, status(Status)),
	thread_send_message(To, exit_status(Status)).

:- multifile user:message_hook/3.
user:message_hook(abnormal_thread_completion(_, exception(stopit)),
		  warning, _).

:- begin_tests(thread_output).

% Threads inherit the memory stream of with_output_to/2,3 as their
% output.  This stream has no mutex by default.

write_lines(N) :-
	forall(between(1, N, I),
	       with_output_to(user_output, format("~w~n", [I]))).

test(inherit_capture, Len =:= 5*Lines) :-
	Lines = 2000,
	with_output_to(
	    string(S),
	    ( findall(T, (between(1, 4, _),
			  thread_create(write_lines(Lines), T)), Ts),
	      write_lines(Lines),
	      maplist(thread_join, Ts)
	    ),
	    [capture([user_output])]),
	split_string(S, "\n", "", Parts),
	length(Parts, Len0),
	Len is Len0-1.

% #1051: a thread inherits the output of with_output_to/2.  If that
% stream is closed before the thread uses it, current_output/1 must
% raise an existence error rather than make the closed stream known to
% Prolog again.
test(erased_inherited_output,
     Status = exception(error(existence_error(stream, current_output), _))) :-
	message_queue_create(Queue),
	with_output_to(string(_),
		       thread_create((thread_get_message(Queue, go),
				      current_output(_)),
				     Thread, [])),
	thread_send_message(Queue, go),
	thread_join(Thread, Status),
	message_queue_destroy(Queue).

:- end_tests(thread_output).

:- begin_tests(thread_errors).

test(null, error(type_error(message_queue, 0))) :-
	thread_send_message(0, foo).
test(null, error(existence_error(message_queue, not_a_thread))) :-
	thread_send_message(not_a_thread, foo).

:- end_tests(thread_errors).


:- begin_tests(thread_property).

receive(Sender, Goal) :-
	thread_send_message(Sender, ready),
	Goal,
	thread_get_message(done).

wait_status(Id, Status) :-
	repeat,
	thread_property(Id, status(Status)),
	(   Status == running
	->  sleep(0.01),
	    fail
	;   !,
	    thread_join(Id, _)
	).

test(alias, Alias == th42) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, [alias(th42)]),
	thread_get_message(ready),
	thread_property(Id, alias(Alias)),
	thread_send_message(Id, done),
	thread_join(Id, true).

test(detached_false, State == false) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, []),
	thread_get_message(ready),
	thread_property(Id, detached(State)),
	thread_send_message(Id, done),
	thread_join(Id, true).

test(detached_true, State == true) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, [detached(true)]),
	thread_get_message(ready),
	thread_property(Id, detached(State)),
	thread_send_message(Id, done).

test(status_running, Status == running) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, []),
	thread_get_message(ready),
	thread_property(Id, status(Status)),
	thread_send_message(Id, done),
	thread_join(Id, true).

test(status_true, Status == true) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, []),
	thread_get_message(ready),
	thread_send_message(Id, done),
	wait_status(Id, Status).

test(status_fail, Status == false) :-
	thread_self(Me),
	thread_create(receive(Me, fail), Id, []),
	thread_get_message(ready),
	wait_status(Id, Status).

test(status_exception, Status == exception(error)) :-
	thread_self(Me),
	thread_create(receive(Me, throw(error)), Id, []),
	thread_get_message(ready),
	wait_status(Id, Status).

test(status_enum1, true) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, []),
	thread_get_message(ready),
	thread_property(Thread, status(_Status)),
	Thread == Id, !,
	thread_send_message(Id, done),
	thread_join(Id, true).

test(status_enum2, true) :-
	thread_self(Me),
	thread_create(receive(Me, true), Id, []),
	thread_get_message(ready),
	thread_property(Thread, status(_Status)),
	Thread == Me, !,
	thread_send_message(Id, done),
	thread_join(Id, true).

test(existence, error(existence_error(thread, foobar))) :-
	thread_property(foobar, _).

test(existence, error(domain_error(thread_property, a))) :-
	thread_property(_, a).

:- end_tests(thread_property).


		 /*******************************
		 *	       MUTEXES		*
		 *******************************/

:- begin_tests(mutex).

test(lock) :-
	mutex_create(M),
	mutex_lock(M),
	mutex_unlock(M),
	mutex_destroy(M),
	assertion(gone(M)).
test(destroy, error(existence_error(mutex, M))) :-
	mutex_create(M),
	mutex_destroy(M),
	mutex_lock(M).
test(destroy_locked) :-
	mutex_create(M),
	mutex_lock(M),
	mutex_destroy(M),
	mutex_unlock(M),
	assertion(gone(M)).
test(destroy_locked_other_thread) :-
	mutex_create(M),
	mutex_lock(M),
	in_thread(mutex_destroy(M)),
	mutex_unlock(M),
	assertion(gone(M)).

:- meta_predicate in_thread(0).

in_thread(G) :-
	thread_create(G, Id, []),
	thread_join(Id, Status),
	assertion(Status == true).

gone(M) :-
	catch(mutex_property(M, status(_)),
	      error(existence_error(mutex, M), _),
	      Gone = true),
	Gone == true.

test(trylock, fail) :-
	gensym(mutex, Mutex),
	thread_self(Main),
	thread_create(( mutex_lock(Mutex),
			thread_send_message(Main, locked),
			thread_get_message(_),
			mutex_unlock(Mutex)),
		      Id, []),
	thread_get_message(locked),
	call_cleanup(mutex_trylock(Mutex),
		     ( thread_send_message(Id, done),
		       thread_join(Id, true),
		       mutex_destroy(Mutex)
		     )).
test(unlock, error(permission_error(unlock, mutex, Mutex))) :-
	gensym(mutex, Mutex),
	mutex_lock(Mutex),
	mutex_unlock(Mutex),
	call_cleanup(mutex_unlock(Mutex),
		     mutex_destroy(Mutex)).
test(create_named) :-
	gensym(mutex, Mutex),
	mutex_create(Mutex),
	mutex_destroy(Mutex).

:- end_tests(mutex).

:- begin_tests(mutex_property).

test(alias, Alias == m42) :-
	mutex_create(X, [alias(m42)]),
	mutex_property(X, alias(Alias)),
	mutex_destroy(X).

test(generate, true) :-
	mutex_create(X, [alias(m43)]),
	mutex_create(Y, [alias(m44)]),
	findall(I, mutex_property(_, alias(I)), Is),
	mutex_destroy(X),
	mutex_destroy(Y),
	subset([m43,m44], Is).

test(locked, [By,Count] == [Me,1]) :-
	thread_self(Me),
	mutex_create(X, []),
	mutex_lock(X),
	mutex_property(X, status(locked(By, Count))),
	mutex_unlock(X),
	mutex_destroy(X).

:- end_tests(mutex_property).


		 /*******************************
		 *	       QUEUES		*
		 *******************************/

:- begin_tests(message_queue).

test(max_size_prop, true) :-
	message_queue_create(Queue, [max_size(5)]),
	message_queue_property(Queue, P),
	P = max_size(5), !,
	message_queue_destroy(Queue).

test(size_prop, true) :-
	message_queue_create(Queue, []),
	thread_send_message(Queue, 1),
	thread_send_message(Queue, 2),
	message_queue_property(Queue, P),
	P = size(2), !,
	message_queue_destroy(Queue).

:- end_tests(message_queue).
