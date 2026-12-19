:- module(test_error, [test_error/0]).
:- use_module(library(plunit)).

test_error :-
	run_tests([ must_be ]).

:- begin_tests(must_be, []).
:- use_module(library(error)).

test(integer, []) :-
	1 = Culprit, must_be(integer,Culprit).
test(integer, [error(instantiation_error)]) :-
	_ = Culprit, must_be(integer, Culprit).
test(integer, [error(instantiation_error)]) :-
	_ = Culprit, must_be(Culprit, integer).
test(integer, [error(type_error(integer,Culprit))]) :-
	x = Culprit, must_be(integer, Culprit).
test(integer, [error(type_error(integer,Culprit))]) :-
	[_] = Culprit, must_be(integer, Culprit).
test(rational, [error(instantiation_error)]) :-
	a(_) = Culprit, must_be(rational,Culprit).
test(rational, []) :-
	1 = Culprit, must_be(rational,Culprit).
test(rational, [error(type_error(rational,Culprit))]) :-
	a = Culprit, must_be(rational,Culprit).
test(rational, [error(type_error(rational,rdiv(x,2)))]) :-
	rdiv(x,2) = Culprit, must_be(rational,Culprit).
test(rational, [error(instantiation_error)]) :-
	rdiv(_,2) = Culprit, must_be(rational,Culprit).
test(list_of_integer, [error(instantiation_error)]) :-
	_ = Culprit, must_be(list(integer), Culprit).
test(list_of_integer, [error(instantiation_error)]) :-
	[_] = Culprit, must_be(list(integer), Culprit).
test(list_of_integer, [error(instantiation_error)]) :-
	[1,_] = Culprit, must_be(list(integer), Culprit).
test(list_of_integer, [error(type_error(integer,x))]) :-  % per analogiam 8.16.4.3 d
	[x] = Culprit, must_be(list(integer), Culprit).
test(list_of_integer, [error(instantiation_error)]) :-  % per analogiam 8.16.4.3 a
	[x|_] = Culprit, must_be(list(integer), Culprit).
test(list_of_integer, [sto(rational_trees),error(type_error(list(integer), Culprit))]) :-
	[1|Culprit] = Culprit, must_be(list(integer),Culprit).
test(list_of_integer, [error(type_error(list(integer), Culprit))]) :-
	[1|x] = Culprit, must_be(list(integer),Culprit).
test(list_of_integer, [error(type_error(list(integer), Culprit))]) :-
	[1|s(_)] = Culprit, must_be(list(integer),Culprit).

test(nonneg, [error(domain_error(nonneg, -1))]) :-
	must_be(nonneg, -1).
test(nonneg, [error(type_error(nonneg, a))]) :-
	must_be(nonneg, a).
test(positive_integer, [error(domain_error(positive_integer, 0))]) :-
	must_be(positive_integer, 0).
test(positive_integer, [error(type_error(positive_integer, 1.0))]) :-
	must_be(positive_integer, 1.0).
test(negative_integer, [error(domain_error(negative_integer, 0))]) :-
	must_be(negative_integer, 0).
test(between, [error(domain_error(between(1,10), 11))]) :-
	must_be(between(1,10), 11).
test(between, [error(type_error(between(1,10), 5.0))]) :-
	must_be(between(1,10), 5.0).
test(between, [error(domain_error(between(0.0,1.0), 2))]) :-
	must_be(between(0.0,1.0), 2).
test(between, [error(type_error(between(0.0,1.0), a))]) :-
	must_be(between(0.0,1.0), a).
test(oneof, [error(domain_error(oneof([a,b]), c))]) :-
	must_be(oneof([a,b]), c).
test(oneof, [error(type_error(oneof([a,b]), f(x)))]) :-
	must_be(oneof([a,b]), f(x)).

:- end_tests(must_be).
