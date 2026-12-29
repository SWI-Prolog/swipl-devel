:- module(learn_dup, []).
% Test data for test_auto_table.pl, learning: joins that project away a
% variable.  There is no recursion.  p/2 and q/2 are called only once,
% but produce each answer 20 times.  u/2 produces unique answers.

e(X, Y) :- between(1, 20, X), between(1, 20, Y).

p(X, Y) :- e(X, Z), e(Z, Y).
q(X, Y) :- p(X, Z), e(Z, Y).
r(X, Y) :- q(X, Z), q(Z, Y).

u(X, Y) :- e(X, Y), X \== Y.
