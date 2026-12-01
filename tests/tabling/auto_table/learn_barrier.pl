:- module(learn_barrier, []).
% Test data for test_auto_table.pl, learning:
%   - reach/2 loops through findall/3: tabling cannot break the loop.
%   - p/1 loops through a cut that prunes the recursive call: tabling
%     raises an error, while the counter makes the original terminate.

:- use_module(library(lists)).

edge(a,b). edge(b,c). edge(c,a).

reach(X, Y) :- edge(X, Y).
reach(X, Y) :- edge(X, Z), findall(W, reach(Z, W), Ws), member(Y, Ws).

p(X) :- q(X), !.
q(X) :- r(X).
q(1).
r(X) :- flag(learn_barrier_count, N, N+1), N < 2, p(X).
