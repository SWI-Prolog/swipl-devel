:- module(auto_table_barrier, []).
% Test data for test_auto_table.pl: recursion through findall/3 and C

:- use_module(library(lists)).

edge(a,b). edge(b,c). edge(c,a).

% Not tabled: the cycle passes findall/3.  p/2 and q/2 form one SCC.
p(X, Y) :- edge(X, Y).
p(X, Y) :- q(X, Y).
q(X, Y) :- edge(X, Z), findall(W, p(Z, W), Ws), member(Y, Ws).

% Not tabled: the cycle passes with_output_to/2, defined in C.
out(X, Y) :- edge(X, Y).
out(X, Y) :- edge(X, Z), with_output_to(string(_), out(Z, Y)).

% Tabled: the recursion through findall/3 passes a subterm and is
% assumed to terminate, the other one is left recursion.
size(leaf, 0).
size(node(L), N) :- findall(N1, size(L, N1), [N0]), N is N0+1.
size(T, N) :- size(T, N0), N0 > 100, N = N0.
