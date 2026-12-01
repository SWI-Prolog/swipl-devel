% Test data for the `barrier` key of the edges of call_graph_sccs/2.

:- module(call_cycles_barrier, []).
:- use_module(library(aggregate)).
:- use_module(library(lists)).

edge(a,b). edge(b,c). edge(c,a).

bag(X, Y) :- edge(X, Y).
bag(X, Y) :- edge(X, Z), findall(W, bag(Z, W), Ws), member(Y, Ws).

out(X, Y) :- edge(X, Y).
out(X, Y) :- edge(X, Z), with_output_to(string(_), out(Z, Y)).

count(X, N) :- aggregate_all(count, step(X, _), N).
step(X, Y) :- edge(X, Y), count(Y, _).

nested(X) :- edge(X, Y), findall(Y, forall(edge(Y, _), nested(Y)), _).

plain(X) :- edge(X, Y), plain(Y).
