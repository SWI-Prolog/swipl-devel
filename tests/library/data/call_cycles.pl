:- module(call_cycles_data, []).
% Test data for test_call_cycles.pl.  Line numbers matter!

p(a) :- s(f(a)).
s(_) :- p(f(a)).

r(X) :- q(X, _), r(_).
q(_, _).

mem(H, [H|_]).
mem(H, [_|T]) :- mem(H, T).

a(X) :- b(X), e(X).
b(X) :- X > 0, a(X).
b(_).
e(1).

path(X, Y, Acc) :- edge(X, Z), path(Z, Y, [X|Acc]).
path(X, X, _).
edge(1, 2).

f1(X) :- findall(Y, f2(X, Y), _).
f2(X, _) :- f1(X).

g1(X) :- ( X == a -> g2(X) ; g3(X) ).
g2(X) :- g1(X).
g3(_).

h(X) :- e(X).

d(X) :- debug(foo, 'x', []), d(X).

:- dynamic counter/1.
bump :- retract(counter(N)), N1 is N+1, assertz(counter(N1)).
count(N) :- counter(N).

listen :- prolog_listen(this_thread_exit, on_exit), prolog_listen(thread_exit, on_exit).
on_exit.
on_exit(_).
