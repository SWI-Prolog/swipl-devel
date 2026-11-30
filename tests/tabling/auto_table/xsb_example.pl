:- module(xsb_example, [p/1]).
% The example from the XSB manual, section "Tabling Directives",
% extended with left recursion through two predicates and a cycle
% that is broken by an explicit table declaration.

:- auto_table([verbose(false)]).

p(a) :- s(f(a)).
s(_) :- p(f(a)).

r(X) :- q(X, _), r(_).
q(_, _).

m(X) :- tnot(f(X)).
f(_) :- fail.

ap1([H|T], L, [H|L1]) :- ap1(T, L, L1).

ap([], F, F).
ap([H|T], L, [H|L1]) :- ap(T, L, L1).

mem(H, [H|_]).
mem(H, [_|T]) :- mem(H, T).

conn(X, Y) :- conn(X, Z), e(Z, Y).
conn(X, Y) :- e(X, Y).

e(1, 2).
e(2, 3).
e(3, 1).

acc_a(X, Acc) :- acc_b(X, [X|Acc]).
acc_a(_, _).
acc_b(X, Acc) :- acc_a(X, Acc).

:- table t1/1.
t1(X) :- t2(X).
t2(X) :- t1(X).
