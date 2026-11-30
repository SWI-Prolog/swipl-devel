:- module(learn_tc, [q/0]).
% Left recursive transitive closure called for many bound first
% arguments after the open call: subsumptive tabling uses a single
% table.  u/1 and v/1 are tabled but gain nothing from it.

:- table u/1, v/1.

q :-
    forall(tc(_,_), true),
    forall(between(1, 50, N), forall(tc(N,_), true)),
    forall(between(1, 20, _), forall(u(_), true)).

tc(X,Y) :- tc(X,Z), e(Z,Y).
tc(X,Y) :- e(X,Y).

e(X,Y) :- between(1, 50, X), Y is X+1.
e(50,1).

u(X) :- v(X).
v(X) :- between(1, 100, X).
