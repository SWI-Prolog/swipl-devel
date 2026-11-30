:- module(learn_mi, [solve/1, tsolve/1]).
% A meta-interpreter running a left-recursive object program.  The
% recursion is invisible to the static call graph analysis.

solve(true) :- !.
solve((A,B)) :- !, solve(A), solve(B).
solve(H) :- rule(H, B), solve(B).

rule(path(X,Y), (path(X,Z), edge(Z,Y))).
rule(path(X,Y), edge(X,Y)).
rule(edge(1,2), true).
rule(edge(2,3), true).
rule(edge(3,1), true).

% Same, but the loop runs through a tabled predicate
:- table tlit/1.
tsolve(true) :- !.
tsolve((A,B)) :- !, tsolve(A), tsolve(B).
tsolve(H) :- tlit(H).
tlit(H) :- rule(H, B), tsolve(B).
