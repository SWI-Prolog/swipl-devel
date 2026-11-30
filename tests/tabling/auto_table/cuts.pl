:- module(auto_table_cuts, []).
% Test data for test_auto_table.pl: cuts that prune calls in an SCC

p(X) :- q(X), !.                        % left recursion, pruned call
q(1).
q(X) :- p(Y), X is Y+1, X < 5.

r([_|T]) :- r(T), !.                    % not left recursive
r([]).
