:- module(auto_table_analysis_data, []).
% Analysed using auto_table_analysis/3; not tabled.

path(X, Y) :- edge(X, Z), path(Z, Y).
path(X, X).

left(X, Y) :- left(X, Z), edge(Z, Y).
left(X, Y) :- edge(X, Y).

len([], 0).
len([_|T], N) :- len(T, N0), N is N0+1.

edge(1, 2).
