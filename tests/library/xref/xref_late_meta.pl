:- module(xref_late_meta, [top/2]).
% Test data for test_prolog_xref.pl: map_last/3 is declared a
% meta-predicate after it is called with a nested closure.

top(L0, L) :-
    map_last(map_last(absent), L0, L).

:- meta_predicate map_last(2, +, -).

map_last(G, [X0], [X]) :-
    call(G, X0, X).

absent(C, absent(C)).
