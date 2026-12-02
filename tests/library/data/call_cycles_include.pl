% Data for test_call_cycles.pl: a cycle across an included file

:- module(call_cycles_include, []).
:- include(call_cycles_included).

inc_a(X) :- inc_b(X).
