%%%%

p.

%%%%

:- meta_predicate q(:).
:- module_transparent r/1.
:- public s/0.

p.
q(x).
q(_:y).
r(M) :- context_module(M).
s.
