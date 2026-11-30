% Test data: edit/1 finds the foreign/3 declaration of a predicate
% whose C source is unknown.

:- module(edit_qpforeign, []).

foreign(c_double, c, double_it(+integer, [-integer])).
