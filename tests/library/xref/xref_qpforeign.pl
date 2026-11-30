% Test data: foreign predicates declared for library(qpforeign) are
% foreign once load_foreign_resource/1 is called.

foreign_resource(test_res, [c_twice]).

foreign(c_twice, c, twice(+integer, [-integer])).
foreign(c_half, half(+integer, [-integer])).

:- load_foreign_resource(test_res).

quadruple(X, Y) :-
    twice(X, Y0),
    twice(Y0, Y).
