:- module(test_clpfd, [test_clpfd/0]).
:- use_module(library(plunit)).
:- use_module(library(clpfd)).

test_clpfd :-
    run_tests([clpfd_division]).

:- begin_tests(clpfd_division).

test(tdiv_negative_divisor_with_hole, true(Q == -1)) :-
    A // -2 #\= 0, A = 3, Q is A // -2.
test(div_negative_divisor_with_hole, true(Q == -2)) :-
    A div -2 #\= 0, A = 3, Q is A div -2.
test(negative_divisor_holes) :-
    forall(( member(Op, [//, div]),
             member(M, [-1, -2, -3]),
             between(-3, 3, Hole)
           ),
           same_solutions(Op, M, Hole)).

%!  same_solutions(+Op, +M, +Hole) is semidet.
%
%   The solutions of `A Op M #\= Hole` agree with plain arithmetic.

same_solutions(Op, M, Hole) :-
    E =.. [Op, A, M],
    findall(A, ( E #\= Hole, A in -12..12, label([A]) ), Found),
    findall(N, ( between(-12, 12, N), F =.. [Op, N, M], F =\= Hole ), Expected),
    Found == Expected.

:- end_tests(clpfd_division).
