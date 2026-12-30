/*  Part of SWI-Prolog

    Author:        CaptureALag
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, CaptureALag
    All rights reserved.

    Redistribution and use in source and binary forms, with or without
    modification, are permitted provided that the following conditions
    are met:

    1. Redistributions of source code must retain the above copyright
       notice, this list of conditions and the following disclaimer.

    2. Redistributions in binary form must reproduce the above copyright
       notice, this list of conditions and the following disclaimer in
       the documentation and/or other materials provided with the
       distribution.

    THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
    "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
    LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
    FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
    COPYRIGHT OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
    INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
    BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
    LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
    CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
    LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
    ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
    POSSIBILITY OF SUCH DAMAGE.
*/

:- module(test_clpfd, [test_clpfd/0]).
:- use_module(library(plunit)).
:- use_module(library(clpfd)).

test_clpfd :-
    run_tests([ clpfd_division,
                clpfd_propagation
              ]).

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
test(div_negative_divisor_domain, Dom == (inf.. -6 \/ -2..sup)) :-
    A div -3 #\= 1,
    fd_dom(A, Dom).

%!  same_solutions(+Op, +M, +Hole) is semidet.
%
%   The solutions of `A Op M #\= Hole` agree with plain arithmetic.

same_solutions(Op, M, Hole) :-
    E =.. [Op, A, M],
    findall(A, ( E #\= Hole, A in -12..12, label([A]) ), Found),
    findall(N, ( between(-12, 12, N), F =.. [Op, N, M], F =\= Hole ), Expected),
    Found == Expected.

:- end_tests(clpfd_division).

:- begin_tests(clpfd_propagation).

% The number of steps used to grow exponentially with the size of the
% domains if both factors can be negative and positive.
test(product_mixed_signs, Result == false) :-
    call_with_inference_limit(
        (   product_exceeds_abs(20)
        ->  Result = true
        ;   Result = false
        ),
        1 000 000, _).

product_exceeds_abs(N) :-
    Min is -N,
    [X,Y,Z] ins Min..N,
    X*Y #= Z,
    Z #> abs(Z).

:- end_tests(clpfd_propagation).
