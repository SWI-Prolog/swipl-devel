/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026, SWI-Prolog Solutions b.v.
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

:- module(test_arg_reuse,
          [ test_arg_reuse/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(yall)).

/** <module> Test variables in argument slots

With the flag `optimise`, the compiler stores a variable in the slot of
a head argument that is not a variable if the last call needs the
variable at the same argument position.  Clause choicepoints and the
debugger need the original arguments.  See choose_arg_slots() in
pl-comp.c and saveArgsFrame() in pl-incl.h.
*/

test_arg_reuse :-
    run_tests([ arg_reuse
              ]).

:- set_prolog_flag(optimise, true).

app([], L, L).
app([H|T], L, [H|R]) :- app(T, L, R).

% clause 1 fails in the body after the head moved T0 into slot 0
rsk([V1-_|T0], V, T) :- V1 == V, rsk(T0, V, T).
rsk(L, _, L).

% clause 1 fails in the head after it moved T into slot 0
hf([_|T], b, R) :- hf(T, b, R).
hf(L, _, L).

% clause 1 fails after a nondeterministic body goal
db([_|T], R) :- member(X, [1,2,3]), X > 5, db(T, R).
db(L, L).

% garbage collection while the saved arguments are needed
gcp([_|T], R) :- garbage_collect, gcp_fail(T, R).
gcp(L, L).

gcp_fail(_, _) :- fail.

% garbage collection after an exit, before backtracking into the clause
% choicepoint.  Only the saved argument references [x,y].
gcc(R) :-
    gcc2([x,y], R),
    garbage_collect,
    R \== [y].

gcc2([_|T], R) :- gcc_id(T, R).
gcc2(L, L).

gcc_id(X, X).

% a variable whose first occurrence is in the body
bf(f(X), Y) :- atom_length(X, L), bf2(L, Y).

bf2(L, L).

% the debugger shows overwritten arguments as '<optimised>'
w([H|T], N, [H|R]) :- show(N), w(T, N, R).
w([], _, []).

show(N) :-
    (   N == 1
    ->  nb_getval(arg_reuse, D),
        D1 is D+1,
        nb_setval(arg_reuse, D1),
        (   D1 == 2
        ->  prolog_current_frame(F),
            prolog_frame_attribute(F, parent, P),
            prolog_frame_attribute(P, goal, QG),
            strip_module(QG, _, G),
            nb_setval(arg_reuse_goal, G)
        ;   true
        )
    ;   true
    ).

vm_code(Ref, PC, [I|T]) :-
    '$fetch_vm'(Ref, PC, NPC, I),
    !,
    vm_code(Ref, NPC, T).
vm_code(_, _, []).

parent_goal(G) :-
    nb_setval(arg_reuse, 0),
    w([a,b,c], 1, _),
    nb_getval(arg_reuse_goal, G).

% hl/2: H_LIST_FF builds the list for an unbound first argument.  X
% takes the slot of that argument, which must be bound first.

hl([X|Y], Z) :- atom(Z), hl2(X, Y, Z).

hl2(X, Y, Z) :- X = Z, Y = [].

% er/3: the compiler moves E = e(A,B) into the head, unifying the second
% argument.  B must not take the slot of the third argument, which is
% unified after the second.

er(T, E, r(T, E, C)) :- E = e(A, B), atom(A), er2(A, C, B).

er2(A, C, B) :- C = A-B.

:- set_prolog_flag(optimise, false).	% plunit skips tests if optimised

:- begin_tests(arg_reuse).

test(code, Moves == []) :-
    nth_clause(app(_,_,_), 2, Ref),
    vm_code(Ref, 0, Code),
    include([I]>>functor(I, l_var, _), Code, Moves).
test(app, L == [a,b,c]) :-
    app([a], [b,c], L).
test(app_split, Ls == [[]-[1,2], [1]-[2], [1,2]-[]]) :-
    findall(X-Y, app(X, Y, [1,2]), Ls).
test(body_fail, [L1, L2] == [[b-3], [b-1]]) :-
    once(rsk([a-1,a-2,b-3], a, L1)),
    once(rsk([b-1], a, L2)).
test(head_fail, L == [x,y]) :-
    hf([x,y], c, L).
test(deep_backtrack, L == [x,y]) :-
    db([x,y], L).
test(gc, L == [x,y]) :-
    gcp([x,y], L).
test(gc_choice, L == [x,y]) :-
    gcc(L).
test(body_firstvar, Y == 3) :-
    bf(f(abc), Y).
test(decompile, [H,B] =@= [app([X|T],L,[X|R]), app(T,L,R)]) :-
    nth_clause(app(_,_,_), 2, Ref),
    clause(QH, B, Ref),
    strip_module(QH, _, H).
test(optimised, G == w('<optimised>', 1, '<optimised>')) :-
    parent_goal(G).
test(debug, G =@= w([b,c], 1, [b|_])) :-
    setup_call_cleanup(debug, parent_goal(G), nodebug).
test(list_void, L == [a]) :-
    hl(L, a).
test(list_void_arg, true) :-
    hl(_, a).
test(list_attvar, [L == [a], X == a]) :-
    freeze(L, L = [X]),
    hl(L, a).
test(moved_unify, R == r(t, e(a,b), a-b)) :-
    er(t, e(a,b), R).

:- end_tests(arg_reuse).
