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


:- module(test_headsel,
          [ test_headsel/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(lists)).
:- use_module(library(vm)).

/** <module> Test clause selection on head patterns

See doc/vm/headsel.md.
*/

test_headsel :-
    run_tests([ head_pattern,
                head_select
              ]).

%!  pattern(+Head, +N, -Pattern) is det.
%
%   Pattern is the head pattern of the N-th clause of Head.

pattern(Head, N, Pattern) :-
    nth_clause(Head, N, Ref),
    '$head_pattern'(Ref, Pattern).

% Test predicates.  They are outside the unit, which has its own module.

p1(a, 1, [], f(x)).
p1([a|_], _, g(_, b), _).
p2(f(a, g(b, c)), [_|_], s(t(u(v)))).
p3(X, X, _).
p3(1.5, "s", 100000000000000000000).
p4(a) :- !, true.
p4(_) :- true, !.
p5(a, _) => true.
p5(X, _), atom(X) => true.
?=>(p5(a, _), true).
p6(_, _, _, _, _, _, _, a).
p7(X, Y) :- atom(X), integer(Y), !.
p7(X, Y) :- X == a, Y \== 1, !.
p7(f(X), _) :- callable(X), !.
p7(f([X|_]), _) :- var(X), number(X).
p7(X, _) :- is_list(X), !.

:- table w1/1.
w1(1).
w1(2).

:- begin_tests(head_pattern).

test(constants, P == head_pattern([exact],
                                  [ [1]-const(a), [2]-const(1),
                                    [3]-const([]),
                                    [4]-functor(f/1), [4,1]-const(x)
                                  ])) :-
    pattern(p1(_,_,_,_), 1, P).
test(list, P == head_pattern([exact],
                             [ [1]-functor('[|]'/2), [1,1]-const(a),
                               [3]-functor(g/2), [3,2]-const(b)
                             ])) :-
    pattern(p1(_,_,_,_), 2, P).
test(nested, P == head_pattern([],
                               [ [1]-functor(f/2), [1,1]-const(a),
                                 [1,2]-functor(g/2), [1,2,1]-const(b),
                                 [1,2,2]-const(c),
                                 [2]-functor('[|]'/2),
                                 [3]-functor(s/1), [3,1]-functor(t/1),
                                 [3,1,1]-functor(u/1)
                               ])) :-
    pattern(p2(_,_,_), 1, P).
test(repeated_var, P == head_pattern([], [])) :-
    pattern(p3(_,_,_), 1, P).
test(indirect, P == head_pattern([], [])) :-
    pattern(p3(_,_,_), 2, P).
test(commits, P == head_pattern([exact,commits], [[1]-const(a)])) :-
    pattern(p4(_), 1, P).
test(no_commit, P == head_pattern([exact], [])) :-
    pattern(p4(_), 2, P).
test(ssu, P == head_pattern([exact,commits,ssu], [[1]-const(a)])) :-
    pattern(p5(_,_), 1, P).
test(ssu_guard, P == head_pattern([exact,commits,ssu], [[1]-type([atom])])) :-
    pattern(p5(_,_), 2, P).
test(ssu_choice, P == head_pattern([exact,ssu], [[1]-const(a)])) :-
    pattern(p5(_,_), 3, P).
test(void_n, P == head_pattern([exact], [[8]-const(a)])) :-
    pattern(p6(_,_,_,_,_,_,_,_), 1, P).
test(type_guards, P == head_pattern([exact,commits],
                                    [ [1]-type([atom]),
                                      [2]-type([integer])
                                    ])) :-
    pattern(p7(_,_), 1, P).
test(eq_guards, P == head_pattern([exact,commits],
                                  [ [1]-eq(a), [2]-neq(1) ])) :-
    pattern(p7(_,_), 2, P).
test(approx_guard, P == head_pattern([exact,commits],
                                     [ [1]-functor(f/1),
                                       [1,1]-type_approx([atom,compound])
                                     ])) :-
    pattern(p7(_,_), 3, P).
test(nested_guards, P == head_pattern([exact],
                                      [ [1]-functor(f/1),
                                        [1,1]-functor('[|]'/2),
                                        [1,1,1]-type([var,attvar]),
                                        [1,1,1]-type([integer,rational,
                                                      float])
                                      ])) :-
    pattern(p7(_,_), 4, P).
test(no_guard, P == head_pattern([exact], [])) :-
    pattern(p7(_,_), 5, P).

:- end_tests(head_pattern).

%   Each sel_* predicate is defined twice: the copy called on/N uses the
%   head selection supervisor, off/N is created with the flag
%   head_selection set to false.  Both must give the same answers in the
%   same order and leave a choicepoint for at most the same calls.

%   Arithmetic guards are only compiled to A_<cmp>_VV and A_<cmp>_VI with
%   optimise=true.  The copies of these are defined at the end of this
%   file.

sel_optimised(s28).
sel_optimised(s29).
sel_optimised(s30).
sel_optimised(s31).
sel_optimised(s32).
sel_optimised(s33).
sel_optimised(s34).
sel_optimised(s35).
sel_optimised(s36).
sel_optimised(s37).
sel_optimised(s38).
sel_optimised(s39).

sel_clauses(s1, [ s1(a, x, 1), s1(a, y, 2), s1(b, _, 3), s1(f(z), w, 4),
                  s1(_, y, 5), s1(g(a, h(b)), _, 6), s1(g(a, h(c)), q, 7),
                  s1(g(_, k), _, 8), s1([a|_], _, 9), s1([], [], 10),
                  s1(1, 2, 11), s1(2, 1, 12)
                ]).
sel_clauses(s2, [ (s2(a, X) :- !, X = 1),
                  s2(b, 2),
                  (s2(X, Y) :- atom(X), !, Y = 3),
                  s2(_, 4)
                ]).
sel_clauses(s3, [ (s3(a, b) :- !),
                  (s3(f(a), g(_)) :- !),
                  s3(_, _)
                ]).
sel_clauses(s4, [ s4(a, b),
                  s4(_, _)
                ]).
sel_clauses(s5, [ (s5(X, R) :- var(X), !, R = var),
                  (s5(X, R) :- X == foo, !, R = foo),
                  (s5(X, R) :- atom(X), !, R = atom),
                  (s5(X, R) :- integer(X), !, R = int),
                  (s5(X, R) :- number(X), !, R = num),
                  (s5(X, R) :- string(X), !, R = string),
                  (s5(X, R) :- callable(X), !, R = callable),
                  (s5(X, R) :- compound(X), !, R = compound),
                  s5(_, other)
                ]).
sel_clauses(s6, [ (s6(X, Y) :- atom(X), !, Y = atom),
                  (s6(f(X), a) :- integer(X), !),
                  (s6(X, b) :- var(X), !),
                  (s6(g(X, Y), c) :- X == Y, !),
                  s6(_, other)
                ]).
sel_clauses(s8, [ (s8(_, R) :- R is 1),
                  (s8(0, R) :- R is 0)
                ]).
sel_clauses(s9, [ (s9(a, R) :- !, R is 1),
                  (s9(_, R) :- R is 2)
                ]).
sel_clauses(s10, [ s10(vc, [start_coord(vb,_), vb_v, lex(verb(_,_,_))]),
                   s10(vc, [vb_v, vgap, get_val]),
                   s10(vb, [start_coord(vb,en), vb_v, te, lex(compl(te))]),
                   s10(vc, [start_coord(v,_), lex(verb(_,_,_))])
                 ]).
sel_clauses(s11, [ s11(a, x, 1),			% mode(s11(+,?,-))
                   s11(b, y, 2),
                   s11(c, x, 3)
                 ]).
sel_clauses(s12, [ (s12(a, x, R) :- !, R = 1),
                   (s12(b, y, R) :- !, R = 2),
                   s12(_, z, 3)
                 ]).
sel_clauses(s13, Clauses) :-		% 16 clauses, all arguments split
    findall(s13(A,B,C,D,I),
            ( between(0, 15, I),
              findall(V, ( between(0, 3, K),
                           Bit is (I>>K) /\ 1,
                           atom_concat(v, Bit, V)
                         ), [A,B,C,D])
            ), Clauses).
sel_clauses(s15, [ (s15(log(U), D/U) :- !, D = d),
                   s15(_, other)
                 ]).
sel_clauses(s18, Clauses) :-		% s13 with a copy of the last argument
    sel_clauses(s13, Clauses13),
    maplist(s13_s18, Clauses13, Clauses).
sel_clauses(s16, [ s16(a, x, 1), s16(a, y, 2), s16(b, x, 3), s16(b, y, 4)
                 ]).
sel_clauses(s20, [ (s20(log(U), D/U) :- !, D = d),	% s15, not switching
                   s20(_, other)				% on argument 2
                 ]).
sel_clauses(s21, [ (s21(_, X) :- nonvar(X), !),
                   (s21(a, f(_)) :- !),
                   s21(_, g)
                 ]).
sel_clauses(s22, [ (s22(L, X), L = [H|_] => X = first(H)),	% SSU
                   (s22([], X) => X = nil),
                   (s22(L, X), var(L) => X = var),
                   (s22(f(A), X), atom(A) => X = fa(A)),
                   ?=>(s22(g(a,B), X), s22_g(B, X)),	% leaves a choice
                   (s22(h(B), X) => X = h(B)),		% X = h(B) is moved
                   (s22(k(a), X) => X = ka),		% k(b): no rule
                   ?=>(s22(m(B), X), s22_g(B, X)),	% no commit
                   (s22(g(_,_), X) => X = g2)
                 ]).
sel_clauses(s23, [ (s23(X, X, k, R) => R = same),	% SSU: unifying two
                   (s23(a, _, k, R) => R = a),		% unbound arguments
                   (s23(_, b, k, R) => R = b),		% fails
                   (s23(_, _, _, R) => R = other)
                 ]).
sel_clauses(s24, [ (s24(a, R) => R = 1),
                   (s24(X, R), atom(X) => R = 2),
                   (s24(_, R) => R = 3)
                 ]).
% Integer keys that do not fit in a 32-bit code (WASM): 2^25+1 has the
% same low 32 bits as 1 when tagged.  The atoms make the table hashed.
sel_clauses(s25, [ s25(1, one), s25(33554433, big), s25(-1, minus),
                   s25(-33554433, bigminus), s25(1073741824, two30),
                   s25(0, zero), s25(f(33554433), fbig),
                   (s25(X, R) :- X == 16777216, !, R = eq),
                   s25(a, a), s25(b, b), s25(c, c),
                   s25(_, other)
                 ]).
sel_clauses(s26, [ s26(1, one), s26(33554433, big), s26(_, other)
                 ]).			% as s25, linear table
sel_clauses(s27, [ s27(0), s27(1), s27(2), s27(3), s27(4)
                 ]).			% unbound: try all, plain choicepoint
sel_clauses(s19, [ s19(a, x, 1), s19(a, y, 2), s19(b, x, 3), s19(b, y, 4)
                 ]).
sel_clauses(s17, [ s17(a, x, 1), s17(a, y, 2), s17(b, x, 3), s17(b, y, 4)
                 ]).
sel_clauses(s7, [ (s7(X, Y, 1) :- X == a, Y \== b, !),
                  (s7(X, _, 2) :- X \== c, !),
                  s7(_, _, 3)
                ]).

sel_clauses(s28, [ (s28(X, Y, R) :- X =< Y, R = le),	% tak/4
                   (s28(X, Y, R) :- X > Y, R = gt)
                 ]).
sel_clauses(s29, [ (s29(N, R) :- N < 0, R = neg),
                   (s29(N, R) :- N =:= 0, R = zero),
                   (s29(N, R) :- N > 0, N =< 9, R = digit),
                   (s29(N, R) :- N >= 10, R = big),
                   (s29(N, R) :- N =\= 5, R = not5)
                 ]).
sel_clauses(s30, [ (s30(X, Y, R) :- X > 0, Y > 0, R = a), % X > 0 may raise:
                   (s30(_, Y, R) :- Y =< 0, R = b)	  % Y > 0 not used
                 ]).
sel_clauses(s31, [ (s31(X, Y, R) :- X > 0, atom(Y), R = a),
                   s31(_, _, b)
                 ]).
sel_clauses(s32, [ (s32(X, R) :- X < 5, !, R = small),
                   s32(_, big)
                 ]).
sel_clauses(s33, [ (s33(f(X), R) :- X > 0, R = pos),
                   (s33(f(X), R) :- X =< 0, R = nonpos),
                   s33(g, g)
                 ]).
sel_clauses(s34, [ (s34(X, Y, R) :- X < Y, R = lt),
                   (s34(X, Y, R) :- Y < X, R = gt),
                   (s34(X, Y, R) :- X =:= Y, R = eq)
                 ]).
sel_clauses(s36, [ s36(0, zero),			% keys decide guards
                   s36(1, one),
                   (s36(N, R) :- N > 0, R = pos),
                   (s36(N, R) :- N < 0, R = neg)
                 ]).
sel_clauses(s37, [ (s37(N, R) :- N < 0, R = neg),	% s29 without overlap
                   (s37(N, R) :- N =:= 0, R = zero),
                   (s37(N, R) :- N > 0, N =< 9, R = digit),
                   (s37(N, R) :- N >= 10, R = big)
                 ]).
sel_clauses(s38, [ s38(X, X, same),		% as term_add/3 of poly_10:
                   (s38(X, Y, R) :- X < Y, !, R = lt), % never one clause
                   s38(_, _, other)
                 ]).
sel_clauses(s39, [ (s39(N, R) :- N =< 5, !, R = small), % N >= 6 is certain
                   (s39(N, R) :- N >= 6, !, R = big),	  % if N =< 5 fails
                   s39(_, other)
                 ]).
sel_clauses(s35, [ (s35(X, X, R) :- X > 0, R = pos),
                   s35(_, _, other)
                 ]).

s22_g(B, g(B)).

s13_s18(H13, H) :-
    H13 =.. [s13|Args],
    last(Args, I),
    append(Args, [I], Args18),
    H =.. [s18|Args18].

term_expansion(sel_preds, Clauses) :-
    findall(C, ( sel_clauses(P, Cs),
                 \+ sel_optimised(P),
                 member(Copy, [on, off]),
                 member(C0, Cs),
                 rename(C0, Copy, C)
               ), Clauses).

term_expansion(sel_preds_optimised, Clauses) :-
    findall(C, ( sel_optimised(P),
                 sel_clauses(P, Cs),
                 member(Copy, [on, off]),
                 member(C0, Cs),
                 rename(C0, Copy, C)
               ), Clauses).

rename((H0 :- B), Copy, (H :- B)) :-
    !,
    rename(H0, Copy, H).
rename((H0 => B), Copy, (H => B)) :-
    !,
    rename(H0, Copy, H).
rename(?=>(H0, B), Copy, ?=>(H, B)) :-
    !,
    rename(H0, Copy, H).
rename((H0, G), Copy, (H, G)) :-		% SSU Head, Guard
    !,
    rename(H0, Copy, H).
rename(H0, Copy, H) :-
    H0 =.. [Name0|Args],
    atomic_list_concat([Name0, '_', Copy], Name),
    H =.. [Name|Args].

sel_preds.

:- mode(s11_on(+,?,-)).

sel_calls(s1, [ s1(_,_,_), s1(a,_,_), s1(a,x,_), s1(a,y,_), s1(b,q,_),
                s1(c,_,_), s1(_,y,_), s1(f(z),_,_), s1(f(_),w,_),
                s1(g(a,h(b)),_,_), s1(g(a,h(_)),q,_), s1(g(a,k),z,_),
                s1(g(b,_),_,_), s1([a,b],_,_), s1([b],_,_), s1([],_,_),
                s1(1,_,_), s1(2,1,_), s1(3,_,_), s1(1.0,_,_), s1("a",_,_),
                s1(F,_,_)-freeze(F, true), s1(F,y,_)-freeze(F, F \== a),
                s1(g(F,_),_,_)-freeze(F, F == a)
              ]).
sel_calls(s2, [ s2(a,_), s2(b,_), s2(c,_), s2(1,_), s2(_,_), s2(a,4),
                s2(F,_)-freeze(F, true)
              ]).
sel_calls(s4, [ s4(a,b), s4(X,X), s4(_,_) ]).
sel_calls(s5, [ s5(_,_), s5(foo,_), s5(bar,_), s5([],_), s5(1,_),
                s5(100000000000000000000,_), s5(1.0,_), s5("s",_),
                s5(f(x),_), s5([a],_), s5(foo,atom), s5(F,_)-freeze(F, true)
              ]).
sel_calls(s6, [ s6(Z,Z), s6(f(Z),Z), s6(f(1),_), s6(f(1),a), s6(f(x),_),
                s6(_,_), s6(foo,_), s6(_,b), s6(g(X,X),_), s6(g(a,_),_),
                s6(g(X,Y),Y), s6(F,b)-freeze(F, true),
                s6(f(F),_)-freeze(F, true)
              ]).
sel_calls(s7, [ s7(a,b,_), s7(a,c,_), s7(a,_,_), s7(c,_,_), s7(_,_,_),
                s7(d,b,_), s7(X,X,_), s7(a,b,1), s7(a,c,2), s7(c,c,3),
                s7(F,_,_)-freeze(F, true), s7(a,F,_)-freeze(F, true)
              ]).
sel_calls(s8, [ s8(0,_), s8(1,_), s8(_,_), s8(a,_), s8(f(0),_), s8(0,0),
                s8(F,_)-freeze(F, true), s8(F,_)-freeze(F, F == 0)
              ]).
sel_calls(s9, [ s9(a,_), s9(b,_), s9(_,_), s9(f(a),_), s9(a,2),
                s9(F,_)-freeze(F, true), s9(F,_)-freeze(F, F \== a)
              ]).
sel_calls(s10, [ s10(vc,[vb_v,vgap,get_val]), s10(vc,[vb_v,x]),
                 s10(vc,[start_coord(v,a),lex(verb(a,b,c))]), s10(vc,_),
                 s10(vc,[start_coord(_,_)|_]), s10(_,[vb_v|_]), s10(np,_),
                 s10(_,_), s10(F,_)-freeze(F, true)
               ]).
sel_calls(s11, [ s11(a,_,_), s11(b,x,_), s11(_,x,_), s11(_,_,_), s11(c,x,3),
                 s11(F,x,_)-freeze(F, true)
               ]).
sel_calls(s12, [ s12(a,x,_), s12(b,_,_), s12(_,x,_), s12(_,z,_), s12(a,z,_),
                 s12(F,x,_)-freeze(F, true), s12(F,z,_)-freeze(F, F == b)
               ]).
sel_calls(s13, [ s13(_,_,_,_,7), s13(_,_,_,_,_), s13(v1,_,_,_,_),
                 s13(_,v0,_,v1,_), s13(_,_,v1,_,5), s13(_,_,_,_,16),
                 s13(F,_,_,_,3)-freeze(F, true)
               ]).
sel_calls(s16, [ s16(_,_,_), s16(a,_,_), s16(a,y,_), s16(_,y,_), s16(_,_,3),
                 s16(F,y,_)-freeze(F, true)
               ]).
sel_calls(s18, [ s18(v0,v0,v0,v0,0,_), s18(_,_,_,_,7,_), s18(v1,_,_,_,_,7) ]).
sel_calls(s20, [ s20(log(a),_), s20(log(a),F)-freeze(F, F \= _/_),
                 s20(log(a),x), s20(log(R),R), s20(x,_)
               ]).
sel_calls(s21, [ s21(a,_), s21(a,F)-freeze(F, F \= f(_)), s21(a,F)-freeze(F, true),
                 s21(b,_), s21(a,g), s21(_,_), s21(a,f(x))
               ]).
sel_calls(s22, [ s22([a],_), s22([],_), s22(_,_), s22(f(b),_), s22(f(1),_),
                 s22(f(_),_), s22(g(a,1),_), s22(g(b,1),_), s22(g(_,1),_),
                 s22(foo,_), s22([a],first(a)), s22([a],first(b)),
                 s22(g(a,1),g(1)), s22(h(1),_), s22(h(1),h(1)), s22(h(1),h(2)),
                 s22(k(a),_), s22(k(b),_), s22(k(_),_), s22(m(1),_),
                 s22(F,_)-freeze(F, true), s22(F,_)-freeze(F, F = [_])
               ]).
sel_calls(s23, [ s23(_,_,k,_), s23(_,_,j,_), s23(A,A,k,_), s23(a,a,k,_),
                 s23(a,b,k,_), s23(f(_),f(_),k,_), s23(a,a,k,other)
               ]).
sel_calls(s24, [ s24(a,_), s24(b,_), s24(1,_), s24(_,_), s24(a,2) ]).
sel_calls(s25, [ s25(1,_), s25(33554433,_), s25(-1,_), s25(-33554433,_),
                 s25(1073741824,_), s25(0,_), s25(f(33554433),_),
                 s25(f(1),_), s25(16777216,_), s25(a,_), s25(c,_), s25(d,_),
                 s25(2,_), s25(_,_), s25(F,_)-freeze(F, true)
               ]).
sel_calls(s26, [ s26(1,_), s26(33554433,_), s26(2,_), s26(_,_) ]).
sel_calls(s27, [ s27(_), s27(3), s27(a) ]).
sel_calls(s28, [ s28(1,2,_), s28(2,1,_), s28(2,2,_), s28(a,1,_), s28(1,a,_),
                 s28(1.5,1,_), s28(1,1.0,_), s28(_,1,_), s28(X,X,_),
                 s28(100000000000000000000,1,_)
               ]).
sel_calls(s29, [ s29(-3,_), s29(0,_), s29(5,_), s29(7,_), s29(9,_),
                 s29(10,_), s29(100000000000000000000,_), s29(2.0,_),
                 s29(a,_), s29(_,_), s29(5,digit), s29(4,not5)
               ]).
sel_calls(s30, [ s30(a,-1,_), s30(1,-1,_), s30(-1,1,_), s30(1,1,_),
                 s30(1,a,_)
               ]).
sel_calls(s31, [ s31(a,1,_), s31(1,1,_), s31(1,x,_), s31(-1,x,_) ]).
sel_calls(s32, [ s32(1,_), s32(7,_), s32(5,_), s32(a,_), s32(_,_),
                 s32(1,big)
               ]).
sel_calls(s33, [ s33(f(1),_), s33(f(0),_), s33(f(a),_), s33(g,_),
                 s33(_,_), s33(f(_),_), s33(f(1),nonpos)
               ]).
sel_calls(s34, [ s34(1,2,_), s34(2,1,_), s34(2,2,_), s34(1,2.0,_),
                 s34(a,b,_), s34(3,_,_)
               ]).
sel_calls(s36, [ s36(0,_), s36(1,_), s36(2,_), s36(-1,_), s36(a,_), s36(_,_),
                 s36(1,pos)
               ]).
sel_calls(s37, [ s37(-3,_), s37(0,_), s37(5,_), s37(9,_), s37(10,_),
                 s37(2.0,_), s37(a,_), s37(_,_)
               ]).
sel_calls(s38, [ s38(1,1,_), s38(1,2,_), s38(2,1,_), s38(a,1,_) ]).
sel_calls(s39, [ s39(5,_), s39(6,_), s39(a,_), s39(5.5,_), s39(6,other) ]).
sel_calls(s35, [ s35(1,1,_), s35(1,2,_), s35(-1,-1,_), s35(_,3,_),
                 s35(3,_,_), s35(X,X,_)
               ]).
sel_calls(s19, [ s19(_,_,_), s19(a,x,_), s19(_,y,_), s19(_,_,4) ]).
sel_calls(s17, [ s17(a,_,_), s17(_,_,_), s17(a,y,_), s17(_,y,_), s17(_,_,3),
                 s17(F,y,_)-freeze(F, true)
               ]).
sel_calls(s15, [ s15(log(a),_), s15(log(a),d/a), s15(log(a),x), s15(x,_),
                 s15(_,_), s15(log(R),R)
               ]).
sel_calls(s3, [ s3(X,X), s3(a,_), s3(_,b), s3(_,_), s3(a,c), s3(f(X),X),
                s3(f(X),g(X)), s3(f(_),g(_)), s3(_,g(_)),
                s3(F,b)-freeze(F, F == z), s3(F,_)-freeze(F, true)
              ]).

%   answers(+Copy, +Call, -Answers, -Det)

answers(Copy, Call0, Answers, Det) :-
    copy_term(Call0, Call1),
    instance(Copy, Call1, Template, Goal),
    catch(findall(Template, Goal, Answers), error(E, _),
          error_kind(E, Answers)),
    copy_term(Call0, Call2),
    instance(Copy, Call2, _, Goal2),
    (   catch(call_cleanup(Goal2, Det0 = true), error(_, _), Det0 = error)
    ->  ( Det0 == true -> Det = true ; Det = Det0 )
    ;   Det = fail
    ).

error_kind(E, error(Name/Arity)) :-	% the context names s<N>_on or _off
    functor(E, Name, Arity).

instance(Copy, Call0-Freeze, Call0, (Freeze, Call)) :-
    !,
    rename(Call0, Copy, Call).
instance(Copy, Call0, Call0, Call) :-
    rename(Call0, Copy, Call).

same_answers(Pred, Call) :-
    sel_calls(Pred, Calls),
    member(Call, Calls),
    answers(off, Call, Off, DetOff),
    answers(on, Call, On, DetOn),
    \+ ( On =@= Off,
          ( DetOn == DetOff ; DetOn == true )
        ).

:- begin_tests(head_select).

test(supervisor, Op == s_hsel_switch) :-
    s1_on(a, x, _),
    '$fetch_vm'(s1_on(_,_,_), 0, _, VMI),
    functor(VMI, Op, _).
test(wrapper, VMI = s_tabled(_,_,table)) :-
    once(w1(_)),
    '$fetch_vm'(w1(_), 0, _, VMI).
test(wrapped, Op == s_hsel_switch) :-	% not rebuilt: switch on all args
    once(w1(_)),
    '$fetch_vm'(w1(_), 0, _, s_tabled(_, Closure, _)),
    '$fetch_vm'(Closure, 0, _, VMI),
    functor(VMI, Op, _).
test(fetch_switch, Path-Keys == [1]-[1,2,[],a,b,'[|]'/2,f/1,g/2]) :-
    s1_on(a, x, _),
    '$fetch_vm'(s1_on(_,_,_), 0, _, s_hsel_switch(Path, Cases)),
    assertion(memberchk(var-_, Cases)),
    assertion(memberchk(attvar-_, Cases)),
    assertion(memberchk(default-_, Cases)),
    findall(K, member(key(K)-_, Cases), Keys0),
    msort(Keys0, Keys).
test(fetch_classes, Classes == [atom,blob,integer,rational,float,string,
                                compound]) :-
    s5_on(a, _),
    '$fetch_vm'(s5_on(_,_), 0, _, s_hsel_switch(_, Cases)),
    findall(C, member(class(C)-_, Cases), Classes).
test(budget, Leaves == [s_trustme(C2), s_trustme(C4), s_trustme(C1)]) :-
    s10_on(vc, [vb_v,vgap,get_val]),	% bound branches get the switches
    Head = s10_on(_,_),			% before the unbound ones
    findall(C, nth_clause(Head, _, C), [C1,C2,_,C4]),
    maplist(hsel_leaf(Head),
            [ s10_on(vc, [vb_v,x]),
              s10_on(vc, [start_coord(v,a),x]),
              s10_on(vc, [start_coord(vb,a),x])
            ], Leaves).
test(mode_bound, Leaves == [s_hsel_try(C1, C2, [C3]), s_trustme(C1)]) :-
    once(s11_on(_, x, _)),		% unbound + argument: no subtree
    Head = s11_on(_,_,_),
    findall(C, nth_clause(Head, _, C), [C1,C2,C3]),
    maplist(hsel_leaf(Head), [s11_on(_,y,_), s11_on(a,_,_)], Leaves).
test(attvar_leaf, Leaf == s_hsel_try(C1, C2, [C3])) :-
    s12_on(a, x, _),			% attributed: leaf, not a subtree
    Head = s12_on(_,_,_),
    findall(C, nth_clause(Head, _, C), [C1,C2,C3]),
    freeze(F, true),
    hsel_leaf(Head, s12_on(F,y,_), Leaf).
test(mode_threads, [ [Before, Wrong, After] == [wait, [], rebuilt],
                     condition(current_prolog_flag(threads, true))
                   ]) :-
    ignore(s14(v0,v0,v0,v0,_)),		% tree waits for argument 5
    mode_waits(Before),
    findall(Id, ( between(1, 4, I),
                  thread_create(mode_thread(I), Id, [])
                ), Ids),
    maplist(thread_join, Ids, Rs),
    exclude(==(true), Rs, Wrong),
    mode_waits(After).
test(occurs_leaf, Leaves == [s_trustme(C1), s_hsel_try(C1, C2, [])]) :-
    s15_on(log(a), d/a),		% repeated U in the unbound argument
    Head = s15_on(_,_),
    findall(C, nth_clause(Head, _, C), [C1,C2]),
    maplist(occurs_leaf(Head, s15_on(log(a),_)), [false, true], Leaves).
test(mode_first, [Before, After] == [s_hsel_wait, s_hsel_switch]) :-
    Head = s16_on(_,_,_),		% first call binds nothing: wait
    once(s16_on(_, _, _)),
    '$fetch_vm'(Head, 0, _, VMI0), functor(VMI0, Before, _),
    forall(between(1, 8, _), once(s16_on(a, _, _))),
    '$fetch_vm'(Head, 0, _, VMI1), functor(VMI1, After, _).
test(mode_wait, [Before, After] == [wait([2,3], s_hsel_try(C1, C2, [])),
                                    s_trustme(C2)]) :-
    Head = s17_on(_,_,_),		% only switch on arguments calls bind
    once(s17_on(a, _, _)),
    findall(C, nth_clause(Head, _, C), [C1,C2|_]),
    hsel_leaf(Head, s17_on(a, y, _), Before),
    forall(between(1, 8, _), once(s17_on(a, y, _))),
    hsel_leaf(Head, s17_on(a, y, _), After).
test(wait_static, R-Det == 1-true) :-
    once(s19_on(_, _, _)),		% waits for both: S_STATIC runs a(x)
    call_cleanup(s19_on(a, x, R), Det = true).
test(wait_trust, Leaf == wait([2], s_trustme(C1))) :-
    once(s20_on(log(a), _)),		% after the wait, argument 2 is unbound
    nth_clause(s20_on(_,_), 1, C1),
    hsel_leaf(s20_on(_,_), s20_on(log(a), _), Leaf).
test(wait_fused, [WOC, W] == [s_hsel_wtrust_oc([2],C1,0),
                               s_hsel_wtrust([2],C2,0)]) :-
    once(s20_on(log(a), _)),		% a wait for a leaf of one clause
    once(s21_on(a, _)),
    nth_clause(s20_on(_,_), 1, C1),
    nth_clause(s21_on(_,_), 2, C2),
    fetch_vm(s20_on(_,_), 5, _, s_hsel_wtrust_oc(A1,_,X1,J1)),
    fetch_vm(s21_on(_,_), 5, _, s_hsel_wtrust(A2,_,X2,J2)),
    WOC = s_hsel_wtrust_oc(A1,X1,J1),
    W = s_hsel_wtrust(A2,X2,J2).
test(wait_occurs, L == [other]) :-
    once(s20_on(log(a), _)),		% S_HSEL_WTRUST_OC
    setup_call_cleanup(set_prolog_flag(occurs_check, true),
                       findall(R, s20_on(log(R), R), L),
                       set_prolog_flag(occurs_check, false)).
test(ssu_var, Leaf == s_ssu_trustme(C3)) :-
    s22_on([a], _),			% SSU: clauses that bind L are out
    nth_clause(s22_on(_,_), 3, C3),
    hsel_leaf(s22_on(_,_), s22_on(_,_), Leaf).
test(ssu_commit, Leaves == [s_ssu_trustme(C1), s_ssu_trustme(C2)]) :-
    s24_on(a, _),			% => and Guard => commit
    findall(C, nth_clause(s24_on(_,_), _, C), [C1,C2,_]),
    maplist(hsel_leaf(s24_on(_,_)), [s24_on(a,_), s24_on(b,_)], Leaves).
test(ssu_outer_choice, L == [1-1, 2-1]) :-
    s24_on(a, _),			% S_SSU_TRUSTME: no choicepoint of
    findall(X-R,			% its own for the commit
            ( V = _, member(X, [1,2]), V = X, s24_on(a, R) ),
            L).
test(ssu_debug, R == 1) :-
    s24_on(a, _),
    setup_call_cleanup(debug, s24_on(a, R), nodebug).
test(ssu_det, Det == true) :-
    s24_on(a, _),
    call_cleanup(s24_on(a, _), Det = true).
test(wait_attvar, Leaves == [ wait([2], s_trustme(C2)),
                             wait([2], s_hsel_try(C2, C3, []))
                           ]) :-
    once(s21_on(a, _)),			% binding an attvar may fail
    findall(C, nth_clause(s21_on(_,_), _, C), [_,C2,C3]),
    freeze(F, true),
    maplist(hsel_leaf(s21_on(_,_)), [s21_on(a, _), s21_on(a, F)], Leaves).
test(mode_wait_leaf, Leaf = wait([6], s_hsel_try(_,_,_))) :-
    Head = s18_on(_,_,_,_,_,_),		% waits for argument 6
    s18_on(v0, v0, v0, v0, 0, _),
    hsel_leaf(Head, s18_on(_,_,_,_,7,_), Leaf).
test(occurs_check, L == [other]) :-
    s15_on(log(a), _),
    setup_call_cleanup(set_prolog_flag(occurs_check, true),
                       findall(R, s15_on(log(R), R), L),
                       set_prolog_flag(occurs_check, false)).
test(fetch_try) :-
    s1_on(a, x, _),
    supervisor(s1_on(_,_,_), VMIs),
    findall(C, nth_clause(s1_on(_,_,_), _, C), Cs),
    nth1(1, Cs, C1), nth1(2, Cs, C2), nth1(3, Cs, C3), nth1(5, Cs, C5),
    nth1(6, Cs, C6), nth1(8, Cs, C8), nth1(9, Cs, C9), nth1(10, Cs, C10),
    assertion(memberchk(s_hsel_try(C1, C2, [C5]), VMIs)),
    assertion(memberchk(s_hsel_try(C3, C6, [C8, C9, C10]), VMIs)).
test(vm_list) :-
    s1_on(a, x, _),
    with_output_to(string(S), vm_list(s1_on/3)),
    assertion(sub_string(S, _, _, _, "s_hsel_switch([1],['L1'=[var,attvar],")),
    assertion(sub_string(S, _, _, _, ":    3 s_hsel_switch([2],")),
    assertion(sub_string(S, _, _, _, "s_trustme(clause(1))")),
    assertion(sub_string(S, _, _, _,
                         "s_hsel_try(clause(1),clause(2),[clause(5)])")),
    assertion(sub_string(S, _, _, _, "s_hsel_wait([3],")).
test(vm_list_labels, Missing == []) :-
    s1_on(a, x, _),
    missing_labels(s1_on/3, Missing).
test(vm_list_back_labels, Missing == []) :-
    once(s20_on(log(a), _)),		% S_HSEL_WAIT jumps back to a leaf
    missing_labels(test_headsel:s20_on/2, Missing).
test(no_supervisor, Op == s_static) :-
    setup_call_cleanup(set_prolog_flag(head_selection, false),
                       once(s1_off(a, x, _)),
                       set_prolog_flag(head_selection, true)),
    '$fetch_vm'(s1_off(_,_,_), 0, _, VMI),
    functor(VMI, Op, _).
test(same, Wrong == []) :-
    setup_call_cleanup(set_prolog_flag(head_selection, false),
                       forall(sel_clauses(P, _),
                              ( sel_calls(P, [C|_]),
                                answers(off, C, _, _))),
                       set_prolog_flag(head_selection, true)),
    findall(P-C, ( sel_clauses(P, _), same_answers(P, C) ), Wrong).
test(det, Det == [true,true,true,true,true,true,true,true,true,true]) :-
    findall(D, ( member(C, [ s1(a,x,_), s1(b,q,_), s1(f(z),w,_),
                             s1(g(a,h(c)),q,_), s1([],[],_), s1(2,1,_),
                             s8(1,_), s8(f(0),_),
                             % bound branches get the budget first
                             s10(vc,[vb_v,vgap,get_val]),
                             s10(vc,[start_coord(v,a),lex(verb(a,b,c))])
                           ]),
                 answers(on, C, _, D)
               ), Det).
test(commit) :-
    s2_on(a, _),
    forall(between(1, 8, _), s3_on(a, b)), % `same` called s3_on(X,X) first
    assertion(trusts_first(s2_on(_,_))),
    assertion(trusts_first(s3_on(_,_))).
test(no_commit) :-
    once(s4_on(a, b)),
    assertion(\+ trusts_first(s4_on(_,_))).
test(guard_det, Det == [true,true,true,true,true,true,true,true]) :-
    findall(D, ( member(C, [ s5(foo,_), s5(bar,_), s5(1,_), s5(1.0,_),
                             s5("s",_), s5([],_), s6(f(1),_), s7(a,c,_)
                           ]),
                 answers(on, C, _, D)
               ), Det).
test(key_switch, [Var,AttVar,Key] == [Both,Both,Both]) :-
    once(s8_on(0, _)),
    once('$fetch_vm'(s8_on(_,_), 0, End, VMI)),
    VMI = s_hsel_key([1], [var-Var, attvar-AttVar, key(0)-Key, default-Other]),
    nth_clause(s8_on(_,_), 1, C1),
    nth_clause(s8_on(_,_), 2, C2),
    BothPC is End+Var, OtherPC is End+Other,
    once(fetch_vm(s8_on(_,_), BothPC, _, s_hsel_try(C1, C2, []))),
    once('$fetch_vm'(s8_on(_,_), OtherPC, _, s_trustme(C1))),
    Both = Var.
test(type_switch, Switches == 1) :-
    s5_on(a, _),
    supervisor(s5_on(_,_), VMIs),
    aggregate_all(count, member(s_hsel_switch(_,_), VMIs), Switches),
    nth_clause(s5_on(_,_), 7, C7),
    nth_clause(s5_on(_,_), 8, C8),
    assertion(memberchk(s_hsel_try(C7, C8, []), VMIs)).
test(shared_leaves, Dupl == []) :-
    findall(P-Leaf,
            ( sel_clauses(P, _),
              sel_calls(P, [C|_]),
              answers(on, C, _, _),
              functor(C, Name, Arity),
              atom_concat(Name, '_on', NameOn),
              functor(Head, NameOn, Arity),
              supervisor(Head, VMIs),
              msort(VMIs, Sorted),
              append(_, [Leaf,Leaf|_], Sorted),
              leaf(Leaf)
            ), Dupl).
test(reload, Ops-Old-New ==
     [s_hsel_switch,s_static,s_hsel_switch]-[a-1,b-2,c-3]-[a-1,b-2,c-4]) :-
    tmp_file_stream(text, File, S0), close(S0),
    setup_call_cleanup(
        set_prolog_gc_thread(false),
        reload(File, Ops, Old, New),
        ( set_prolog_gc_thread(true),
          delete_file(File) )).

test(reload_same, Op == s_hsel_switch) :-
    tmp_file_stream(text, File, S0), close(S0),
    call_cleanup(reload_same(File, Op), delete_file(File)).

test(reload_hidden, Seen == []) :-
    tmp_file_stream(text, File, S0), close(S0),
    call_cleanup(reload_hidden(File, Seen), delete_file(File)).

%   reload_hidden(+File, -Seen)
%
%   Reload rl/2, removing rl(c,3).  A directive calls rl/2 through go/0
%   while it is reloading.  The loading thread no longer sees rl(c,3),
%   although the tree created before the reload trusts it for rl(c,_).

reload_hidden(File, Seen) :-
    M = hsel_reload_hidden,
    write_rl(File, M, 3),
    load_files(File, []),
    rl_op(M, s_hsel_switch),
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, ":- module(~q, []).~n\c
                     rl(a, 1).~nrl(b, 2).~n\c
                     go :- findall(Y, rl(c, Y), L),~n\c
                     \tnb_setval(hsel_reload_seen, L).~n\c
                     :- go.~n", [M]),
        close(Out)),
    load_files(File, [if(true)]),
    nb_getval(hsel_reload_seen, Seen).

%   reload_same(+File, -Op)
%
%   Reload rl/2 without changing its clauses.  The directive added to
%   the file calls rl/2 through go/0 while it is reloading, which creates
%   a supervisor without head selection.  After the reload, rl/2 must be
%   clean (P_RELOADING cleared) and use head selection again.

reload_same(File, Op) :-
    M = hsel_reload_same,
    write_rl(File, M, 3),
    load_files(File, []),
    setup_call_cleanup(
        open(File, append, Out),
        format(Out, "go :- rl(b, _).~n:- go.~n", []),
        close(Out)),
    load_files(File, [if(true)]),
    rl_op(M, Op).

%   reload(+File, -Ops, -Old, -New)
%
%   Reload rl/2 with a changed clause while a goal on it runs.  Until that goal is gone and
%   the old clause is reclaimed, rl/2 cannot use head selection.  Then,
%   it must use it again.  The old goal sees the old clauses.

reload(File, [A,B,C], Old, New) :-
    M = hsel_reload,
    write_rl(File, M, 3),
    load_files(File, []),
    rl_op(M, A),
    findall(X-Y, ( M:rl(X, Y),
                   (   X == a
                   ->  write_rl(File, M, 4),
                       load_files(File, [if(true)]),
                       rl_op(M, B0),
                       nb_setval(hsel_reload, B0)
                   ;   true
                   )
                 ), Old),
    nb_getval(hsel_reload, B),
    garbage_collect_clauses,
    rl_op(M, C),
    findall(X-Y, M:rl(X, Y), New).

write_rl(File, M, C) :-
    setup_call_cleanup(
        open(File, write, Out),
        format(Out, ":- module(~q, []).~n\c
                     rl(a, 1).~nrl(b, 2).~nrl(c, ~q).~n", [M, C]),
        close(Out)).

rl_op(M, Op) :-
    M:rl(b, _),
    '$fetch_vm'(M:rl(_,_), 0, _, VMI),
    functor(VMI, Op, _).

label_digits([H|T]) --> [H], { code_type(H, digit) }, !, label_digits(T).
label_digits([]) --> [].

%   occurs_leaf(+Head, +Call, +OccursCheck, -Leaf)

occurs_leaf(Head, Call, OC, Leaf) :-
    current_prolog_flag(occurs_check, Old),
    setup_call_cleanup(set_prolog_flag(occurs_check, OC),
                       hsel_leaf(Head, Call, Leaf),
                       set_prolog_flag(occurs_check, Old)).

mode_waits(State) :-
    hsel_leaf(s14(_,_,_,_,_), s14(_,_,_,_,7), Leaf),
    (   Leaf = wait(_,_)
    ->  State = wait
    ;   State = rebuilt
    ).

%   mode_thread(+I)
%
%   Call s14/5, a copy of s13 without other users, concurrently with
%   the last argument bound, such that its tree is rebuilt for this
%   mode while the threads run it.  Check the answers.

mode_thread(I) :-
    forall(between(1, 1500, _),
           ( findall(A-B-C-D, s14(A,B,C,D,I), [Answer]),
             Expected is I,
             findall(X, ( between(0, 3, K),
                          Bit is (Expected>>K) /\ 1,
                          atom_concat(v, Bit, X)
                        ), [A0,B0,C0,D0]),
             Answer == A0-B0-C0-D0
           )).

term_expansion(s14_clauses, Clauses) :-
    sel_clauses(s13, Clauses0),
    maplist(s14_clause, Clauses0, Clauses).

s14_clause(s13(A,B,C,D,I), s14(A,B,C,D,I)).

s14_clauses.

%   hsel_leaf(+Head, +Call, -Leaf)
%
%   Follow Call through the head selection tree of Head to its leaf.

hsel_leaf(Head, Call, Leaf) :-
    hsel_leaf(Head, Call, 0, Leaf).

hsel_leaf(Head, Call, PC, Leaf) :-
    fetch_vm(Head, PC, NPC, VMI),
    (   supervisor_prefix(VMI)
    ->  hsel_leaf(Head, Call, NPC, Leaf)
    ;   hsel_switch(VMI, Path, Cases)
    ->  hsel_subterm(Path, Call, T),
        hsel_case(T, Cases, Offset),
        PC1 is NPC+Offset,
        hsel_leaf(Head, Call, PC1, Leaf)
    ;   VMI = s_hsel_occurs(NoCheck, Check)
    ->  current_prolog_flag(occurs_check, OC),
        (   OC == false
        ->  Offset = NoCheck
        ;   Offset = Check
        ),
        PC1 is NPC+Offset,
        hsel_leaf(Head, Call, PC1, Leaf)
    ;   VMI = s_hsel_wait(Args, _, VarOffset, AttVarOffset)
    ->  Leaf = wait(Args, Leaf1),
        (   member(A, Args), arg(A, Call, T), attvar(T)
        ->  Offset = AttVarOffset
        ;   Offset = VarOffset
        ),
        PC1 is NPC+Offset,
        hsel_leaf(Head, Call, PC1, Leaf1)
    ;   VMI = s_hsel_wtrust(Args, _, Clause, AttVarOffset)
    ->  Leaf = wait(Args, Leaf1),
        (   member(A, Args), arg(A, Call, T), attvar(T)
        ->  PC1 is NPC+AttVarOffset,
            hsel_leaf(Head, Call, PC1, Leaf1)
        ;   Leaf1 = s_trustme(Clause)
        )
    ;   VMI = s_hsel_wtrust_oc(Args, _, Clause, AttVarOffset)
    ->  Leaf = wait(Args, Leaf1),
        (   member(A, Args), arg(A, Call, T), attvar(T)
        ->  PC1 is NPC+AttVarOffset,
            hsel_leaf(Head, Call, PC1, Leaf1)
        ;   current_prolog_flag(occurs_check, false)
        ->  Leaf1 = s_trustme(Clause)
        ;   hsel_leaf(Head, Call, NPC, Leaf1)
        )
    ;   Leaf = VMI
    ).

supervisor_prefix(s_ssu_det).
supervisor_prefix(s_det).
supervisor_prefix(s_mqual(_)).
supervisor_prefix(s_lmqual(_)).

hsel_switch(s_hsel_switch(Path, Cases), Path, Cases).
hsel_switch(s_hsel_key(Path, Cases), Path, Cases).

hsel_subterm([], T, T).
hsel_subterm([A|As], T0, T) :-
    arg(A, T0, T1),
    hsel_subterm(As, T1, T).

hsel_case(T, Cases, Offset) :-
    (   attvar(T)
    ->  memberchk(attvar-Offset, Cases)
    ;   var(T)
    ->  memberchk(var-Offset, Cases)
    ;   compound(T)
    ->  compound_name_arity(T, Name, Arity),
        hsel_case_key(Name/Arity, compound, Cases, Offset)
    ;   atom(T)
    ->  hsel_case_key(T, atom, Cases, Offset)
    ;   integer(T)
    ->  hsel_case_key(T, integer, Cases, Offset)
    ).

hsel_case_key(Key, Class, Cases, Offset) :-
    (   memberchk(key(Key)-Offset, Cases)
    ->  true
    ;   memberchk(class(Class)-Offset, Cases)
    ->  true
    ;   memberchk(default-Offset, Cases)
    ).

leaf(s_trustme(_)).
leaf(s_hsel_try(_,_,_)).
leaf(s_hsel_fail).

%   trusts_first(+Head)
%
%   True if the supervisor of Head has a leaf that runs the first clause
%   without a choicepoint.  The last clause of the tested predicates
%   matches any call, so only a commit can produce such a leaf.

trusts_first(Head) :-
    nth_clause(Head, 1, First),
    supervisor(Head, VMIs),
    memberchk(s_trustme(First), VMIs).

supervisor(Head, VMIs) :-
    supervisor(Head, 0, VMIs).

%   fetch_vm(+Head, +PC, -NextPC, -VMI)
%
%   As '$fetch_vm'/4 on the supervisor of Head, showing the masks of
%   s_hsel_try (clauses tried after the second) and the waits
%   (arguments) as lists, as vm_list/1 does.

fetch_vm(Head, PC, NPC, VMI) :-
    '$fetch_vm'(Head, PC, NPC, VMI0),
    (   VMI0 = s_hsel_try(C1, C2, Mask)
    ->  nth_clause(Head, N2, C2),
        findall(C, ( mask_bit(Mask, I),
                     N is N2+I+1,
                     nth_clause(Head, N, C)
                   ), More),
        VMI = s_hsel_try(C1, C2, More)
    ;   VMI0 = s_hsel_try_rest(C1, C2)	% all clauses after C2
    ->  nth_clause(Head, N2, C2),
        findall(C, ( nth_clause(Head, N, C), N > N2 ), More),
        VMI = s_hsel_try(C1, C2, More)
    ;   VMI0 =.. [Name, Mask|Rest],
        memberchk(Name, [s_hsel_wait, s_hsel_wtrust, s_hsel_wtrust_oc])
    ->  findall(A, ( mask_bit(Mask, I), A is I+1 ), Args),
        VMI =.. [Name, Args|Rest]
    ;   VMI = VMI0
    ).

mask_bit(Mask, I) :-
    between(0, 63, I),
    (Mask >> I) /\ 1 =:= 1.

supervisor(Head, PC, [VMI|VMIs]) :-
    fetch_vm(Head, PC, NPC, VMI),
    !,
    supervisor(Head, NPC, VMIs).
supervisor(_, _, []).

%   raw_supervisor(+Head, +PC, -VMIs)
%
%   As supervisor/3, but the VMIs as '$fetch_vm'/4 returns them.

raw_supervisor(Head, PC, [VMI|VMIs]) :-
    '$fetch_vm'(Head, PC, NPC, VMI),
    !,
    raw_supervisor(Head, NPC, VMIs).
raw_supervisor(_, _, []).

%   missing_labels(+PI, -Missing)
%
%   Missing are the labels vm_list/1 uses for PI but does not define.

missing_labels(PI, Missing) :-
    with_output_to(string(S), vm_list(PI)),
    findall(L, ( sub_atom(S, _, _, A, '\'L'),
                 sub_atom(S, _, A, 0, Rest),
                 atom_codes(Rest, Codes),
                 phrase(label_digits(Ds), Codes, _),
                 Ds \== [],
                 atom_codes(L, [0'L|Ds])
               ), Used),
    sort(Used, Labels),
    assertion(Labels \== []),
    findall(L, ( member(L, Labels),
                 format(string(Def), "~n~w:", [L]),
                 \+ sub_string(S, _, _, _, Def)
               ), Missing).

test(cmp_tree, Tests == [s_hsel_cmp([1]=<[2])]) :-
    once(s28_on(1, 2, _)),
    raw_supervisor(s28_on(_,_,_), 0, VMIs),
    findall(s_hsel_cmp(T), member(s_hsel_cmp(T, _), VMIs), Tests).
test(cmp_ranges, Tests == Expected) :-
    once(s37_on(7, _)),
    raw_supervisor(s37_on(_,_), 0, VMIs),
    findall(T, member(s_hsel_cmp(T, _), VMIs), Tests0),
    sort(Tests0, Tests),
    sort([[1]<0, [1]=:=0, [1]=<9], Expected).
test(cmp_range_facts, Tests == [[1]=<5]) :- % N =< 5 false decides N >= 6
    once(s39_on(7, _)),
    raw_supervisor(s39_on(_,_), 0, VMIs),
    findall(T, member(s_hsel_cmp(T, _), VMIs), Tests).
test(cmp_no_gain, Tests == []) :-	% never leaves one clause: no tests
    once(s38_on(1, 2, _)),
    raw_supervisor(s38_on(_,_,_), 0, VMIs),
    findall(T, member(s_hsel_cmp(T, _), VMIs), Tests).
test(cmp_det, Det == [true,true,true,true,true,true,true,true,true,
                      true,true,true,true,true,true]) :-
    findall(D, ( member(C, [ s28(1,2,_), s28(2,1,_), s28(2,2,_), s36(0,_),
                             s37(-3,_), s37(0,_), s37(5,_), s37(10,_),
                             s39(5,_), s39(6,_),
                             s32(1,_), s32(7,_),
                             s33(f(1),_), s34(2,1,_), s34(2,2,_)
                           ]),
                 rename(C, on, G),
                 (call_cleanup(G, D0=true) -> D = D0 ; D = fail)
               ), Det).
test(cmp_labels, Missing == []) :-
    once(s37_on(7, _)),
    missing_labels(test_headsel:s37_on/2, Missing).
test(try_rest, [ Leaf == wait([1], s_hsel_try(C1, C2, [C3, C4, C5])),
                 L == [0,1,2,3,4]
               ]) :-
    once(s27_on(1)),
    findall(C, nth_clause(s27_on(_), _, C), [C1,C2,C3,C4,C5]),
    hsel_leaf(s27_on(_), s27_on(_), Leaf),
    raw_supervisor(s27_on(_), 0, VMIs),
    memberchk(s_hsel_try_rest(C1, C2), VMIs),
    findall(X, s27_on(X), L).

:- end_tests(head_select).

% Arithmetic guards need optimise=true (see sel_optimised/1).  Nothing
% after this may need the unoptimised compiler.

:- set_prolog_flag(optimise, true).

sel_preds_optimised.
