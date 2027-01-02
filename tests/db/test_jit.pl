/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           www.swi-prolog.org
    Copyright (c)  2011-2025, University of Amsterdam
                              VU University Amsterdam
                              SWI-Prolog Solutions b.v.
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

:- module(test_jit,
          [ test_jit/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(apply)).
:- use_module(library(lists)).

test_jit :-
    run_tests([ jit,
                jit_static,
                jit_sel,
                jit_mixed,
                jit_many
              ]).

/** <module> Test unit for Just-In-Time indexing

This module tests behaviour of the just-in-time indexes.
*/

% These tests examine the indexes on clauses.  Avoid merging facts.

:- begin_tests(jit,
	       [ setup(merge_threshold(Old, 1 000 000 000)),
		 cleanup(merge_threshold(_, Old))
	       ]).

:- dynamic
    d/2.

:- meta_predicate
    has_hashes(:, ?),
    not_hashed(:).

%!  has_hashes(+Pred, +Hashes:List) is semidet.
%
%   Verify that Pred hash single  argument   hashes  on the arguments in
%   List.
%
%   @tbd Deal with deep and multi argument hashes.

has_hashes(P, Hashes) :-
    sort(Hashes, SHashes),
    predicate_property(P, indexed(Indexed)),
    maplist(hash_arg, Indexed, Args),
    sort(Args, SHashes).

hash_arg(Dict, Arg) :-
    [Arg] = Dict.arguments.

not_hashed(P) :-
    \+ predicate_property(P, indexed(_)).


test(remove, [cleanup(retractall(d(_,_)))]) :-
    forall(between(1,50,X), assertz(d(X,X))),
    d(_,30),
    assertion(has_hashes(d(_,_), [2])),
    forall(between(51,125,X), assertz(d(X,X))),
    assertion(not_hashed(p(_,_))),
    d(30,_),
    assertion(has_hashes(d(_,_), [1])).
test(remove, [cleanup(retractall(d(_,_)))]) :-
    forall(between(1,40,X), assertz(d(X,a))),
    forall(between(41,50,X), assertz(d(X,X))),
    d(30,a),
    assertion(has_hashes(d(_,_), [1])),
    retractall(d(_,a)),
    assertion(not_hashed(p(_,_))),
    d(_,45),
    assertion(has_hashes(d(_,_), [2])).
test(retract, [cleanup(retractall(d(_,_))), Xs == Xsok]) :-
    forall(between(1,10,X), assertz(d(X,X))),
    forall(between(11,100,X), assertz(d(a,X))),
    findall(X, retract(d(a,X)), Xs),
    numlist(11, 100, Xsok).
test(retract2, [cleanup(retractall(d(_,_))), Xs == Xsok]) :-
    forall(between(1,10,X), assertz(d(X,X))),
    forall(between(11,100,X), assertz(d(a,X))),
    findall(X, rmd(a,X), Xs),
    numlist(11, 100, Xsok).
test(clause, [cleanup(retractall(d(_,_))), Xs == Xsok]) :-
    forall(between(1,10,X), assertz(d(X,X))),
    forall(between(11,100,X), assertz(d(a,X))),
    findall(X, claused(a,X), Xs),
    numlist(11, 100, Xsok).
test(string, [cleanup(retractall(d(_,_)))]) :-
    test_index_1(string_concat("a")).
test(bigint, [condition(current_prolog_flag(bounded, false)),
              cleanup(retractall(d(_,_)))]) :-
    test_index_1(mkbigint(100)).
test(midint, [cleanup(retractall(d(_,_)))]) :-
    test_index_1(mkbigint(60)).
test(float, [cleanup(retractall(d(_,_)))]) :-
    test_index_1(mkfloat).
test(string, [cleanup(retractall(d(_,_)))]) :-
    test_index_2(string_concat("a")).
test(bigint, [condition(current_prolog_flag(bounded, false)),
              cleanup(retractall(d(_,_)))]) :-
    test_index_2(mkbigint(100)).
test(midint, [cleanup(retractall(d(_,_)))]) :-
    test_index_2(mkbigint(60)).
test(float, [cleanup(retractall(d(_,_)))]) :-
    test_index_2(mkfloat).

rmd(X,Y) :-
    retract(d(X, Y)),
    (   Y == 89
    ->  garbage_collect_clauses
    ;   true
    ).

claused(X,Y) :-
    clause(d(X, Y), true),
    (   Y == 89
    ->  garbage_collect_clauses
    ;   true
    ).

mkbigint(Shift, I, Big) :-
    Big is 1<<Shift+I.
mkfloat(I, Float) :-
    Float is float(I).

:- meta_predicate
    test_index_1(2),
    test_index_2(2).

test_index_1(Convert) :-
    retractall(d(_,_)),
    forall(between(1, 1000, I),
           (   call(Convert, I, D),
               assertz(d(D, I))
           )),
    forall(between(1, 1000, I),
           (   call(Convert, I, D),
               assertion((d(D, I2), I2 == I))
           )),
    assertion(has_hashes(d(_,_), [1])).

test_index_2(Convert) :-
    retractall(d(_,_)),
    forall(between(1, 1000, I),
           (   call(Convert, I, D),
               assertz(d(I, D))
           )),
    forall(between(1, 1000, I),
           (   call(Convert, I, D),
               assertion((d(I2, D), I2 == I))
           )),
    assertion(has_hashes(d(_,_), [2])).

p1(a(b(c(d(e(f(g(1)))))))).
p1(a(b(c(d(e(f(g(2)))))))).

p2(a(b(c(d(e(f(g(h(1))))))))).
p2(a(b(c(d(e(f(g(h(2))))))))).

% Issue #1537: an argument right after a run of void head arguments
% (H_VOID_N) must be indexable.

:- dynamic
    hv3/3,
    hv4/4.

test(h_void_n_1) :-
    retractall(hv3(_,_,_)),
    forall(between(1, 100, I),
           (   atom_concat(a, I, A),
               assertz(hv3(_,_,A))
           )),
    hv3(_,_,a50),
    assertion(has_hashes(hv3(_,_,_), [3])).
test(h_void_n_2) :-
    retractall(hv4(_,_,_,_)),
    forall(between(1, 100, I),
           (   atom_concat(a, I, A),
               atom_concat(b, I, B),
               assertz(hv4(_,_,A,B))
           )),
    hv4(_,_,a50,b50),
    hv4(_,_,_,b50),
    assertion(has_hashes(hv4(_,_,_,_), [3,4])).

test(depth) :-
    p1(a(b(c(d(e(f(g(1)))))))),
    p1(a(b(c(d(e(f(g(2)))))))).
test(depth_exceeded, nondet) :-
    p2(a(b(c(d(e(f(g(h(1))))))))),
    p2(a(b(c(d(e(f(g(h(2))))))))).

% Issue #1671: retracting clauses must remove them from the indexes of
% the clause lists of a list index (deep indexing).  Clause GC reclaimed
% none of them, so lookups slowed down.

:- dynamic
    owner/2.

test(deep_retract, [ setup(set_prolog_gc_thread(false)),
                     cleanup(( retractall(owner(_,_)),
                               set_prolog_gc_thread(true) )),
                     true(Growth < 300)
                   ]) :-
    forall(between(1, 3, I), assertz(owner(I, ctx(scope(s(7)), 1)))),
    owner_churn(1, 10),
    garbage_collect_clauses,
    statistics(clauses, C0),
    owner_churn(11, 210),
    garbage_collect_clauses,
    statistics(clauses, C1),
    Growth is C1-C0.

owner_churn(From, To) :-
    forall(between(From, To, N),
           (   A is N*10+1, B is A+8,
               forall(between(A, B, I),
                      assertz(owner(I, ctx(scope(s(7)), 1)))),
               forall(between(A, B, I),
                      ( once(owner(I, _)),
                        findall(K, owner(K, ctx(scope(s(7)), _)), _) )),
               forall(between(A, B, I), retractall(owner(I, _)))
           )).

:- end_tests(jit).

merge_threshold(Old, New) :-
	current_prolog_flag(fact_table_merge_threshold, Old),
	set_prolog_flag(fact_table_merge_threshold, New).

:- begin_tests(jit_static).

x(x,x,x,x,[]).
x(x,x,x,x,[_|_]).

a(_,_,_,_,[]).
a(_,_,_,_,[_|_]).

:- mode(m(?,?,?,?,-)).
m(_,_,_,_,[]).
m(_,_,_,_,[_|_]).

b(_,_,_,_,[]).
b(_,_,_,[_|_],_).

pa(_, _).
pa(_, x).

mc(200, ok).                            % mode/1 changed at runtime
mc(404, not_found).
mc(500, server_error).

lc([], nil).
lc([_|_], list).

ix1386(real,    (-1.0e+16, 1.0e+16)).
ix1386(boolean, (0, 1)).

term_expansion(bintree(Depth), Clauses) :-
    Max is 2^Depth-1,
    findall(bintree(P, I), (between(2, Max, I), P is I//2), Clauses).

bintree(10).                            % bintree(Parent, Child)

%   word_frame(Word, Frame, Score) is like Alpino's z_f2/3: the word is
%   a poor index (10 clauses per key), but much better than the frame,
%   which becomes a deep list index as most frames are verb(_).

term_expansion(word_frames(N), Clauses) :-
    findall(word_frame(W, F, S),
            ( between(1, N, I),
              W is I mod (N//10),
              frame(I, F),
              S is I mod (N//5)
            ), Clauses).

frame(I, F) :-
    K is I mod 5,
    (   K == 0
    ->  F = adj
    ;   K == 1
    ->  F = noun
    ;   X is K mod 3,
        F = verb(X)
    ).

word_frames(2000).

%   A small table with a catch-all last clause, looked up on argument 2.
%   One clause with a variable among 7 keys used to make argument 2
%   unindexable (`max_var_fraction`).

catch_all(1,a). catch_all(2,b). catch_all(3,c). catch_all(4,d).
catch_all(5,e). catch_all(6,f). catch_all(7,g). catch_all(8,_).

test(x) :-				% must use S_LIST
    x(_,_,_,_,[]).
test(a) :-				% must use S_LIST (test H_VOID_N)
    a(_,_,_,_,[]).
test(b) :-				% may not use S_LIST (test H_VOID_N)
    call_cleanup(b(_,_,_,_,[]), Det=true),
    assertion(var(Det)),
    !.
test(b_primary) :-			% Issue #1537: must find an index
    call_cleanup(b(_,_,_,_,[]), true),
    !,
    '$get_predicate_attribute'(b(_,_,_,_,_), primary_index, _).
test(m) :-				% may not use S_LIST (test mode/1)
    call_cleanup(m(_,_,_,_,[]), Det=true),
    assertion(var(Det)),
    !.
test(mode_change, Dets == [true, false, true]) :-
    maplist(mode_det(mc, 200), [?,-,?], Dets).
test(mode_change_list, Dets == [true, false, true]) :-
    maplist(mode_det(lc, []), [?,-,?], Dets).
test(pa) :-                             % primary index should be on arg 2
    pa(_,y).
test(bintree, Realised == [1]) :-     % arg 1 is a candidate if arg 2 is
    bintree(100, X), !,                 % a better one
    assertion(X == 200),
    predicate_property(bintree(_,_), indexed(Indexes)),
    findall(A, ( member(I, Indexes),
                 I.realised == true,
                 I.arguments = [A]
               ), Realised).
test(word_frame, Realised == [1]) :-  % the frame index came first, so
    word_frame(5, adj, S), !,           % the word index was never used
    assertion(S == 5),
    predicate_property(word_frame(_,_,_), indexed(Indexes)),
    findall(A, ( member(I, Indexes),
                 I.realised == true,
                 I.position == [],
                 I.arguments = [A],
                 A \== 2
               ), Realised).
test(catch_all, Realised == [2]) :-	% head selection avoids the JIT
    setup_call_cleanup(set_prolog_flag(head_selection, false),
                       catch_all(X, g),
                       set_prolog_flag(head_selection, true)),
    !,
    assertion(X == 7),
    predicate_property(catch_all(_,_), indexed(Indexes)),
    findall(A, ( member(I, Indexes),
                 I.realised == true,
                 I.arguments = [A]
               ), Realised).
test(ix1386) :-                         % Issue #1386: primary must win over
    call_cleanup(ix1386(real, (_,_)),   % a shallow-useless deep list index
                 Det=true),
    assertion(Det == true).

%   mode_det(+Name, +Key, +Mode, -Det) declares the first argument of
%   Name/2 with Mode and tells whether Name(Key, _) succeeds
%   deterministically.

mode_det(Name, Key, Mode, Det) :-
    Head =.. [Name, Mode, ?],
    mode(Head),
    Goal =.. [Name, Key, _],
    call_cleanup(Goal, Det0=true),
    (   Det0 == true
    ->  Det = true
    ;   Det = false
    ),
    !.

:- end_tests(jit_static).

%   Deep indexes must also be found if the clauses for the same functor
%   are not adjacent.

:- begin_tests(jit_mixed, [cleanup(retractall(mixed(_,_)))]).

:- dynamic mixed/2.

fill_mixed :-
    retractall(mixed(_,_)),
    forall(between(1, 100, I),
           ( assertz(mixed(a(I), I)),
             assertz(mixed(b(I), I))
           )).

test(deep, [ setup(fill_mixed), Det-X-Pos == true-50-[[],[1]] ]) :-
    call_cleanup(mixed(b(50), X), Det=true),
    predicate_property(mixed(_,_), indexed(Indexes)),
    findall(P, ( member(I, Indexes), P = I.position ), Pos).

:- end_tests(jit_mixed).

%   Clause selection for small clean static predicates called with a
%   bound primary argument.

:- begin_tests(jit_sel).

sel(a, 1).
sel(f(x), 2).
sel(42, 3).
sel(b, 4).
sel(a, 5).
sel(_, 6).
sel(c, 7).

dup(a, 1).
dup(a, 2).
dup(b, 3).

det(G, Det) :-
    call_cleanup(G, Det0=true),
    (   Det0 == true
    ->  Det = true
    ;   Det = false
    ),
    !.

test(order, L == [1,5,6]) :-
    findall(X, sel(a, X), L).
test(compound, L == [2,6]) :-
    findall(X, sel(f(_), X), L).
test(int, L == [3,6]) :-
    findall(X, sel(42, X), L).
test(absent, L == [6]) :-
    findall(X, sel(zz, X), L).
test(absent_compound, L == [6]) :-
    findall(X, sel(g(_), X), L).
test(last_key, L == [6,7]) :-
    findall(X, sel(c, X), L).
test(det_absent, Det == true) :-
    det(sel(zz, _), Det).
test(nondet_catch_all, Det == false) :-
    det(sel(b, _), Det).
test(det_last, Det == true) :-
    det(sel(c, 7), Det).
test(dup, L == [1,2]) :-
    findall(X, dup(a, X), L).
test(dup_other, Det == true) :-
    det(dup(b, 3), Det).
test(reload, [ setup(tmp_file_stream(text, File, Out)),
               cleanup(delete_file(File)),
               L1-L2 == [1,3]-[4]
             ]) :-
    format(Out, ':- module(sel_reload, [r/2]).~n', []),
    format(Out, 'r(a, 1). r(b, 2). r(_, 3).~n', []),
    close(Out),
    load_files(File, [if(true), silent(true)]),
    findall(X, sel_reload:r(a, X), L1),
    setup_call_cleanup(
        open(File, write, Out2),
        ( format(Out2, ':- module(sel_reload, [r/2]).~n', []),
          format(Out2, 'r(b, 9). r(a, 4). r(c, 5).~n', [])
        ),
        close(Out2)),
    load_files(File, [if(true), silent(true)]),
    findall(X, sel_reload:r(a, X), L2).

:- end_tests(jit_sel).

/* Many clauses per key.  This fills the index bucket by bucket and
   prefetches clauses while enumerating them.
*/

:- begin_tests(jit_many).

:- dynamic
    many/2.

fill_many :-
    retractall(many(_,_)),
    forall(between(1, 5000, X),
           ( K is X mod 10,
             assertz(many(K, X))
           )).

expected(K, L) :-
    findall(X, (between(1, 5000, X), K =:= X mod 10), L).

test(order, [setup(fill_many), all(K-L == [])]) :-
    between(0, 9, K),
    expected(K, L0),
    findall(X, many(K,X), L),
    L \== L0.
test(add, [setup(fill_many), L == Expected]) :-
    expected(3, L0),
    append([first|L0], [last], Expected),
    aggregate_all(count, many(3,_), 500),
    asserta(many(3, first)),
    assertz(many(3, last)),
    assertz(many(4, other)),
    findall(X, many(3,X), L).
test(var, [setup(fill_many), L == Expected]) :-
    asserta(many(_, first)),
    assertz(many(_, last)),
    expected(3, L0),
    append([first|L0], [last], Expected),
    findall(X, many(3,X), L).
test(erased, [setup(fill_many), L == Expected]) :-
    expected(3, L0),
    exclude([X]>>(0 =:= X mod 3), L0, Expected),
    forall(( clause(many(_,X), true, Ref),
             0 =:= X mod 3
           ),
           erase(Ref)),
    findall(X, many(3,X), L).
test(logical_update, [setup(fill_many), L-After == L0-[]]) :-
    expected(3, L0),
    findall(X, retract(many(3,X)), L),
    findall(X, many(3,X), After).
test(retract_ahead, [setup(fill_many), L == L0]) :-
    expected(3, L0),
    findall(X,
            ( many(3,X),
              retractall(many(3,_)),
              garbage_collect_clauses
            ), L).

:- end_tests(jit_many).
