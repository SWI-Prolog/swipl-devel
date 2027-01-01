/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2026-2027, SWI-Prolog Solutions b.v.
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

:- module(ugraph_dominators,
          [ ugraph_dominators/3         % +UGraph, +Entries, -IDom
          ]).
:- autoload(library(apply), [foldl/4, include/3]).
:- autoload(library(assoc),
            [ empty_assoc/1, get_assoc/3, put_assoc/4, list_to_assoc/2,
              assoc_to_list/2, del_assoc/4
            ]).
:- autoload(library(lists), [member/2, reverse/2]).
:- autoload(library(pairs), [group_pairs_by_key/2]).

/** <module> Dominators of a graph

In a graph that is entered at some vertices, D _dominates_ V if all paths from
the entries to V go through D.  In a call graph this means that V is part of
how D is implemented.

@see library(ugraphs)
*/

%!  ugraph_dominators(+UGraph, +Entries, -IDom:assoc) is det.
%
%   IDom is an assoc that maps each vertex that can be reached from Entries
%   to its immediate dominator.  This is `'$root'` if the vertex is not
%   dominated by another vertex, which holds for all Entries.

ugraph_dominators(UGraph, Entries, IDom) :-
    list_to_assoc(['$root'-Entries|UGraph], Succ),
    postorder(Succ, '$root', PostOrder),
    numbered_order(PostOrder, 0, Numbers),
    list_to_assoc(Numbers, PO),
    reverse(PostOrder, [_|RPO]),
    predecessors(Succ, Preds),
    list_to_assoc(['$root'-'$root'], IDom0),
    dominator_fixpoint(RPO, Preds, PO, IDom0, IDom1),
    del_assoc('$root', IDom1, _, IDom).

postorder(Succ, Root, PostOrder) :-
    empty_assoc(V0),
    postorder(Root, Succ, V0, _, PostOrder, []).

postorder(N, Succ, V0, V, L0, L) :-
    put_assoc(N, V0, true, V1),
    (   get_assoc(N, Succ, Ss)
    ->  true
    ;   Ss = []
    ),
    postorder_list(Ss, Succ, V1, V, L0, [N|L]).

postorder_list([], _, V, V, L, L).
postorder_list([S|Ss], Succ, V0, V, L0, L) :-
    (   get_assoc(S, V0, _)
    ->  postorder_list(Ss, Succ, V0, V, L0, L)
    ;   postorder(S, Succ, V0, V1, L0, L1),
        postorder_list(Ss, Succ, V1, V, L1, L)
    ).

numbered_order([], _, []).
numbered_order([N|T0], I, [N-I|T]) :-
    I1 is I+1,
    numbered_order(T0, I1, T).

predecessors(Succ, Preds) :-
    assoc_to_list(Succ, Pairs),
    findall(Q-P, (member(P-Qs, Pairs), member(Q, Qs)), QP0),
    keysort(QP0, QP),
    group_pairs_by_key(QP, Grouped),
    list_to_assoc(Grouped, Preds).

%   The iterative algorithm of Cooper, Harvey and Kennedy, "A Simple,
%   Fast Dominance Algorithm".

dominator_fixpoint(RPO, Preds, PO, IDom0, IDom) :-
    foldl(update_idom(Preds, PO), RPO, IDom0-false, IDom1-Changed),
    (   Changed == true
    ->  dominator_fixpoint(RPO, Preds, PO, IDom1, IDom)
    ;   IDom = IDom1
    ).

update_idom(Preds, PO, B, IDom0-C0, IDom-C) :-
    get_assoc(B, Preds, Ps),
    include(has_idom(IDom0), Ps, Processed),
    Processed = [First|Rest],
    foldl(intersect(IDom0, PO), Rest, First, New),
    (   get_assoc(B, IDom0, Old),
        Old == New
    ->  IDom = IDom0, C = C0
    ;   put_assoc(B, IDom0, New, IDom), C = true
    ).

has_idom(IDom, P) :-
    get_assoc(P, IDom, _).

intersect(IDom, PO, B1, B2, D) :-
    get_assoc(B1, PO, N1),
    get_assoc(B2, PO, N2),
    (   N1 =:= N2
    ->  D = B1
    ;   N1 < N2
    ->  get_assoc(B1, IDom, U1),
        intersect(IDom, PO, U1, B2, D)
    ;   get_assoc(B2, IDom, U2),
        intersect(IDom, PO, B1, U2, D)
    ).
