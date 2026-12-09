/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           www.swi-prolog.org
    Copyright (c)  2008-2020, University of Amsterdam
                              VU University Amsterdam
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

:- module(prolog_vm,
          [ vm_list/1,                  % :Spec
            clause_vm/2,                % +ClauseRef,-VM:list
            vmi_labels/2                % ?VMI,?Labeled
          ]).
:- autoload(library(lists), [member/2, selectchk/3]).
:- autoload(library(apply), [foldl/4, maplist/3]).
:- autoload(library(prolog_clause), [predicate_name/2]).


/** <module> SWI-Prolog Virtual Machine utilities

This is an internal developers  module   to  manage  the virtual machine
instructions.
*/

:- meta_predicate
    vm_list(:).

%!  vm_list(:Spec) is det.
%
%   Lists  the  definition  of  the   predicates  matching  Spec  to
%   =current_output=. Spec is also allowed to be a clause-reference.

vm_list(_:Ref) :-
    blob(Ref, clause),
    !,
    (   nth_clause(_Head, N, Ref),
        format('~40c~nclause ~d (~w):~n~40c~n', [0'-, N, Ref, 0'-]),
        vm_list_clause(Ref),
        fail
    ;   true
    ).
vm_list(Spec) :-
    '$find_predicate'(Spec, List),
    (   member(PI, List),
        pi_to_head(PI, Head),
        unify_args(Head, Spec),
        predicate_name(Head, Name),
        format('~72c~n~w~n~72c~n', [0'=, Name, 0'=]),
        (   '$fetch_vm'(Head, 0, _, _)
        ->  vm_list_supervisor(Head, Head),
            vm_list_wrapped(Head, Head)
        ;   format('    (No supervisor)~n')
        ),
        (   nth_clause(Head, N, Ref),
            clause(MHead, _, Ref),
            same_head(Head, MHead),
            format('~40c~nclause ~d (~w):~n~40c~n', [0'-, N, Ref, 0'-]),
            vm_list_clause(Ref),
            fail
        ;   true
        ),
        fail
    ;   true
    ).

%   vm_list_wrapped(+Code, +Head)
%
%   If the supervisor Code (a predicate or a closure) is a wrapper (e.g.,
%   for tabling), list the supervisor of the wrapped predicate.  This
%   may again be a wrapper.

vm_list_wrapped(Code, Head) :-
    (   clause_vm(Code, VM),
        member(vmi(VMI, _), VM),
        compound(VMI),
        arg(_, VMI, Closure),
        blob(Closure, closure),
        '$fetch_vm'(Closure, 0, _, _)
    ->  format('~40c~nwrapped supervisor (~w):~n~40c~n',
               [0'-, Closure, 0'-]),
        vm_list_supervisor(Closure, Head),
        vm_list_wrapped(Closure, Head)
    ;   true
    ).

%   vm_list_supervisor(+Code, +Head)
%
%   List the supervisor Code of the predicate Head.  Clauses of Head
%   are shown as clause(N), matching the clause listings that follow.

vm_list_supervisor(Code, Head) :-
    clause_vm(Code, VM),
    vmi_labels(VM, Labeled0),
    maplist(hsel_masks(Head), Labeled0, Labeled1),
    maplist(clause_numbers(Head), Labeled1, Labeled),
    vm_list_labeled(Labeled, 0).

%   hsel_masks(+Head, +VMI0, -VMI)
%
%   Show the masks of head selection instructions (see pl-headsel.c) as
%   lists.  s_hsel_try(Clause1, Clause2, Mask) gets the list of clauses
%   after Clause2 that are tried next: bit I of Mask stands for the
%   clause I+1 positions after Clause2.  The waits get the list of
%   (1-based) arguments they wait for.

hsel_masks(Head, vmi(VMI0, Size), vmi(VMI, Size)) :-
    hsel_mask_vmi(Head, VMI0, VMI),
    !.
hsel_masks(_, X, X).

hsel_mask_vmi(Head, s_hsel_try(C1, C2, Mask), s_hsel_try(C1, C2, More)) :-
    nth_clause(Head, N2, C2),
    findall(C, ( mask_bit(Mask, I),
                 N is N2+I+1,
                 nth_clause(Head, N, C)
               ), More).
hsel_mask_vmi(_, VMI0, VMI) :-
    VMI0 =.. [Name, Mask|Rest],
    hsel_wait(Name),
    findall(A, ( mask_bit(Mask, I), A is I+1 ), Args),
    VMI =.. [Name, Args|Rest].

hsel_wait(s_hsel_wait).
hsel_wait(s_hsel_wtrust).
hsel_wait(s_hsel_wtrust_oc).

mask_bit(Mask, I) :-
    between(0, 63, I),
    (Mask >> I) /\ 1 =:= 1.

clause_numbers(Head, vmi(VMI0, Size), vmi(VMI, Size)) :-
    !,
    clause_number_args(Head, VMI0, VMI).
clause_numbers(_, X, X).

clause_number_args(Head, Ref, clause(N)) :-
    blob(Ref, clause),
    nth_clause(Head, N, Ref),
    !.
clause_number_args(Head, T0, T) :-
    compound(T0),
    !,
    compound_name_arguments(T0, Name, Args0),
    maplist(clause_number_args(Head), Args0, Args),
    compound_name_arguments(T, Name, Args).
clause_number_args(_, T, T).

pi_to_head(M:PI, M:Head) :-
    !,
    pi_to_head(PI, Head).
pi_to_head(Name/Arity, Head) :-
    functor(Head, Name, Arity).

vm_list_clause(Clause) :-
    clause_vm(Clause, VM),
    vmi_labels(VM, Labeled),
    vm_list_labeled(Labeled, 0).

vm_list_labeled([], _).
vm_list_labeled([label(L),vmi(break(VMI),Size)|T], PC) :-
    !,
    format('~w: ~t~d~8| ~q % <breakpoint>~n', [L, PC, VMI]),
    PC1 is PC+Size,
    vm_list_labeled(T, PC1).
vm_list_labeled([label(L),vmi(VMI,Size)|T], PC) :-
    format('~w: ~t~d~8| ~q~n', [L, PC, VMI]),
    PC1 is PC+Size,
    vm_list_labeled(T, PC1).
vm_list_labeled([vmi(break(VMI),Size)|T], PC) :-
    !,
    format('~t~d~8| ~q % <breakpoint>~n', [PC, VMI]),
    PC1 is PC+Size,
    vm_list_labeled(T, PC1).
vm_list_labeled([vmi(VMI,Size)|T], PC) :-
    format('~t~d~8| ~q~n', [PC, VMI]),
    PC1 is PC+Size,
    vm_list_labeled(T, PC1).

%       Unify the arguments of the specification with the given term,
%       so we can partially instantate the head.

unify_args(_, _/_) :- !.                % Name/arity spec
unify_args(X, X) :- !.
unify_args(_:X, X) :- !.
unify_args(_, _).

same_head(X, X) :- !.
same_head(H1, H2) :-
    strip_module(H1, _, H),
    strip_module(H2, _, H).


%!  clause_vm(+ClauseRef, -VM:list) is det.
%
%   True when VM  is  the  virtual   machine  code  of  ClauseRef.  Each
%   instruction is a term vmi(VMI,Size).

clause_vm(Ref, VM) :-
    clause_vm(Ref, 0, VM).

clause_vm(Clause, PC, [vmi(VMI,Size)|T]) :-
    '$fetch_vm'(Clause, PC, NextPC, VMI),
    !,
    Size is NextPC-PC,
    clause_vm(Clause, NextPC, T).
clause_vm(_, _, []).


%!  vmi_labels(?VMI, ?Labeled)
%
%   Translated between a raw and  a   labeled  representation  for a VMI
%   sequence as produced by clause_vm/2.  Instructions may jump forward
%   and, in the head selection supervisor (see pl-headsel.c), back to a
%   shared leaf.  Only forward jumps can be translated back to the raw
%   representation.
%
%   In the labeled represention the `jump`   arguments of VMIs are label
%   names and there are entries label(Name) in the list.

vmi_labels(VMI, Labeled) :-
    nonvar(VMI),
    !,
    label_vmi(VMI, 0, 0, [], Located, Labels),
    insert_labels(Located, Labels, Labeled).
vmi_labels(VMI, Labeled) :-
    unlabel_vmi(Labeled, 0, [], VMI).

% Raw --> Labeled.  The first pass names the jump targets, the second
% inserts label(Name) before the instruction at each target.

label_vmi([], _, _, Labels, [], Labels).
label_vmi([H|T], Here0, LI0, Labels0, [Here0-vmi(VMI,Size)|Located], Labels) :-
    H = vmi(VMI0,Size),
    Here is Here0+Size,
    new_labels(VMI0, VMI, LI0, LI1, Here0, Here, Labels0, Labels1),
    label_vmi(T, Here, LI1, Labels1, Located, Labels).

insert_labels([], _, []).
insert_labels([Here-VMI|T], Labels, Labeled) :-
    (   memberchk(Label-Here, Labels)
    ->  Labeled = [label(Label),VMI|Labeled1]
    ;   Labeled = [VMI|Labeled1]
    ),
    insert_labels(T, Labels, Labeled1).

new_labels(break(VMI0), break(VMI), LI0, LI, Start, End, Labels0, Labels) :-
    !,
    new_labels(VMI0, VMI, LI0, LI, Start, End, Labels0, Labels).
new_labels(VMI0, VMI, LI0, LI, _Start, End, Labels0, Labels) :-
    hsel_switch(VMI0, Name, Path, Cases0),
    !,
    foldl(case_label(End), Cases0, Cases1, LI0-Labels0, LI-Labels),
    group_cases(Cases1, Cases),
    VMI =.. [Name, Path, Cases].
new_labels(VMI0, VMI, LI0, LI, Start, End, Labels0, Labels) :-
    VMI0 =.. [Name|Argv0],
    '$vmi_property'(Name, argv(ArgvTypes)),
    jmp_rel(Name, Start, End, Rel),
    new_labels_(ArgvTypes, Argv0, Argv, LI0, LI, Rel, Labels0, Labels),
    VMI =.. [Name|Argv].

%!  jmp_rel(+VMIName, +Start, +End, -JmpRel)
%
%   Relative position for the (choice) jump.  This   is  the  end of the
%   instruction for most, but after the   address  for the compiled trie
%   instructions.   Should be made consistent.

jmp_rel(TrieVMI, Start, _End, Rel) :-
    trie_vmi(TrieVMI), !,
    Rel is Start+2.
jmp_rel(_, _, End, End).

trie_vmi(VMI) :- sub_atom(VMI, 0, _, _, t_).

new_labels_([], [], [], LI, LI, _, Labels, Labels).
new_labels_([jump|TT], [Offset|AT], [Label|LT], LI0, LI, End, Labels0, Labels) :-
    !,
    To is End+Offset,
    (   memberchk(Label-To, Labels0)
    ->  Labels1 = Labels0,
        LI1 = LI0
    ;   LI1 is LI0+1,
        atom_concat('L', LI1, Label),
        Labels1 = [Label-To|Labels0]
    ),
    new_labels_(TT, AT, LT, LI1, LI, End, Labels1, Labels).
new_labels_([_|TT], [A|AT], [A|LT], LI0, LI, End, Labels0, Labels) :-
    new_labels_(TT, AT, LT, LI0, LI, End, Labels0, Labels).

%   The head selection switches (see pl-headsel.c) have a list of
%   Case-Offset.  These are labeled and grouped as Label=Cases.

hsel_switch(s_hsel_switch(Path, Cases), s_hsel_switch, Path, Cases).
hsel_switch(s_hsel_key(Path, Cases), s_hsel_key, Path, Cases).
hsel_switch(s_hsel_cmp(Test, Cases), s_hsel_cmp, Test, Cases).

case_label(End, Case-Offset, Case-Label, LI0-Labels0, LI-Labels) :-
    To is End+Offset,
    (   memberchk(Label-To, Labels0)
    ->  Labels = Labels0,
        LI = LI0
    ;   LI is LI0+1,
        atom_concat('L', LI, Label),
        Labels = [Label-To|Labels0]
    ).

group_cases([], []).
group_cases([Case-Label|T0], [Label=[Case|Cases]|T]) :-
    same_label(T0, Label, Cases, T1),
    group_cases(T1, T).

same_label([], _, [], []).
same_label([Case-Label|T0], Label, [Case|Cases], T) :-
    !,
    same_label(T0, Label, Cases, T).
same_label([H|T0], Label, Cases, [H|T]) :-
    same_label(T0, Label, Cases, T).

% Labeled --> Raw

unlabel_vmi([], _, _, []).
unlabel_vmi([label(L)|T0], Here, Labels0, T) :-
    !,
    resolve_labels(L, Here, Labels0, Labels),
    unlabel_vmi(T0, Here, Labels, T).
unlabel_vmi([vmi(VMI0,Size)|T0], Here0, Labels0, [vmi(VMI,Size)|T]) :-
    Here is Here0+Size,
    get_labels(VMI0, VMI, Here, Labels0, Labels),
    unlabel_vmi(T0, Here, Labels, T).

get_labels(VMI0, VMI, Here, Labels0, Labels) :-
    VMI0 =.. [Name|Argv0],
    '$vmi_property'(Name, argv(ArgvTypes)),
    get_labels_(ArgvTypes, Argv0, Argv, Here, Labels0, Labels),
    VMI =.. [Name|Argv].

get_labels_([], [], [], _, Labels, Labels).
get_labels_([jump|TT], [Label|LT], [Offset|AT], Here,
            Labels0, [l(Label,Here,Offset)|Labels]) :-
    !,
    get_labels_(TT, LT, AT, Here, Labels0, Labels).
get_labels_([_|TT], [A|LT], [A|AT], Here, Labels0, Labels) :-
    get_labels_(TT, LT, AT, Here, Labels0, Labels).

resolve_labels(L, Here, Labels0, Labels) :-
    selectchk(l(L,End,Offset), Labels0, Labels1),
    !,
    Offset is Here-End,
    resolve_labels(L, Here, Labels1, Labels).
resolve_labels(_, _, Labels, Labels).
