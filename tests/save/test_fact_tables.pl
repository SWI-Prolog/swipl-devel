/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2027, SWI-Prolog Solutions b.v.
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

:- module(test_fact_tables, [test_fact_tables/0]).

has_foreign_lib(Name) :-
    exists_source(library(Name)),
    catch(load_files(library(Name), [if(not_loaded), imports([])]), _, fail).

:- if(has_foreign_lib(process)).

:- use_module(library(plunit)).
:- use_module(library(process)).
:- use_module(library(filesex)).
:- use_module(library(lists)).
:- use_module(library(apply)).
:- use_module(library(aggregate)).

/** <module> Test fact tables

Predicates with only facts are stored as a table in .qlf files (see
src/pl-facts.c).  This must not be visible,  except for performance.  The
same facts are in the modules `t<N>_<Name>`, compiled using tables, and
`c_<Name>`, compiled to clauses.  We call these using all modes and compare
the answers.  Reloading a file always uses clauses.  So, each test uses the
next <N>.
*/

test_fact_tables :-
    getenv('SWIPL_QLF_EAGER', _),       % no tables
    !.
test_fact_tables :-
    setup_call_cleanup(
        create_files,
        run_tests([ fact_tables ]),
        delete_files).

:- dynamic
    dir/1.                              % directory holding the files

create_files :-
    tmp_file(fact_tables, Dir),
    make_directory(Dir),
    asserta(dir(Dir)),
    findall(Name, name(Name), Names),
    findall(Prefix, table_prefix(_, Prefix), Prefixes),
    forall(( member(Name, Names),
             member(Prefix, [c_|Prefixes])
           ),
           create_file(Dir, Prefix, Name)),
    forall(member(Name, Names), flag(Name, _, 1)),
    compile_all(Dir, Prefixes, 0, Names),
    compile_all(Dir, [c_], 1000000, Names).

%!  table_prefix(?N, -Prefix) is nondet.
%
%   There must be enough copies for all tests that use the same facts.

table_prefix(N, Prefix) :-
    between(1, 30, N),
    atomic_list_concat([t, N, '_'], Prefix).

compile_all(Dir, Prefixes, Threshold, Names) :-
    format(string(Goal),
           "set_prolog_flag(fact_table_threshold, ~d),\c
            forall((member(N, ~q), member(P, ~q)),\c
                   (atom_concat(P, N, F), qcompile(F, [imports([])])))",
           [Threshold, Names, Prefixes]),
    process_create(prolog(swipl),
                   ['-f', none, '--no-packs', '--no-pce', '-g', Goal,
                    '-t', halt],
                   [cwd(Dir)]).

create_file(Dir, Prefix, Name) :-
    format(atom(File), '~w/~w~w.pl', [Dir, Prefix, Name]),
    setup_call_cleanup(
        open(File, write, Out, [encoding(utf8)]),
        ( format(Out, ':- encoding(utf8).~n', []),
          format(Out, ':- module(~w~w, []).~n', [Prefix, Name]),
          forall(declaration(Name, before, Decl),
                 format(Out, ':- ~q.~n', [Decl])),
          forall(content(Name, Fact), format(Out, '~k.~n', [Fact])),
          forall(declaration(Name, after, Decl),
                 format(Out, ':- ~q.~n', [Decl]))
        ),
        close(Out)).

delete_files :-
    retract(dir(Dir)),
    delete_directory_and_contents(Dir).

%!  content(?Name, -Fact) is nondet.
%
%   The facts.  Each module defines f/N.

content(ints, f(I, J, K, L)) :-
    between(1, 300, I),
    J is I mod 7,
    K is (I mod 50)*1000-20000,
    L is (I mod 3)*(1<<40) - 5.
content(single, f(a, 1)).
content(types, f(I, A, F, S)) :-
    between(1, 200, I),
    X is I mod 20,
    atom_concat(a, X, A),
    F is X/8.0,
    string_concat("s", X, S).
content(special_floats, f(I, F)) :-
    nth1(I, [0.0, -0.0, 1.0, -1.5e300, 5.0e-324, 0.1], F).
content(text, f(I, A, S)) :-
    texts(Texts),
    nth1(I, Texts, A),
    atom_string(A, S).
content(null_var, f(A, B)) :-
    between(1, 100, I),
    (   I mod 10 =:= 0
    ->  true
    ;   A is I mod 15
    ),
    (   I mod 7 =:= 0
    ->  true
    ;   atom_concat(x, I, B)
    ).
content(all_var, f(_, _, I)) :-
    between(1, 10, I).
content(void_end, f(I, _, _)) :-
    between(1, 10, I).
content(void_middle, f(I, _, _, I)) :-
    between(1, 10, I).
content(null_const, f(I, A, B, C)) :-
    between(1, 100, I),
    (   I mod 10 =:= 3 -> A = null ; A is I mod 9 ),
    (   I mod 4 =:= 0 -> B = [] ; atom_concat(b, I, B) ),
    (   I < 30 -> C = "none" ; C is I/4.0 ).
content(null_first, f(I, A)) :-
    nth1(I, [null,null,1,2,null,1], A).
content(null_second, f(I, A)) :-
    nth1(I, [1,null,null,2,null,1], A).
content(all_nil, f(I, [])) :-
    between(1, 10, I).
content(duplicates, f(A, B)) :-
    between(1, 60, I),
    A is I mod 2,
    B is I mod 3.
content(retry, f(A, B, K)) :-           % only integers and atoms
    between(1, 40, I),
    A is I mod 4,
    B is I mod 7,
    K0 is I mod 3,
    atom_concat(k, K0, K).
content(wide, Fact) :-
    between(1, 20, I),
    findall(X, (between(1, 64, A), X is (I*A) mod 11), Args),
    Fact =.. [f|Args].
content(lines, f(I)) :-                 % see lines/1
    between(1, 20, I).
content(compound, f(I, A)) :-           % not a table
    between(1, 20, I),
    (   I =:= 15 -> A = g(I) ; A = I ).
content(mixed, f(I, A)) :-              % not a table
    nth1(I, [1,2,a,b,3], A).
content(shared, f(A, B)) :-             % not a table
    between(1, 20, I),
    (   I =:= 10 -> A = B ; A = I, B = I ).
content(bigint, f(I, A)) :-             % not a table
    between(1, 10, I),
    A is 1<<(I*10).
content(rule, (f(X) :- Body)) :-        % not a table
    member(X-Body, [1-true, 2-true, _-fail, 3-true]).

content(meta, f(I, a)) :-               % not a table
    between(1, 20, I).
content(meta_after, f(I, a)) :-         % not a table
    between(1, 20, I).
content(mode, f(I, a)) :-
    between(1, 20, I).

%!  declaration(?Name, ?Where, -Declaration) is nondet.

declaration(meta,       before, meta_predicate(f(?, :))).
declaration(meta_after, after,  meta_predicate(f(?, :))).
declaration(mode,       before, meta_predicate(f(?, +))).

%!  name(-Name) is nondet.
%
%   Enumerate the modules

name(Name) :-
    findall(N, content(N, _), Names0),
    sort(Names0, Names),
    member(Name, Names).

texts([ '', a, 'A b', 'hello world', '\u00e9l\u00e8ve', '\u00ff',
        '\u4e2d\u6587', '\U0001F600 smile', 'nul\000\char', '[]', '{}',
        'quote''s', '\n'
      ]).

no_table(compound).
no_table(mixed).
no_table(shared).
no_table(bigint).
no_table(rule).
no_table(meta).
no_table(meta_after).

load(Name, T, C) :-
    flag(Name, N, N+1),
    once(table_prefix(N, Prefix)),
    atom_concat(Prefix, Name, T),
    atom_concat(c_, Name, C),
    dir(Dir),
    forall(member(M, [T,C]),
           ( format(atom(File), '~w/~w', [Dir, M]),
             load_files(File, [imports([]), silent(true)])
           )).

unload(T, C) :-
    dir(Dir),
    forall(member(M, [T,C]),
           ( format(atom(File), '~w/~w', [Dir, M]),
             unload_file(File)
           )).

head(Name, Head) :-
    once(content(Name, Fact)),
    (   Fact = (Head0 :- _)
    ->  true
    ;   Head0 = Fact
    ),
    functor(Head0, N, A),
    functor(Head, N, A).

is_table(G) :-
    '$get_predicate_attribute'(G, fact_table, true).

%!  solutions(:Head, -Solutions)
%
%   Solutions is a list Head-Det, where Det is `true` for the last if the
%   goal left no choice point.

solutions(M:Head, Solutions) :-
    findall(Head-Det, call_cleanup(M:Head, Det=true), Solutions).

answers(G, Answers) :-
    solutions(G, Solutions),
    findall(Head, member(Head-_, Solutions), Answers).

%!  must_be_same(+T, +C, +Head)
%
%   Calling Head must give the same answers, in the same order.  The table
%   must be deterministic on the last answer.

must_be_same(T, C, Head) :-
    solutions(T:Head, TSol),
    answers(C:Head, CAns),
    findall(H, member(H-_, TSol), TAns),
    (   TAns =@= CAns
    ->  true
    ;   throw(error(different_answers(Head, TAns, CAns), _))
    ),
    (   append(Pre, [_-Det], TSol)
    ->  (   Det == true,
            forall(member(_-D, Pre), var(D))
        ->  true
        ;   throw(error(not_deterministic(Head), _))
        )
    ;   true
    ).

%!  modes(+Name, -Head) is nondet.
%
%   Generate calls with all combinations of instantiated arguments from the
%   facts and arguments that do not match.

modes(Name, Head) :-
    findall(Fact, content(Name, Fact), Facts),
    length(Facts, Len),
    Step is max(1, Len//15),
    nth0(I, Facts, Fact),
    I mod Step =:= 0,
    Fact =.. [F|Args0],
    length(Args0, Arity),
    (   Arity > 5
    ->  Max = 5
    ;   Max = Arity
    ),
    length(Pre0, Max),
    append(Pre0, Rest0, Args0),
    maplist(mode_arg, Pre0, Pre),
    same_length(Rest0, Rest),
    append(Pre, Rest, Args),
    Head =.. [F|Args].

mode_arg(_, _).
mode_arg(A, A) :-
    nonvar(A).

other_value(X) :-
    member(X, [ 0, 1, -1, 7, 1.0, 0.0, -0.0, 100000000000000000000000, 1r3,
                1152921504606846976, foo, null, [], '[]', "", "s1", '',
                "none", a1, f(x), [a], '\u4e2d\u6587', "\u4e2d\u6587",
                '\u4e2d'
              ]).

:- begin_tests(fact_tables).

test(is_table, true(Is == Expected)) :-
    findall(Name, name(Name), Names),
    findall(Name, (member(Name,Names), \+ no_table(Name)), Expected),
    findall(Name, ( member(Name, Names),
                    setup_call_cleanup(
                        load(Name, T, C),
                        ( head(Name, Head),
                          assertion(\+ is_table(C:Head)),
                          is_table(T:Head)
                        ),
                        unload(T, C))
                  ), Is).
test(modes,
     [ forall((name(N), N \== rule)),
       setup(load(N, T, C)), cleanup(unload(T, C))
     ]) :-
    head(N, Head1),
    (   no_table(N)
    ->  forall(modes(N, Head), must_be_same_answers(T, C, Head))
    ;   forall(modes(N, Head), must_be_same(T, C, Head)),
        assertion(is_table(T:Head1))
    ).
test(other_values,
     [ forall((name(N), \+ no_table(N))),
       setup(load(N, T, C)), cleanup(unload(T, C))
     ]) :-
    head(N, Head),
    functor(Head, _, Arity),
    forall(( between(1, Arity, I), I =< 5,
             other_value(X)
           ),
           ( arg(I, Head, X),
             must_be_same(T, C, Head)
           )).
test(shared_variables,
     [ forall(member(N, [ints, types, duplicates, null_var, all_var,
                         null_const, void_middle])),
       setup(load(N, T, C)), cleanup(unload(T, C))
     ]) :-
    head(N, Head),
    functor(Head, _, Arity),
    forall(( between(1, Arity, I), between(1, Arity, J), I < J,
             arg(I, Head, A), arg(J, Head, A)
           ),
           must_be_same_answers(T, C, Head)).
test(attributed_variables,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    findall(X-Y, (freeze(X, X mod 10 =:= 0), T:f(X,Y,_,_)), L1),
    findall(X-Y, (freeze(X, X mod 10 =:= 0), C:f(X,Y,_,_)), L2).
test(cut,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       X-Y == 1-1
     ]) :-
    T:f(X,Y,_,_),
    !.
test(nested,
     [ setup(load(duplicates, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    aggregate_all(count, (T:f(X,Y), T:f(Y,X)), L1),
    aggregate_all(count, (C:f(X1,Y1), C:f(Y1,X1)), L2).
test(gc,
     [ setup(load(text, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    findall(A-S, (T:f(_,A,S), garbage_collect, garbage_collect_atoms), L1),
    findall(A-S, C:f(_,A,S), L2).
test(retry_gc,                          % moves the stacks between retries
     [ forall(member(H-V,
                     [ f(_,B,_)-B, f(1,B,_)-B, f(_,1,k1)-x, f(1,_,K)-K ])),
       setup(load(retry, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    aggregate_all(bag(V-X), (T:H, trim_stacks, use_stacks(20000, X)), L1),
    aggregate_all(bag(V-X), (C:H, use_stacks(20, X)), L2).
test(retry_debug,                       % change to the foreign predicate
     [ forall(member(H, [f(_,_,_), f(1,_,_), f(_,1,k1)])),
       setup(load(retry, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    flag(retry_debug, Old, 0),
    call_cleanup(
        findall(H, ( T:H,
                     flag(retry_debug, N, N+1),
                     (   N mod 3 =:= 1
                     ->  set_prolog_flag(debug, true)
                     ;   set_prolog_flag(debug, false)
                     )), L1),
        set_prolog_flag(debug, false)),
    flag(retry_debug, _, Old),
    findall(H, C:H, L2).
test(retry_cut,
     [ setup(load(retry, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    findall(X-Y, (between(1,5,X), retry_cut(T, X, Y)), L1),
    findall(X-Y, (between(1,5,X), retry_cut(C, X, Y)), L2).
test(repeat,                            % 2nd time finds the atom handle
     [ forall(member(N, [types, text, retry, null_const, null_var])),
       setup(load(N, T, C)), cleanup(unload(T, C))
     ]) :-
    forall(( between(1, 3, _), modes(N, Head) ),
           must_be_same(T, C, Head)).
test(clauses,                           % Creates clauses from the table
     [ forall((name(N), \+ no_table(N))),
       setup(load(N, T, C)), cleanup(unload(T, C))
     ]) :-
    head(N, Head),
    findall(Head, T:Head, L1),
    assertion(is_table(T:Head)),
    findall(Head-Vm, (clause(T:Head, true, R), vm(R, Vm)), L2),
    findall(Head-Vm, (clause(C:Head, true, R), vm(R, Vm)), L3),
    assertion(L2 =@= L3),
    convert(T:Head),
    assertion(\+ is_table(T:Head)),
    findall(Head, member(Head-_, L2), L4),
    assertion(L1 =@= L4),
    forall(modes(N, Head1), must_be_same_answers(T, C, Head1)).
test(convert_while_running,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       L == L2
     ]) :-
    findall(X, ( T:f(X,_,_,_),
                 (   X == 10
                 ->  aggregate_all(count, '$clause'(T:f(_,_,_,_), _, _, _),
                                   Count),
                     assertion(Count == 300),
                     garbage_collect_clauses
                 ;   true
                 )
               ), L),
    numlist(1, 300, L2).
test(unload_while_running,
     [ setup(load(ints, T, C)),
       L == L2
     ]) :-
    findall(X, ( T:f(X,_,_,_),
                 (   X == 10
                 ->  unload(T, C),
                     garbage_collect_clauses,
                     garbage_collect_atoms
                 ;   true
                 )
               ), L),
    numlist(1, 300, L2).
test(properties,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       P1 == P2
     ]) :-
    G = f(_,_,_,_),
    T:G, !,
    findall(P, property(T:G, P), P1),
    findall(P, property(C:G, P), P2),
    assertion(is_table(T:G)).
test(det,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       E1-E2 =@= determinism_error(T:f/4, det, nondet, property)-
                 determinism_error(C:f/4, det, nondet, property)
     ]) :-
    once(T:f(_,_,_,_)),
    assertion(is_table(T:f(_,_,_,_))),
    '$set_predicate_attribute'(T:f(_,_,_,_), det, true),
    '$set_predicate_attribute'(C:f(_,_,_,_), det, true),
    catch(T:f(_,_,_,_), error(E1, _), true),
    catch(C:f(_,_,_,_), error(E2, _), true).
test(wrap,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       [L1,L2,L3] == [L,L,L]
     ]) :-
    once(T:f(_,_,_,_)),
    G = T:f(X,2,_,_),
    findall(X, C:f(X,2,_,_), L),
    flag(wrapped, _, 0),
    wrap_predicate(T:f(_,_,_,_), test, Wrapped,
                   (flag(wrapped, N, N+1), Wrapped)),
    findall(X, G, L1),
    convert(T:f(_,_,_,_)),
    findall(X, G, L2),
    flag(wrapped, Count, 0),
    assertion(Count == 2),
    unwrap_predicate(T:f/4, test),
    findall(X, G, L3).
test(clause,
     [ forall(name(N)),
       setup(load(N, T, C)), cleanup(unload(T, C))
     ]) :-
    head(N, Head1),
    forall(modes(N, Head),
           forall(clause_goal(M, Head, Goal, Templ),
                  ( findall(Templ, call_in(M, T, Goal), L1),
                    findall(Templ, call_in(M, C, Goal), L2),
                    assertion(L1 =@= L2)
                  ))),
    (   no_table(N)
    ->  true
    ;   assertion(is_table(T:Head1))
    ).
test(reference,
     [ setup(load(types, T, C)), cleanup(unload(T, C)),
       Refs2-Refs3 == Refs1-Refs1
     ]) :-
    H = f(I,_,_,_),
    findall(I-R, (clause(T:H, true, R), I mod 3 =:= 0), Refs1),
    findall(I-R, (nth_clause(T:H, I, R), I mod 3 =:= 0), Refs2),
    forall(member(X-R, Refs1),
           ( clause(T:H1, B, R),
             assertion(B == true),
             assertion(arg(1, H1, X)),
             nth_clause(P, Nth, R),
             assertion(P-Nth =@= (T:f(_,_,_,_))-X)
           )),
    assertion(is_table(T:H)),
    convert(T:H),
    assertion(\+ is_table(T:H)),
    findall(I-R, (clause(T:H, true, R), I mod 3 =:= 0), Refs3),
    forall(member(X-R, Refs1),
           ( nth_clause(_, Nth, R),
             assertion(Nth == X)
           )).
test(reference_gc,
     [ setup(load(types, T, C)), cleanup(unload(T, C)),
       L1 =@= L2
     ]) :-
    forall(between(1, 5, _),
           ( forall(clause(T:f(_,_,_,_), true, _), true),
             garbage_collect_atoms
           )),
    assertion(is_table(T:f(_,_,_,_))),
    findall(H, (H=f(_,_,_,_), clause(T:H, true, _)), L1),
    convert(T:f(_,_,_,_)),
    garbage_collect_atoms,
    findall(H, (H=f(_,_,_,_), clause(T:H, true, _)), L2).
test(reference_erased,
     [ setup(load(ints, T, C)),
       Erased == [true]
     ]) :-
    findall(R, clause(T:f(_,_,_,_), true, R), Refs),
    assertion(is_table(T:f(_,_,_,_))),
    unload(T, C),
    garbage_collect_clauses,
    assertion(forall(member(R, Refs), \+ clause(_, _, R))),
    findall(E, (member(R, Refs), clause_property(R, erased), E=true), Es),
    sort(Es, Erased),
    same_length(Refs, Es).
test(convert_while_clause,
     [ setup(load(ints, T, C)), cleanup(unload(T, C)),
       L-All == L2-true
     ]) :-
    H = f(X,_,_,_),
    findall(X-R, ( clause(T:H, true, R),
                   (   X == 10
                   ->  convert(T:H),
                       garbage_collect_clauses,
                       garbage_collect_atoms
                   ;   true
                   )
                 ), L),
    findall(X-R, clause(T:H, true, R), L2),
    (   forall(member(_-R, L), clause(_, true, R))
    ->  All = true
    ;   All = false
    ).
test(break,
     [ condition(current_prolog_flag(threads, true)),
       setup(load(ints, T, C)), cleanup(unload(T, C))
     ]) :-
    clause(T:f(5,_,_,_), true, R),
    assertion(is_table(T:f(_,_,_,_))),
    catch(ignore('$break_at'(R, 0, true)), _, true),
    assertion(\+ is_table(T:f(_,_,_,_))),
    catch(ignore('$break_at'(R, 0, false)), _, true).
test(reference_threads,
     [ condition(current_prolog_flag(threads, true)),
       forall(between(1, 5, _)),
       setup(load(types, T, C)), cleanup(unload(T, C)),
       Status == [true]
     ]) :-
    findall(Id, ( between(1, 8, I),
                  thread_create(use_references(I, T), Id)
                ), Ids),
    maplist(thread_join, Ids, All),
    sort(All, Status).
test(line,
     [ setup(load(lines, T, C)), cleanup(unload(T, C)),
       L1 == L2
     ]) :-
    findall(X-L, (clause(T:f(X), true, R), clause_property(R,line_count(L))),
            L1),
    findall(X-L, (clause(C:f(X), true, R), clause_property(R,line_count(L))),
            L2).
test(threads,
     [ condition(current_prolog_flag(threads, true)),
       setup(load(types, T, C)), cleanup(unload(T, C)),
       Status == [true]
     ]) :-
    findall(Id, ( between(1, 8, _),
                  thread_create(forall(modes(types, Head),
                                       must_be_same(T, C, Head)), Id)
                ), Ids),
    maplist(thread_join, Ids, All),
    sort(All, Status).

:- end_tests(fact_tables).

%!  use_stacks(+Depth, -X)
%
%   Use the local and global stack and run the garbage collector.

use_stacks(Depth, X) :-
    deep(Depth, L),
    garbage_collect,
    last(L, X).

deep(0, [x]) :-
    !.
deep(N, [N|T]) :-
    N1 is N-1,
    deep(N1, T),
    true.

retry_cut(M, X, Y) :-
    M:f(A, X, _),
    M:f(A, Y, _),
    Y > X,
    !.

%!  clause_goal(-Module, +Head, -Goal, -Template) is nondet.
%
%   Goals to compare.  `M` in Goal is the module of the predicate.

clause_goal(M, H, clause(M:H, B), H-B).
clause_goal(M, H, clause(M:H, B, _), H-B).
clause_goal(M, H, (rule(M:H, R), \+ H \= R), H-R).    % clauses only use
clause_goal(M, H, (rule(M:H, R, _), \+ H \= R), H-R). % the index
clause_goal(M, H, clause(M:H, fail), H).
clause_goal(M, H, clause(M:H, true, a), H).
clause_goal(M, H, (nth_clause(M:G, N, R), clause(M:H, B, R)), N-H-B) :-
    functor(H, Name, Arity),
    functor(G, Name, Arity).
clause_goal(M, H, (nth_clause(M:G, 3, R), clause(M:H, B, R)), H-B) :-
    functor(H, Name, Arity),
    functor(G, Name, Arity).
clause_goal(M, H, nth_clause(M:G, 1000, _), x) :-
    functor(H, Name, Arity),
    functor(G, Name, Arity).

call_in(M, M, Goal) :-
    catch(Goal, error(type_error(_,_), _), fail).

convert(G) :-                           % no table for the variable names
    forall('$clause'(G, _, _, _), true).

use_references(I, T) :-
    forall(between(1, 20, J),
           ( (   I =:= 1,
                 J =:= 10
             ->  convert(T:f(_,_,_,_))
             ;   true
             ),
             (   I =:= 2
             ->  garbage_collect_atoms,
                 garbage_collect_clauses
             ;   true
             ),
             forall(( H = f(_,_,_,_),
                      clause(T:H, true, R)
                    ),
                    ( clause(T:H2, true, R),
                      H2 =@= H
                    ))
           )).

property(G, P) :-
    member(P, [ defined, static, number_of_clauses(_), number_of_rules(_),
                foreign, dynamic, nodebug, visible ]),
    predicate_property(G, P).

must_be_same_answers(T, C, Head) :-
    answers(T:Head, L1),
    answers(C:Head, L2),
    assertion(L1 =@= L2).

vm(Clause, Codes) :-
    '$fetch_vm'(Clause, 0, Next, Instr),
    Codes = [Instr|Rest],
    vm(Next, Clause, Rest).

vm(PC, Clause, Codes) :-
    (   '$fetch_vm'(Clause, PC, Next, Instr)
    ->  Codes = [Instr|Rest],
        vm(Next, Clause, Rest)
    ;   Codes = []
    ).

:- else.

test_fact_tables.

:- endif.
