/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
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

:- module(test_fact_segments, [test_fact_segments/0]).

has_foreign_lib(Name) :-
    exists_source(library(Name)),
    catch(load_files(library(Name), [if(not_loaded), imports([])]), _, fail).

:- if(has_foreign_lib(process)).

:- use_module(library(plunit)).
:- use_module(library(process)).
:- use_module(library(aggregate)).
:- use_module(library(apply)).
:- use_module(library(debug)).
:- use_module(library(filesex)).
:- use_module(library(gensym)).
:- use_module(library(lists)).
:- use_module(library(prolog_proof)).

/** <module> Test fact tables for dynamic predicates

Facts of a dynamic predicate that are loaded from a .qlf file are a single
clause (segment) in the clause list.  Each test uses its own file, compiled
by another process, because loading a file again loads clauses.

Clause GC creates such tables by merging clauses.  This is tested by the unit
`merge_facts`.
*/

test_fact_segments :-
    run_tests([ fact_segments, merge_facts ]).

:- dynamic
    dir/1.                              % directory holding the files

rows(300).

create :-
    tmp_file(fact_segments, Dir),
    asserta(dir(Dir)),
    make_directory_path(Dir),
    findall(Name, module(Name), Names),
    forall(member(Name, Names), create(Name)),
    format(string(Goal),
           "set_prolog_flag(dynamic_fact_table_threshold, 0),\c
            forall(member(F, ~q),\c
                   (qcompile(F, [imports([])]), unload_file(F)))",
           [Names]),
    process_create(prolog(swipl),
                   ['-f', none, '--no-packs', '--no-pce', '-g', Goal,
                    '-t', halt],
                   [cwd(Dir)]).

cleanup :-
    retract(dir(Dir)),
    delete_directory_and_contents(Dir).

module(call).
module(string).
module(add).
module(running).
module(expand_choice).
module(expand_next).
module(expand_erased).
module(clause).
module(retract).
module(retract_running).
module(retractall).
module(transaction).
module(snapshot).
module(load_transaction).
module(static).
module(properties).
module(unload).
module(unload_running).
module(stack_gc).
module(debugger).
module(threads).
module(save).
module(rows).
module(rows_running).
module(rows_nondet).
module(rows_ref).
module(rows_erase).
module(rows_queue).
module(rows_threads).
module(proof).
module(random1).
module(random2).
module(random3).

%!  row(+I, -Key, -Atom, -Float)

row(I, K, A, F) :-
    K is I mod 100,
    AN is I mod 7,
    atom_concat(a, AN, A),
    F is I/2.0.

string_row(1, "").
string_row(2, "hello").
string_row(2, "caf\u00e9").
string_row(3, "\u20ac 100").

create(Name) :-
    dir(Dir),
    rows(Rows),
    format(atom(Pl), '~w/~w.pl', [Dir, Name]),
    setup_call_cleanup(
        open(Pl, write, Out, [encoding(utf8)]),
        ( format(Out, ':- module(~q, []).~n', [Name]),
          format(Out, ':- dynamic f/3, v/2, s/2.~n', []),
          forall(( between(1, Rows, I), row(I, K, A, F) ),
                 format(Out, 'f(~q, ~q, ~q).~n', [K, A, F])),
          format(Out, 'v(1, a).~nv(2, _).~nv(3, b).~n', []),
          forall(string_row(K, S), format(Out, 's(~q, ~q).~n', [K, S]))
        ),
        close(Out)).

load(M) :-
    dir(Dir),
    format(atom(Qlf), '~w/~w.qlf', [Dir, M]),
    load_files(Qlf, [imports([])]).

unload(M) :-                            % loaded as the source
    dir(Dir),
    format(atom(Pl), '~w/~w.pl', [Dir, M]),
    unload_file(Pl).

is_table(M:G) :-
    '$get_predicate_attribute'(M:G, fact_table, true).

%!  expand(+M)
%
%   Replace the tables of M:f/3 by clauses.  Getting the variable names
%   of a clause requires this.

expand(M) :-
    forall('$clause'(M:f(_,_,_), true, _, _), true),
    assertion(\+ is_table(M:f(_,_,_))).

reference(Rows) :-
    rows(N),
    findall(f(K,A,F), (between(1, N, I), row(I, K, A, F)), Rows).

facts(M, Rows) :-
    findall(f(K,A,F), M:f(K,A,F), Rows).

pattern(f(_,_,_)).
pattern(f(7,_,_)).
pattern(f(0,_,_)).
pattern(f(100,_,_)).
pattern(f(x,_,_)).
pattern(f(_,a3,_)).
pattern(f(_,nope,_)).
pattern(f(_,_,2.5)).
pattern(f(_,_,1000.5)).
pattern(f(_,_,2)).
pattern(f(7,a0,_)).
pattern(f(7,_,3.5)).
pattern(f(7,a0,3.5)).
pattern(f(7,a1,3.5)).
pattern(f(X,_,X)).
pattern(f(_,X,X)).
pattern(f(g(_),_,_)).

:- begin_tests(fact_segments, [setup(create), cleanup(cleanup)]).

test(call, [ setup(load(call)), cleanup(unload(call)),
             [Wrong,V1,V2] == [[],[1-a,2-x,3-b],[1,2]] ]) :-
    M = call,
    assertion(is_table(M:f(_,_,_))),
    reference(Ref),
    findall(P,
            ( pattern(P),
              findall(P, member(P, Ref), Expected),
              findall(P, M:P, Answers),
              Answers \== Expected
            ),
            Wrong),
    findall(X-Y, (M:v(X,Y), ignore(Y = x)), V1),
    findall(X, M:v(X,a), V2),
    assertion(is_table(M:f(_,_,_))).
test(det, [ setup(load(call)), cleanup(unload(call)), D == true ]) :-
    call_cleanup(call:f(_,_,150.0), D = true).
test(attvar, [ setup(load(call)), cleanup(unload(call)), Ks == [5,6,7] ]) :-
    rows(N),
    findall(K,
            ( freeze(K, (K > 4, K < 8)),
              call:f(K, _, F),
              F < N/8.0
            ), Ks).
test(string, [ setup(load(string)), cleanup(unload(string)),
               [All,Two,Keys,Table] ==
               [Ref,["hello","caf\u00e9"],[3],true] ]) :-
    M = string,
    findall(K-S, string_row(K, S), Ref),
    findall(K-S, M:s(K, S), All),
    findall(S, M:s(2, S), Two),
    findall(K, M:s(K, "\u20ac 100"), Keys),
    ( is_table(M:s(_,_)) -> Table = true ; Table = false ).
test(add, [ setup(load(add)), cleanup(unload(add)),
            [Wrong,Table] == [[],true] ]) :-
    M = add,
    reference(Ref0),
    asserta(M:f(0, first, 0.5)),
    assertz(M:f(7, last, 0.25)),
    assertz((M:f(rule, X, Y) :- X = a, Y = 1)),
    ( is_table(M:f(_,_,_)) -> Table = true ; Table = false ),
    append([f(0,first,0.5)|Ref0], [f(7,last,0.25), f(rule,a,1)], Ref),
    findall(P,
            ( ( P = f(rule,_,_) ; pattern(P) ),
              findall(P, member(P, Ref), Expected),
              findall(P, M:P, Answers),
              Answers \== Expected
            ),
            Wrong).
test(running, [ setup(load(running)), cleanup(unload(running)),
                [Seen,Now] == [Rows,Now1] ]) :-
    M = running,                        % logical update view
    rows(Rows),
    Now1 is 2*Rows,
    aggregate_all(count, ( M:f(K,A,F), assertz(M:f(K,A,F)) ), Seen),
    aggregate_all(count, M:f(_,_,_), Now).
test(expand_choice, [ setup(load(expand_choice)),
                      cleanup(unload(expand_choice)),
                      [Rows,Table] == [Ref,false] ]) :-
    M = expand_choice,
    reference(Ref0),
    assertz(M:f(end, end, 0.0)),        % found after the table
    append(Ref0, [f(end,end,0.0)], Ref),
    State = state(0),
    findall(f(K,A,F),
            ( M:f(K,A,F),
              arg(1, State, C0), C is C0+1, nb_setarg(1, State, C),
              (   C == 10
              ->  expand(M),
                  garbage_collect_clauses
              ;   C == 20
              ->  garbage_collect_clauses
              ;   true
              )
            ), Rows),
    ( is_table(M:f(_,_,_)) -> Table = true ; Table = false ).
test(expand_next, [ setup(load(expand_next)), cleanup(unload(expand_next)),
                    Rows == Ref ]) :-   % the choice point is on the table
    M = expand_next,
    reference(Ref0),
    asserta(M:f(begin, begin, 0.0)),
    Ref = [f(begin,begin,0.0)|Ref0],
    findall(f(K,A,F),
            ( M:f(K,A,F),
              (   K == begin
              ->  expand(M),
                  garbage_collect_clauses
              ;   true
              )
            ), Rows).
test(expand_erased, [ setup(load(expand_erased)),
                      cleanup(unload(expand_erased)),
                      Rows == Ref ]) :- % clause GC removes the next clause
    M = expand_erased,
    reference(Ref0),
    asserta(M:f(begin, begin, 0.0)),
    forall(between(1, 50, _), assertz(M:f(erased, erased, 0.0))),
    assertz(M:f(end, end, 0.0)),
    retractall(M:f(erased, _, _)),
    append([f(begin,begin,0.0)|Ref0], [f(end,end,0.0)], Ref),
    findall(f(K,A,F),
            ( M:f(K,A,F),
              (   K == begin
              ->  expand(M),
                  garbage_collect_clauses,
                  garbage_collect_clauses,
                  numlist(1, 200, L),   % reuse the memory
                  forall(member(X, L), assertz(M:v(X, X)))
              ;   true
              )
            ), Rows).
test(clause, [ setup(load(clause)), cleanup(unload(clause)),
               [Rows,Nth] == [Ref,Ref10] ]) :-
    M = clause,
    reference(Ref),
    nth1(10, Ref, Ref10),
    findall(f(K,A,F), clause(M:f(K,A,F), true), Rows),
    nth_clause(M:f(_,_,_), 10, CRef),
    clause(M:Nth, true, CRef).
test(retract, [ setup(load(retract)), cleanup(unload(retract)),
                [L,Rows] == [3,Ref] ]) :-
    M = retract,
    reference(Ref0),
    exclude([f(7,_,_)]>>true, Ref0, Ref),
    aggregate_all(count, retract(M:f(7,_,_)), L),
    facts(M, Rows).
test(retract_running, [ setup(load(retract_running)),
                        cleanup(unload(retract_running)),
                        [Rows,Left] == [Ref,[]] ]) :-
    M = retract_running,
    reference(Ref),
    findall(f(K,A,F),
            ( M:f(K,A,F), once(retract(M:f(K,A,F))) ),
            Rows),
    facts(M, Left).
test(retractall, [ setup(load(retractall)), cleanup(unload(retractall)),
                   [C1,C2] == [297,0] ]) :-
    M = retractall,
    retractall(M:f(7,_,_)),
    aggregate_all(count, M:f(_,_,_), C1),
    retractall(M:f(_,_,_)),
    garbage_collect_clauses,
    aggregate_all(count, M:f(_,_,_), C2).
test(transaction, [ setup(load(transaction)), cleanup(unload(transaction)),
                    [In,Out1,Out2] == [298,Rows,298] ]) :-
    M = transaction,
    rows(Rows),
    Change = ( retract(M:f(7,_,_)), retractall(M:f(8,_,_)),
               assertz(M:f(new,new,0.0)), assertz(M:f(new,new,1.0)),
               aggregate_all(count, M:f(_,_,_), C)
             ),
    catch(transaction((Change, throw(rollback(C)))), rollback(In), true),
    aggregate_all(count, M:f(_,_,_), Out1),
    transaction(once(Change)),
    aggregate_all(count, M:f(_,_,_), Out2).
test(snapshot, [ setup(load(snapshot)), cleanup(unload(snapshot)),
                 [In,Out] == [0,Ref] ]) :-
    M = snapshot,
    reference(Ref),
    snapshot(( retractall(M:f(_,_,_)),
               garbage_collect_clauses,
               aggregate_all(count, M:f(_,_,_), In) )),
    facts(M, Out).
test(load_transaction, [ cleanup(unload(load_transaction)),
                         Rows == Ref ]) :-
    reference(Ref),
    transaction(load(load_transaction)),
    facts(load_transaction, Rows).
test(static, [ setup(load(static)), cleanup(unload(static)),
               Rows == Ref ]) :-
    M = static,
    reference(Ref),
    compile_predicates([M:f/3]),
    facts(M, Rows).
test(properties, [ setup(load(properties)), cleanup(unload(properties)),
                   [C,R,Table] == [Rows,0,true] ]) :-
    M = properties,
    rows(Rows),
    forall(predicate_property(M:f(_,_,_), _), true),
    predicate_property(M:f(_,_,_), number_of_clauses(C)),
    predicate_property(M:f(_,_,_), number_of_rules(R)),
    predicate_property(M:f(_,_,_), dynamic),
    ( is_table(M:f(_,_,_)) -> Table = true ; Table = false ).
test(unload, [ setup(load(unload)), Count == 0 ]) :-
    M = unload,
    M:f(7, _, _),
    unload(M),
    garbage_collect_clauses,
    aggregate_all(count, catch(M:f(_,_,_), error(_,_), fail), Count),
    !.
test(unload_running, [ setup(load(unload_running)), Rows == Ref ]) :-
    M = unload_running,
    reference(Ref),
    findall(f(K,A,F),
            ( M:f(K,A,F),
              (   F =:= 5.0
              ->  unload(M),
                  garbage_collect_clauses
              ;   true
              )
            ), Rows).
test(stack_gc, [ setup(load(stack_gc)), cleanup(unload(stack_gc)),
                 [Wrong,V] == [[],[1-a,2-x,3-b]] ]) :-
    M = stack_gc,
    reference(Ref),
    findall(P,
            ( member(P, [f(_,_,_), f(7,_,_), f(_,a3,_), f(X,_,X)]),
              findall(P, member(P, Ref), Expected),
              findall(P, ( M:P, garbage_collect,
                           numlist(1, 500, L), L = [_|_],
                           trim_stacks ), Answers),
              Answers \== Expected
            ),
            Wrong),
    findall(A-B, ( M:v(A,B), garbage_collect, ignore(B = x) ), V).
test(debugger, [ setup(load(debugger)), cleanup(unload(debugger)),
                 [Rows,Ks] == [Ref,Exp] ]) :-
    M = debugger,                       % uses solveSegment()
    reference(Ref),
    findall(K, member(f(K,a3,_), Ref), Exp),
    setup_call_cleanup(
        ( prolog_debug_mode(Old), set_prolog_flag(debug, true) ),
        ( facts(M, Rows),
          findall(K, M:f(K,a3,_), Ks)
        ),
        set_prolog_flag(debug, Old)).
test(threads, [ condition(current_prolog_flag(threads, true)),
                setup(load(threads)), cleanup(unload(threads)),
                Wrong == [] ]) :-       % expand while others are running
    M = threads,
    rows(Rows),
    findall(Id,
            ( between(1, 8, I),
              thread_create(check_count(M, Rows, I), Id)
            ), Ids),
    maplist([Id,Status]>>thread_join(Id, Status), Ids, Status),
    exclude(==(true), Status, Wrong).
test(save, [ setup(load(save)), cleanup(unload(save)),
             Count == Rows ]) :-        % copy using the clauses
    rows(Rows),
    copy_predicate_clauses(save:f/3, save:g/3),
    aggregate_all(count, save:g(_,_,_), Count).

test(rows, [ setup(load(rows)), cleanup(unload(rows)),
             [L,Rows,Nth,C,Table] == [3,Ref,Ref10,297,true] ]) :-
    M = rows,                           % none of these expands the table
    reference(Ref0),
    exclude([f(7,_,_)]>>true, Ref0, Ref),
    nth1(10, Ref, Ref10),
    aggregate_all(count, retract(M:f(7,_,_)), L),
    garbage_collect_clauses,
    findall(f(K,A,F), clause(M:f(K,A,F), true), Rows),
    facts(M, Rows2),
    assertion(Rows == Rows2),
    nth_clause(M:f(_,_,_), 10, CRef),
    clause(M:Nth, true, CRef),
    nth_clause(H, N, CRef),
    assertion(H-N =@= (M:f(_,_,_))-10),
    predicate_property(M:f(_,_,_), number_of_clauses(C)),
    findall(I, nth_clause(M:f(_,_,_), I, _), Is),
    assertion(numlist(1, C, Is)),
    \+ retract((M:f(_,_,_) :- fail)),
    ( is_table(M:f(_,_,_)) -> Table = true ; Table = false ).
test(rows_running, [ setup(load(rows_running)), cleanup(unload(rows_running)),
                     [Rows,Left,C] == [Ref,[],0] ]) :-
    M = rows_running,                   % logical update view
    reference(Ref),
    findall(f(K,A,F),
            ( M:f(K,A,F),
              (   K == 5
              ->  retractall(M:f(6,_,_)),
                  retractall(M:f(_,a3,_)),
                  garbage_collect_clauses
              ;   F =:= 100.0
              ->  retractall(M:f(_,_,_)),
                  garbage_collect_clauses
              ;   true
              )
            ), Rows),
    facts(M, Left),
    garbage_collect_clauses,
    predicate_property(M:f(_,_,_), number_of_clauses(C0)),
    C = C0.
test(rows_nondet, [ setup(load(rows_nondet)), cleanup(unload(rows_nondet)),
                    [Rows,Left] == [Ref,[f(x,y,1)]] ]) :-
    M = rows_nondet,                    % convert while retracting
    reference(Ref),
    assertz((M:f(x,y,Z) :- Z = 1)),
    findall(f(K,A,F),
            ( retract(M:f(K,A,F)),
              (   F =:= 50.0
              ->  expand(M),
                  garbage_collect_clauses
              ;   true
              )
            ), Rows),
    facts(M, Left).
test(rows_ref, [ setup(load(rows_ref)), cleanup(unload(rows_ref)),
                 [R1,Row,N] == [R2,f(9,a2,4.5),9] ]) :-
    M = rows_ref,                       % references remain valid
    clause(M:f(9,_,4.5), true, R1),
    nth_clause(M:f(_,_,_), 1, R0),
    erase(R0),
    assertion(\+ clause(_, _, R0)),
    garbage_collect_clauses,
    garbage_collect_atoms,
    expand(M),
    garbage_collect_clauses,
    clause(M:f(9,_,4.5), true, R2),
    clause(M:Row, true, R1),
    nth_clause(_, N0, R1),
    N is N0+1.
test(rows_erase, [ setup(load(rows_erase)), cleanup(unload(rows_erase)),
                   [L,Out] == [[300,299,294,9],300] ]) :-
    M = rows_erase,                     % nested transactions
    catch(transaction(
              ( count(M, C0),
                transaction(catch(transaction(( retract(M:f(7,_,_)),
                                                count(M, C1),
                                                throw(undo(C1)) )),
                                  undo(C1), true)),
                transaction(( retractall(M:f(0,_,_)),
                              retractall(M:f(1,_,_)),
                              count(M, C2) )),
                forall(( clause(M:f(K,_,_), true, R), K > 4 ), erase(R)),
                count(M, C3),
                throw(done([C0,C1,C2,C3])) )),
          done(L), true),
    count(M, Out).
test(rows_queue, [ condition(current_prolog_flag(threads, true)),
                   setup(load(rows_queue)), cleanup(unload(rows_queue)),
                   N == Rows ]) :-
    M = rows_queue,                     % each row is retracted once
    rows(Rows),
    findall(Id,
            ( between(1, 8, _),
              thread_create(forall(drain(M), true), Id)
            ), Ids),
    maplist([Id]>>thread_join(Id, true), Ids),
    aggregate_all(count, M:v(got,_), N).
test(rows_threads, [ condition(current_prolog_flag(threads, true)),
                     setup(load(rows_threads)), cleanup(unload(rows_threads)),
                     [Wrong,C] == [[],0] ]) :-
    M = rows_threads,                   % readers, writers and expansion
    findall(Id,
            ( between(1, 8, I),
              thread_create(update_rows(M, I), Id)
            ), Ids),
    maplist([Id,Status]>>thread_join(Id, Status), Ids, Status),
    exclude(==(true), Status, Wrong),
    aggregate_all(count, M:f(_,_,_), C).
test(proof, [ setup(load(proof)), cleanup(unload(proof)),
              [Row,Table] == [f(9,a4,54.5),true] ]) :-
    M = proof,                          % find the row used in a proof
    record_proof((M:f(9,A,F), F > 50), Proof),
    !,
    assertion(A-F == a4-54.5),
    proof_children(Proof, [Node|_]),
    proof_clause(Node, Ref),
    clause(M:Row, true, Ref),
    ( is_table(M:f(_,_,_)) -> Table = true ; Table = false ).
test(random, [ forall(member(M, [random1,random2,random3])),
               setup(load(M)), cleanup(unload(M)),
               Diff == [] ]) :-
    atom_concat(random, SeedA, M),
    atom_number(SeedA, Seed),
    random_updates(M, Seed, 150, Diff).

:- end_tests(fact_segments).

:- begin_tests(merge_facts, [ setup(merge_setup(Old)),
                              cleanup(merge_cleanup(Old)) ]).

test(merge, [ setup(filled(M)), cleanup(emptied(M)),
              [Rows,Nths,C,Ks,Table] == [Ref,Ref,N,Ks0,true] ]) :-
    reference(Ref),
    length(Ref, N),
    facts(M, Rows),
    findall(f(K,A,F),
            ( nth_clause(M:f(_,_,_), _, R), clause(M:f(K,A,F), true, R) ),
            Nths),
    predicate_property(M:f(_,_,_), number_of_clauses(C)),
    findall(K, member(f(K,a3,_), Ref), Ks0),
    findall(K, M:f(K,a3,_), Ks),
    table(M, Table).
test(mixed, [ cleanup(emptied(M)), Rows == Ref ]) :-
    M = mixed,                          % rules, types that do not fit
    emptied(M),
    forall(between(1, 200, I), assertz(M:f(I, a, I))),
    forall(between(201, 400, I), assertz(M:f(b, I, "s"))),
    assertz((M:f(401, X, X) :- X = 401)),
    forall(between(402, 600, I), assertz(M:f(I, g(I), I))),
    forall(between(601, 800, I), ( Y is I/2.0, assertz(M:f(I, _, Y)))),
    findall(K-A, M:f(K,A,_), Ref0),
    collect,
    assertion(table(M, true)),
    findall(K-A, M:f(K,A,_), Rows0),
    maplist(ground_pair, Ref0, Ref),
    maplist(ground_pair, Rows0, Rows).
test(grow, [ setup(filled(M)), cleanup(emptied(M)),
             [Rows,Table] == [Ref,true] ]) :-
    reference(Ref0),                    % merge the table and the clauses
    forall(member(f(K,A,F), Ref0), assertz(M:f(K,A,F))),
    collect,
    reverse(Ref0, Rev),
    forall(member(f(K,A,F), Rev), asserta(M:f(K,A,F))),
    forall(member(f(K,A,F), Ref0), assertz(M:f(K,A,F))),
    collect,
    append([Ref0,Ref0,Ref0,Ref0], Ref),
    facts(M, Rows),
    table(M, Table).
test(atoms, [ cleanup(emptied(M)),
              [Rows1,Rows2] == [Ref1,Ref2] ]) :-
    % merged tables must reference their atoms, also after merging again
    M = merged_atoms,
    dynamic(M:f/3),
    atom_rows(M, 1, 100),
    collect,
    assertion(table(M, true)),
    garbage_collect_atoms,
    atom_values(M, Rows1),
    atom_refs(1, 100, Ref1),
    atom_rows(M, 101, 300),
    collect,
    collect,                            % discard the first table
    garbage_collect_atoms,
    atom_values(M, Rows2),
    atom_refs(1, 300, Ref2).
test(atoms_released, [ cleanup(emptied(M)), true(Left < 10) ]) :-
    M = merged_atoms2,
    dynamic(M:f/3),
    atom_rows(M, 1001, 1300),
    collect,
    assertion(table(M, true)),
    retractall(M:f(_,_,_)),
    collect,
    garbage_collect_atoms,
    aggregate_all(count, ( current_atom(A),
                           sub_atom(A, 0, _, _, 'merged atom 1')
                         ), Left).
test(running, [ setup(clauses(M)), cleanup(emptied(M)),
                [Rows,Left,Table] == [Ref,Ref1,true] ]) :-
    reference(Ref),                     % retract while merging
    exclude([f(5,_,_)]>>true, Ref, Ref1),
    findall(f(K,A,F),
            ( clause(M:f(K,A,F), true),
              (   F =:= 1.0
              ->  collect
              ;   F =:= 100.0
              ->  retractall(M:f(5,_,_)),
                  collect
              ;   true
              )
            ), Rows),
    facts(M, Left),
    table(M, Table).
test(retract, [ setup(clauses(M)), cleanup(emptied(M)),
                [Rows,Now,Left] == [Ref,Nows,0] ]) :-
    reference(Ref),                     % retract merged clauses
    length(Ref, N),
    numlist(1, N, L0),
    reverse([0|L0], [_|Nows]),
    findall(f(K,A,F)-C,
            ( retract(M:f(K,A,F)),
              ( F =:= 5.0 -> collect ; true ),
              count(M, C)
            ), Pairs),
    pairs_keys_values(Pairs, Rows, Now),
    count(M, Left).
test(retract_twice, [ setup(clauses(M)), cleanup(emptied(M)),
                      [Rows,Left] == [Ref,0] ]) :-
    reference(Ref),                     % retry also returns erased clauses
    findall(f(K,A,F),                   % others retract the rows
            ( retract(M:f(K,A,F)),
              (   K == 1
              ->  collect,
                  ignore(retract(M:f(3,_,1.5)))
              ;   K == 4
              ->  retractall(M:f(_,_,_))
              ;   true
              )
            ), Rows),
    count(M, Left).
test(reference, [ setup(clauses(M)), cleanup(emptied(M)),
                  [Row,N,Left,Table] == [f(9,a2,4.5),8,Exp,true] ]) :-
    rows(Rows),
    Exp is Rows-2,
    nth_clause(M:f(_,_,_), 9, R9),
    nth_clause(M:f(_,_,_), 3, R3),
    nth_clause(M:f(_,_,_), 4, R4),
    collect,
    clause(M:Row, true, R9),
    erase(R3),
    assertion(\+ M:f(3,_,1.5)),
    assertion(\+ clause(_, _, R3)),
    retract(M:f(4,_,2.0)),
    assertion(\+ clause(_, _, R4)),
    nth_clause(_, N0, R9),
    N is N0+1,
    count(M, Left),
    table(M, Table).
test(transaction, [ setup(clauses(M)), cleanup(emptied(M)),
                    [In,Out1,Out2] == [296,Rows,296] ]) :-
    rows(Rows),                         % started before the merge
    Change = ( once(( retract(M:f(7,_,_)), collect )),
               forall(( M:f(K,_,F), K == 8 ),
                      ( collect, retract(M:f(K,_,F)) )),
               count(M, C)
             ),
    catch(transaction((Change, throw(rollback(C)))), rollback(In), true),
    count(M, Out1),
    emptied(M),
    clauses(M),
    transaction(once(Change)),
    count(M, Out2).
test(transaction_running, [ setup(clauses(M)), cleanup(emptied(M)),
                            [C0,C1,C2,C3] == [Rows,Rows,Rows2,Rows2] ]) :-
    rows(Rows),                         % retract a merged clause
    Rows2 is Rows-1,
    (   clause(M:f(3,_,F), true, Ref),
        M:f(K,_,F),
        collect,
        catch(transaction(( erase(Ref),
                            count(M, Rows2),
                            throw(undo) )), undo, true),
        count(M, C0),
        snapshot(( retract(M:f(K,_,F)), count(M, Rows2) )),
        count(M, C1),
        transaction(erase(Ref)),
        count(M, C2)
    ->  collect,
        count(M, C3)
    ).
test(dead, [ setup(filled(M)), cleanup(emptied(M)),
             [Rows,Left,Table] == [Ref,Ref2,true] ]) :-
    reference(Ref),                     % replace a table with dead rows
    include([f(K,_,_)]>>(K mod 10 =:= 0), Ref, Ref1),
    exclude([f(20,_,_)]>>true, Ref1, Ref2),
    findall(f(K,A,F),
            ( M:f(K,A,F),
              (   F =:= 1.0
              ->  forall(( between(0, 99, I), I mod 10 =\= 0 ),
                         retractall(M:f(I,_,_)))
              ;   true
              )
            ), Rows),
    clause(M:f(20,_,_), true, R20),
    !,
    collect,
    (   M:f(20,_,F0),                   % merge while running
        retractall(M:f(0,_,_)),
        retractall(M:f(10,_,_)),
        forall(member(f(K,A,F), Ref1),
               ( memberchk(K, [0,10]) -> assertz(M:f(K,A,F)) ; true )),
        collect,
        retract(M:f(20,_,F0)),
        fail
    ;   true
    ),
    assertion(\+ clause(_, _, R20)),
    facts(M, Left0),
    msort(Left0, Left1),
    msort(Ref2, Ref3),
    ( Left1 == Ref3 -> Left = Ref2 ; Left = Left0 ),
    table(M, Table).
test(volatile, [ cleanup(emptied(M)),
                 Tables == [true,false,false,true] ]) :-
    % Do not merge if many rows were retracted, unless there are many more.
    % Some of the 100 facts are not in the table when we retract them.
    M = merged_volatile,
    dynamic(M:f/3),
    findall(Table,
            ( member(Count-Retract, [100-true, 100-false, 100-false,
                                     200-false]),
              forall(between(1, Count, I), assertz(M:f(I, a, 1.0))),
              collect,
              table(M, Table),
              (   Retract == true
              ->  forall(retract(M:f(_,_,_)), true),
                  collect
              ;   true
              )
            ), Tables).
test(reload, [ cleanup(emptied(M)), Tables == [true,true,true] ]) :-
    M = merged_reload,                  % retractall/1 does not count
    dynamic(M:f/3),
    findall(Table,
            ( between(1, 3, _),
              forall(between(1, 100, I), assertz(M:f(I, a, 1.0))),
              collect,
              table(M, Table),
              retractall(M:f(_,_,_)),
              collect
            ), Tables).
test(all_dead, [ setup(filled(M)), cleanup(emptied(M)),
                 [C,Table,Rows] == [0,false,Ref] ]) :-
    forall(between(0, 99, K), retractall(M:f(K,_,_))),
    collect,
    count(M, C),
    table(M, Table),
    clauses(M),
    collect,
    reference(Ref),
    facts(M, Rows).
test(expand, [ setup(clauses(M)), cleanup(emptied(M)),
               [Rows,Left,Table] == [Ref,0,false] ]) :-
    reference(Ref),                     % while old goals use the clauses
    findall(f(K,A,F),
            ( retract(M:f(K,A,F)),
              (   F =:= 5.0
              ->  collect,
                  assertion(table(M, true)),
                  forall('$clause'(M:f(_,_,_), true, _, _), true)
              ;   F =:= 6.0
              ->  garbage_collect_clauses
              ;   true
              )
            ), Rows),
    count(M, Left),
    table(M, Table).
test(names, [ setup(clauses(M)), cleanup(emptied(M)),
              Rows == Ref ]) :-         % no merge while enumerating
    reference(Ref),
    findall(f(K,A,F),
            ( '$clause'(M:f(K,A,F), true, _, Bindings),
              assertion(nonvar(Bindings)),
              ( F =:= 5.0 -> collect ; true )
            ), Rows).
test(properties, [ cleanup(emptied(M)), Tables == [false,false,false] ]) :-
    M = merge,                          % these must not be merged
    clauses(M, h),
    prolog_listen(M:h/3, updated(M)),
    assertz(M:h(x,y,z)),
    collect,
    table(M, h, T1),
    prolog_unlisten(M:h/3, updated(M)),
    dynamic([M:i/3], [incremental(true)]),
    clauses(M, i),
    collect,
    table(M, i, T2),
    clauses(M, j),
    garbage_collect_clauses,
    compile_predicates([M:j/3]),
    table(M, j, T3),
    Tables = [T1,T2,T3].
test(threads, [ condition(current_prolog_flag(threads, true)),
                cleanup(emptied(M)),
                [Wrong,Left,Taken] == [[],[],All] ]) :-
    M = merge,                          % producers, consumers and readers
    emptied(M),
    N = 2000,
    Total is 2*N,
    numlist(1, Total, All),
    findall(Id,
            ( between(0, 7, I),
              thread_create(merge_worker(I, M, N), Id)
            ), Ids),
    maplist([Id,Status]>>thread_join(Id, Status), Ids, Status),
    exclude(==(true), Status, Wrong),
    findall(K, M:f(K,a,_), Left),
    findall(K, M:got(K), Taken0),
    msort(Taken0, Taken).
test(random, [ forall(between(1, 20, Seed)),
               setup(filled(M)), cleanup(emptied(M)),
               Diff == [] ]) :-
    random_updates(M, Seed, 100, Diff).

:- end_tests(merge_facts).

%!  merge_setup(-Old)
%
%   Merge as soon as possible and run clause GC in this thread.

merge_setup(Old) :-
    (   current_prolog_flag(threads, true)
    ->  current_prolog_flag(gc_thread, GC),
        set_prolog_gc_thread(false)
    ;   GC = false
    ),
    current_prolog_flag(fact_table_merge_threshold, N),
    set_prolog_flag(fact_table_merge_threshold, 20),
    Old = old(GC, N).

merge_cleanup(old(GC, N)) :-
    set_prolog_flag(fact_table_merge_threshold, N),
    (   GC == true
    ->  set_prolog_gc_thread(true)
    ;   true
    ).

%!  atom_rows(+M, +Low, +High) is det.
%!  atom_values(+M, -Rows:list(string)) is det.
%!  atom_refs(+Low, +High, -Rows:list(string)) is det.
%
%   Facts with atoms that are only used by these facts. The second column
%   has an atom that represents NULL.

atom_rows(M, Low, High) :-
    forall(between(Low, High, I),
           ( atom_concat('merged atom ', I, A),
             (   I mod 10 =:= 0
             ->  atom_concat('merged atom ', null, V)
             ;   V = I
             ),
             assertz(M:f(A, V, I))
           )).

atom_values(M, Rows) :-
    findall(S-VS, ( M:f(A, V, _),
                    atom_string(A, S),
                    format(string(VS), '~w', [V])
                  ), Rows).

atom_refs(Low, High, Rows) :-
    findall(S-VS, ( between(Low, High, I),
                    format(string(S), 'merged atom ~d', [I]),
                    (   I mod 10 =:= 0
                    ->  VS = "merged atom null"
                    ;   format(string(VS), '~d', [I])
                    )
                  ), Rows).

%!  collect
%
%   Merge the clauses, if needed.

collect :-
    garbage_collect_clauses.

filled(M) :-
    clauses(M),
    collect,
    assertion(table(M, true)).

%!  clauses(?M) is det.
%
%   Add the reference rows to M:f/3.  This asks for merging the clauses,
%   which is delayed until we call garbage_collect_clauses/0 because the
%   flag `gc_code` disables this.

clauses(M) :-
    clauses(M, f).

clauses(M, Name) :-
    (   var(M)
    ->  gensym(merge_, M)           % merging depends on old retracts
    ;   true
    ),
    functor(Gen, Name, 3),
    dynamic(M:Name/3),
    retractall(M:Gen),
    garbage_collect_clauses,
    reference(Ref),
    current_prolog_flag(gc_code, Old),
    setup_call_cleanup(
        set_prolog_flag(gc_code, false),
        forall(member(f(K,A,F), Ref),
               ( G =.. [Name,K,A,F], assertz(M:G) )),
        set_prolog_flag(gc_code, Old)),
    assertion(table(M, Name, false)).

emptied(M) :-
    dynamic([M:f/3, M:got/1]),
    retractall(M:f(_,_,_)),
    retractall(M:got(_)).

table(M, Bool) :-
    table(M, f, Bool).

table(M, Name, Bool) :-
    functor(G, Name, 3),
    (   is_table(M:G)
    ->  Bool = true
    ;   Bool = false
    ).

ground_pair(Pair, Pair2) :-
    copy_term(Pair, Pair2),
    term_variables(Pair2, Vars),
    maplist(=(var), Vars).

updated(_, _, _).

%   Two producers, three consumers, two readers and one that runs GC.

merge_worker(I, M, N) :-
    I < 2,
    !,
    forall(between(1, N, X), ( K is I*N+X, assertz(M:f(K,a,I)) )),
    assertz(M:f(end, end, I)).
merge_worker(I, M, _) :-
    I < 5,
    !,
    repeat,
    aggregate_all(count, M:f(end,_,_), Ended),
    (   retract(M:f(K, a, _))           % committed: each row once
    ->  assertz(M:got(K)),
        fail
    ;   Ended == 2
    ),
    !.
merge_worker(I, M, _) :-
    I < 7,
    !,
    forall(between(1, 200, _),
           snapshot(( aggregate_all(count, M:f(_,_,_), C),
                      aggregate_all(count, clause(M:f(_,_,_), true), C),
                      findall(K, M:f(K,a,0), Ks),
                      sort(Ks, Ks)      % ordered, no duplicates
                    ))).
merge_worker(_, _, _) :-
    forall(between(1, 100, _),
           ( garbage_collect_clauses, sleep(0) )).

:- dynamic save:g/3.

count(M, Count) :-
    aggregate_all(count, M:f(_,_,_), Count).

%!  drain(+M)
%
%   Retract a row from a shared queue.

drain(M) :-
    repeat,
    (   retract(M:f(K,_,_))
    ->  assertz(M:v(got, K))
    ;   !
    ).

update_rows(M, I) :-
    I mod 2 =:= 0,                      % reader: each view is consistent
    !,
    forall(between(1, 50, N),
           (   K is 2*N,                % use the index as well
               snapshot(( aggregate_all(count, M:f(K,_,_), C1),
                          aggregate_all(count, clause(M:f(K,_,_), true), C1),
                          aggregate_all(count, M:f(_,_,_), C),
                          aggregate_all(count, clause(M:f(_,_,_), true), C)
                        ))
           )).
update_rows(M, I) :-
    forall(( between(0, 99, K), K mod 4 =:= I//2 ),
           ( retractall(M:f(K,_,_)),
             (   K =:= 50
             ->  forall('$clause'(M:f(_,_,_), true, _, _), true)
             ;   true
             )
           )).

%!  random_updates(+M, +Seed, +Count, -Differences)
%
%   Perform the same random operations on M:f/3, which starts as a table,
%   and g/3, which are normal clauses and compare the results.

:- thread_local g/3.                    % never uses a table
:- dynamic kept/2.

random_updates(M, Seed, Count, Diff) :-
    set_random(seed(Seed)),
    retractall(g(_,_,_)),
    retractall(kept(_,_)),
    reference(Ref),
    forall(member(f(K,A,F), Ref), assertz(g(K,A,F))),
    findall(I-Op, ( between(1, Count, I), random_op(Op, 2) ), Ops),
    (   member(I-Op, Ops),
        do_op(Op, M:f, R1),
        do_op(Op, test_fact_segments:g, R2),
        facts(M, L1),
        findall(f(K,A,F), g(K,A,F), L2),
        R1-L1 \=@= R2-L2
    ->  Diff = [I-Op]
    ;   Diff = []
    ).

random_op(Op, Depth) :-
    random_between(1, 32, N),
    random_pattern(P),
    random_op(N, P, Depth, Op).

random_op(N, _, D, tr(Type, Ops)) :-
    N =< 4, D > 0,
    !,
    nth1(N, [commit,commit,rollback,snapshot], Type),
    D1 is D-1,
    length(Ops, 4),
    maplist(random_sub_op(D1), Ops).
random_op(N, _, _, gc) :- N =< 6, !.
random_op(7, _, _, agc) :- !.
random_op(N, P, _, retract_first(P)) :- N =< 10, !.
random_op(11, P, _, retract_all(P)) :- !.
random_op(12, P, _, retractall(P)) :- !.
random_op(13, P, _, running(P,Q)) :- !, random_pattern(Q).
random_op(14, _, _, erase(I)) :- !, random_between(1, 300, I).
random_op(15, _, _, asserta(I)) :- !, random_between(1, 100, I).
random_op(N, _, _, assertz(I)) :- N =< 17, !, random_between(1, 100, I).
random_op(18, _, _, nth(I)) :- !, random_between(1, 300, I).
random_op(19, _, _, nths) :- !.
random_op(20, _, _, property) :- !.
random_op(21, _, _, rule) :- !.         % bound arguments: depends on indexes
random_op(N, _, D, nested(Type, Ops)) :-
    N >= 22, N =< 25,
    D > 0,
    !,
    nth0(I, [call,retract,clause,nth], Type),
    I is N-22,
    !,
    D1 is D-1,
    length(Ops, 4),
    maplist(random_sub_op(D1), Ops).
random_op(26, _, _, add(N)) :- !, random_between(20, 100, N).
random_op(27, _, _, keep(I)) :- !, random_between(1, 300, I).
random_op(28, _, _, kept) :- !.
random_op(29, _, _, erase_kept) :- !.
random_op(_, P, _, clause(P)).

random_sub_op(Depth, Op) :-
    random_op(Op, Depth).

random_pattern(P) :-
    random_between(1, 4, N),
    random_between(0, 110, K),
    random_between(0, 7, AN),
    atom_concat(a, AN, A),
    F is K/2.0,
    nth1(N, [p(K,_,_), p(K,A,_), p(_,_,F), p(K,_,F)], P).

goal(M:N, p(A1,A2,A3), M:G) :-
    G =.. [N,A1,A2,A3].

do_op(tr(Type, Ops), Pred, R) :-
    Goal = op_list(Ops, Pred, R),
    (   Type == commit
    ->  transaction(Goal)
    ;   Type == rollback
    ->  catch(transaction((Goal, throw(result(R)))), result(R), true)
    ;   snapshot(Goal)
    ).
do_op(gc, _, true) :- garbage_collect_clauses.
do_op(agc, _, true) :- garbage_collect_atoms.
do_op(retract_first(P), Pred, R) :-
    goal(Pred, P, G),
    ( retract(G) -> R = P ; R = false ).
do_op(retract_all(P), Pred, R) :-
    goal(Pred, P, G),
    findall(P, retract(G), R).
do_op(retractall(P), Pred, true) :-
    goal(Pred, P, G),
    retractall(G).
do_op(running(P, Q), Pred, R) :-           % update while running
    goal(Pred, p(K,A,F), All),
    goal(Pred, P, G1),
    goal(Pred, Q, G2),
    State = state(0),
    findall(K-A-F,
            ( All,
              arg(1, State, C0), C is C0+1, nb_setarg(1, State, C),
              (   C == 5
              ->  retractall(G1),
                  garbage_collect_clauses
              ;   C == 10
              ->  ignore(retract(G2))
              ;   true
              )
            ), R).
do_op(erase(I), Pred, R) :-
    goal(Pred, _, G),
    (   nth_clause(G, I, Ref)
    ->  clause(G, true, Ref),
        nth_clause(_, N, Ref),
        erase(Ref),
        R = N
    ;   R = false
    ).
do_op(asserta(I), Pred, true) :-
    row(I, K, A, F),
    goal(Pred, p(K,A,F), G),
    asserta(G).
do_op(assertz(I), Pred, true) :-
    row(I, K, A, F),
    goal(Pred, p(K,A,F), G),
    assertz(G).
do_op(nth(I), Pred, R) :-
    goal(Pred, P, G),
    ( nth_clause(G, I, Ref) -> clause(G, true, Ref), R = P ; R = false ).
do_op(nths, Pred, R) :-
    goal(Pred, P, G0),
    goal(Pred, _, G),
    findall(I-P, ( nth_clause(G, I, Ref), clause(G0, true, Ref) ), R).
do_op(property, Pred, C) :-
    goal(Pred, _, G),
    ( predicate_property(G, number_of_clauses(C0)) -> C = C0 ; C = 0 ).
do_op(rule, Pred, R) :-
    goal(Pred, _, G),
    G = _:H,
    H =.. [_|Av],
    findall(Av-Bv, ( rule(G, B), strip_module(B, _, B1), B1 =.. [_|Bv] ), R).
do_op(clause(P), Pred, R) :-
    goal(Pred, P, G),
    findall(P, clause(G, true), R).

do_op(nested(Type, Ops), Pred, Rows-R) :-  % change while running
    goal(Pred, p(K,A,F), G),
    length(Ops, Len),
    State = state(0, []),
    findall(K-A-F,
            ( nested_goal(Type, G),
              arg(1, State, C0), C is C0+1, nb_setarg(1, State, C),
              (   C mod 20 =:= 0,
                  I is C//20, I =< Len
              ->  nth1(I, Ops, Op),
                  do_op(Op, Pred, R1),
                  garbage_collect_clauses,
                  arg(2, State, Rs),
                  nb_setarg(2, State, [R1|Rs])
              ;   C =< 100
              )
            ), Rows),
    arg(2, State, R).
do_op(add(N), Pred, true) :-
    forall(between(1, N, I),
           ( row(I, K, A, F), goal(Pred, p(K,A,F), G), assertz(G) )).
do_op(keep(I), Pred, R) :-                 % references remain valid
    goal(Pred, P, G),
    (   nth_clause(G, I, Ref)
    ->  clause(G, true, Ref),
        assertz(kept(Pred, Ref)),
        R = P
    ;   R = false
    ).
do_op(kept, Pred, R) :-
    goal(Pred, P, G),
    findall(P, ( kept(Pred, Ref), clause(G, true, Ref) ), R).
do_op(erase_kept, Pred, R) :-
    (   retract(kept(Pred, Ref))
    ->  ( catch(erase(Ref), error(_,_), fail) -> R = true ; R = false )
    ;   R = none
    ).

nested_goal(call, G) :- call(G).
nested_goal(retract, G) :- retract(G).
nested_goal(clause, G) :- clause(G, true).
nested_goal(nth, G) :-
    nth_clause(G, _, Ref),
    clause(G, true, Ref).

op_list([], _, []).
op_list([H|T], Pred, [R|Rs]) :-
    do_op(H, Pred, R),
    findall(K-A-F, ( goal(Pred, p(K,A,F), G), G ), _),
    op_list(T, Pred, Rs).

prolog_debug_mode(Old) :-
    current_prolog_flag(debug, Old).

check_count(M, Rows, I) :-
    forall(between(1, 20, N),
           ( (   I == 1, N == 3
             ->  expand(M)
             ;   true
             ),
             aggregate_all(count, M:f(_,_,_), Rows),
             aggregate_all(count, M:f(7,_,_), 3)
           )).

:- else.

test_fact_segments.

:- endif.
