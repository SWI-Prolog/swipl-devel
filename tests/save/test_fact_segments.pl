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
:- use_module(library(lists)).

/** <module> Test fact tables for dynamic predicates

Facts of a dynamic predicate that are loaded from a .qlf file are a single
clause (segment) in the clause list.  Each test uses its own file, compiled
by another process, because loading a file again loads clauses.
*/

test_fact_segments :-
    getenv('SWIPL_QLF_EAGER', _),       % no tables
    !.
test_fact_segments :-
    run_tests([ fact_segments ]).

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
module(add).
module(running).
module(expand_choice).
module(expand_next).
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

%!  row(+I, -Key, -Atom, -Float)

row(I, K, A, F) :-
    K is I mod 100,
    AN is I mod 7,
    atom_concat(a, AN, A),
    F is I/2.0.

create(Name) :-
    dir(Dir),
    rows(Rows),
    format(atom(Pl), '~w/~w.pl', [Dir, Name]),
    setup_call_cleanup(
        open(Pl, write, Out),
        ( format(Out, ':- module(~q, []).~n', [Name]),
          format(Out, ':- dynamic f/3, v/2.~n', []),
          forall(( between(1, Rows, I), row(I, K, A, F) ),
                 format(Out, 'f(~q, ~q, ~q).~n', [K, A, F])),
          format(Out, 'v(1, a).~nv(2, _).~nv(3, b).~n', [])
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
              ->  forall(clause(M:f(_,_,_), true), true),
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
              ->  forall(clause(M:f(_,_,_), true), true),
                  garbage_collect_clauses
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

:- end_tests(fact_segments).

:- dynamic save:g/3.

prolog_debug_mode(Old) :-
    current_prolog_flag(debug, Old).

check_count(M, Rows, I) :-
    forall(between(1, 20, N),
           ( (   I == 1, N == 3
             ->  forall(clause(M:f(_,_,_), true), true)
             ;   true
             ),
             aggregate_all(count, M:f(_,_,_), Rows),
             aggregate_all(count, M:f(7,_,_), 3)
           )).

:- else.

test_fact_segments.

:- endif.
