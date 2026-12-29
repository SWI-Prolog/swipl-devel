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

:- module(test_auto_table,
          [ test_auto_table/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(prolog_auto_table)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- if(exists_source(library(pldoc))).
:- use_module(library(pldoc), []).	% process the PlDoc modes of modes.pl
:- endif.

/** <module> Test library(prolog_auto_table)
*/

test_auto_table :-
    run_tests([ auto_table
              ]).

:- dynamic data_dir/1.

data_file(Name, Path) :-
    data_dir(Dir),
    directory_file_path(Dir, Name, Path).

load_data :-
    prolog_load_context(directory, Dir),
    directory_file_path(Dir, auto_table, DataDir),
    asserta(data_dir(DataDir)),
    data_file('xsb_example.pl', XSB),
    use_module(XSB, []),
    data_file('analysis.pl', Analysis),
    use_module(Analysis, []),
    data_file('modes.pl', Modes),
    use_module(Modes, []),
    data_file('cuts.pl', Cuts),
    use_module(Cuts, []),
    data_file('barrier.pl', Barrier),
    use_module(Barrier, []),
    data_file('learn_mi.pl', LearnMI),
    use_module(LearnMI, []),
    data_file('learn_tc.pl', LearnTC),
    use_module(LearnTC, []),
    data_file('learn_barrier.pl', LearnBarrier),
    use_module(LearnBarrier, []),
    data_file('learn_dup.pl', LearnDup),
    use_module(LearnDup, []),
    use_module(library(dialect/xsb), []),
    data_file('xsb_modes.P', XSBModes),
    current_prolog_flag(verbose, Verbose),
    setup_call_cleanup(
        set_prolog_flag(verbose, silent),
        load_files(XSBModes, [if(not_loaded)]),
        set_prolog_flag(verbose, Verbose)).

:- initialization(load_data, now).

tabled_in(M, PIs) :-
    findall(N/A,
            ( current_predicate(M:N/A),
              functor(H, N, A),
              \+ predicate_property(M:H, imported_from(_)),
              predicate_property(M:H, tabled)
            ), PIs0),
    sort(PIs0, PIs).

selected(Options, PIs) :-
    auto_table_analysis(module(auto_table_analysis_data), A, Options),
    findall(PI, member((_:PI)-_, A.selected), PIs0),
    sort(PIs0, PIs).

cuts(Options, Cuts) :-
    auto_table_analysis(module(auto_table_cuts), A, Options),
    findall(F-T,
            ( member(SCC, A.sccs),
              member(E, SCC.cuts),
              E.from = _:F,
              E.to = _:T
            ), Cuts0),
    sort(Cuts0, Cuts).

:- begin_tests(auto_table).

test(xsb_example, Tabled == [acc_a/2, ap/3, ap1/3, conn/2, f/1, mem/2, p/1,
                             r/1, t1/1]) :-
    tabled_in(xsb_example, Tabled).
test(left_recursion, Ys == [1,2,3]) :-
    findall(Y, xsb_example:conn(1, Y), Ys0),
    sort(Ys0, Ys).
test(all_cycles, PIs == [left/2, len/2, path/2, updown/1]) :-
    selected([], PIs).
test(left_cycles, PIs == [left/2]) :-
    selected([cycles(left)], PIs).
test(structural, PIs == [left/2, path/2, updown/1]) :-
    selected([structural(true)], PIs).
test(left_report, Members == [auto_table_analysis_data:left/2]) :-
    auto_table_analysis(module(auto_table_analysis_data), A, []),
    member(SCC, A.sccs),
    SCC.members == [auto_table_analysis_data:left/2],
    !,
    SCC.left_recursion = [L],
    Members = L.members.
test(goal, PIs == [auto_table_analysis_data:left/2]) :-
    auto_table_analysis(goal(auto_table_analysis_data:left(1, _)), A, []),
    pairs_keys(A.selected, PIs).
test(goal_filter, PIs == []) :-
    auto_table_analysis(goal(auto_table_analysis_data:left(1, _)), A,
                        [module(auto_table_modes_data)]),
    pairs_keys(A.selected, PIs).
% PlDoc mode declarations need library(pldoc), which is not part of WASM
test(swi_modes, [ condition(exists_source(library(pldoc))),
                  [PIs, Term] ==
                  [ [cnt/2, len2/2, mlen2/2, nodoc/2],
                    [both/2, len/2, mlen/2, sum/2]
                  ]
                ]) :-
    auto_table_analysis(module(auto_table_modes_data), A, []),
    findall(PI, member((_:PI)-_, A.selected), PIs0),
    sort(PIs0, PIs),
    findall(T, (member(SCC, A.sccs), member(_:T, SCC.terminating)), Term0),
    sort(Term0, Term).
test(mode_decls, [PIs, Term] == [[mlen2/2], [both/2, mlen/2]]) :-
    auto_table_analysis(module(auto_table_modes_data), A, []),
    Decl = [both/2, mlen/2, mlen2/2],
    findall(PI, (member((_:PI)-_, A.selected), memberchk(PI, Decl)), PIs0),
    sort(PIs0, PIs),
    findall(T, ( member(SCC, A.sccs), member(_:T, SCC.terminating),
                 memberchk(T, Decl)
               ), Term0),
    sort(Term0, Term).
test(cuts, [Left, All] == [[p/1-q/1], [p/1-q/1, r/1-r/1]]) :-
    cuts([cycles(left)], Left),
    cuts([], All).
test(barrier, [Selected, Barriers, Terminating] ==
              [ [size/2],
                [out/2-out/2-with_output_to/2, q/2-p/2-findall/3],
                [size/2]
              ]) :-
    auto_table_analysis(module(auto_table_barrier), A, []),
    findall(PI, member((_:PI)-_, A.selected), Selected0),
    sort(Selected0, Selected),
    findall(F-T-B,
            ( member(SCC, A.sccs),
              member(E, SCC.barriers),
              E.from = _:F,
              E.to = _:T,
              B = E.barrier
            ), Barriers0),
    sort(Barriers0, Barriers),
    findall(T, (member(SCC, A.sccs), member(_:T, SCC.terminating)), Term0),
    sort(Term0, Terminating).
test(xsb_modes, Tabled == [xsb_conn/2, xsb_mem/2]) :-
    tabled_in(xsb_modes, Tabled).
test(xsb_left_recursion, Ys == [1,2,3]) :-
    findall(Y, xsb_modes:xsb_conn(1, Y), Ys0),
    sort(Ys0, Ys).

test(learn_mi, [Loops, Selected, Status] ==
                [[[learn_mi:solve/1]], [learn_mi:solve/1], true]) :-
    auto_table_learn(learn_mi:solve(path(1,_)), R,
                     [modules([learn_mi]), time_limit(10)]),
    Loops = R.loops,
    Selected = R.selected,
    R.goals = [_-Status].
test(learn_inference_limit, Status == inference_limit_exceeded) :-
    auto_table_learn(learn_mi:solve(path(1,_)), R,
                     [modules([learn_mi]), inference_limit(10), search(false)]),
    R.goals = [_-Status].
test(learn_tabled, [Selected, Status] == [[], true]) :-
    auto_table_learn(learn_mi:tsolve(path(1,_)), R,
                     [modules([learn_mi]), time_limit(10)]),
    Selected = R.selected,
    R.goals = [_-Status].

test(learn_barrier, [Selected, Barrier] ==
                     [ [],
                       [ [learn_barrier:reach/2, learn_barrier:reach/2]-
                         findall/3
                       ]
                     ]) :-
    auto_table_learn(learn_barrier:reach(a,_), R,
                     [modules([learn_barrier]), time_limit(10), search(false)]),
    Selected = R.selected,
    Barrier = R.barrier_loops.
test(learn_fallback, [Selected, Moves, Config] ==
                     [[learn_barrier:p/1], [initial, original], []]) :-
    flag(learn_barrier_count, _, 0),
    auto_table_learn(learn_barrier:p(_), R,
                     [ modules([learn_barrier]),
                       time_limit(10),
                       max_runs(2)
                     ]),
    Selected = R.selected,
    findall(M, (member(Run, R.runs), M = Run.move), Moves),
    Config = R.config.

test(learn_duplicates, Dupl == [p/2-8000/400]) :-
    auto_table_learn(learn_dup:p(_,_), R,
                     [modules([learn_dup]), time_limit(10), search(false)]),
    findall(PI-A/D,
            ( member(P, R.duplicates),
              _:PI = P.pi, A = P.answers, D = P.distinct
            ), Dupl).
test(learn_unique, [Dupl, Moves, Config] == [[], [initial], []]) :-
    auto_table_learn(learn_dup:u(_,_), R,
                     [modules([learn_dup]), time_limit(10)]),
    Dupl = R.duplicates,
    findall(M, (member(Run, R.runs), M = Run.move), Moves),
    Config = R.config.
test(learn_reuse, [Move, Status, Tabled, Restored] ==
                  [reuse, ok, [p/2,q/2], []]) :-
    % Without tabling, r/2 has over 1G (duplicate) answers.  Tabling must be
    % learned from an incomplete run.
    auto_table_learn(learn_dup:r(_,_), R,
                     [ modules([learn_dup]),
                       inference_limit(3 000 000),
                       max_runs(1),
                       time_limit(60)
                     ]),
    R.runs = [Run|_],
    Move = Run.move,
    Status = Run.status,
    findall(PI, ( member(PI, [p/2,q/2]),
                  memberchk((learn_dup:PI)-_, R.config)
                ), Tabled),
    tabled_in(learn_dup, Restored).
test(sketch_small, [Count, Same] == [3, true]) :-
    sketch([a, f(_), 1, f(_), a], S1),
    sketch([1, f(_), a], S2),
    prolog_auto_table:sketch_count(S1, Count),
    same(S1, S2, Same).
test(sketch_large, [Close, Same, Differ] == [true, true, false]) :-
    numlist(1, 20 000, L1),
    reverse(L1, L2),
    numlist(5 000, 25 000, L3),
    maplist(sketch, [L1,L2,L3], [S1,S2,S3]),
    prolog_auto_table:sketch_count(S1, Count),
    (   Count > 15 000, Count < 25 000 -> Close = true ; Close = Count ),
    same(S1, S2, Same),
    same(S1, S3, Differ).
test(sketch_special, [Count, Same] == [2, true]) :-
    Cyclic = f(Cyclic),
    put_attr(X, test_auto_table, a),
    sketch([Cyclic, g(X), Cyclic], S1),
    sketch([g(X), Cyclic], S2),
    prolog_auto_table:sketch_count(S1, Count),
    same(S1, S2, Same).

test(learn_search, [Config, Restored] ==
                    [[(learn_tc:tc/2)-subsumptive], [u/1,v/1]]) :-
    auto_table_learn(learn_tc:q, R,
                     [ modules([learn_tc]),
                       objective(memory),
                       time_limit(10)
                     ]),
    Config = R.config,
    tabled_in(learn_tc, Restored).
test(learn_apply, [Directives, Tabled] ==
                  [[(:- table(learn_tc:tc/2 as subsumptive))], [tc/2]]) :-
    auto_table_learn(learn_tc:q, R,
                     [ modules([learn_tc]),
                       objective(memory),
                       time_limit(10),
                       apply(true)
                     ]),
    Directives = R.directives,
    tabled_in(learn_tc, Tabled),
    untable(learn_tc:tc/2),
    table(learn_tc:u/1),
    table(learn_tc:v/1).

:- end_tests(auto_table).

sketch(Terms, Sketch) :-
    prolog_auto_table:new_sketch(1000, Sketch),
    forall(member(T, Terms), prolog_auto_table:sketch_add(Sketch, T)).

same(S1, S2, Same) :-
    (   prolog_auto_table:same_sketch(S1, S2)
    ->  Same = true
    ;   Same = false
    ).
