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

:- module(test_call_cycles,
          [ test_call_cycles/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(prolog_call_cycles)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(readutil), []).     % for test(foreign)

/** <module> Test library(prolog_call_cycles)
*/

test_call_cycles :-
    run_tests([ call_cycles
              ]).

:- dynamic data_file/1.

load_data :-
    prolog_load_context(directory, Dir),
    directory_file_path(Dir, 'data/call_cycles.pl', File),
    asserta(data_file(File)),
    use_module(File, []),
    directory_file_path(Dir, 'data/call_cycles_dcg.pl', DCGFile),
    use_module(DCGFile, []),
    directory_file_path(Dir, 'data/call_cycles_barrier.pl', BarrierFile),
    use_module(BarrierFile, []),
    directory_file_path(Dir, 'data/call_cycles_include.pl', IncludeFile),
    use_module(IncludeFile, []).

:- initialization(load_data, now).

sccs(SCCs) :-
    data_file(File),
    call_graph_sccs(SCCs, [files(File)]).

members(Members) :-
    sccs(SCCs),
    maplist(scc_members, SCCs, Members0),
    sort(Members0, Members).

scc_members(SCC, Members) :-
    maplist(strip_pi, SCC.members, Members).

strip_pi(_:PI, PI).

edge_pair(Edge, From-To) :-
    strip_pi(Edge.from, From),
    strip_pi(Edge.to, To).

scc_edges(PI, Edges) :-
    sccs(SCCs),
    member(SCC, SCCs),
    memberchk(call_cycles_data:PI, SCC.members),
    !,
    Edges = SCC.edges.

edge_to(PI, Edges, Edge) :-
    member(Edge, Edges),
    Edge.to == call_cycles_data:PI,
    !.

self_edge(PI, Edge) :-
    self_edges(PI, [Edge]).

%   include_sccs(+DataFile, -SCCs)
%
%   SCCs for files(File), where File is DataFile relative to this file.

include_sccs(DataFile, SCCs) :-
    source_file(test_call_cycles, Me),
    file_directory_name(Me, Dir),
    directory_file_path(Dir, DataFile, File),
    call_graph_sccs(SCCs, [files(File)]).

self_edges(PI, Edges) :-
    call_graph_sccs(SCCs, [module(call_cycles_dcg)]),
    member(SCC, SCCs),
    SCC.members == [call_cycles_dcg:PI],
    !,
    Edges = SCC.edges.

:- begin_tests(call_cycles).

test(sccs, Members == [ [a/1,b/1], [d/1], [f1/1,f2/2], [g1/1,g2/1], [mem/2],
                        [p/1,s/1], [path/3], [r/1] ]) :-
    members(Members).
test(left_two, [Left, Args, Line] == [true, [pass], 14]) :-
    scc_edges(a/1, Edges),
    edge_to(a/1, Edges, E),
    Left = E.left, Args = E.args, Line = E.location.line_count.
test(right_acc, [Left, Args, Dec] == [false, [bound_earlier,pass,constructed],
                                       false]) :-
    scc_edges(path/3, [E]),
    Left = E.left, Args = E.args, Dec = E.decreasing.
test(not_left, Left == false) :-
    scc_edges(r/1, [E]),
    Left = E.left.
test(decreasing, [Left, Args, Dec] == [false, [pass,subterm], true]) :-
    scc_edges(mem/2, [E]),
    Left = E.left, Args = E.args, Dec = E.decreasing.
test(meta_arg, [Left, Args] == [true, [pass,fresh]]) :-
    scc_edges(f1/1, Edges),
    edge_to(f2/2, Edges, E),
    Left = E.left, Args = E.args.
test(if_then_else, Left == true) :-
    scc_edges(g1/1, Edges),
    edge_to(g2/1, Edges, E),
    Left = E.left.
test(position, Pos == 15) :-
    scc_edges(a/1, Edges),
    edge_to(a/1, Edges, E),
    Pos = E.location.line_position.
test(left_recursion, Sets == [ [a/1,b/1], [d/1], [f1/1,f2/2], [g1/1,g2/1]
                             ]) :-
    sccs(SCCs),
    findall(Ms,
            ( left_recursion(SCCs, L, []),
              maplist(strip_pi, L.members, Ms)
            ), Sets0),
    sort(Sets0, Sets).
test(cycle, Cycle == [a/1-b/1, b/1-a/1]) :-
    sccs(SCCs),
    left_recursion(SCCs, L, []),
    L.members = [call_cycles_data:a/1|_],
    !,
    maplist(edge_pair, L.cycle, Cycle).
test(graph, Vs == [a/1,b/1,bump/0,count/1,counter/1,d/1,e/1,edge/2,f1/1,
                   f2/2,g1/1,g2/1,g3/1,h/1,listen/0,mem/2,on_exit/0,on_exit/1,
                   p/1,path/3,q/2,r/1,s/1]) :-
    data_file(File),
    call_graph(G, [files(File)]),
    maplist(strip_pi, G.vertices, Vs).
test(dynamic, Calls == [count/1-counter/1]) :-
    data_file(File),
    call_graph(G, [files(File)]),
    findall(F-T, ( member(E, G.edges),
                   E.to == call_cycles_data:counter/1,
                   strip_pi(E.from, F),
                   strip_pi(E.to, T)
                 ), Calls).
test(foreign, [ condition(predicate_property(read_util:read_line_to_codes(_,_),
                                              foreign)),
                true(memberchk(read_util:read_line_to_codes/2, Vertices))
              ]) :-
    call_graph(G, [files(library(readutil))]),
    Vertices = G.vertices.
test(listen, Calls == [listen/0-on_exit/0, listen/0-on_exit/1]) :-
    data_file(File),
    call_graph(G, [files(File)]),
    findall(F-T, ( member(E, G.edges),
                   strip_pi(E.from, F),
                   F == listen/0,
                   strip_pi(E.to, T)
                 ), Calls0),
    sort(Calls0, Calls).
test(external, true) :-
    data_file(File),
    call_graph(G, [files(File), external(true)]),
    member(E, G.external),
    E.to == system:(>)/2,
    !.

test(include, [Members, Locations] ==
              [ [inc_a/1, inc_b/1],
                [ inc_a/1-'call_cycles_include.pl':6,
                  inc_b/1-'call_cycles_included.pl':4
                ]
              ]) :-
    include_sccs('data/call_cycles_include.pl', SCCs),
    SCCs = [SCC],
    scc_members(SCC, Members),
    findall(From-Base:Line,
            ( member(E, SCC.edges),
              strip_pi(E.from, From),
              file_base_name(E.location.file, Base),
              Line = E.location.line_count
            ), Locations0),
    sort(Locations0, Locations).
test(include_file, Members == [inc_a/1, inc_b/1]) :-
    include_sccs('data/call_cycles_included.pl', [SCC]),
    scc_members(SCC, Members).

test(goal, Vs == [e/1, h/1]) :-
    call_graph(G, [goal(call_cycles_data:h(_))]),
    maplist(strip_pi, G.vertices, Vs).
test(goal_control, Vs == [a/1, b/1, e/1, g1/1, g2/1, g3/1]) :-
    call_graph(G, [goal(call_cycles_data:(a(1), \+ g1(x)))]),
    maplist(strip_pi, G.vertices, Vs).
test(goal_meta, Vs == [f1/1, f2/2]) :-
    call_graph(G, [goal(findall(X, call_cycles_data:f1(X), _))]),
    maplist(strip_pi, G.vertices, Vs).
test(goal_library, true) :-
    call_graph(G, [goal((call_cycles_data:mem(_, _), lists:last([a], _)))]),
    memberchk(lists:last/2, G.vertices).
test(goal_module, Vs == [call_cycles_data:mem/2]) :-
    call_graph(G, [ goal((call_cycles_data:mem(_, _), lists:last([a], _))),
                    module(call_cycles_data)
                  ]),
    Vs = G.vertices.
test(goal_sccs, Members == [[call_cycles_data:a/1, call_cycles_data:b/1]]) :-
    call_graph_sccs(SCCs, [goal(call_cycles_data:a(1))]),
    maplist(get_dict(members), SCCs, Members).

test(dcg_left, Left == [branch/1, c/1, celse/1, late/1, lr/2, opt/2,
                       peek/1, same/1, tail/1]) :-
    findall(PI,
            ( left_recursion(L, [module(call_cycles_dcg)]),
              member(_:PI, L.members)
            ), Left0),
    sort(Left0, Left).
test(dcg_args, Args == [subterm, pass]) :-
    self_edge(ws/2, Edge),
    Args = Edge.args.
test(computed, [Args, Dec, Steps] == [[computed], false, [1-down]]) :-
    self_edge(count/1, Edge),
    Args = Edge.args, Dec = Edge.decreasing, Steps = Edge.steps.
test(succ, [Args, Steps] == [[computed], [1-up]]) :-
    self_edge(up/1, Edge),
    Args = Edge.args, Steps = Edge.steps.
test(arg, [Args, Dec] == [[pass, subterm], true]) :-
    self_edge(sub/2, Edge),
    Args = Edge.args, Dec = Edge.decreasing.
test(univ, [Args, Dec] == [[subterm], true]) :-
    self_edge(univ2/1, Edge),
    Args = Edge.args, Dec = Edge.decreasing.
test(meta_restart, Args == [[subterm, pass], [subterm, pass]]) :-
    self_edges(walk/2, Edges),
    maplist(get_dict(args), Edges, Args).
test(side_effect, Left == false) :-
    self_edge(lines/1, Edge),
    Left = Edge.left.
test(condition, [Left, Args] == [false, [subterm]]) :-
    self_edge(cond/1, Edge),
    Left = Edge.left, Args = Edge.args.
test(maplist, [Left, Args] == [false, [subterm]]) :-
    self_edge(elems/1, Edge),
    Left = Edge.left, Args = Edge.args.
test(pruned, Pruned == [ cut1-true, cut2-true, cut3-false, cut4-true,
                         cut5-true, cut6-true, cut7-false, cut8-true,
                         cut9-false ]) :-
    findall(Name-P,
            ( between(1, 9, I),
              atom_concat(cut, I, Name),
              self_edge(Name/1, Edge),
              P = Edge.pruned
            ), Pruned).
test(phrase, [Left, Args] == [false, [subterm, fresh, fresh]]) :-
    self_edge(nest/3, Edge),
    Left = Edge.left, Args = Edge.args.
test(barrier, Barriers == [ bag/2-bag/2-'findall/3',
                             count/2-step/2-'aggregate_all/3',
                             nested/1-nested/1-'findall/3',
                             out/2-out/2-'with_output_to/2',
                             plain/1-plain/1-none,
                             step/2-count/2-none
                           ]) :-
    call_graph_sccs(SCCs, [module(call_cycles_barrier)]),
    findall(F-T-B,
            ( member(SCC, SCCs),
              member(E, SCC.edges),
              strip_pi(E.from, F),
              strip_pi(E.to, T),
              format(atom(B), '~q', [E.barrier])
            ), Barriers0),
    sort(Barriers0, Barriers).

:- end_tests(call_cycles).
