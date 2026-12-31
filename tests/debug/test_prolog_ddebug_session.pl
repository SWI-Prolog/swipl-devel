/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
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

:- module(test_prolog_ddebug_session, [test_prolog_ddebug_session/0]).
:- use_module(library(plunit)).
:- use_module(library(prolog_proof)).
:- use_module(library(prolog_proof_search)).
:- use_module(library(prolog_diagnose)).
:- use_module(library(prolog_ddebug_session)).
:- autoload(library(apply), [exclude/3]).
:- autoload(library(lists), [last/2, member/2, nth1/3]).
:- autoload(library(pairs), [pairs_keys/2]).

/** <module> Test bindings and sessions for declarative debugging
*/

:- set_test_options([load(always)]).

test_prolog_ddebug_session :-
    run_tests([ dd_bindings,
                dd_session,
                dd_query,
                dd_tabled,
                dd_moded,
                dd_shared_session
              ]).

hs(X, Y, Z) :-
    S is X+Y,
    ( S > 2 -> half(S, H) ; H = S ),
    T = f(H),
    out(T, Z),
    \+ bad(S, _Q).

half(S, H) :- H is S//2.
out(f(X), X).
bad(100, _).

ins(X, [], [X]).
ins(X, [H|T], [X,H|T]) :- X =< H, !.
ins(X, [H|T], [H|R]) :- X > H, ins(X, T, R).

br(X, Y) :-
    (   X > 0
    ->  half(X, Y)
    ;   X < -10
    ->  out(f(X), _Z),
        Y = z
    ;   out(f(X), Y)
    ).

% wrong: the last clause must insert H instead of X
drv :- drv2(_).
drv2(X) :- drvn(X), X > 2.
drv2(_).
drvn(1).
drvn(2).

hay(X, Y) :- hay2(X, Y).
hay2(_, _).

srt([], []).
srt([H|T], L) :- srt(T, L0), insb(H, L0, L).

insb(X, [], [X]).
insb(X, [H|T], [X,H|T]) :- X =< H, !.
insb(X, [H|T], [X|R]) :- X > H, insb(X, T, R).

m(1).
m(2).
m(3).

judge(srt(L,S), V)    => ( msort(L, S) -> V = correct ; V = wrong ).
judge(insb(X,L,S), V) => ( msort([X|L], S) -> V = correct ; V = wrong ).
judge(_, V)           => V = correct.

:- meta_predicate proof_bindings(0, -), answer_bindings(0, -),
                  session(0, -).

proof_bindings(G, Bindings) :-
    record_proof(G, P),
    !,
    dd_start(P, Node),
    dd_bindings(Node, Bindings).

answer_bindings(G, Bindings) :-
    record_search(G, Root, []),
    dd_start(Root, Call),
    search_answers(Call, [Answer|_]),
    dd_bindings(Answer, Bindings).

session(G, S) :-
    record_proof(G, P),
    !,
    dd_start(P, Node),
    dd_session(Node, [], S).

:- begin_tests(dd_bindings).

test(local, B == ['X'=1,'Y'=2,'Z'=1,'S'=3,'H'=1,'T'=f(1)]) :-
    proof_bindings(hs(1,2,_), B).
test(local_search, B == ['X'=1,'Y'=2,'Z'=1,'S'=3,'H'=1,'T'=f(1)]) :-
    answer_bindings(hs(1,2,_), B).
test(tail_recursion, B == ['X'=3,'H'=1,'T'=[2],'R'=[2,3]]) :-
    proof_bindings(ins(3,[1,2],_), B).
test(then, B == ['X'=4,'Y'=2]) :-
    proof_bindings(br(4,_), B).
test(else_if, B =@= ['X'= -20,'Y'=z]) :-
    proof_bindings(br(-20,_), B0),
    exclude(hidden, B0, B).
test(else, B == ['X'= -2,'Y'= -2]) :-
    proof_bindings(br(-2,_), B0),
    exclude(hidden, B0, B).
test(foreign, fail) :-
    proof_bindings(atom_length(abc,_), _).

hidden(Name=_) :-
    sub_atom(Name, 0, _, _, '_').

:- end_tests(dd_bindings).

:- begin_tests(dd_session).

test(path_up, Ps == ['1.1','1',top]) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('1.1'), S0, S),
    maplist(dd_path(S), [0,1,2], Ps).
test(path_up, fail) :-
    session(srt([1,2,3],_), S),
    dd_path(S, 1, _).
test(paths, [P0,P1,P2] == [top,'1','1.1']) :-
    session(srt([1,2,3],_), S0),
    dd_path(S0, P0),
    dd_move(down(1), S0, S1),
    dd_path(S1, P1),
    dd_move(down(1), S1, S2),
    dd_path(S2, P2).
test(path, [P,G] == ['1.2', insb(2,[3],[2,3])]) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('1.2'), S0, S),
    dd_path(S, P),
    dd_current(S, Node),
    dd_goal(Node, _:G).
test(search_path, [P,K] == ['1.s.a1', answer]) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('1.s.a1'), S0, S),
    dd_path(S, P),
    dd_current(S, Node),
    dd_kind(Node, K).
test(keep_nodes, true) :-               % does not run the search again
    session(srt([1,2,3],_), S0),
    dd_move(path('1.s.1'), S0, S1),
    dd_move(path('1.s.2'), S1, S2),
    S1.path = [_,Search1|_],
    S2.path = [_,Search2|_],
    Search1 == Search2.
test(bad_step, fail) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('1.x'), S0, _).
test(no_path, fail) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('7'), S0, _).
test(top_up, fail) :-
    session(srt([1,2,3],_), S0),
    dd_move(up, S0, _).
test(sibling, [P1,P2] == ['2','1']) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('1'), S0, S1),
    dd_move(sibling(1), S1, S2),
    dd_path(S2, P1),
    dd_move(sibling(-1), S2, S3),
    dd_path(S3, P2).
test(undo, [V,Judged] == [correct,false]) :-
    session(srt([1,2,3],_), S0),
    dd_judge(correct, S0, S1, _),
    dd_current(S1, Node),
    dd_verdict(S1, Node, V),
    dd_undo(S1, S2),
    (   dd_verdict(S2, Node, _)
    ->  Judged = true
    ;   Judged = false
    ).
test(diagnose, G == insb(3,[1],[3,3])) :-
    session(srt([3,1],_), S0),
    dd_judge(wrong, S0, S1, Next),
    diagnose(Next, S1, S),
    dd_current(S, Node),
    dd_goal(Node, _:G).
test(filter, Counts-Goals == (1-1)-['1'-false,'1.1'-false,'1.1.1'-true]) :-
    session(srt([1,2,3],_), S),
    dd_filter(srt([],_), S, Dict, []),
    Counts = Dict.count-Dict.shown,
    path_matches(Dict, Goals).
test(filter_share, Counts-Goals == (3-3)-['1'-true,'1.1'-true,'1.1.1'-true]) :-
    session(srt([1,2,3],_), S),
    dd_filter(text("srt("), S, Dict, []),
    Counts = Dict.count-Dict.shown,
    path_matches(Dict, Goals).
test(filter_below, Goals == ['1.1.1'-true]) :-
    session(srt([1,2,3],_), S0),
    dd_move(path('1.1'), S0, S),
    dd_filter(text("srt("), S, Dict, []),
    path_matches(Dict, Goals).
test(filter_max, Counts-Goals == (3-2)-['1'-true,'1.1'-true]) :-
    session(srt([1,2,3],_), S),
    dd_filter(text("srt("), S, Dict, [max_goals(2)]),
    Counts = Dict.count-Dict.shown,
    path_matches(Dict, Goals).
%   Goals in calls we asked for using `s` and in opened tabled goals.

test(filter_search, [N0,Goals,Same] ==
                    [0,['1'-false,'1.s'-false,'1.s.1'-true],true]) :-
    session(drv, S0),
    dd_filter(text("drvn("), S0, Dict0, []),
    N0 = Dict0.count,
    dd_move(path('1.s'), S0, S1),
    dd_current(S1, Call1),
    dd_move(top, S1, S2),
    dd_filter(text("drvn("), S2, Dict, []),
    path_matches(Dict, Goals),
    dd_find(text("drvn("), S2, [Steps-_]),
    dd_path_below(S2, Steps, '1.s.1'),
    dd_move(path('1.s.1'), S2, S3),     % must not run the goal again
    dd_move(up, S3, S4),
    dd_current(S4, Call2),
    (   same_term(Call1, Call2)
    ->  Same = true
    ;   Same = false
    ).
test(filter_search_below, Goals == ['1.s.1'-true]) :-
    session(drv, S0),
    dd_move(path('1.s'), S0, S1),
    dd_filter(text("drvn("), S1, Dict, []),
    path_matches(Dict, Goals).
test(filter_none, Dict == #{count:0, shown:0, goals:[]}) :-
    session(srt([1,2,3],_), S),
    dd_filter(text("nomatch"), S, Dict, []).
test(describe_match, Steps == [2]) :-
    session(srt([1,2,3],_), S),
    dd_describe(S, Dict, [match(text("insb("))]),
    findall(Step, ( member(C, Dict.children),
                    get_dict(match, C, true),
                    Step = C.step
                  ), Steps).

%   Goals that have no children are described as `leaf`.

test(describe_leaf, Leafs == [[1,2],[]]) :-
    session(srt([1],_), S0),
    leafs(S0, L0),
    session(srt([2,1],_), S1),
    leafs(S1, L1),
    Leafs = [L0,L1].

leafs(S, Steps) :-
    dd_describe(S, Dict, []),
    findall(Step, ( member(C, Dict.children),
                    get_dict(leaf, C, true),
                    Step = C.step
                  ), Steps).

%   A leaf is a goal that turns out to have no children if we open it.  Not
%   keeping the children must not make a goal a leaf.

test(is_leaf, [ forall(( member(Kind, [proof,call,answer]),
                         member(Options, [[],[max_nodes(3)]])
                       )),
                Wrong == []
              ]) :-
    start(Kind, srt([4,1,3,2],_), Options, Node),
    findall(Goal, wrong_leaf(Node, Goal), Wrong).

start(proof, Goal, Options, Node) =>
    once(record_proof(Goal, Root, Options)),
    dd_start(Root, Node).
start(call, Goal, Options, Node) =>
    record_search(Goal, Root, Options),
    dd_start(Root, Node).
start(answer, Goal, Options, Node) =>
    start(call, Goal, Options, Call),
    search_answers(Call, [Node|_]).

wrong_leaf(Node, Goal) :-
    dd_children(Node, Children),
    (   dd_is_leaf(Node)
    ->  Children \== [],
        dd_goal(Node, Goal)
    ;   Children == []
    ->  \+ dd_property(Node, cut),
        dd_goal(Node, Goal)
    ;   member(Child, Children),
        wrong_leaf(Child, Goal)
    ).

%   Only the ellipsis that hides the text.  The text may be partly hidden,
%   also if it starts or ends in the visible part.

test(hidden_match, Hidden == ["\u2026))), [s(t(\u2026)), 2|\u2026])"]) :-
    hidden("needle", [max_depth(5)], Hidden).
test(hidden_match_case, Hidden == ["\u2026))), [s(t(\u2026)), 2|\u2026])"]) :-
    hidden("k(l(NE", [max_depth(5)], []),
    hidden("k( l(ne", [max_depth(5)], Hidden).
test(hidden_match_nested, Hidden == ["\u2026), [\u2026|\u2026])"]) :-
    hidden("needle", [max_depth(3)], Hidden).
test(hidden_match_start, Hidden == ["\u2026))), [s(t(\u2026)), 2|\u2026])"]) :-
    hidden("h(i(j", [max_depth(5)], Hidden).
test(hidden_match_end, Hidden == ["\u2026])"]) :-
    hidden("2,3,4,5", [max_depth(5)], Hidden).
test(hidden_match_visible, Hidden == []) :-
    hidden("needle", [max_depth(0)], Hidden).
test(hidden_match_none, Hidden == []) :-
    hidden("hay", [max_depth(5)], Hidden).

%   Hidden is the text that starts at each of the ellipses.

hidden(Find, Options, Hidden) :-
    session(hay(f(g(h(i(j(k(l(needle))))))),
                [s(t(u(v(w(x(straw)))))),2,3,4,5,6,7,8]), S),
    dd_filter(text(Find), S, Dict, Options),
    (   member(Goal, Dict.goals),
        get_dict(hidden_match, Goal, Places)
    ->  findall(Text, ( member(Place, Places),
                        sub_string(Goal.goal, Place, _, 0, Text)
                      ), Hidden)
    ;   Hidden = []
    ).

path_matches(Dict, Goals) :-
    findall(Path-Match,
            ( member(G, Dict.goals),
              Path = G.path,
              (   get_dict(match, G, true)
              ->  Match = true
              ;   Match = false
              )
            ), Goals).

test(find, [Ps,H] == [['1.1.1'],true]) :-
    session(srt([1,2,3],_), S0),
    dd_find(srt([],_), S0, Hits),
    pairs_keys(Hits, Steps),
    maplist(dd_path_below(S0), Steps, Ps),
    (   Ps = [P],
        dd_move(path(P), S0, S),
        dd_path(S, P)
    ->  H = true
    ;   H = false
    ).

diagnose(bug, S, S) :-
    !.
diagnose(question, S0, S) :-
    dd_current(S0, Node),
    dd_goal(Node, _:G),
    judge(G, V),
    dd_judge(V, S0, S1, Next),
    diagnose(Next, S1, S).

:- end_tests(dd_session).

:- begin_tests(dd_query).

test(text, T == text("srt(")) :-
    dd_query("srt(", T, []).
test(text, Ts == [text(" = x"), text("=.. x"), text("=:="), text("=<")]) :-
    findall(T, ( member(Text, [" = x", "=.. x", "=:=", "=<"]),
                 dd_query(Text, T, [])
               ), Ts).
test(unify, T =@= match(=, f(X,_,X), user:true)) :-
    dd_query('=f(X,_,X)', T, [module(user)]).
test(equal, T == match(==, m:f(x), user:true)) :-
    dd_query("== m:f(x)", T, [module(user)]).
test(variant, T =@= match(=@=, f(_), user:true)) :-
    dd_query("=@= f(_)", T, [module(user)]).
test(condition, T =@= match(=, f(L), user:(length(L,N), N > 3))) :-
    dd_query("= f(L), length(L,N), N > 3", T, [module(user)]).
test(prefix, [C1-R1,C2-R2] == [(=)-"",(=@=)-" f(_)"]) :-
    dd_query_prefix("=", C1, R1),
    dd_query_prefix("=@= f(_)", C2, R2).
test(prefix, fail) :-
    dd_query_prefix("=:= x", _, _).
test(no_pattern, error(syntax_error(_))) :-
    dd_query("= ", _, []).
test(syntax, error(syntax_error(_))) :-
    dd_query("= f(", _, []).
test(pattern, error(type_error(callable, 1))) :-
    dd_query("= 1", _, []).
test(condition, error(instantiation_error)) :-
    dd_query("= f(X), X", _, []).

%   insb/3 is called as insb(3,[],_), insb(2,[3],_) and insb(1,[2,3],_).
%   As this is the proof, we see the answers.

test(find_unify, Ps == ['1.2','2']) :-
    found("= insb(_, [_|_], _)", Ps).
test(find_shared, Ps-None == ['1','1.1','1.1.1']-[]) :-
    found("= srt(X, X)", Ps),
    found("= insb(X, [X|_], _)", None).
test(find_module, Ps == ['1.1.1']) :-
    found("= test_prolog_ddebug_session:srt([],_)", Ps).
test(find_other_module, Ps == []) :-
    found("= no_such_module:srt(_,_)", Ps).
test(find_any_module, Ps == ['1','1.1','1.1.1']) :-
    found("= _:srt(_,_)", Ps).
test(find_strict, Ps == []) :-          % an atom is not a predicate name
    found("= srt", Ps).
test(find_equal, Ps-None == ['1.1.1']-[]) :-
    found("== srt([],[])", Ps),
    found("== srt([],_)", None).
test(find_condition, Ps == ['1']) :-
    found("= srt(L,_), length(L,N), N > 1", Ps).
test(find_condition_any_goal, Ps == ['1','1.1','1.1.1']) :-
    found("= G, functor(G, srt, 2)", Ps).
test(no_bindings, Ps == ['1.1.1']) :-   % every goal starts with a new pattern
    found("= srt(L,S), L == [], S = []", Ps).
test(data_error, Ps == ['2.1']) :-      % [] and [_|_] are not numbers
    found("= G, arg(2, G, X), X =:= 2", Ps).
test(unknown, error(existence_error(procedure, _))) :-
    found("= srt(L,_), no_such_predicate(L)", _).

%   Calls have unbound arguments.

test(call_variant, Ps == ['1.1.1']) :-
    found_call("=@= srt([],_)", Ps).
test(call_unify, Ps == ['1','1.1','1.1.1']) :-
    found_call("= srt(_,[_|_])", Ps).
test(partial_list, Ps == []) :-         % condition may not instantiate
    found_call("= srt(_,L), length(L,N), N > 1000", Ps).

found(Text, Paths) :-
    session(srt([1,2,3],_), S),
    found_in(Text, S, Paths).

found_call(Text, Paths) :-
    record_search(srt([1,2,3],_), Root, []),
    dd_start(Root, Call),
    dd_session(Call, [], S),
    found_in(Text, S, Paths).

found_in(Text, S, Paths) :-
    dd_query(Text, Term, []),
    dd_find(Term, S, Hits),
    pairs_keys(Hits, Steps),
    maplist(dd_path_below(S), Steps, Paths).

:- end_tests(dd_query).

:- begin_tests(dd_tabled, [cleanup(abolish_all_tables)]).

:- table tn_reach/2, tn_p/0, tn_q/0, tn_s/0.
:- table tb_fib/2, tb_path/2, tb_p/1, tb_q/1, tb_win/1.

tb_fib(0, 0).
tb_fib(1, 1).
tb_fib(N, F) :-
    N > 1,
    N1 is N-1,
    N2 is N-2,
    tb_fib(N1, F1),
    tb_fib(N2, F2),
    tb_add(F1, F2, F).

tb_add(2, 1, 4) :- !.                   % wrong
tb_add(X, Y, Z) :- Z is X+Y.

tb_top(X) :- tb_fib(6, X).

tb_e(1, 2).
tb_e(2, 3).
tb_e(3, 1).

tb_path(X, Y) :- tb_path(X, Z), tb_e(Z, Y).
tb_path(X, Y) :- tb_e(X, Y).

tb_p(X) :- tb_q(X).
tb_p(1).
tb_q(X) :- tb_p(X).

tb_win(X) :- tb_move(X, Y), tnot(tb_win(Y)).
tb_no_win(X) :- member(X, [1,2]), tnot(tb_win(X)).
tb_move(1, 2).
tb_move(2, 1).

:- table td_ok/1, td_bad/1, td_known/1, td_worse/1, td_x/1, td_y/1.

:- table td_none/1, td_two/1.
td_none(X) :- tnot(td_two(X)).
td_two(X) :- td_x(X).
td_two(X) :- td_bad(X), td_x(X).

td_ok(X) :- tnot(td_bad(X)).
td_bad(X) :- td_known(X), td_worse(X).
td_known(X) :- td_y(X).
td_y(a).
td_worse(X) :- td_x(X).
td_x(b).

tn_reach(X, Y) :- tn_e(X, Y).
tn_reach(X, Y) :- tn_reach(X, Z), tn_e(Z, Y).
tn_e(1, 2).
tn_e(2, 1).                             % tn_e(2,3) is missing
tn_e(3, 4).

tn_unreachable(X, Y) :-
    member(Y, [1,2,3]),
    tnot(tn_reach(X, Y)).
tn_no_way(X, Y) :-
    not_exists(tn_reach(X, Y)).

tn_p :- tnot(tn_q).                     % tn_q is false because tn_p is true
tn_p :- tnot(tn_s).
tn_q :- tnot(tn_p).
tn_s :- tn_s.

tn_oracle(Node, Verdict) :-
    dd_goal(Node, _:Goal),
    dd_kind(Node, Kind),
    (   Kind == call, Goal = tn_e(2,_)
    ->  Verdict = wrong                 % tn_e(2,3) must be true
    ;   Kind == call, Goal = tn_reach(1,_)
    ->  Verdict = wrong
    ;   Verdict = correct
    ).

tb_child(Node, Child) :-
    dd_children(Node, Children),
    member(Child, Children).

tb_fib_oracle(Node, Verdict) :-
    dd_goal(Node, _:Goal),
    (   tb_ok(Goal)
    ->  Verdict = correct
    ;   Verdict = wrong
    ).

tb_ok(tb_fib(N, F)) :- nth0(N, [0,1,1,2,3,5,8], F).
tb_ok(tb_add(X, Y, Z)) :- Z =:= X+Y.

%   All calls are wrong, except for tb_e/2.

tb_wrong(Node, Verdict) :-
    dd_goal(Node, _:Goal),
    (   functor(Goal, tb_e, _)
    ->  Verdict = correct
    ;   Verdict = wrong
    ).

%   tb_move(2,1) should not be there.  So, tb_win(1) must be true and
%   tb_win(2) must be false.

tb_win_oracle(Node, Verdict) :-
    dd_goal(Node, _:Goal),
    dd_kind(Node, Kind),
    (   Kind == call
    ->  (   ( Goal = tb_win(_) ; Goal = tnot(_) ; Goal = tb_move(2,_) )
        ->  Verdict = wrong
        ;   Verdict = correct
        )
    ;   tb_win_truth(Goal, Verdict)
    ).

tb_win_truth(tb_win(1),       true).
tb_win_truth(tb_win(2),       false).
tb_win_truth(tnot(_:tb_win(1)), false).
tb_win_truth(tnot(_:tb_win(2)), true).
tb_win_truth(tnot(tb_win(1)), false).
tb_win_truth(tnot(tb_win(2)), true).
tb_win_truth(tb_move(1,2),    true).
tb_win_truth(tb_move(2,1),    false).

so_top :- so_sort([2,1], _), so_sort([2,1], _).
so_sort([], []).
so_sort([H|T], L) :- so_sort(T, L0), so_insert(H, L0, L).
so_insert(X, [], [X]).
so_insert(X, [H|T], [X,H|T]) :- X =< H.
so_insert(X, [H|T], [H|R]) :- X > H, so_insert(X, T, R).

tb_proof(Goal, Node) :-
    abolish_all_tables,
    once(record_proof(Goal, Root)),
    dd_start(Root, Node).

%   Goals is a list Path-Parent-Properties

tb_tree(Node, Options, Dict, Goals) :-
    dd_session(Node, [], S),
    dd_outline(S, _, Dict, Options),
    findall(Path-Parent-Properties,
            ( member(G, Dict.goals),
              _{path:Path, parent:Parent} :< G,
              findall(P, ( P = negated, get_dict(negated, G, true)
                         ; get_dict(seen, G, Seen), P = seen(Seen)
                         ), Properties)
            ), Goals).

path_goal(S0, Path, Goal) :-
    dd_move(path(Path), S0, S),
    dd_current(S, Node),
    dd_goal(Node, _:Goal).

tb_first(S0, Goals0, Goals) :-
    dd_current(S0, Node),
    dd_goal(Node, _:Goal),
    (   Goal = tb_path(_,_)
    ->  assertion(\+ memberchk(Goal, Goals0)),
        length(Goals0, Len),
        assertion(Len < 5),
        dd_move(down(1), S0, S),
        tb_first(S, [Goal|Goals0], Goals)
    ;   Goals = Goals0
    ).

tb_search(Goal, Node) :-
    abolish_all_tables,
    record_search(Goal, Root),
    dd_start(Root, Node).

test(wrong_answer, Goal == tb_add(2,1,4)) :-
    tb_proof(tb_top(_), Node),
    dd_diagnose(Node, tb_fib_oracle, Bug, []),
    assertion(Bug = bug(_)),
    arg(1, Bug, Sub),
    dd_goal(Sub, _:Goal).
test(wrong_answer_search, Goal == tb_add(2,1,4)) :-
    tb_search(tb_top(_), Call),
    search_answers(Call, [Answer]),
    dd_diagnose(Answer, tb_fib_oracle, bug(Sub), []),
    dd_goal(Sub, _:Goal).
test(open, Goals-NoText == [tb_fib(5,6),tb_fib(4,4)]-true) :-
    tb_proof(tb_top(_), Node),
    dd_session(Node, [], S0),
    dd_move(down(1), S0, S),
    dd_current(S, Current),
    assertion(dd_clause(Current, _)),
    dd_current_children(S, Children),
    findall(G, ( member(C, Children),
                 dd_property(C, tabled),
                 dd_goal(C, _:G)
               ), Goals),
    (   dd_no_children(S, _)
    ->  NoText = false
    ;   NoText = true
    ).
test(not_circular, Goals == [tb_path(1,2),tb_path(1,3),tb_path(1,1)]) :-
    tb_proof(tb_path(1,1), Node),       % follow the first goal
    dd_session(Node, [], S0),
    tb_first(S0, [], Goals).
test(self, Kind-Goal =@= call-tb_path(1,_)) :-  % does not loop
    tb_search(tb_path(1,_), Node),
    dd_diagnose(Node, tb_wrong, bug(Sub), []),
    dd_kind(Sub, Kind),
    dd_goal(Sub, _:Goal).
test(mutual, Goal == tb_p(3)) :-        % does not loop
    tb_search(tb_p(3), Node),
    dd_diagnose(Node, tb_wrong, bug(Sub), []),
    dd_goal(Sub, _:Goal).
test(undefined, Goals == [tb_move(1,2),tnot(tb_win(2))]) :-
    tb_proof(tb_win(1), Node),
    assertion(dd_property(Node, undefined)),
    dd_session(Node, [], S),
    dd_current_children(S, Children),
    findall(G, (member(C, Children), dd_goal(C, _:G)), Goals).
test(undefined_wrong, error(domain_error(_, wrong))) :-
    tb_proof(tb_win(1), Node),          % must tell what it should be
    dd_normal_verdict(Node, wrong, _).
test(undefined_diagnose, Bugs =@= [proof-tb_move(2,1), call-tb_move(2,_)]) :-
    findall(Kind-Goal,                  % should be false and true
            ( member(Win, [tb_win(2),tb_win(1)]),
              tb_proof(Win, Node),
              dd_diagnose(Node, tb_win_oracle, bug(Sub), []),
              dd_kind(Sub, Kind),
              dd_goal(Sub, _:Goal)
            ), Bugs).
test(undefined_true, true) :-           % true: search all calls
    tb_proof(tb_win(1), Node),
    dd_session(Node, [], S0),
    dd_judge(true, S0, S, _),
    dd_path(S, Path),
    split_string(Path, ".", "", Steps),
    assertion(memberchk("s", Steps)).
test(undefined_verdict, Kind-V == answer-false) :-
    tb_proof(tb_win(2), Node),
    dd_session(Node, [], S0),
    dd_judge(false, S0, S, _),
    dd_verdicts(S, [verdict(Kind, _, V, _)]).
test(undefined_describe, true) :-
    tb_proof(tb_win(1), Node),
    dd_session(Node, [], S),
    dd_describe(S, Dict, []),
    assertion(Dict.undefined == true),
    assertion(Dict.question == "Is it correct that this is undefined?"),
    findall(G, ( member(C, Dict.children),
                 get_dict(undefined, C, true),
                 G = C.goal
               ), Goals),
    assertion(Goals = [_]).

test(describe_tabled, Tabled-Opened == []-true) :- % tnot(tb_win(2)) is not
    tb_proof(tb_win(1), Node),
    dd_session(Node, [], S),
    dd_describe(S, Dict, []),
    Opened = Dict.tabled,
    findall(Goal, ( member(C, Dict.children),
                    get_dict(tabled, C, true),
                    Goal = C.goal
                  ), Tabled).

test(filter_opened, [P1,P2] == [[],['2','2.1','2.1.1']]) :-
    tb_proof(tb_no_win(1), Node),
    dd_session(Node, [], S0),
    dd_filter(text("tb_move("), S0, D1, []),
    findall(P, (member(G,D1.goals),P=G.path), P1),
    dd_children(Node, Children),
    nth1(I, Children, TNot),
    dd_goal(TNot, _:tnot(_)),
    !,
    dd_move(down(I), S0, S1),
    dd_move(down(1), S1, S2),
    dd_move(top, S2, S3),
    dd_filter(text("tb_move("), S3, D2, []),
    findall(P, (member(G,D2.goals),P=G.path), P2).
test(tabled, L == [ '2.1'-top-[negated] ]) :-
    tb_proof(tb_no_win(1), Node),
    tb_tree(Node, [], _, L).
test(tabled_undefined, L == [ '2.1'-top-[negated],
                              '2.1.2.1'-'2.1'-[negated],
                              '2.1.2.1.2.1'-'2.1.2.1'-[negated,seen('2.1')]
                            ]) :-
    tb_proof(tb_no_win(1), Node),
    tb_tree(Node, [undefined(true),open(undefined)], _, L).
test(tabled_none_undefined, L-Opened == []-[top]) :-
    tb_proof(tb_path(1,2), Node),
    tb_tree(Node, [undefined(true),open(undefined)], Dict, L),
    Opened = Dict.opened.
test(tabled_once, true) :-              % no table is open twice
    tb_proof(tb_no_win(1), Node),
    dd_session(Node, [], S0),
    dd_outline(S0, S, Dict, [open(all)]),
    findall(P, member(_-P, S.tables), Paths),
    sort(Paths, Set),
    msort(Dict.opened, Opened),
    assertion(Set == Opened),
    assertion(Dict.more == false),
    forall(( member(G, Dict.goals), get_dict(seen, G, Seen) ),
           assertion(memberchk(Seen, Set))).
test(tabled_decisive, L == [ td_ok(a)-[td_bad(a)],
                             td_bad(a)-[td_known(a),td_worse(a)],
                             td_worse(a)-[td_x(a)]
                           ]) :-         % does not open td_known(a)
    tb_proof(td_ok(a), Node),
    dd_session(Node, [], S0),
    dd_outline(S0, _, Dict, [open(decisive)]),
    findall(Goal-Below,
            ( member(Path, Dict.opened),
              path_goal(S0, Path, Goal),
              findall(G, ( member(D, Dict.goals),
                           D.parent == Path,
                           path_goal(S0, D.path, G)
                         ), Below),
              Below \== []
            ), L).
test(tabled_no_support, L == [ '1.1'-top-[negated] ]) :-
    tb_proof(td_none(a), Node),
    tb_tree(Node, [open(decisive)], _, L).
test(tabled_max, More-Count == true-1) :-
    tb_proof(tb_no_win(1), Node),
    tb_tree(Node, [open(all),max_goals(1)], Dict, L),
    More = Dict.more,
    length(L, Count).
test(tabled_move, L1-L2 == ['2.1','2.1.2.1']-
                           ['2.1','2.1.2.1','2.1.2.1.2.1']) :-
    tb_proof(tb_no_win(1), Node),
    dd_session(Node, [], S0),
    dd_outline(S0, S1, _, []),
    dd_move(path('2.1'), S1, S2),
    dd_outline(S2, S3, D1, []),
    dd_path(S3, '2.1'),
    dd_move(path('2.1.2.1'), S3, S4),
    dd_outline(S4, _, D2, []),
    findall(P, (member(G,D1.goals),P=G.path), L1),
    findall(P, (member(G,D2.goals),P=G.path), L2).
test(outline_predicates, L == ['1'-top-[], '2'-top-[]]) :-
    so_outline([so_sort/2], [], L).
test(outline_all, L == [ '1'-top-[], '2'-top-[],     % no goals are shared
                         '1.1'-'1'-[], '2.1'-'2'-[],
                         '1.1.1'-'1.1'-[], '2.1.1'-'2.1'-[]
                       ]) :-
    so_outline([so_sort/2], [open(all)], L).
test(outline_skip, L == ['1.1.2'-top-[], '1.2'-top-[],
                         '2.1.2'-top-[], '2.2'-top-[]]) :-
    so_outline([so_insert/3], [], L).

so_outline(PIs, Options, L) :-
    context_module(M),
    findall(M:PI, member(PI, PIs), Selected),
    tb_proof(so_top, Node),
    tb_tree(Node, [select(predicates(Selected))|Options], _, L).

test(residual, Clauses == [ (tb_win(1):-tnot(tb_win(2))),
                            (tb_win(2):-tnot(tb_win(1)))
                          ]) :-
    tb_proof(tb_win(1), Node),
    dd_residual_program(Node, Clauses).
test(residual_tnot, Clauses == [ (tb_win(2):-tnot(tb_win(1))),
                                 (tb_win(1):-tnot(tb_win(2)))
                               ]) :-
    tb_proof(tb_win(1), Node),
    dd_children(Node, [_,TNot]),
    dd_residual_program(TNot, Clauses).
test(residual_not_tabled, Clauses == [ (tb_no_win(1):-tnot(tb_win(1))),
                                       (tb_win(1):-tnot(tb_win(2))),
                                       (tb_win(2):-tnot(tb_win(1)))
                                     ]) :-
    tb_proof(tb_no_win(1), Node),
    dd_residual_program(Node, Clauses).
test(residual_answers, Heads == [tb_no_win(1),tb_no_win(2),tb_win(1),tb_win(2)]) :-
    record_search(tb_no_win(_), Root, []),
    dd_start(Root, Node),
    dd_residual_program(Node, Clauses),
    findall(H, member((H:-_), Clauses), Heads).
test(residual_true, fail) :-            % not undefined
    tb_proof(tb_path(_,_), Node),
    dd_residual_program(Node, _).
test(residual_no_table, error(existence_error(table, _:tb_win(1)))) :-
    tb_proof(tb_win(1), Node),
    abolish_all_tables,
    dd_residual_program(Node, _).

test(describe_undefined, Keys-Child == [1,1]-[1,1]) :- % a call
    tb_proof(tb_win(1), Node),
    dd_session(Node, [], S0),
    dd_move(down(2), S0, S1),
    dd_move(down(1), S1, S),
    dd_describe(S, Dict, []),
    Keys = [Dict.answer_count, Dict.undefined_count],
    last(Dict.children, C),
    Child = [C.answer_count, C.undefined_count].
test(describe_failed, Status-Count-Tabled == failed-0-true) :-
    tb_proof(tn_unreachable(1,_), Node),
    dd_session(Node, [], S0),
    once(( nth1(I, S0.children, Child), dd_goal(Child, _:tnot(_)) )),
    dd_move(down(I), S0, S1),
    dd_move(down(1), S1, S),
    dd_describe(S, Dict, []),
    Status-Count-Tabled = Dict.status-Dict.answer_count-Dict.tabled.

test(describe_predicate, [ Top-PIs == (M:tn_unreachable/2)-[M:tn_reach/2],
                           Default == false ]) :-
    tb_proof(tn_unreachable(1,_), Node),
    dd_session(Node, [], S),
    dd_describe(S, Dict, [predicate(true)]),
    Top = Dict.predicate,
    Top = M:_,
    findall(PI, ( member(Child, Dict.children),
                  PI = Child.predicate,
                  PI = _:tn_reach/2
                ), PIs),
    dd_describe(S, Dict0, []),
    (   get_dict(predicate, Dict0, _)
    ->  Default = true
    ;   Default = false
    ).

test(tnot, Kind-Goal-Count == call-tn_reach(1,3)-0) :-
    tb_proof(tn_unreachable(1,_), Node),
    once(( tb_child(Node, TNot), dd_goal(TNot, _:tnot(_)) )),
    dd_children(TNot, [Call]),
    dd_kind(Call, Kind),
    dd_goal(Call, _:Goal),
    dd_property(Call, answer_count(Count)).
test(tnot_failed, Goal-Count == tn_reach(1,2)-1) :-
    tb_search(tn_unreachable(1,2), Node),
    once(( tb_child(Node, TNot), dd_goal(TNot, _:tnot(_)) )),
    dd_children(TNot, [Call]),
    dd_goal(Call, _:Goal),
    dd_property(Call, answer_count(Count)).
test(not_exists, Goal =@= tn_reach(4,_)) :-
    tb_proof(tn_no_way(4,_), Node),
    dd_children(Node, [Not]),
    dd_children(Not, [Call]),
    dd_goal(Call, _:Goal).
test(tnot_wrong, Kind-Goal =@= call-tn_e(2,_)) :-
    tb_proof(tn_unreachable(1,_), Node),
    dd_diagnose(Node, tn_oracle, bug(Sub), []),
    dd_kind(Sub, Kind),
    dd_goal(Sub, _:Goal).
test(tnot_not_circular, Goals == [tnot(tn_s)]) :-
    tb_proof(tn_p, Node),
    dd_session(Node, [], S),
    dd_current_children(S, Children),
    findall(G, (member(C, Children), dd_goal(C, _:G)), Goals).

:- end_tests(dd_tabled).

:- begin_tests(dd_moded, [cleanup(abolish_all_tables)]).

:- table total(_,sum), sp(_,_,min).

total(P, C) :- part(P, S, N), price(S, C0), C is N*C0.
part(bike, wheel, 2).
part(bike, frame, 1).
part(bike, bell, 1).
price(wheel, 50).
price(frame, 20).                       % should be 200
price(bell, 5).

cost(X, C) :- total(X, C0), C is C0+10.

sp(X, Y, C) :- sp(X, Z, C0), road(Z, Y, C1), C is C0+C1.
sp(X, Y, C) :- road(X, Y, C).
road(a, b, 10).
road(a, c, 2).
road(c, d, 2).                          % road(d,b,1) is missing

correct(cost(bike,315)).
correct(total(bike,305)).
correct(part(P,S,N)) :- part(P,S,N).
correct(price(wheel,50)).
correct(price(bell,5)).
correct(sp(a,c,2)).
correct(sp(a,d,4)).
correct(sp(a,b,5)).
correct(road(X,Y,Z)) :- road(X,Y,Z).

moded_oracle(Node, Verdict) :-
    dd_goal(Node, _:Goal),
    (   dd_kind(Node, call)
    ->  search_answers(Node, Answers),
        (   \+ Goal = road(d,_,_),
            forall(member(A, Answers), (dd_goal(A, _:G), correct(G)))
        ->  Verdict = correct
        ;   Verdict = wrong
        )
    ;   correct(Goal)
    ->  Verdict = correct
    ;   Verdict = wrong
    ).

moded_proof(Goal, Node) :-
    abolish_all_tables,
    once(record_proof(Goal, Root)),
    dd_start(Root, Node).

test(combined, Goal =@= price(frame,_)) :-
    moded_proof(cost(bike,_), Node),
    dd_diagnose(Node, moded_oracle, bug(Sub), []),
    dd_goal(Sub, _:Goal).
test(combined_top, Goal =@= price(frame,_)) :-
    moded_proof(total(bike,_), Node),
    dd_diagnose(Node, moded_oracle, bug(Sub), []),
    dd_goal(Sub, _:Goal).
test(better, Goal =@= road(d,_,_)) :-   % proof of sp(a,b,10) is correct
    moded_proof(sp(a,b,_), Node),
    dd_diagnose(Node, moded_oracle, bug(Sub), []),
    dd_goal(Sub, _:Goal).
test(session, Path-Goal =@= "1.s.1"-part(bike,_,_)) :-
    moded_proof(cost(bike,_), Node),
    dd_session(Node, [], S0),
    dd_judge(wrong, S0, S1, _),
    dd_judge(wrong, S1, S, _),
    dd_path(S, Path0),
    format(string(Path), '~w', [Path0]),
    dd_current(S, Current),
    dd_goal(Current, _:Goal).
test(contribution, Kinds-V == [contribution]-none) :- % not an answer
    moded_proof(total(bike,_), Node),
    dd_session(Node, [], S0),
    dd_describe(S0, Dict, []),
    assertion(Dict.combined == true),
    dd_move(down(2), S0, S1),
    dd_judge(correct, S1, S, _),
    dd_verdicts(S, Verdicts),
    findall(K, member(verdict(K,_,_,_), Verdicts), Kinds),
    (   dd_verdict(S, Node, V)
    ->  true
    ;   V = none
    ).

:- end_tests(dd_moded).

:- begin_tests(dd_shared_session).

request(Id, Request, Values) :-
    dd_request(Id, Request, Reply),
    values(Values, Reply).

values([], _).
values([K-V|T], Reply) :-
    (   get_dict(K, Reply, V0)
    ->  V = V0
    ;   V = (-)
    ),
    values(T, Reply).

test(open, [E,P,G,Q] == [answer,top,"hs(1, 2, 1)","Is this correct?"]) :-
    setup_call_cleanup(
        dd_open(test_prolog_ddebug_session:hs(1,2,_), [], Id, R),
        values([event-E,path-P,goal-G0,question-Q], R),
        dd_close(Id)),
    split_string(G0, ":", "", [_,G]).
test(bindings, B == ["1","2","1","3","1","f(1)"]) :-
    setup_call_cleanup(
        dd_open(hs(1,2,_), [], Id, R),
        findall(V, (member(D, R.bindings), V = D.value), B),
        dd_close(Id)).
test(ground, true) :-                   % must be valid for JSON
    setup_call_cleanup(
        dd_open(ins(_,[],_), [], Id, R),
        ground(R),
        dd_close(Id)).
test(next, [E1,E2,E3,C] == [answer,answer,search,3]) :-
    setup_call_cleanup(
        dd_open(m(_), [], Id, _),
        ( request(Id, next, [event-E1]),
          request(Id, next, [event-E2]),
          request(Id, next, [event-E3,answer_count-C])
        ),
        dd_close(Id)).
test(keep_verdict, V == correct) :-
    setup_call_cleanup(
        dd_open(m(_), [], Id, _),
        ( request(Id, judge(correct), []),
          request(Id, next, []),
          request(Id, next, []),
          request(Id, next, []),
          request(Id, move(answer(1)), [verdict-V])
        ),
        dd_close(Id)).
test(diagnose, [E1,E2,E3,E4,G] ==
               [question,question,question,bug,"insb(3, [1], [3, 3])"]) :-
    setup_call_cleanup(
        dd_open(srt([3,1],_), [], Id, _),
        ( request(Id, judge(wrong), [event-E1]),
          request(Id, judge(correct), [event-E2]),
          request(Id, judge(wrong), [event-E3]),
          request(Id, judge(correct), [event-E4,goal-G0])
        ),
        dd_close(Id)),
    split_string(G0, ":", "", L),
    last(L, G).
test(failed, [E,S,Q] == [search,failed,"Should this fail?"]) :-
    setup_call_cleanup(
        dd_open(m(4), [], Id, R),
        values([event-E,status-S,question-Q], R),
        dd_close(Id)).
test(system, [L,C] == [-,-]) :-         % no locations in the system
    setup_call_cleanup(
        dd_open((m(X),X==4), [], Id, R),
        values([location-L,called_from-C], R),
        dd_close(Id)).
test(raised, [E,S,X] == [search,raised,true]) :-
    setup_call_cleanup(
        dd_open(half(_,_), [], Id, R),
        ( values([event-E,status-S], R),
          (   string(R.exception)
          ->  X = true
          ;   X = false
          )
        ),
        dd_close(Id)).
test(no_node, [E,P] == [true,top]) :-
    setup_call_cleanup(
        dd_open(m(1), [], Id, _),
        ( dd_request(Id, move(down(9)), R),
          (   _ = R.get(error)
          ->  E = true
          ;   E = false
          ),
          request(Id, show, [path-P])
        ),
        dd_close(Id)).
test(bad_request, P == top) :-
    setup_call_cleanup(
        dd_open(m(1), [], Id, _),
        ( dd_request(Id, noreq, R),
          _ = R.get(error),
          request(Id, show, [path-P])
        ),
        dd_close(Id)).
test(verdicts, Vs == [srt-wrong-"not sorted",srt-correct-""]) :-
    setup_call_cleanup(
        dd_open(srt([3,1],_), [], Id, _),
        ( request(Id, judge(wrong, "not sorted"), []),
          request(Id, judge(correct), []),
          dd_request(Id, verdicts, R),
          findall(N-V-W,
                  ( member(D, R.verdicts),
                    #{goal:G, verdict:V, reason:W} :< D,
                    term_string(T, G),
                    strip_module(T, _, P),
                    functor(P, N, _)
                  ), Vs)
        ),
        dd_close(Id)).
test(no_more, [E1,E2,S] == ["No more answers","No more answers",failed]) :-
    setup_call_cleanup(
        dd_open(m(4), [], Id, _),
        ( request(Id, next, [error-E1]),
          request(Id, next, [error-E2]),
          request(Id, show, [status-S])
        ),
        dd_close(Id)).
test(no_undo, E == "There are no verdicts") :-
    setup_call_cleanup(
        dd_open(m(1), [], Id, _),
        request(Id, undo, [error-E]),
        dd_close(Id)).
test(closed, error(existence_error(ddebug_session, Id))) :-
    dd_open(m(1), [], Id, _),
    dd_close(Id),
    dd_request(Id, show, _).

:- end_tests(dd_shared_session).
