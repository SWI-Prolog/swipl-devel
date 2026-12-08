% Generators with reset/3 and shift/1.  gen/2 is not tail recursive, so
% the continuation at the N-th shift has N frames.  tgen/2 is the
% tail-recursive control.
gen(N, Max) :- N < Max, !, shift(N), N1 is N+1, gen(N1, Max), done(N).
gen(_, _).
tgen(N, Max) :- N < Max, !, shift(N), N1 is N+1, tgen(N1, Max).
tgen(_, _).
done(_).

run(G) :- reset(G, B, C), loop(B, C).
loop(_, 0) :- !.
loop(_, C) :- reset(C, B, C2), loop(B, C2).

time(G, Max) :-
    Goal =.. [G, 0, Max],
    garbage_collect,
    statistics(cputime, T0), run(Goal), statistics(cputime, T1),
    T is (T1-T0)*1000, format("~w ~D ~1f~n", [G, Max, T]).

main :-
    forall(member(M, [5000, 10000, 20000, 40000]),
           ( time(gen, M), time(tgen, M) )).
