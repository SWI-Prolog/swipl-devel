% A tabled goal that, inside a non-tabled, non-tail-recursive walk/1,
% repeatedly calls an incomplete table.  Each call suspends at a
% deeper level.
:- table r/1.
r(0).
r(X) :- max(M), walk(M), X = 0.
walk(0) :- !.
walk(N) :- r(_), N1 is N-1, walk(N1), done(N).
done(_).
:- dynamic max/1.

main :-
    forall(member(M, [250, 500, 1000, 2000]),
           ( retractall(max(_)), assertz(max(M)), abolish_all_tables,
             garbage_collect,
             statistics(cputime, T0), findall(X, r(X), _), statistics(cputime, T1),
             T is (T1-T0)*1000, format("tab ~D ~1f~n", [M, T]) )).
