loop(N, L) :- loop2(N, L).

loop2(0, []) :- !.
loop2(N, [Y|T]) :-
    one(Y),
    (   N == 3
    ->  test_reload:reload_and_gc(running_clause_gc, 2)
    ;   true
    ),
    N1 is N-1,
    loop2(N1, T).

one(old).

%%%%%%%%%%%%%%%%
loop(N, L) :- loop2(N, L).

loop2(0, []) :- !.
loop2(N, [Y|T]) :-
    one(Y),
    N1 is N-1,
    loop2(N1, T).

one(new).
