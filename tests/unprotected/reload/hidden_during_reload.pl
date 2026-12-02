rl(c, 3).
ls([]).
ls([_|_]).
%%%%%%%%%%%%%%%%
go :-
    findall(Y, rl(c, Y), RL),
    findall(x, ls([a]), LS),
    nb_setval(hidden_during_reload, RL-LS).
:- go.
rl(d, 4).
ls(x).
ls(y).
