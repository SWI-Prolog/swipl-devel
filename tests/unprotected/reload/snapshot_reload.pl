:- dynamic p/1, q/1.

p(a).
p(b).
p(c).
q(old).
%%%%%%%%%%%%%%%%
:- dynamic p/1, q/1.

p(a).
:- findall(X, p(X), Xs), nb_setval(snapshot_reload, Xs).
p(new).
p(c).
%%%%%%%%%%%%%%%%
:- dynamic p/1.

p(other).
%%%%%%%%%%%%%%%%
:- dynamic p/1, q/1.

p(a).
p(b).
p(c).
p(d).
q(old).
