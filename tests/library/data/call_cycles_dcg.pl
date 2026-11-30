:- module(call_cycles_dcg, []).
% Test data for test_call_cycles.pl: calls that cannot be variants of
% the calling goal and therefore are not left recursive.

ws --> [C], { code_type(C, space) }, !, ws.
ws --> [].

hdr --> "x", hdr.
hdr --> [].

str([H|T]) --> [H], str(T).
str([]) --> [].

lr --> lr, "a".
lr --> "b".

opt --> ( "a" -> [] ; [] ), opt.

late(X) :- late(Y), X = f(Y).

count(N) :- ( N > 0 -> M is N-1, count(M) ; true ).
up(N) :- succ(N, M), up(M).
sub(X, X).
sub(X, T) :- compound(T), arg(_, T, A), sub(X, A).
univ(X, T) :- T =.. [_|As], member(A, As), univ(X, A).
same(N) :- M is N+0, same(M).
branch(T) :- ( arg(1, T, A) ; A = T ), branch(A).
univ2(T) :- T =.. [_, A|_], univ2(A).
tail(T) :- T =.. [_|As], tail(As).
walk(leaf, _).
walk(node(L, V, R), P) :- walk(L, P), call(P, V), walk(R, P).
lines(In) :- read_term(In, T, []), ( T == end_of_file -> true ; lines(In) ).
peek(In) :- peek_char(In, _), peek(In).
cond(T) :- ( nonvar(T), T = f(A) -> cond(A) ; true ).
celse(T) :- ( T = f(A) -> atom(A) ; celse(A), atom(A) ).
elems(L) :- maplist(elems, L).
c(a) :- c(b).                           % loops: c(a) -> c(b) -> c(a)
c(b) :- c(a).
agg(count, X) :- agg(sum(1), X).        % different principal functor
agg(sum(_), _).
swap(X, Y) :- var(X), nonvar(Y), !, swap(Y, X).
swap(_, _).
tg(X) :- atom(X), !, tg([X]).
tg(_).
updir(D) :- file_directory_name(D, P), P \== D, updir(P).
ip((A->B), R) :- !, idj((A->B), fail, R).
ip(_, _).
idj((_->_), C, R) :- !, ip(C, R).
idj(A, _, R) :- ip(A, R).
grow(X) :- grow([a|X]).               % grows: never a variant
nth(G, N) :- integer(N), !, nth(G, M), M =:= N.
nth(_, _).
w.
cut1(X) :- w, cut1(Y), !, X = Y.                % pruned by the cut
cut2(X) :- w, ( cut2(X) -> true ; true ).       % pruned by ->
cut3(X) :- w, cut3(X), true.                    % not pruned
cut4(X) :- w, \+ cut4(X).                       % pruned by \+
cut5(X) :- w, once(cut5(X)).                    % pruned by once/1
cut6(X) :- w, ( w -> cut6(X) ; true ), !.       % pruned by the later cut
cut7(_) :- w, findall(Y, cut7(Y), _), !.        % findall/3 completes
cut8(X) :- w, ( cut8(X), ! ; true ).            % pruned in the branch
cut9(X) :- w, ( w, ! ; true ), cut9(X).         % cut before the call
nest(f(X)) --> { phrase(nest(X), _) }.  % phrase/2 passes a subterm
