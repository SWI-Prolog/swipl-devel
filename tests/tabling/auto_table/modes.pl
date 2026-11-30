:- module(auto_table_modes_data, []).
% Analysed using auto_table_analysis/3; not tabled.  Tests using mode/1
% and PlDoc mode declarations to prove termination of direct recursion.

:- mode(mlen(+, -)).

mlen([], 0).
mlen([_|T], N) :- mlen(T, N0), N is N0+1.

:- mode(mlen2(?, -)).

mlen2([], 0).
mlen2([_|T], N) :- mlen2(T, N0), N is N0+1.

%!  both(?List, -Len) is det.
%   The mode/1 declaration takes precedence.

:- mode(both(+, -)).

both([], 0).
both([_|T], N) :- both(T, N0), N is N0+1.

%!  len(+List, -Len) is det.

len([], 0).
len([_|T], N) :- len(T, N0), N is N0+1.

%!  sum(++List, -Sum) is det.

sum([], 0).
sum([H|T], S) :- sum(T, S0), S is S0+H.

%!  len2(?List, ?Len).

len2([], 0).
len2([_|T], N) :- len2(T, N0), N is N0+1.

%!  cnt(+List, -Len) is det.
%!  cnt(-List, +Len) is det.

cnt([], 0).
cnt([_|T], N) :- cnt(T, N0), N is N0+1.

nodoc([], 0).
nodoc([_|T], N) :- nodoc(T, N0), N is N0+1.
