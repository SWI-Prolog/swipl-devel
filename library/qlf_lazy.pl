/*  Part of SWI-Prolog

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

:- module(qlf_lazy, []).
:- use_module(library(aggregate)).
:- use_module(library(apply)).
:- use_module(library(lists)).
:- use_module(library(pairs)).

/** <module> Optional QLF directory

Use qcompile/2 with directory(true) to request a directory.

Keep the ordinary clause stream. Group consecutive marks into
single-source predicates that the reader can load independently.
*/

save_directory(Module, BufferBytes, Marks) :-
    maplist(mark_predicate, Marks, Pairs),
    group_pairs_by_key(Pairs, Groups),
    findall(Region, (member(PI-Group, Groups),
                     region(Module, PI, Group, BufferBytes, Region)), Regions),
    (   Regions == []
    ->  true
    ;   '$qlf_write_directory'(directory(Module, Regions))
    ).

mark_predicate(mark(Name, Arity, N, At, XR, End, Next, Native, Refs),
               Name/Arity-mark(N, At, XR, End, Next, Bytes, Refs)) :-
    Bytes is End-At+Native.

% A separate read costs a stream buffer plus the encoded offsets of the
% symbols introduced by this predicate. Compare that with the combined
% on-disk and in-memory size of its clauses, before considering any key.
region(M, PI, Marks, Buffer, region(PI, Kind, span(Start,XR,Count), End, Next, predicate)) :-
    aggregate_all(sum(N)+sum(Bytes-Refs), member(mark(N,_,_,_,_,Bytes,Refs), Marks),
                  Count+Saving),
    Saving > Buffer,
    Marks = [mark(_, Start, XR, _, _, _, _)|_],
    contiguous(Marks),
    last(Marks, mark(_, _, _, End, Next, _, _)),
    PI = Name/Arity,
    functor(H, Name, Arity),
    predicate_property(M:H, number_of_clauses(Count)),
    \+ predicate_property(M:H, multifile),
    \+ predicate_property(M:H, discontiguous),
    \+ predicate_property(M:H, tabled),
    \+ predicate_property(M:H, incremental),
    \+ predicate_property(M:H, monotonic),
    ( predicate_property(M:H, dynamic) -> Kind = 'dynamic' ; Kind = static ).

% Do not skip an intervening rule, predicate or directive, even if the
% surrounding runs of the same predicate both end on page boundaries.
contiguous([_]).
contiguous([mark(_,_,_,End,Next,_,_),Mark|Rest]) :-
    Mark = mark(_,End,Next,_,_,_,_),
    contiguous([Mark|Rest]).
