/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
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

:- module(test_dicts,
          [ test_dicts/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(dicts)).

test_dicts :-
    run_tests([ mapdict,
                dicts_to_same_keys,
                dicts_join
              ]).

:- begin_tests(mapdict).

double(_, V0, V) :- V is V0*2.
sum(_, V1, V2, V) :- V is V1+V2.

test(tag_forward, D == point{x:2, y:4}) :-
    mapdict(double, point{x:1, y:2}, D).
test(tag_anonymous, D == #{x:2}) :-
    mapdict(double, #{x:1}, D).
test(tag_backward, D == point{x:1}) :-
    mapdict([_,V0,V]>>(V0 is V/2), D, point{x:2}).
test(tag_var) :-
    mapdict(double, T{x:1}, D),
    is_dict(D, Tag),
    var(Tag),
    Tag \== T.
test(tag_given_kept, Tag2 == other) :-
    D = Tag2{x:_},
    mapdict(double, point{x:1}, D),
    Tag2 = other.
test(tag3, D == point{x:4}) :-
    mapdict(sum, point{x:1}, #{x:3}, D).
test(tag3_first, D == a{x:3}) :-
    mapdict([_,V1,V2,V]>>(V1 is V-V2), D, a{x:1}, b{x:4}).
test(incompatible, error(domain_error(incompatible_dict, _))) :-
    mapdict(double, #{x:1}, #{y:_}).

:- end_tests(mapdict).

:- begin_tests(dicts_to_same_keys).

test(fill, L == [#{a:1, b:0}, #{a:0, b:2}]) :-
    dicts_to_same_keys([#{a:1}, #{b:2}], dict_fill(0), L).
test(steadfast) :-
    dicts_to_same_keys([#{a:1}, #{b:2}], dict_fill(0),
                       [#{a:1, b:0}, #{a:0, b:2}]).
test(merge, C == #{a:1, b:2}) :-
    dicts_to_same_keys([#{a:1}, #{b:2}], dict_fill(_), [C,C]).

:- end_tests(dicts_to_same_keys).

:- begin_tests(dicts_join).

test(join3, L == [r{x:1, y:2, z:3}, r{x:2, y:4}]) :-
    dicts_join(x, [r{x:1, y:2}, r{x:1, z:3}, r{x:2, y:4}], L).
test(join4, DL == [r{x:1, y:1, z:2}, r{x:2, y:4}, r{x:3, z:4}]) :-
    dicts_join(x, [r{x:1,y:1},r{x:2,y:4}],
                  [r{x:1,z:2},r{x:3,z:4}], DL).
test(one_to_many, DL == [#{msg:a, name:ann, uid:1},
                         #{msg:b, name:ann, uid:1}]) :-
    dicts_join(uid, [#{uid:1, name:ann}],
                    [#{uid:1, msg:a}, #{uid:1, msg:b}], DL).
test(many_to_many, Len == 4) :-
    dicts_join(k, [#{k:1, a:1}, #{k:1, a:2}],
                  [#{k:1, b:1}, #{k:1, b:2}], DL),
    length(DL, Len).
test(unmatched, DL == [#{k:1, a:x}, #{k:2, b:y}]) :-
    dicts_join(k, [#{k:1, a:x}], [#{k:2, b:y}], DL).
test(conflict, fail) :-
    dicts_join(k, [#{k:1, a:x}], [#{k:1, a:y}], _).

:- end_tests(dicts_join).
