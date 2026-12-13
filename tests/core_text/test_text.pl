/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2007-2026, University of Amsterdam
                              SWI-Prolog Solutions b.v.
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

:- module(test_text, [test_text/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).

/** <module> Test Prolog core text processing primitives

This module is a Unit test for  Prolog built-ins that process characters
or character codes.  Please define a test-set for each predicate.

@author Jan Wielemaker
*/

test_text :-
    run_tests([ char_code,
                atom_codes,
                atom_concat,
                term_to_atom,
                atom_to_term,
                number_codes,
                number_chars,
                number_string,
                name,
                sub_atom,
                atomic_list_concat,
                substring,
                surrogate,
                atom_length,
                atom_number,
                current_atom
              ]).

:- begin_tests(char_code).

test(ascii, C == 97) :-
    char_code(a, C).
test(ascii, A == a) :-
    char_code(A, 97).
test(wide, true) :-
    char_code(A, 1050),
    atom_codes(A, [1050]).
test(wide, true) :-
    atom_codes(A, [1050]),
    char_code(A, 1050).
test(error, error(instantiation_error)) :-
    char_code(_,_).
test(error, error(type_error(character, 42))) :-
    char_code(42,_).
test(error, error(type_error(integer, x))) :-
    char_code(_,x).
test(error, error(type_error(character_code, -1))) :-
    char_code(_,-1).
test(error, error(type_error(character_code, 0xfffffff))) :-
    char_code(_,0xfffffff).

:- end_tests(char_code).

:- begin_tests(atom_codes).

test(error, error(type_error(character_code, _))) :-
    atom_codes(_, [-1]).

test(error, error(type_error(character_code, _))) :-
    atom_codes(_, [0x110000]).

test(error, error(type_error(character_code, _))) :-
    atom_codes(_, [0x80000000]).

test(error, error(type_error(character_code, _))) :-
    atom_codes(_, [0xffffffff]).

:- end_tests(atom_codes).

:- begin_tests(surrogate).

% Lone UTF-16 surrogate code points (0xD800..0xDFFF) are not valid
% Unicode code points and must be rejected on every Prolog API surface
% that takes a character code as input.

test(char_code, error(type_error(character_code, 0xD800))) :-
    char_code(_, 0xD800).
test(char_code, error(type_error(character_code, 0xDC00))) :-
    char_code(_, 0xDC00).
test(char_code, error(type_error(character_code, 0xDFFF))) :-
    char_code(_, 0xDFFF).

test(atom_codes, error(type_error(character_code, _))) :-
    atom_codes(_, [0xD800]).
test(atom_codes, error(type_error(character_code, _))) :-
    atom_codes(_, [0xDC00]).
test(atom_codes, error(type_error(character_code, _))) :-
    atom_codes(_, [0xDFFF]).

test(string_codes, error(type_error(character_code, _))) :-
    string_codes(_, [0xD800]).
test(string_codes, error(type_error(character_code, _))) :-
    string_codes(_, [0xDFFF]).

test(put_code, error(type_error(character_code, 0xD800))) :-
    with_output_to(string(_), put_code(0xD800)).
test(put_code, error(type_error(character_code, 0xDFFF))) :-
    with_output_to(string(_), put_code(0xDFFF)).

test(format_c, error(format_argument_type(c, 0xD800))) :-
    with_output_to(string(_), format("~c", [0xD800])).

% Decoders must not produce surrogate code points either.  A UTF-8 byte
% sequence encoding a surrogate (e.g. ED A0 80 → U+D800) is malformed
% per RFC 3629 and should be replaced by U+FFFD.  Same for a lone
% UTF-16 trail surrogate without a preceding lead.

test(utf8_stream, C == 0xFFFD) :-
    read_one_code_from_bytes([0xED, 0xA0, 0x80], utf8, C).
test(utf8_stream, C == 0xFFFD) :-
    read_one_code_from_bytes([0xED, 0xBF, 0xBF], utf8, C).
test(utf8_stream_valid_low, C == 0xCFFF) :-             % boundary
    read_one_code_from_bytes([0xEC, 0xBF, 0xBF], utf8, C).
test(utf8_stream_valid_high, C == 0xE000) :-            % boundary
    read_one_code_from_bytes([0xEE, 0x80, 0x80], utf8, C).

test(utf8_string_bytes, S == "�") :-
    string_bytes(S, [0xED, 0xA0, 0x80], utf8).

test(utf16le_lone_trail, C == 0xFFFD) :-
    read_one_code_from_bytes([0x00, 0xDC], utf16le, C).
test(utf16be_lone_trail, C == 0xFFFD) :-
    read_one_code_from_bytes([0xDC, 0x00], utf16be, C).

read_one_code_from_bytes(Bytes, Enc, Code) :-
    setup_call_cleanup(
        tmp_file_stream(binary, F, Out),
        ( maplist(put_byte(Out), Bytes), close(Out) ),
        setup_call_cleanup(
            open(F, read, In, [encoding(Enc), type(text)]),
            get_code(In, Code),
            ( close(In), delete_file(F) ))).

:- end_tests(surrogate).

:- begin_tests(atom_concat).

test(shared, X == ab) :-                % deal with atom_concat(X,X,...)
    atom_concat(X, X, abab).
test(shared, X == '') :-
    atom_concat(X, X, '').
test(shared, fail) :-
    atom_concat(X, X, abac).
test(attvar, X-Y == ab-ok) :-
    freeze(X, Y = ok),
    atom_concat(a, b, X).

test(concat, true) :-
    atom_concat(gnu, gnat, gnugnat).
test(prefix, X == gnu) :-
    atom_concat(X, gnat, gnugnat).
test(suffix, X == gnat) :-
    atom_concat(gnu, X, gnugnat).
test(empty, X == '') :-
    atom_concat('', X, '').
test(enum, Pairs == [''-abc, a-bc, ab-c, abc-'']) :-
    findall(X-Y, atom_concat(X, Y, 'abc'), Pairs).
test(empty_prefix, X == '') :-
    atom_concat(X, a, a).
test(empty_both, X-Y == ''-'') :-
    atom_concat(X, Y, '').

:- end_tests(atom_concat).


:- begin_tests(term_to_atom).

test(write, A == 'foo(a)') :-
    term_to_atom(foo(a), A).
test(read, T == foo(a)) :-
    term_to_atom(T, 'foo(a)').
test(read, T == '\'a\\nb\\\\c\'') :-
    term_to_atom('a\nb\\c', T).


s(0, 0) :- !.
s(N, s(S)) :-
    NN is N - 1,
    s(NN, S).

termtest(N) :-
    s(N, S),
    term_to_atom(S, A),
    atom_length(A, L),
    L =:= 3*N+1,
    atom_to_term(A, S2, []),
    S == S2.

test(nested_10) :-
    termtest(10).
test(nested_1000) :-
    termtest(1000).

:- end_tests(term_to_atom).

:- begin_tests(atom_to_term).

test(read, T-V =@= foo(A)-['A' = A] ) :-
    atom_to_term('foo(A)', T, V).
test(error, error(instantiation_error)) :-
    atom_to_term(_, _, _).
test(eof, error(syntax_error(_))) :-
    atom_to_term('x /* comment', _, _).
test(read, T-V =@= A-['A' = A] ) :-
    atom_to_term('A', T, V).

:- end_tests(atom_to_term).


:- begin_tests(number_codes).

test(whitespace, X == 42) :-
    number_codes(X, "  42").        % ISO
test(whitespace, X == 42) :-
    number_codes(X, "\n 42").
test(whitespace, error(syntax_error(_))) :-
    number_codes(_, "42 ").         % ISO (dubious)
test(whitespace, error(syntax_error(_))) :-
    number_codes(_, "/**/42").      % ISO demands acceptance!?
test(unify, fail) :-
    number_codes(0, [C,C]).

:- end_tests(number_codes).

% See    http://www.complang.tuwien.ac.at/ulrich/iso-prolog/number_chars
% SWI-specific tests are names swi*. Some of   these  are because both a
% code-list and character list  are  accepted.   Some  are  because  SWI
% accepts 0-code/characters.

:- begin_tests(number_chars).

test(iso, true) :-
    number_chars(1, ['0','1']).
test(iso, N = 0'a) :-
    number_chars(N, [' ','0','''',a]) .
test(swi, error(syntax_error(_))) :-
    number_chars(_, [/,*,*,/,'1']).
test(iso, error(instantiation_error)) :-
    number_chars(_,[_]).
test(iso, error(instantiation_error)) :-
    number_chars(_,['0'|_]).
test(swi, error(type_error(_, []))) :-
    number_chars(1,[[]]).
test(iso, error(type_error(list, '1'))) :-
    number_chars(_,'1').
test(swi, N==1) :-
    number_chars(N,[0'1]).
test(iso, error(syntax_error(_))) :-
    number_chars(1,[a]).
test(iso, error(type_error(list, [a|a]))) :-
    number_chars(_,[a|a]).
test(swi, error(syntax_error(_))) :-
    number_chars(1,[0]).
test(iso, error(syntax_error(_))) :-
    number_chars(1,[]).
test(iso, error(syntax_error(_))) :-
    number_chars(_,[]).
test(iso, error(syntax_error(_))) :-
    number_chars(_,['3',' ']).
test(iso, error(syntax_error(_))) :-
    number_chars(_,[-,/,*,*,/,'1']).
test(float, true) :-
    forall(between(-500, 500, E),
           test_float(E)).

test_float(E) :-
    (   catch(X is 10.0**E, _, fail)
    ->  number_codes(X, Codes),
        number_codes(X2, Codes),
        (   X == X2
        ->  true
        ;   format(user_error, '~w \\== ~w~n', [X, X2]),
            fail
        )
    ;   true
    ).

% 8.16.7.3 proposal

test(iso2, C == '1') :-
    number_chars(1,[C]).
test(iso2, fail) :-
    number_chars(1,[_,_]).
test(iso2, fail) :-
    number_chars(1,[C,C]).
test(iso2, fail) :-
    number_chars(0,[C,C]).
test(iso2, [C-D == '1'-'0']) :-
    number_chars(10,[C,D]).
test(iso2, fail) :-
    number_chars(100,[_,_]).
test(iso2, error(instantiation_error)) :-
    number_chars(_,[_|1]).
test(iso2, error(instantiation_error)) :-
    number_chars(_, [1|_]).
test(iso2, error(type_error(list, [1|2]))) :-
    number_chars(_, [1|2]).
test(iso2, error(type_error(list, 1))) :-
    number_chars(1,1).
test(iso2, error(type_error(list, [a|1]))) :-
    number_chars(1, [a|1]).

:- end_tests(number_chars).

:- begin_tests(number_string).

test(atom, error(type_error(string, '123'))) :-
    number_string(_N, '123').
test(fail, fail) :-
    number_string(_N, "123aap").

:- end_tests(number_string).

:- begin_tests(name).

test(int, X == 42) :-
    name(X, `42`).
test(atom, X == ' 42') :-
    name(X, ` 42`).
test(atom, X == '42 ') :-
    name(X, `42 `).
test(atom, X == '42 \u8607') :-         % test wchar conversion
    name(X, `42 \u8607`).

test(atom, X == `hello`) :-
    name(hello, X).
test(int, V == 5) :-
    name(V, `5`).
test(float, V =:= 50000) :-
    name(V, `5.0e4`).
test(not_a_number, V == '5.0e4a') :-
    name(V, `5.0e4a`).
test(empty, V == '') :-
    name(V, ``).

:- end_tests(name).

:- begin_tests(sub_atom).

test(neg, C = '\235\') :-               % test signed char handling
    sub_atom('Azi\235\', _, 1, 0, C).
test(nondet, X == 3) :-                 % det when matching at last position
    sub_atom('cadabra', X, 4, _, 'abra').
test(icasechk, S == 4) :-
    sub_atom_icasechk('Jan Wielemaker', S, wiel).
test(icasechk_nonletter, fail) :-       % toLower(' ') is '@'
    sub_atom_icasechk('Jan Wielemaker', _, 'jan@').
test(icasechk_upper_needle, fail) :-    % uppercase only matches itself
    sub_atom_icasechk('Jan Wielemaker', _, 'WIEL').
test(icasechk_latin1, S == 2) :-
    sub_atom_icasechk('L\'ÉCOLE', S, 'école').
test(icasechk_wide, S == 2) :-
    sub_atom_icasechk('ΣΟΦΙΑ', S, 'φια').
test(icasechk_mixed, S == 2) :-         % wide haystack, 8-bit needle
    sub_atom_icasechk('L\'ÉCOLE €', S, 'école').
test(icasechk_non_bmp, S == 1) :-       % Deseret, UTF-16 on Windows
    sub_atom_icasechk('x\x10400\\x10401\', S, '\x10428\\x10429\').
test(icasechk_start_non_bmp) :-         % Start counts code points
    sub_atom_icasechk('\x10400\\x10401\X', 2, x).
test(icasechk_start_fail, fail) :-
    sub_atom_icasechk('ΣΟΦΙΑ', 1, 'φια').

test(after_too_long, fail) :-
    sub_atom(a, _, _, 3, _).
test(len_too_long, fail) :-
    sub_atom(a, _, 3, _, _).
test(before_too_long, fail) :-
    sub_atom(a, 3, _, _, _).
test(shared_vars, List == [t(0, 1, a), t(2, 0, '')]) :-
    findall(t(B,L,S), sub_atom(ab, B, L, L, S), List).

:- end_tests(sub_atom).


:- begin_tests(atomic_list_concat).

test(int64, X == 'x-9223372036854775808') :-
    N is -1<<63,
    atomic_list_concat([x, N], X).
test(error, error(instantiation_error)) :-
    atomic_list_concat([1,_], _).
test(error, error(domain_error(non_empty_atom, ''))) :-
    atomic_list_concat(_L, '', text).

:- end_tests(atomic_list_concat).

% Tests for the examples given in builtins.doc for sub_atom/5.

:- begin_tests(substring).

test(sub_atom) :-
    sub_atom(aaxyzbbb, 2, 3, After, SubAtom),
    assertion(After == 3),
    assertion(SubAtom == xyz).
test(sub_atom) :-
    sub_atom(aaxyzbbb, Before, Length, 3, xyz),
    assertion(Before == 2),
    assertion(Length == 3).

test(name_value) :-
    name_value("foo=bar", Name, Value),
    assertion(Name == foo),
    assertion(Value == bar).

test(string_insert, S == abcdeFOOfgh) :-
    atom_insert("abcdefgh", "FOO", 5, S).
test(string_insert, S == "abcdeFOOfgh") :-
    string_insert("abcdefgh", "FOO", 5, S).

test(prefix) :-
    has_prefix(abcde, abc).
test(prefix, Rest == de) :-
    remove_prefix(abcde, abc, Rest).

test(suffix) :-
    has_suffix("foo.pl", ".pl").
test(suffix, Rest == foo) :-
    remove_suffix("foo.pl", ".pl", Rest).
test(suffix, Rest == foo) :-
    remove_suffix2("foo.pl", '.pl', Rest).

name_value(String, Name, Value) :-
    sub_atom(String, Before, _, After, "="),
    !,
    sub_atom(String, 0, Before, _, Name),
    sub_atom(String, _, After, 0, Value).

atom_insert(Str, Val, At, NewStr) :-
    sub_string(Str, 0, At, A1, S1),
    sub_string(Str, At, A1, _, S2),
    atomic_list_concat([S1,Val,S2], NewStr).

string_insert(Str, Val, At, NewStr) :-
    sub_string(Str, 0, At, A1, S1),
    sub_string(Str, At, A1, _, S2),
    atomics_to_string([S1,Val,S2], NewStr).

has_prefix(Atom, Prefix) :-
    sub_atom(Atom, 0, _, _, Prefix).

has_suffix(Atom, Suffix) :-
    sub_atom(Atom, _, _, 0, Suffix).

remove_prefix(Atom, Prefix, SecondPart) :-
    sub_atom(Atom, 0, Len, After, Prefix),
    sub_atom(Atom, Len, After, 0, SecondPart).

remove_suffix(Atom, Suffix, FirstPart) :-
    sub_atom(Atom, Before, _, 0, Suffix),
    sub_atom(Atom, 0, Before, _, FirstPart).

remove_suffix2(Atom, Suffix, FirstPart) :-
    atom_concat(FirstPart, Suffix, Atom).

:- end_tests(substring).

:- begin_tests(atom_length).

test(len, X == 5) :-
    atom_length('hello', X).

:- end_tests(atom_length).

:- begin_tests(atom_number).

test(int, X == 42) :-
    atom_number('42', X).
test(float) :-
    atom_number('1.0', X),
    float(X).
test(float_to_atom, X == '1.0') :-
    atom_number(X, 1.0).
test(int_to_atom, X == '42') :-
    atom_number(X, 42).
test(bigint, A2 == A) :-
    A is 1<<42,
    number_codes(A, Codes),
    number_codes(A2, Codes).

:- end_tests(atom_number).

:- begin_tests(current_atom).

test(enum) :-
    findall(X, current_atom(X), Atoms),
    maplist(atom, Atoms),
    memberchk(atom, Atoms),
    memberchk(current_atom, Atoms),
    memberchk('', Atoms),
    memberchk(foobar, Atoms),
    length(Atoms, L),
    L > 100.                            % else something is wrong!
test(complete) :-
    '$atom_completions'(stat, List),
    length(List, Len),
    Len > 2.

:- end_tests(current_atom).
