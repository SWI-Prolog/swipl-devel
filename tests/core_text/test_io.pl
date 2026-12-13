/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2011-2015, University of Amsterdam
                              VU University Amsterdam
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

:- module(test_io, [test_io/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(readutil)).

/** <module> Test Prolog core I/O

This module is a Unit test for Prolog built-ins that process I/O.

@author	Jan Wielemaker
*/

test_io :-
	run_tests([ io,
		    stream_pair,
		    line_position,
		    tell
		  ]).

:- begin_tests(io, [sto(rational_trees)]).

test(eof_dom, [ condition(access_file('/dev/null', exist)),
		error(domain_error(eof_action, abc))
	      ]) :-
	open('/dev/null', read, _In, [eof_action(abc)]).
test(eof2, [ condition(access_file('/dev/null', exist)),
	     error(permission_error(input, past_end_of_stream, _))
	   ]) :-
	setup_call_cleanup(
	    open('/dev/null', read, In, [eof_action(error)]),
	    (	get_code(In, _C1),
		get_code(In, _C2)
	    ),
	    close(In)).
test(set_after_close,
     [ error(existence_error(stream, _))
     ]) :-
	open_null_stream(S),
	close(S),
	set_stream(S, timeout(0)).
test(double_close,
     [ error(existence_error(stream, _))
     ]) :-
	open_null_stream(S),
	close(S),
	close(S).
test(current_io_no_alias,
     [ error(domain_error(stream, alias))
     ]) :-
	current_input(alias).
test(current_io_closed,
     [ fail
     ]) :-
	open_null_stream(S),
	close(S),
	current_output(S).
test(input_is_not_output, fail) :-
	current_input(X),
	current_output(X).
test(reuse_alias, error(permission_error(open, source_sink, alias(a)))) :-
	setup_call_cleanup(
	    ( open_null_stream(S),
	      set_stream(S, alias(a))
	    ),
	    open(nonexisting, read, _In, [alias(a)]),
	    close(S)).
test(no_protocol_out, [ condition(\+ protocolling(_)),
			error(existence_error(stream, protocol))
		      ]) :-
	write(protocol, x).
test(no_protocol_in, [ condition(\+ protocolling(_)),
		       error(existence_error(stream, protocol))
		     ]) :-
	read_term(protocol, _, []).
test(newline_dom, error(domain_error(newline, foo))) :-
	open_null_stream(S),
	call_cleanup(set_stream(S, newline(foo)), close(S)).
test(newline_detect_output, error(domain_error(newline, detect))) :-
	open_null_stream(S),
	call_cleanup(set_stream(S, newline(detect)), close(S)).

:- end_tests(io).

:- begin_tests(stream_pair, [sto(rational_trees)]).

test(single, In == user_input) :-
	stream_pair(user_input, In, Out),
	assertion(var(Out)).
test(single, Out == user_output) :-
	stream_pair(user_output, In, Out),
	assertion(var(In)).
test(close, true) :-
	open_null_stream(S),
	stream_pair(Pair, user_input, S),
	close(Pair),
	assertion(catch(write(Pair, hello),
			error(existence_error(_,_),_),
			true)),
	stream_pair(Pair, _In, Out),
	assertion(var(Out)).
test(unique, P1 == P2) :-
	open_null_stream(S),
	stream_pair(P1, user_input, S),
	stream_pair(P2, user_input, S),
	close(S).
test(parts, [In-Out == user_input-S]) :-
	open_null_stream(S),
	stream_pair(P, user_input, S),
	stream_pair(P, In, Out),
	close(S).
test(distinct, true(P1 \== P2)) :-
	open_null_stream(S1),
	open_null_stream(S2),
	stream_pair(P1, user_input, S1),
	stream_pair(P2, user_input, S2),
	close(S1),
	close(S2).
test(no_pair, error(type_error(stream, _))) :-
	open_null_stream(S),
	stream_pair(P, user_input, S),
	call_cleanup(set_stream(P, line_position(0)), close(S)).
test(recreate, Out == S) :-		% the record of a released pair is gone
	open_null_stream(S),
	forall(between(1, 1000, _), stream_pair(_, user_input, S)),
	garbage_collect_atoms,
	stream_pair(P, user_input, S),
	stream_pair(P, _, Out),
	close(S).
test(recreate_other, Outs == [S1,S2,S1]) :- % reuses the freed records
	open_null_stream(S1),
	open_null_stream(S2),
	forall(between(1, 100, _), stream_pair(_, user_input, S1)),
	garbage_collect_atoms,
	forall(between(1, 100, _), stream_pair(_, user_input, S2)),
	garbage_collect_atoms,
	findall(Out, ( member(S, [S1,S2,S1]),
		       stream_pair(P, user_input, S),
		       stream_pair(P, _, Out)
		     ), Outs),
	close(S1),
	close(S2).

:- end_tests(stream_pair).

:- begin_tests(line_position).

%!	lpos(:Goal, -Pos) is det.
%
%	Column reached after running Goal on a fresh output stream.

:- meta_predicate lpos(0, -).

lpos(Goal, Pos) :-
	with_output_to(string(_),
		       (   Goal,
			   line_position(current_output, Pos)
		       )).

test(plain, Pos == 3) :-
	lpos(write(abc), Pos).
test(tab, Pos == 8) :-
	lpos(write('a\t'), Pos).
test(tab_on_stop, Pos == 16) :-
	lpos(write('12345678\t'), Pos).
test(backspace, Pos == 1) :-
	lpos(write('ab\b'), Pos).
test(newline, Pos == 0) :-
	lpos(write('abc\n'), Pos).
test(control, Pos == 0) :-			% BEL takes no columns
	lpos(write('\a'), Pos).
test(wide, Pos == 2) :-				% CJK ideograph
	lpos(write('\u4E2D'), Pos).
test(combining, Pos == 1) :-			% e + combining acute
	lpos(write('e\u0301'), Pos).

					% ANSI escape sequences take no columns
test(sgr, Pos == 2) :-
	lpos(write('\e[1mab\e[0m'), Pos).
test(sgr_split, Pos == 2) :-			% sequence split over writes
	lpos(( write('\e['), write('1m'), write(ab), write('\e[0m') ), Pos).
test(osc, Pos == 2) :-				% hyperlink; ESC \ terminated
	lpos(write('\e]8;;http://x\e\\ab\e]8;;\e\\'), Pos).
test(osc_bell, Pos == 2) :-			% BEL terminated
	lpos(write('\e]0;title\aab'), Pos).
test(two_char, Pos == 2) :-
	lpos(write('\e(Bab'), Pos).
test(abort_on_newline, Pos == 3) :-		% unterminated CSI
	lpos(write('\e[12\nabc'), Pos).
test(abort_on_length, [true(Pos > 0)]) :-	% never swallow the stream
	length(Codes, 1000),
	maplist(=(0'x), Codes),
	lpos(( write('\e['), format('~s', [Codes]) ), Pos).

:- end_tests(line_position).

:- begin_tests(tell).

test(switch, TX-TY == [a,c]-[b]) :-
	tmp_file(test_x, X),
	tmp_file(test_y, Y),
	tell(X),
	format('~q.~n', [a]),
	tell(Y),
	format('~q.~n', [b]),
	tell(X),
	format('~q.~n', [c]),
	told,
	tell(Y),
	told,
	read_file_to_terms(X, TX, []),
	read_file_to_terms(Y, TY, []),
	delete_file(X),
	delete_file(Y),
	\+ stream_property(_, file_name(X)),
	\+ stream_property(_, file_name(Y)).
test(restore, TY == [b]) :-
	tmp_file(test_y, Y),
	current_output(OrgOut),
	open_null_stream(Out),
	set_output(Out),
	write(Out, x),
	telling(Old), tell(Y),
	format('~q.~n', [b]),
	told, tell(Old),
	write(Out, y),
	flush_output(Out),
	character_count(Out, 2),
	close(Out),
	set_output(OrgOut),
	read_file_to_terms(Y, TY, []),
	delete_file(Y).

:- end_tests(tell).
