/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           https://www.swi-prolog.org
    Copyright (c)  2011-2025, University of Amsterdam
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

:- module(test_write, [test_write/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(apply)).
:- use_module(library(ansi_term)).
:- encoding(utf8).

/** <module> Test write_term/2 and friends.

*/

test_write :-
	run_tests([ portray,
		    write_op,
		    write_canonical,
		    write_quoted,
		    write_variable_names,
		    write_float,
		    write_misc,
		    max_text,
		    max_depth,
		    soft_ellipsis,
		    write_size,
		    write_deep
		  ]).

:- meta_predicate
	write_encoding(0, +, -).

:- begin_tests(portray).

user:portray(ptray_test) :-
	throw(nono).

test(exception, throws(nono)) :-
	print(ptray_test).
test(blob, Text == text) :-
	open_null_stream(S),
	with_output_to(atom(Text),
		       write_term(S, [ blobs(portray),
				       portray_goal(portray_stream)
				     ])),
	close(S).

portray_stream(S, _) :-
	stream_property(S, type(T)),
	format('~w', [T]).

:- end_tests(portray).

:- begin_tests(write_op).

:- op(200, yf, {}).

test(nodict, X == 'f {x}') :-
	context_module(M),
	with_output_to(atom(X),
		       write_term(f {x}, [module(M)])).

:- end_tests(write_op).

:- begin_tests(write_canonical).

test(numbervars, X = 'x(_,_)') :-
	with_output_to(atom(X),
		       write_canonical(x(_,_))).
test(numbervars, X = 'x(A,A)') :-
	with_output_to(atom(X),
		       write_canonical(x(B,B))).
test(numbervars, X = 'x(\'$VAR\'(1),_)') :-
	with_output_to(atom(X),
		       write_canonical(x('$VAR'(1),_))).
test(dot_in_atom, X == '\'a.b\'') :-
	with_output_to(atom(X),
		       write_canonical('a.b')).
test(dot_in_atom, L == [39,1080,46,1081,39]) :-
	atom_codes(A, [1080,46,1081]),
	with_output_to(atom(X),
		       write_canonical(A)),
	atom_codes(X,L).
test(varname, L == [39,1040,1080,39]) :-
	atom_codes(A, [1040,1080]),
	with_output_to(atom(X),
		       writeq(A)),
	atom_codes(X,L).
test(braceterm, S=="{}(a)") :-
	with_output_to(string(S),
		       write_canonical({a})).
test(braceterm, S=="{}(','(a,b))") :-
	with_output_to(string(S),
		       write_canonical({a,b})).
test(quote, S=="'\u03B1'") :-		% quote_non_ascii
	with_output_to(string(S),
		       write_canonical('\u03B1')).
test(quote, S=="'\\x3B1\\'") :-
	write_encoding(write_canonical('\u03B1'),
		       ascii, S).

:- end_tests(write_canonical).

:- begin_tests(write_quoted).

test(comment, S == "'/*'") :-
	with_output_to(string(S), writeq('/*')).
test(comment, S == "'/*+'") :-
	with_output_to(string(S), writeq('/*+')).
test(comment, S == "+/*") :-		% Quote /* only when at start
	with_output_to(string(S), writeq('+/*')).
test(comment, S == "'%'") :-
	with_output_to(string(S), writeq('%')).
test(escape, S == "\u03B1") :-		  % Greek Aplha character
	with_output_to(string(S), write_term('\u03B1', [quoted(true)])).
test(escape, S == "'\u03B1'") :-
	with_output_to(string(S),
		       write_term('\u03B1',
				  [ quoted(true),
				    quote_non_ascii(true)
				  ])).
test(escape, S == "'\\u03B1'") :-
	assertion(current_prolog_flag(character_escapes_unicode, true)),
	write_encoding(write_term('\u03B1', [quoted(true)]), ascii, S).
test(escape, S == "'\\x3B1\\'") :-
	write_encoding(write_term('\u03B1',
				  [ quoted(true),
				    character_escapes_unicode(false)
				  ]),
		       ascii, S).
test(space, S == "= (is)") :-
	with_output_to(string(S),
		       (   write('= '),
			   write_term(is,
				      [ quoted(true),
					priority(699),
					partial(true)
				      ])
		       )).
test(backslash, S == "'te\\\\st'") :-
    with_output_to(string(S),
		   write_term('te\\st',
			      [ character_escapes(true),
				quoted(true)
			      ])).
test(backslash, S == "'te\\st'") :-
    with_output_to(string(S),
		   write_term('te\\st',
			      [ character_escapes(false),
				quoted(true)
			      ])).
test(quote_non_ascii, S == "f('aé','éa','é',ab)") :-	% Issue #1542
    with_output_to(string(S),
		   write_term(f(aé,éa,é,ab),
			      [ quoted(true),
				quote_non_ascii(true)
			      ])).
test(nul, S == "f('a\\0\\b',\"\\0\\1\")") :-
    atom_codes(A, [0'a, 0, 0'b]),
    string_codes(Str, [0, 0'1]),
    with_output_to(string(S), writeq(f(A, Str))).
test(nul, T == f(A, Str)) :-
    atom_codes(A, [0'a, 0, 0'b]),
    string_codes(Str, [0, 0'1]),
    with_output_to(string(S), writeq(f(A, Str))),
    term_string(T, S).
test(invisible, S == "c('\\u200E')") :-	% swipl#37: format character (Cf)
    with_output_to(string(S),
		   write_term(c('‎'),
			      [ character_escapes(true),
				quoted(true),
				character_escapes_unicode(true)
			      ])).
test(invisible, S == "'a\\u00A0b\\u2028c\\u00ADd'") :- % Zs, Zl, soft hyphen
    with_output_to(string(S),
		   write_term('a b c­d',
			      [ quoted(true),
				character_escapes_unicode(true)
			      ])).
test(visible, S == "'a‍b́'") :- % ZWJ and combining marks: no escape
    with_output_to(string(S),
		   write_term('a‍b́', [quoted(true)])).

:- end_tests(write_quoted).

:- begin_tests(write_variable_names).

test(variable_names, X = 'a(B)') :-
	with_output_to(
	    atom(X),
	    write_term(a(A), [variable_names(['B'=A])])).
test(variable_names, error(type_error(atom, 1))) :-
	with_output_to(
	    atom(_),
	    write_term(a(A), [variable_names([1=A])])).
test(variable_names, error(domain_error(variable_name, '1'))) :-
	with_output_to(
	    atom(_),
	    write_term(a(A), [variable_names(['1'=A])])).
test(variable_names, X = 'a(\'$VAR\'(1),B)') :-
	with_output_to(
	    atom(X),
	    write_term(a('$VAR'(1), A),
		       [variable_names(['B'=A]), quoted(true)])).
test(variable_names, X = 'a(A,B)') :-
	with_output_to(
	    atom(X),
	    write_term(a('$VAR'(0), A),
		       [variable_names(['B'=A]), numbervars(true)])).
test(variable_names, X = 'a($VAR(0),B)') :-
	with_output_to(
	    atom(X),
	    write_term(a('$VAR'(0), A),
		       [variable_names(['B'=A])])),
        A = 2.
test(variable_names, X = 'a(A,B)') :-
	with_output_to(
	    atom(X),
	    write_term(a('$VAR'(0), A),
		       [variable_names(['B'=A]), numbervars(true)])),
        A = 2.
test(variable_names) :-
	write_term('', [numbervars(true), variable_names(['XN'=V])]),
	V = 2.
test(variable_names, X == 'a(X\U0001D431)') :-	% surrogate pair on Windows
	with_output_to(
	    atom(X),
	    write_term(a(A), [variable_names(['X\U0001D431'=A]), quoted(true)])).
test(variable_names, X == 'X\U0001D431') :-
	with_output_to(atom(X), print('$VAR'('X\U0001D431'))).


:- end_tests(write_variable_names).

:- begin_tests(write_float).

% The NaN representation can vary even in the same architecture,
% but the double extracted from it by setting the exponent bits
% to 0x3ff is always a number in the range (-2,2).
% See https://github.com/SWI-Prolog/swipl-devel/issues/373
% for a more detailed explanation.
test(nan) :-
	A is nan,
	with_output_to(atom(X), write(A)),
	atom_concat(F, 'NaN', X),
	atom_number(F, Float),
	abs(Float) >= 1,
	abs(Float) < 2.
test(float_format_non_bmp, X == 'x mod \U0001D4311.5') :-
	with_output_to(
	    atom(X),
	    write_term(x mod 1.5, [float_format('\U0001D431~w')])).

:- end_tests(write_float).

:- begin_tests(write_misc).

:- op(200, fx, fx200).

test(q_1, T == T2) :-
    T = -(0),
    term_to_atom(T, X),
    term_to_atom(T2, X).
test(q_2, T == T2) :-
    T = +(0),
    term_to_atom(T, X),
    term_to_atom(T2, X).
test(q_3, X == '+a') :-
    term_to_atom(+(a), X).
test(q_4, X == '\'/*\'') :-
    term_to_atom('/*', X).
test(q_5, X == '\'/**\'') :-
    term_to_atom('/**', X).
test(q_6, X == '*/*') :-
    term_to_atom('*/*', X).
test(q_7, X == 'p((0|a))') :-
    term_to_atom(p((0|a)), X).
test(q_8, X == 'p((a|b))') :-
    term_to_atom(p((a|b)), X).
test(q_9, X == '\'.\'') :-
    term_to_atom(., X).
test(op_1, X == '- (a,b)') :-
    term_to_atom(-((a,b)), X).
test(op_2, X == "fx200 (a,b)") :-
    context_module(M),
    term_string(fx200((a,b)), X, [module(M)]).
test(op_3, X == 'dynamic a,b') :-
    term_to_atom(dynamic((a,b)), X).
test(op_4, X == 'dynamic é') :-		% Issue #1542
    term_to_atom(dynamic(é), X).
test(c_1, T2 =@= T) :-
    T = [a,b,c|T],
    term_to_atom(T, X),
    term_to_atom(@(T2,S2), X),
    maplist(call, S2).
test(s_1, X = '[(a,b)]') :-
    term_to_atom([(a,b)], X).
test(bracket_1, S == "'[]'(a)") :-		% Issue #1543
    compound_name_arguments(T, '[]', [a]),
    with_output_to(string(S), writeq(T)).
test(bracket_2, S == "'()'(a)") :-
    compound_name_arguments(T, '()', [a]),
    with_output_to(string(S), writeq(T)).
test(bracket_3, S == "⟨a⟩") :-
    compound_name_arguments(T, '⟨⟩', [a]),
    with_output_to(string(S), writeq(T)).
test(attvar_cycle, S == Expected) :-
    put_attr(X, a, f(X)),
    format(string(Expected), "~w{a:f(~w)}", [X,X]),
    with_output_to(string(S), write_term(X, [attributes(write)])).
test(attvar_cycle2, S == Expected) :-
    put_attr(X, a, f(Y)),
    put_attr(Y, b, g(X)),
    format(string(Expected), "h(~w{a:f(~w{b:g(~w)})},~w{b:g(~w{a:f(~w)})})",
	   [X,Y,X,Y,X,Y]),
    with_output_to(string(S), write_term(h(X,Y), [attributes(write)])).

:- end_tests(write_misc).

:- begin_tests(max_text).

test(string, Out == "\"hello\"") :-
	max_text(5, "hello", Out, [quoted(true)]).
test(string, Out == "\"hel…rld\"") :-
	max_text(6, "hello world", Out, [quoted(true), truncated(Bool)]),
	assertion(Bool == true).
test(string, Out == "\"…\"") :-
	max_text(0, "hello world", Out, [quoted(true)]).
test(string, Out == "\"h…\"") :-
	max_text(1, "hello world", Out, [quoted(true)]).
test(string, Out == "\"h…d\"") :-
	max_text(2, "hello world", Out, [quoted(true)]).
test(string, Out == "\"hel…ιος\"") :-
	max_text(6, "hello υφήλιος", Out, [quoted(true)]).
test(atom, Out == "'hel…ιος'") :-
	max_text(6, 'hello υφήλιος', Out, [quoted(true)]).
test(atom, Out == "hello_υφήλιος") :-
	max_text(20, hello_υφήλιος, Out, [quoted(true)]).
test(atom, Out == "'hel…ιος'") :-
	max_text(6, hello_υφήλιος, Out, [quoted(true)]).
test(atom, Out == "'\\nhe…ιος'") :-
	max_text(6, '\nhello_υφήλιος', Out, [quoted(true)]).
test(atom, Out == "hel…ιος") :-
	max_text(6, hello_υφήλιος, Out, [quoted(false)]).

max_text(Max, Term, String, Options) :-
	with_output_to(string(String),
		       write_term(Term, [max_text(Max)|Options])).

:- end_tests(max_text).

:- begin_tests(max_depth).

%	No ellipsis for terms that are written as a few characters
test(short, S == "f(g(a,\"text\",42,-1.5,[],{},A))") :-
	depth(2, f(g(a,"text",42,-1.5,[],{},'$VAR'(0))), S).
test(var_name, S == "f(X)") :-
	with_output_to(string(S),
		       write_term(f(Y), [variable_names(['X'=Y]),max_depth(1)])).
test(var, true) :-
	depth(1, f(_), S),
	assertion(sub_string(S, 0, _, _, "f(_")).
test(attvar, true) :-
	put_attr(X, test_write, value),
	with_output_to(string(S1),
		       write_term(f(X), [max_depth(1), attributes(ignore)])),
	with_output_to(string(S2),
		       write_term(f(X), [max_depth(1), attributes(write)])),
	assertion(sub_string(S1, 0, _, _, "f(_")),
	assertion(S2 == "f(…)").
test(not_a_var, S == "f(…)") :-
	depth(1, f('$VAR'(x)), S).
test(no_numbervars, S == "f(…)") :-
	with_output_to(string(S), write_term(f('$VAR'(1)), [max_depth(1)])).
test(long, S == "f(…,…,…)") :-
	I is 10**30,
	depth(1, f(abcdefghijklmnopqrstuvw, "abcdefghijklmnopqrstuvw", I), S).
test(compound, S == "f(…,…)") :-
	depth(1, f(g(x), [a]), S).
test(list, S == "[1,2|…]") :-
	depth(3, [1,2,3,4], S).
test(list_elements, S == "f([a|…])") :-
	depth(3, f([a,b,c]), S).
test(last_element, S == "[1,2,3]") :-
	depth(3, [1,2,3], S).
test(last_element, S == "[1,2|…]") :-
	depth(3, [1,2,f(x)], S).
test(last_element, S == "[1,2|…]") :-
	depth(3, [1,2,3|x], S).
test(partial_list, S == "[1,2|x]") :-
	depth(3, [1,2|x], S).
test(truncated, B == false) :-
	with_output_to(string(_), write_term(f(x), [max_depth(1), truncated(B)])).

depth(Max, Term, String) :-
	with_output_to(string(String),
		       write_term(Term, [ quoted(true), numbervars(true),
					  max_depth(Max)
					])).

:- end_tests(max_depth).

:- begin_tests(soft_ellipsis).

%	Soft ellipses must be such that (1) what the user sees is the same
%	as writing with the soft limit as normal limit and (2) expanding
%	all ellipses is the same as writing with the normal limit.

test(list, S == "[1,2,3\e]8230;,4,5,6,7\u000E,8,9,10\u001F|…\u000F\e\\|…\e]8230;\e\\]") :-
	numlist(1, 10, L),
	soft(L, [soft_max_depth(4),max_depth(20)], S).
test(term, S == "f(g(\e]8230;h(a)\e\\…\e]8230;\e\\))") :-
	soft(f(g(h(a))), [soft_max_depth(2)], S).
test(text, S == "'ab\e]8230;cdef\e\\…\e]8230;\e\\gh'") :-
	soft(abcdefgh, [soft_max_text(4)], S).
test(space, S == "- \e]8230;s(a)\e\\…\e]8230;\e\\") :-
	soft(- s(a), [soft_max_depth(1)], S0),
	normalize_label_space(S0, S).
test(visible, [forall(sample(T, Opts)), Soft == Hard]) :-
	soft(T, [ soft_max_depth(4), max_depth(9),
		  soft_max_text(6), max_text(13)
		| Opts
		], S),
	expand(visible, S, Soft),
	hard(T, [max_depth(4), max_text(6)|Opts], Hard).
%	Writing canonical lists counts a level extra for each soft ellipsis
test(expanded, [forall((sample(T, Opts), \+ canonical_list(Opts))),
		Soft == Hard]) :-
	soft(T, [ soft_max_depth(4), max_depth(9),
		  soft_max_text(6), max_text(13)
		| Opts
		], S),
	expand(hidden, S, Soft),
	hard(T, [max_depth(9), max_text(13)|Opts], Hard).
test(no_hard_limit, [forall(sample(T, Opts)), Soft == Hard]) :-
	soft(T, [soft_max_depth(2)|Opts], S),
	expand(hidden, S, Soft),
	hard(T, Opts, Hard).
%	An atom with an ellipsis is always quoted, so compare the terms
test(no_hard_text_limit, [forall(sample(T, [])), Copy =@= T]) :-
	soft(T, [soft_max_depth(2), soft_max_text(3)], S),
	expand(hidden, S, Soft),
	term_string(Copy, Soft).
test(not_a_terminal, S == "[1,2|…]") :-
	hard([1,2,3,4], [soft_max_depth(3), max_depth(10)], S).
test(no_flag, S == "[1,2|…]") :-
	tty([1,2,3,4], [soft_max_depth(3), max_depth(10)], S).
test(not_quoted, S == "[1,2|…]") :-
	setup_call_cleanup(
	    ellipsis_term(Old, true),
	    with_output_to(string(S),
			   ( current_output(Out),
			     set_stream(Out, tty(true)),
			     write_term([1,2,3,4], [soft_max_depth(3)])
			   )),
	    ellipsis_term(_, Old)).
test(soft_above_hard, S == "[1,2|…]") :-
	soft([1,2,3,4], [soft_max_depth(10), max_depth(3)], S).
test(truncated, B == true) :-
	soft([1,2,3,4], [soft_max_depth(3), truncated(B)], _).
test(not_truncated, B == false) :-
	soft([1,2,3,4], [soft_max_depth(9), truncated(B)], _).
test(size, true) :-			% exponential
	length(L, 100),
	X = f(X,X),
	maplist(=(X), L),
	soft(L, [soft_max_depth(5), max_depth(1000)], S),
	string_length(S, Len),
	assertion(between(10 000, 1 000 000, Len)),
	expand(hidden, S, _).
test(long_text, true) :-
	numlist(1, 100 000, L),
	maplist([_,0'a]>>true, L, Codes),
	string_codes(Text, Codes),
	soft(Text, [soft_max_text(10)], S),
	string_length(S, Len),
	assertion(Len < 60 000),
	expand(hidden, S, S1),
	assertion(sub_string(S1, _, _, _, "a…a")).
test(exception, [ true(Tty+S == true+"a(\e]8230;\e\\…\e]8230;\e\\") ]) :-
	setup_call_cleanup(
	    ellipsis_term(Old, true),
	    with_output_to(string(S),
			   ( current_output(Out),
			     set_stream(Out, tty(true)),
			     catch(write_term(a(b(1)),
					      [ quoted(true),
						soft_max_depth(1),
						portray_goal([X,_]>>
						   ( X = b(_), throw(oops)))
					      ]),
				   oops, true),
			     (	 stream_property(Out, tty(true))
			     ->	 Tty = true
			     ;	 Tty = false
			     )
			   )),
	    ellipsis_term(_, Old)),
	!.
test(portray_sees_no_tty, S == "a(\e]8230;false\e\\…\e]8230;\e\\)") :-
	soft(a(b(1)), [soft_max_depth(1), portray_goal(portray_tty)], S).

test(set_depth, O == [soft_max_depth(5),max_depth(100),quoted(true)]) :-
	'$set_write_depth'(5, [quoted(true),soft_max_depth(10),max_depth(100)], O).
test(set_depth, O == [soft_max_depth(500),max_depth(500)]) :-
	'$set_write_depth'(500, [soft_max_depth(10),max_depth(100)], O).
test(set_depth, O == [soft_max_depth(500),max_depth(0)]) :-
	'$set_write_depth'(500, [soft_max_depth(10),max_depth(0)], O).
test(set_depth, O == [max_depth(50),quoted(true)]) :-
	'$set_write_depth'(50, [quoted(true),max_depth(10)], O).

test(ellipsis_in_link, S == "\e]8;;http://x.org\e\\\c
			     f(\e]8230;s(a)\e\\…\e]8230;\e\\)\e]8;;\e\\") :-
	setup_call_cleanup(
	    ( ellipsis_term(Old, true),
	      push_hyperlink(OldLink, true)
	    ),
	    with_output_to(string(S),
			   ( current_output(Out),
			     set_stream(Out, tty(true)),
			     ansi_hyperlink(Out, 'http://x.org', '~W',
					    [ f(s(a)),
					      [quoted(true),soft_max_depth(1)]
					    ])
			   )),
	    ( ellipsis_term(_, Old),
	      push_hyperlink(_, OldLink)
	    )).
test(debugger_depth, [cleanup(( ellipsis_term(_, Old),
				'$update_debugger_write_options')),
		      Depths == [5,10]]) :-
	ellipsis_term(Old, false),
	findall(D, ( member(Bool, [true,false]),
		     ellipsis_term(_, Bool),
		     '$update_debugger_write_options',
		     current_prolog_flag(debugger_write_options, Options),
		     memberchk(soft_max_depth(D), Options)
		   ), Depths).

push_hyperlink(Old, New) :-
	current_prolog_flag(hyperlink_term, Old),
	set_prolog_flag(hyperlink_term, New).

portray_tty(b(_), _) :-
	(   stream_property(current_output, tty(true))
	->  write(true)
	;   write(false)
	).

canonical_list(Options) :-
	(   memberchk(dotlists(true), Options)
	;   memberchk(no_lists(true), Options)
	),
	!.

sample(T, []) :- numlist(1, 40, T).
sample(T, []) :- numlist(1, 7, L), append(L, tail, T).
sample(T, [dotlists(true)]) :- numlist(1, 40, T).
sample(T, [no_lists(true)]) :- numlist(1, 7, T).
sample(f(g(h(i(j(k(l(m(n(o(p)))))))))), []).
sample([[a,[b,[c,[d,[e,[f,[g]]]]]]],[1,2,3,4,5,6,7],x], []).
sample(- - - - - - - - - 1, []).
sample(1-(2-(3-(4-(5-(6-(7-8)))))), []).
sample((a:-b,\+c,\+ (d,e),(f->g;h)), [spacing(next_argument)]).
sample({a,b,{c,{d,{e,{f}}}}}, []).
sample(#{a:1, b: #{c: #{d: #{e: #{f:g}}}}}, []).
sample(f(abcdefghijklmnopqrstuvw, "hello υφήλιος hello", 'a\n\t''bcdefgh'), []).
sample(['hello world'-"it's \"quoted\" text"], []).

normalize_label_space(S0, S) :-		% space is part of the label
	string_concat("-\e]8230;s(a)\e\\ …\e]8230;\e\\", "", S0),
	!,
	S = "- \e]8230;s(a)\e\\…\e]8230;\e\\".
normalize_label_space(S, S).

soft(Term, Options, String) :-
	setup_call_cleanup(
	    ellipsis_term(Old, true),
	    tty(Term, Options, String),
	    ellipsis_term(_, Old)).

ellipsis_term(Old, New) :-
	(   current_prolog_flag(ellipsis_term, Old0)
	->  Old = Old0
	;   Old = false
	),
	create_prolog_flag(ellipsis_term, New, [type(boolean)]).

tty(Term, Options, String) :-
	with_output_to(string(String),
		       ( current_output(Out),
			 set_stream(Out, tty(true)),
			 write_term(Term, [quoted(true)|Options])
		       )).

hard(Term, Options, String) :-
	with_output_to(string(String),
		       write_term(Term, [quoted(true)|Options])).

%!	expand(+What, +String, -Expanded) is det.
%
%	Replace all ellipses by what the user sees (`visible`) or the text
%	that is hidden (`hidden`).  Must consume all input.

expand(What, String, Expanded) :-
	string_codes(String, Codes),
	phrase(text(What, Out, []), Codes),
	!,
	string_codes(Expanded, Out).

text(What, L, T) -->
	{ choose(What, H, HT, V, VT, L, T1) },
	"\e]8230;", \+ "\e\\", !, text(What, H, HT), "\e\\", text(What, V, VT),
	"\e]8230;\e\\",
	text(What, T1, T).
text(What, L, T) -->
	{ choose(What, H, HT, V, VT, L, T1) },
	[0x0e], !, text(What, H, HT), [0x1f], text(What, V, VT), [0x0f],
	text(What, T1, T).
text(What, [C|L], T) -->
	[C], { C >= 0' }, !, text(What, L, T).
text(_, T, T) --> [].

%	choose(+What, -Hidden, -HTail, -Visible, -VTail, ?List, ?Tail)
%
%	Use difference lists: `size` has 100 nested ellipses, so copying
%	the hidden text at each level needs nearly 1Gb.

choose(hidden, L, T, _, [], L, T).
choose(visible, _, [], L, T, L, T).

:- end_tests(soft_ellipsis).

:- begin_tests(write_size).

% Basic width / height — a single-line term is 1 line tall.
test(atom, W-H == 5-1) :-
	write_size(hello, W, H, []).
test(compound, W-H == 8-1) :-
	write_size(foo(bar), W, H, []).
test(empty_atom, W-H == 2-1) :-				% quoted ''
	write_size('', W, H, [quoted(true)]).
test(empty_atom_unquoted, W-H == 0-0) :-		% writes nothing
	write_size('', W, H, [quoted(false)]).
test(trailing_newline, W-H == 1-2) :-			% caret landed on line 2
	write_size('a\n', W, H, [quoted(false)]).

% Width / Height reflect embedded newlines in unquoted atoms.
test(newline, W-H == 1-2) :-				% two lines: "a", "b"
	write_size('a\nb', W, H, [quoted(false)]).
test(newlines, W-H == 2-3) :-				% "a", "bb", "c"
	write_size('a\nbb\nc', W, H, [quoted(false)]).

% max_width: inclusive — exact fit succeeds, strict overflow fails.
test(max_width_exact) :-
	write_size(hello, 5, 1, [max_width(5)]).
test(max_width_overflow, fail) :-
	write_size(hello, _, _, [max_width(4)]).
test(max_width_loose, W-H == 5-1) :-
	write_size(hello, W, H, [max_width(100)]).

% max_height: inclusive count of lines.
test(max_height_single) :-
	write_size(hello, 5, 1, [max_height(1)]).
test(max_height_exact) :-
	write_size('a\nb', 1, 2, [quoted(false), max_height(2)]).
test(max_height_overflow, fail) :-
	write_size('a\nb', _, _, [quoted(false), max_height(1)]).

% Unicode combining marks count as 0 columns.
test(combining, W-H == 1-1) :-				% à NFD: a + U+0300
	atom_codes(A, [0'a, 0x0300]),
	write_size(A, W, H, [quoted(false)]).
test(combining_stack, W-H == 1-1) :-			% u + 2 combiners
	atom_codes(A, [0'u, 0x0308, 0x0306]),
	write_size(A, W, H, [quoted(false)]).

% Wide / double-width characters count as 2 columns.
test(cjk, W-H == 2-1) :-
	write_size('中', W, H, [quoted(false)]).
test(cjk_pair, W-H == 4-1) :-
	write_size('中国', W, H, [quoted(false)]).
test(emoji_vs16, W-H == 2-1) :-				% 🤩 + VS-16
	atom_codes(A, [0x1F929, 0xFE0F]),
	write_size(A, W, H, [quoted(false)]).

% Mixed: ASCII + wide.
test(mixed, W-H == 7-1) :-				% 'hello中'
	write_size('hello中', W, H, [quoted(false)]).

% Long input — the stream buffer holds 100 wchar_t entries, so
% writing a 300-char atom exercises three Swrite_lss chunks.  Also
% pin down that max_width aborts mid-write instead of walking the
% whole atom.
test(long, W-H == 300-1) :-
	length(Cs, 300), maplist(=(0'x), Cs),
	atom_codes(A, Cs),
	write_size(A, W, H, [quoted(false)]).
test(long_max_exact, W-H == 300-1) :-
	length(Cs, 300), maplist(=(0'x), Cs),
	atom_codes(A, Cs),
	write_size(A, W, H, [quoted(false), max_width(300)]).
test(long_max_overflow, fail) :-
	length(Cs, 300), maplist(=(0'x), Cs),
	atom_codes(A, Cs),
	write_size(A, _, _, [quoted(false), max_width(299)]).
test(long_multiline, W-H == 40-12) :-			% 12 × 40 'y' lines
	length(Codes, 40), maplist(=(0'y), Codes),
	atom_codes(LineA, Codes),
	length(Lines, 12), maplist(=(LineA), Lines),
	atomic_list_concat(Lines, '\n', Big),
	write_size(Big, W, H, [quoted(false)]).
test(long_multiline_max_height_overflow, fail) :-
	length(Codes, 40), maplist(=(0'y), Codes),
	atom_codes(LineA, Codes),
	length(Lines, 12), maplist(=(LineA), Lines),
	atomic_list_concat(Lines, '\n', Big),
	write_size(Big, _, _, [quoted(false), max_height(11)]).

% UTF-16 surrogate pair across the buffer boundary (Windows only,
% SIZEOF_WCHAR_T == 2).  99 ASCII chars + one non-BMP emoji (🤩
% U+1F929) produce 101 wchar_t entries on Windows, so the buffer
% flush at 100 wchar_ts lands between the lead and trail surrogates.
% Swrite_lss must stash the lead and prepend it to the next chunk;
% the computed width/height must still match.  On Linux
% (SIZEOF_WCHAR_T == 4) the emoji is a single wchar_t, so the same
% test doubles as a plain long-input check.
test(surrogate_split, W-H == 101-1) :-
	length(Xs, 99), maplist(=(0'x), Xs),
	append(Xs, [0x1F929], Codes),
	atom_codes(A, Codes),
	write_size(A, W, H, [quoted(false)]).
test(surrogate_split_max_exact, W-H == 101-1) :-
	length(Xs, 99), maplist(=(0'x), Xs),
	append(Xs, [0x1F929], Codes),
	atom_codes(A, Codes),
	write_size(A, W, H, [quoted(false), max_width(101)]).
test(surrogate_split_max_overflow, fail) :-
	length(Xs, 99), maplist(=(0'x), Xs),
	append(Xs, [0x1F929], Codes),
	atom_codes(A, Codes),
	write_size(A, _, _, [quoted(false), max_width(100)]).

:- end_tests(write_size).

:- begin_tests(write_deep).

% Writing may not use C stack proportional to the nesting of the term.
% The depth below is well above the number of levels that used to fit in
% the C stack: about 18,000 natively and 2,000 on WASM.

deep(20 000).

:- op(200, xf, deep_fact).			% postfix, for a block operator
:- op(9, fx, deep_low).				% prefix, for a block operator

nested(compound,  T, f(T)).
nested(list,      T, [T]).
nested(list_tail, T, [a|T]).
nested(braces,    T, {T}).
nested(infix,     T, T+b).
nested(prefix,    T, -T).
nested(dict,      T, _{a:T}).
nested(canonical, T, f(a,T)).
nested(mixed,     T, f([{-T}])).
nested(block_pre, T, deep_low [T]).
nested(block_post,T, [T] deep_fact).

%!	deep_term(+Kind, +Depth, -Term) is det.

deep_term(Kind, Depth, Term) :-
	deep_term(Depth, Kind, x, Term).

deep_term(0, _, T, T) :- !.
deep_term(N, Kind, T0, T) :-
	nested(Kind, T0, T1),
	N1 is N-1,
	deep_term(N1, Kind, T1, T).

%!	write_deep(+Kind, +Options, -String) is det.

write_deep(Kind, Options, String) :-
	deep(Depth),
	deep_term(Kind, Depth, T),
	with_output_to(string(String), write_term(T, Options)).

test(compound, S == Len) :-			% f(f(...f(x)...))
	write_deep(compound, [], String),
	deep(Depth), Len is Depth*3+1,
	string_length(String, S).
test(list) :-
	write_deep(list, [], _).
test(list_tail) :-
	write_deep(list_tail, [], _).
test(braces) :-
	write_deep(braces, [], _).
test(infix) :-
	write_deep(infix, [], _).
test(prefix) :-
	write_deep(prefix, [], _).
test(dict) :-
	write_deep(dict, [], _).
test(canonical) :-
	write_deep(canonical, [], _).
test(mixed) :-
	write_deep(mixed, [], _).
test(block_operators) :-
	write_deep(block_pre, [], _),
	write_deep(block_post, [], _).
test(ignore_ops) :-				% canonical notation
	write_deep(mixed, [ignore_ops(true), quoted(true)], _).
test(dotlists) :-				% '[|]'(H,T) notation
	write_deep(list, [dotlists(true)], _).
test(no_lists) :-
	write_deep(list, [no_lists(true)], _).
test(max_depth) :-				% truncated, so short
	deep(Depth),
	deep_term(compound, Depth, T),
	with_output_to(string(S), write_term(T, [max_depth(5)])),
	string_length(S, Len),
	assertion(Len < 100).
test(round_trip, T2 =@= T) :-			% read what we wrote
	deep(Depth),
	deep_term(mixed, Depth, T),
	with_output_to(string(S), write_term(T, [quoted(true)])),
	term_string(T2, S).

:- end_tests(write_deep).

write_encoding(Goal, Encoding, String) :-
	setup_call_cleanup(
	    tmp_file_stream(File, Out, [encoding(Encoding)]),
	    with_output_to(Out, Goal),
	    close(Out)),
	setup_call_cleanup(
	    open(File, read, In, [encoding(Encoding)]),
	    read_string(In, _, String),
	    close(In)),
	delete_file(File).


:- multifile
	prolog:message//1.

prolog:message(write(nan, X)) -->
	[ 'NaN is written as "~w"'-[X] ].
