/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        J.Wielemaker@vu.nl
    WWW:           http://www.swi-prolog.org
    Copyright (c)  2009-2022, University of Amsterdam
                              VU University Amsterdam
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

:- module(test_files, [test_files/0]).
:- use_module(library(plunit)).
:- use_module(library(debug)).
:- use_module(library(apply)).
:- if(exists_source(library(process))).
:- use_module(library(process), [process_create/3, process_wait/2]).
:- endif.

/** <module> Test file-handling

This module is a Unit test for Prolog file-handling primitives.

@author	Jan Wielemaker
*/

test_files :-
	run_tests([ files,
		    file_basics,
		    unicode_file,
		    seek
		  ]).

:- begin_tests(files).

% this test verifies that atoms associated with temporary files
% are properly deleted.

test(tmp_cleanup) :-
	tmp_atoms(Atoms0),
	(   between(1, 10, _),
	    tmp_file(magic_sjwefrbas, Tmp),
	    open(Tmp, write, Out),
	    close(Out),
	    delete_file(Tmp),
	    fail
	;   tmp_atoms(Atoms1)
	),
        subset(Atoms0, Atoms1).

test(tmp_directory, [true(Dir1 \== Dir2), cleanup(rm_dirs([Dir1,Dir2]))]) :-
	tmp_directory(test, Dir1),
	tmp_directory(test, Dir2),
	assertion(exists_directory(Dir1)),
	assertion(exists_directory(Dir2)),
	current_prolog_flag(tmp_dir, Tmp),
	file_directory_name(Dir1, Parent),
	assertion(same_file(Parent, Tmp)).
test(tmp_directory_clash,		% the next name exists: skip it
     [ condition(\+ current_prolog_flag(windows, true)),
       true(Dir \== Next),
       cleanup(rm_dirs([Next,Dir]))
     ]) :-
	tmp_file(test, Name),
	atomic_list_concat(Parts, '_', Name),
	once(append(Prefix, [N0], Parts)),
	atom_number(N0, N),
	N1 is N+1,
	append(Prefix, [N1], NextParts),
	atomic_list_concat(NextParts, '_', Next),
	make_directory(Next),
	tmp_directory(test, Dir),
	assertion(exists_directory(Dir)).

test(tmp_file_extension, Ext == c) :-
	tmp_file_stream(File, Out, [extension(c)]),
	close(Out),
	delete_file(File),
	file_name_extension(_, Ext, File).
test(tmp_directory_halt,		% halt removes files before their dir
     [ condition(exists_source(library(process))),
       Left == []
     ]) :-
	tmp_directory(halt, Parent),
	format(string(Goal),		% 10 nested dirs, each with a file
	       "set_prolog_flag(tmp_dir, ~q),\c
		forall(between(1, 10, _),\c
		       ( tmp_directory(nested, D),\c
			 set_prolog_flag(tmp_dir, D),\c
			 tmp_file_stream(text, _, S), close(S)\c
		       ))", [Parent]),
	process_create(prolog(swipl), ['-f', none, '-g', Goal, '-t', halt],
		       [process(PID)]),
	process_wait(PID, exit(0)),
	directory_files(Parent, Entries),
	subtract(Entries, ['.', '..'], Left),
	delete_directory_and_contents(Parent).

rm_dirs(Dirs) :-
	forall(member(Dir, Dirs),
	       catch(delete_directory(Dir), error(_,_), true)).

tmp_atoms(List) :-
	flush_unregistering,
	agc,
	findall(X, tmp_atom(X), Xs),
	sort(Xs, List).

tmp_atom(X) :-
	current_atom(X),
	sub_atom(X, _, _, _, magic_sjwefrbas).

:- dynamic a/1.

%%	flush_unregistering
%
%	Register/unregister    an    arbitrary    atom      to     flush
%	LD->atoms.unregistering.

flush_unregistering :-
	assertz(a(a)),
	retractall(a(_)).

%%	agc
%
%	If   other   threads   are   active,   it   is   possible   that
%	garbage_collect_atoms/0 succeeds without doing anything: the AGC
%	request is scheduled, but  executed  at   a  time  that no other
%	threads execute slow calls that block AGC.
%
%	This predicate loops until AGC has really been performed.

agc :-
	statistics(agc, AGC0),
	repeat,
	    garbage_collect_atoms,
	    statistics(agc, AGC1),
	(   AGC1 > AGC0
	->  !
	;   sleep(0.01),
	    fail
	).

:- meta_predicate
	with_input_stream(+, +, ?, 0).

with_input_stream(Type, Content, In, Action) :-
	setup_call_cleanup(
	    setup_call_cleanup(
		tmp_file_stream(Type, File, Out),
		write(Out, Content),
		close(Out)),
	    setup_call_cleanup(
		open(File, read, In),
		call(Action),
		close(In)),
	    delete_file(File)).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% more tests
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

magic_pred_123.

test(directory_files, error(existence_error(_,_))) :-
	directory_files(magic_sgf7222389y91, _).
test(directory_files, true) :-
	once(predicate_property(_:magic_pred_123, file(File))),
	file_directory_name(File, Dir),
	file_base_name(File, Plain),
	directory_files(Dir, Files),
	memberchk(Plain, Files).
test(max_path_len, error(representation_error(max_path_length))) :-
	long_segment(40000, F),
	absolute_file_name(F, _, [access(read)]).
test(max_path_len, error(representation_error(max_path_length))) :-
	long_segment(40000, F),
	file_base_name(F, _).
test(max_path_len, error(representation_error(max_path_length))) :-
	long_segment(40000, D),
	long_segment(2000, F),
	atomic_list_concat([D,F], /, Path),
	file_directory_name(Path, _).
test(at_end_of_stream) :-
	with_input_stream(
	    text, '', In,
	    at_end_of_stream(In)).
test(at_end_of_stream) :-
	with_input_stream(
	    text, 'a', In,
	    ( get_char(In, C),
	      assertion(C == 'a'),
	      at_end_of_stream(In))).
test(at_end_of_stream) :-
	with_input_stream(
	    text, 'a', In,
	    \+ at_end_of_stream(In)).
test(file_directory_name, D == '/a') :-
	file_directory_name('/a/b/', D).
test(file_directory_name, D == '.') :-
	file_directory_name('abc', D).
test(file_directory_name, D == '.') :-
	file_directory_name('abc/', D).
test(file_base_name, D == 'b') :-
	file_base_name('/a/b/', D).
test(file_base_name, D == '') :-
	file_base_name('', D).
test(file_base_name, D == 'aaa') :-
	file_base_name('aaa/', D).
test(file_base_name, D == '/') :-
	file_base_name('///', D).
test(nul, [condition(current_prolog_flag(windows,true))]) :-
	setup_call_cleanup(
	    open(nul, write, Out),
	    format(Out, 'Sending to NUL', []),
	    close(Out)).

% seen/0 restored user_input as current input without counting the
% reference that set_input/1 took from it.  After a few iterations its
% reference count dropped to zero while its stream handle was alive.

test(set_input_seen, Mode == read) :-
	cycle_current_input(set_input_seen),
	garbage_collect_atoms,
	stream_property(user_input, mode(Mode)).
test(see_seen, Mode == read) :-
	cycle_current_input(see_seen),
	garbage_collect_atoms,
	stream_property(user_input, mode(Mode)).

cycle_current_input(How) :-
	tmp_file_stream(text, File, Out),
	close(Out),
	current_input(Old),
	setup_call_cleanup(
	    true,
	    forall(between(1, 20, _),
		   ( switch_input(How, File),
		     seen,
		     stream_property(S, alias(user_input)),
		     (   stream_property(S, file_name(_))
		     ->  true
		     ;   true
		     )
		   )),
	    ( set_input(Old),
	      delete_file(File)
	    )).

switch_input(set_input_seen, File) :-
	open(File, read, In),
	set_input(In).
switch_input(see_seen, File) :-
	see(File).

long_segment(N, Seg) :-
	length(L, N),
	maplist(=('a'), L),
	atom_chars(Seg, L).

:- end_tests(files).

:- begin_tests(file_basics).

testfile(File) :-
	module_property(test_files, file(File)).

root(Root) :-
	(   current_prolog_flag(windows, true)
	->  atom_concat(L, ':/', Root),
	    char_type(L, alpha)
	;   Root == (/)
	).

touch(File) :-
	open(File, update, Out),
	close(Out).

test(canonicalise_1, true(root(X))) :-
	absolute_file_name('/foo/..', X).
test(canonicalise_2, true(root(X))) :-
	absolute_file_name('/foo/../..', X).
test(canonicalise_3, true(root(X))) :-
	absolute_file_name('/foo/../../..', X).
test(canonicalise_4, true(root(X))) :-
	absolute_file_name('/foo/../../../', X).
test(exists_file, fail) :-
	exists_file(foobar26).
test(exists_file) :-
	testfile(File),
	exists_file(File).
test(exists_file_dir, fail) :-
	exists_file('.').
test(exists_directory) :-
	exists_directory('.').
test(exists_directory_file, fail) :-
	testfile(File),
	exists_directory(File).
test(cwd) :-
	working_directory(CWD, CWD),
	exists_directory(CWD),
	same_file(CWD, '.').
test(absfile) :-			% canonicaliseDir() caching issues
	current_prolog_flag(pid, Pid),
	atom_concat('pl-test-x-', Pid, X),
	atom_concat('pl-test-y-', Pid, Y),
	atom_concat(X, '/file', XF),
	atom_concat(Y, '/file', YF),
	make_directory(X),
	touch(XF),
	absolute_file_name(XF, Abs1),
	atom_concat(_, XF, Abs1),
	delete_file(XF),
	delete_directory(X),
	make_directory(Y),
	touch(YF),
	absolute_file_name(YF, Abs2),
	delete_file(YF),
	delete_directory(Y),
	atom_concat(_, YF, Abs2).
test(ext, fail) :-
	file_name_extension(foo, _, 'bar.pl').	% Bug#69
test(open_lock, error(domain_error(lock, qqq))) :-
	open(foobar, read, _, [lock(qqq)]).

:- end_tests(file_basics).

%!  unicode_file_locale
%
%   True if out filesystem can   handle Unicode filenames. Difficult
%   to have a good test.

unicode_file_locale :-
	current_prolog_flag(encoding, utf8),
	!.
unicode_file_locale :-
	catch(file_name_extension(_,_,[1050]), E, true),
	(   var(E)
	->  true
	;   E \= error(representation_error(encoding), _)
	).

:- begin_tests(unicode_file, [condition(unicode_file_locale)]).

unicode_file_name(Name) :-
	current_prolog_flag(pid, Pid),
	atom_codes(Name0, [1074, 1086, 1079, 1076, 1091, 1093, 1072]),
	atomic_list_concat([Name0, -, Pid], Name).

test(mkdir) :-				% create Cyrillic directory
	unicode_file_name(Dir),
	catch(delete_directory(Dir), _, true),
	make_directory(Dir),
	exists_directory(Dir),
	working_directory(Old, Dir),
	working_directory(O2, '..'),
	same_file(Old, '.'),
	same_file(O2, Dir),
	delete_directory(Dir).
test(file, Read =@= Term) :-		% create Cyrillic file
	unicode_file_name(File),
	Term = hello(world),
	catch(delete_file(File), _, true),
	open(File, write, Out),
	format(Out, '~q.~n', [Term]),
	close(Out),
	exists_file(File),
	open(File, read, In),
	read(In, Read),
	close(In),
	delete_file(File).
test(absfile, Base == File) :-
	unicode_file_name(File),
	absolute_file_name(File, Path),
	file_directory_name(Path, Dir),
	same_file(Dir, '.'),
	file_base_name(Path, Base).
test(ext) :-
	atom_codes(File, [1074, 1086, 1079, 1076, 0'., 1091, 1093, 1072]),
	file_name_extension(Base, Ext, File),
	atom_codes(Base, [1074, 1086, 1079, 1076]),
	atom_codes(Ext, [1091, 1093, 1072]).

:- end_tests(unicode_file).

:- begin_tests(seek).

must_read([], _) :- !.
must_read([H|T], In) :-
	get_byte(In, Byte),
	H == Byte,
	must_read(T, In).

test(write) :-
	tmp_file(seek, File),
	open(File, write, S, [type(binary)]),
	Max = 999,
	forall(between(0, Max, _),
	       format(S, '1234567890~n', [])),
	forall(between(0, Max, N),
	       (   Pos is N * 11 + 6,
		   seek(S, Pos, bof, _),
		   format(S, 'x', [])
	       )),
	close(S),
	open(File, read, In, [type(binary)]),
	atom_codes('123456x890\n', Bytes),
	forall(between(0, Max, _),
	       must_read(Bytes, In)),
	close(In),
	delete_file(File).

:- end_tests(seek).
