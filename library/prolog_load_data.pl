/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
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

:- module(prolog_load_data,
          [ assert_data_file/5          % +File, +Module, +Type, +Dir, +Opts
          ]).
:- autoload(library(error), [permission_error/3, must_be/2]).
:- autoload(library(prolog_hooks), [current_prolog_hook/1]).

/** <module> Load data files

This library implements the load_files/2  option format(data) as well as
XSB load_dync/2.  It is loaded on demand by load_files/2, which calls
load_data_file/4 and load_thread_data/3 module-qualified.

Data files may only contain facts and a few directives.  Loading never
calls code that is defined or named  by   the  file and, because a data
file contains no rules, calling the  loaded   predicates  does  not run
code from the file either.  A data file may not add clauses to hooks (see
current_prolog_hook/1) or predicates whose name starts with `$`.  Data
cannot be loaded into the modules `system` and `prolog` or a module of
class `system` or `library`.
*/

		 /*******************************
		 *           LOAD DATA          *
		 *******************************/

%!  load_data_file(+Path, +Id, -Module, +Options) is det.
%
%   Implements the load_files/2 option format(data).  Read the terms and
%   add them as clauses, without term  or goal expansion.  Only accepts
%   the directives handled by data_directive/3 and calls these explicitly.
%
%   Data has no module header: it is loaded into the context module.

load_data_file(Path, Id, Module, Options) :-
    '$current_source_module'(Context),
    data_module(Context),
    '$compilation_mode'(Mode),
    (   Mode == database
    ->  true
    ;   permission_error(qcompile, data_file, Id)
    ),
    State = state(false, _, true, false, Id, -),
    '$start_non_module'(Id, data, State, Options),
    arg(2, State, Module),
    (   '$option'(all_dynamic(false), Options)
    ->  Type = static
    ;   Type = (dynamic)
    ),
    load_data(Path, data(Type, Module, Id), Options),
    '$fixup_reconsult'(Id).

%!  load_thread_data(+File, +Module, +Options) is det.
%
%   Load data into thread-local predicates.   As  the clauses are only
%   visible to the calling thread, this   bypasses all source admin: that
%   is shared and makes other threads  that   want  to load the same file
%   believe it is already loaded.

load_thread_data(File, _Module, Options) :-
    \+ '$option'(format(data), Options),
    !,
    throw(error(permission_error(load, thread_local, File),
		context(load_files/2,
			'thread_local(true) requires format(data)'))).
load_thread_data(File, Module, Options) :-
    assert_data_file(File, Module, thread_local, z, Options).

%!  assert_data_file(+File, +Module, +Type, +Dir, +Options) is det.
%
%   Read File as data and add the clauses   to Module using asserta/1 (Dir
%   is `a`) or assertz/1 (Dir is `z`).  Type is `dynamic` or
%   `thread_local`.  As with assert/1, this bypasses all source admin: the
%   file is not registered as loaded and   loading it again adds the
%   clauses again.  Used for thread_local(true) and XSB load_dync/2.
%
%   Options processed are stream(In) and   if(exists), as well as the
%   options of '$open_source'/5.

assert_data_file(File, Module, Type, Dir, Options) :-
    must_be(oneof([dynamic, thread_local]), Type),
    must_be(oneof([a, z]), Dir),
    data_module(Module),
    assert_data_file_(File, Module, Type, Dir, Options).

assert_data_file_(File, Module, Type, Dir, Options) :-
    '$option'(stream(In), Options),
    !,
    assert_data_from(stream(File, In, Options), Module, Type, Dir, Options).
assert_data_file_(File, Module, Type, Dir, Options) :-
    '$resolve_source_path'(File, FullFile, Options),
    !,
    '$must_be_data_source'(File, FullFile),
    assert_data_from(FullFile, Module, Type, Dir, Options).
assert_data_file_(_, _, _, _, _).               % if(exists)

assert_data_from(From, Module, Type, Dir, Options) :-
    '$save_lex_state'(LexState, Options),
    setup_call_cleanup(
	'$set_source_module'(OldModule, Module),
	load_data(From, data(Type, Module, assert(Dir)), Options),
	( '$set_source_module'(OldModule),
	  '$restore_lex_state'(LexState)
	)).

%!  data_module(+Module) is det.
%
%   Verify we may load data into Module.  The modules `system` and
%   `prolog` and modules of class `system` or `library` define hooks
%   that are not all known to current_prolog_hook/1.
%
%   @error permission_error(load, data_module, Module)

data_module(Module) :-
    must_be(atom, Module),
    (   no_data_module(Module)
    ->  throw(error(permission_error(load, data_module, Module),
		    context(_, 'cannot load data into a system or library module')))
    ;   true
    ).

no_data_module(system).
no_data_module(prolog).
no_data_module(Module) :-
    module_property(Module, class(Class)),
    (   Class == system
    ;   Class == library
    ),
    !.

%!  load_data(+From, +Target, +Options) is det.
%
%   @arg Target is a term data(Type, Module, Owner), where Type is one of
%   `static`, `dynamic` or `thread_local`.  Owner is the source file id
%   if the clauses are part of a loaded file or assert(Dir), where Dir
%   is `a` or `z`, to add them using asserta/1 or assertz/1.

:- thread_local
    data_predicate/3.                   % Name, Arity, Load
:- volatile
    data_predicate/3.
:- '$notransact'(data_predicate/3).

load_data(From, Target, Options) :-
    save_syntax_flags(Flags),
    flag('$load_data', Load, Load+1),
    setup_call_cleanup(
	'$open_source'(From, In, State, [], Options),
	load_data_stream(In, Load, Target, Options),
	( retractall(data_predicate(_,_,Load)),
	  '$restore_file_scoped_flags'(Flags),
	  '$close_source'(State, true)
	)).

load_data_stream(In, Load, Target, Options) :-
    '$skip_script_line'(In, Options),
    State = state(-, -, -, Load),
    repeat,
      read_clause(In, Term, []),        % default is syntax_errors(dec10)
      (   Term == end_of_file
      ->  !
      ;   same_predicate(Term, State)
      ->  store_data_clause(Target, Term),
          fail
      ;   fatal_data_term(Term, State, Target)
      ->  !
      ;   fail
      ).

%!  same_predicate(@Term, +State) is semidet.
%
%   True when Term is a fact for the  same predicate as the last clause we
%   added.  This is the common case.  As this predicate has been verified
%   and accepted a clause, we can add Term without further checks.

same_predicate(Term, State) :-
    compound(Term),
    compound_name_arity(Term, Name, Arity),
    arg(2, State, Name),
    arg(3, State, Arity).

%!  fatal_data_term(+Term, +State, +Target) is semidet.
%
%   Handle a term.  Succeeds after printing  the   error  if Term implies
%   the file is not a data file, which stops loading it.

fatal_data_term(Term, State, Target) :-
    E = error(_,_),
    catch(( data_term(Term, State, Target),
	    fail
	  ), E, true),
    print_message(error, E).

%!  data_term(+Term, +State, +Target) is det.
%
%   Handle a term. Errors that  only  affect   this  term  are printed.
%   Errors that make the file unsuitable  as   data,  i.e., a rule or a
%   clause for a hook, are raised.

data_term(Term, State, Target) :-
    E = error(_,_),
    catch(data_clause(Term, Clause, Name, Arity), E,
	  ( print_message(error, E),
	    fail
	  )),
    (   Clause = (:- Directive)
    ->  catch(data_directive(Directive, State, Target), E,
	      print_message(error, E))
    ;   declare_data_predicate(Clause, Name, Arity, State, Target),
	catch(( store_data_clause(Target, Clause),
		nb_setarg(2, State, Name),
		nb_setarg(3, State, Arity)
	      ), E,
	      print_message(error, E))
    ).

%!  data_clause(+Term, -Clause, -Name, -Arity) is det.
%
%   Clause is the clause to add for Term. `Head :- true` is a fact. Other
%   rules are left as is and thus appear to be clauses for e.g. (:-)/2.
%   These are rejected by declare_data_predicate/5.

data_clause((:- Term), Directive, Name, Arity) =>
    Directive = (:- Term),
    Name = (-),
    Arity = (-).
data_clause((Head :- Body), Clause, Name, Arity), Body == true =>
    Clause = Head,
    data_head(Head, Name, Arity).
data_clause(Head, Clause, Name, Arity) =>
    Clause = Head,
    data_head(Head, Name, Arity).

%!  data_head(+Head, -Name, -Arity) is det.
%
%   True when Head is the head of a valid data predicate and Name/Arity
%   is the predicate it belongs too.

data_head(Head, _, _), Head = _:_ =>    % no clauses in other modules
    permission_error(load, data_clause, Head).
data_head(Head, Name, Arity), callable(Head) =>
    functor(Head, Name, Arity).
data_head(Head, _, _) =>
    must_be(callable, Head).

%!  declare_data_predicate(+Clause, +Name, +Arity, +State, +Target) is det.
%
%   Verify we may add clauses to the  predicate and make it dynamic or
%   thread-local. We must do so on every   load  because reloading a file
%   resets the properties that are not set by the new version of the file.
%
%   As this is only executed if Clause belongs to another predicate than
%   the previous clause, this is also the place to check for rules.
%
%   @error permission_error(load, rule, Clause) if Clause is a rule.
%   @error permission_error(modify, reserved_predicate, PI) if the
%   name of the predicate starts with `$`.  These are reserved for the
%   system, which uses some of them as per-module hooks.
%   @error permission_error(modify, hook, PI) if the predicate is a
%   known hook (see current_prolog_hook/1).

declare_data_predicate(_, Name, Arity, State, _) :-
    arg(2, State, Name),
    arg(3, State, Arity),
    !.
declare_data_predicate(Clause, Name, Arity, _, _) :-
    rule_functor(Name, Arity),
    !,
    throw(error(permission_error(load, rule, Clause),
		context(_, 'data files may only contain facts'))).
declare_data_predicate(_, Name, Arity, State, data(Type,Module,_)) :-
    arg(4, State, Load),
    (   data_predicate(Name, Arity, Load)
    ->  true
    ;   functor(Head, Name, Arity),
	not_a_hook(Module, Head),
	(   Type == static
	->  true
	;   '$set_pi_attr'(Module:Name/Arity, Type, true)
	),
	assertz(data_predicate(Name, Arity, Load))
    ).

rule_functor(:-,  2).
rule_functor(=>,  2).
rule_functor(?=>, 2).
rule_functor(-->, 2).

not_a_hook(Module, Head) :-
    functor(Head, Name, Arity),
    sub_atom(Name, 0, _, _, '$'),
    !,
    permission_error(modify, reserved_predicate, Module:Name/Arity).
not_a_hook(Module, Head) :-
    (   \+ \+ current_prolog_hook(Head)
    ;   \+ \+ current_prolog_hook(Module:Head)
    ),
    !,
    functor(Head, Name, Arity),
    permission_error(modify, hook, Module:Name/Arity).
not_a_hook(_, _).

store_data_clause(data(_,Module,assert(a)), Clause) =>
    asserta(Module:Clause).
store_data_clause(data(_,Module,assert(z)), Clause) =>
    assertz(Module:Clause).
store_data_clause(data(_,_,Id), Clause) =>
    '$record_clause'(Clause, Id, -).

%!  data_directive(+Directive, +State, +Target) is det.
%
%   Run a directive from a data file. Only  accepts directives that affect
%   reading the file or declare the data.  They are called from this
%   module, so the file cannot redefine them.

:- det(data_directive/3).
data_directive(encoding(Encoding), _, _) =>
    once('$load_input'(_, In)),
    set_stream(In, encoding(Encoding)).
data_directive(op(Priority, Type, Names), _, data(_,Module,_)),
    unqualified(Names) =>
    op(Priority, Type, Module:Names).
data_directive(dynamic(Spec), _, data(Type,Module,_)),
    unqualified(Spec) =>
    (   Type == (thread_local)
    ->  '$set_pattr'(Spec, Module, pred, thread_local(true))
    ;   '$set_pattr'(Spec, Module, pred, dynamic(true))
    ).
data_directive(thread_local(Spec), _, data(_,Module,_)),
    unqualified(Spec) =>
    '$set_pattr'(Spec, Module, pred, thread_local(true)).
data_directive(discontiguous(Spec), _, data(_,Module,_)),
    unqualified(Spec) =>
    '$set_pattr'(Spec, Module, pred, discontiguous(true)).
data_directive(multifile(Spec), _, data(_,Module,_)),
    unqualified(Spec) =>
    '$set_pattr'(Spec, Module, pred, multifile(true)).
data_directive(mode(Heads), _, data(_,Module,_)),
    unqualified(Heads) =>
    @(mode(Heads), Module).
data_directive(style_check(Style), _, _) =>
    style_check(Style).
data_directive(set_prolog_flag(Flag, Value), _, _),
    atom(Flag),
    syntax_flag(Flag) =>
    set_prolog_flag(Flag, Value).
data_directive(Directive, _, _), var(Directive) =>
    throw(error(instantiation_error, _)).
data_directive(Directive, _, _) =>
    permission_error(execute, data_directive, Directive).

%!  unqualified(@Spec) is semidet.
%
%   True when Spec does not  address  another   module.  Spec  is a single
%   name or PI, a (partial) list or comma list of them or a term `Spec as
%   Options`.

unqualified(Var), var(Var) => true.
unqualified(_:_) => fail.
unqualified((A,B)) =>
    unqualified(A),
    unqualified(B).
unqualified([H|T]) =>
    unqualified(H),
    unqualified(T).
unqualified(Spec as _Options) =>
    unqualified(Spec).
unqualified(_) => true.

%!  syntax_flag(?Flag) is nondet.
%
%   Flags that may be set from a data   file.  These affect how the file
%   is read and are restored after loading it.

syntax_flag(back_quotes).
syntax_flag(double_quotes).
syntax_flag(character_escapes).
syntax_flag(rational_syntax).
syntax_flag(var_prefix).

save_syntax_flags(Flags) :-
    findall(Flag-Value,
	    ( syntax_flag(Flag),
	      current_prolog_flag(Flag, Value)
	    ), Flags).
