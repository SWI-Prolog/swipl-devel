/*  Part of SWI-Prolog

    Author:        Jan Wielemaker
    E-mail:        jan@swi-prolog.org
    WWW:           https://www.swi-prolog.org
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

:- module(test_foreign_supervisor,
          [ test_foreign_supervisor/0
          ]).
:- use_module(library(plunit)).
:- use_module(library(readutil)).
:- use_module(library(prolog_wrap)).

/** <module> Test resetting the supervisor of foreign predicates

Reloading a file that declares a foreign predicate, det/1 and
meta_predicate/1 reset the supervisor of the predicate.  The next call
must create a new supervisor that calls the C function.

@see https://github.com/SWI-Prolog/swipl-devel/issues/1695
*/

test_foreign_supervisor :-
    run_tests([ foreign_supervisor ]).

:- begin_tests(foreign_supervisor,
               [ condition(predicate_property(
                               read_util:read_stream_to_codes(_,_),
                               foreign))
               ]).

test(reload, Codes == `abc`) :-
    reload_readutil,
    read_abc(Codes).
test(det, [cleanup(set_det(false)), Codes == `abc`]) :-
    set_det(true),
    read_abc(Codes).
test(meta, [cleanup(reload_readutil), Codes == `abc`]) :-
    meta_predicate(read_util:read_stream_to_codes(+,-)),
    read_abc(Codes).
test(wrapped, [cleanup(unwrap), Count-Codes == 1-`abc`]) :-
    wrap_predicate(read_util:read_stream_to_codes(_,_), test_reload, Wrapped,
                   ( Wrapped,
                     nb_setval(test_foreign_supervisor, 1)
                   )),
    nb_setval(test_foreign_supervisor, 0),
    reload_readutil,
    read_abc(Codes),
    nb_getval(test_foreign_supervisor, Count).
test(wrapped_install, [ condition(shared_readutil(_)),
                        cleanup(unwrap), Count-Codes == 1-`abc`
                      ]) :-             % as reloading using static linking
    wrap_predicate(read_util:read_stream_to_codes(_,_), test_reload, Wrapped,
                   ( Wrapped,
                     nb_setval(test_foreign_supervisor, 1)
                   )),
    nb_setval(test_foreign_supervisor, 0),
    shared_readutil(File),
    open_shared_object(File, Handle),
    @(call_shared_object_function(Handle, install_readutil), read_util),
    read_abc(Codes),
    nb_getval(test_foreign_supervisor, Count).

:- end_tests(foreign_supervisor).

shared_readutil(File) :-
    current_prolog_flag(open_shared_object, true),
    absolute_file_name(foreign(readutil), File,
                       [ file_type(executable),
                         access(read),
                         file_errors(fail)
                       ]).

read_abc(Codes) :-
    setup_call_cleanup(
        open_string("abc", In),
        read_stream_to_codes(In, Codes),
        close(In)).

reload_readutil :-
    module_property(read_util, file(File)),
    load_files(read_util:File, [if(true), silent(true)]).

set_det(Bool) :-
    '$set_predicate_attribute'(read_util:read_stream_to_codes/2, det, Bool).

unwrap :-
    unwrap_predicate(read_util:read_stream_to_codes/2, test_reload),
    nb_delete(test_foreign_supervisor).
