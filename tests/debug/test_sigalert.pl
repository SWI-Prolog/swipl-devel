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

:- module(test_sigalert,
          [ test_sigalert/0
          ]).
:- use_module(library(plunit)).

/** <module> Test the command line option --sigalert=SIG,...

Runs Prolog in a new process to test parsing the option.
*/

:- if(( exists_source(library(process)),
        \+ current_prolog_flag(emscripten, true))).
:- use_module(library(process), [process_create/3, process_wait/2]).

test_sigalert :-
    run_tests([ sigalert
              ]).

:- begin_tests(sigalert).

:- if(current_predicate(prolog_alert_signal/2)).
test(number, Alert == usr1) :-
    once(current_signal(usr1, Num, _)),
    alert(Num, Alert).
test(none, Alert == 0) :-
    alert(0, Alert).
test(name, Alert == usr1) :-
    alert(usr1, Alert).
test(sig_name, Alert == usr1) :-
    alert('SIGUSR1', Alert).
test(first, Alert == usr1) :-
    alert('usr1,usr2,0', Alert).
test(first, Alert == 0) :-
    alert('0,usr1', Alert).
test(skip, Alert == usr1) :-
    alert('nosig,SIGNOSIG,usr1,0', Alert).
test(skip, Alert == 0) :-
    alert('nosig,0', Alert).
test(skip_long, Alert == 0) :-
    alert('a_very_long_name_that_is_not_a_signal,0', Alert).
test(skip_internal, Alert == 0) :-      % not an OS signal
    alert('prolog:gc,0', Alert).
test(error, [forall(invalid(List)), true(Status \== exit(0))]) :-
    run(List, true, _, Status).
:- endif.

% The option must be accepted, also if we do not use alert signals
test(argv, Status-Argv == exit(0)-[x]) :-
    run('usr2,0', (current_prolog_flag(argv, Av), print(Av)),
        Output, Status),
    term_string(Argv, Output).

:- end_tests(sigalert).

invalid('').
invalid(nosig).
invalid('nosig,SIGNOSIG').
invalid(',usr1').
invalid('usr1,').
invalid('usr1,,0').
invalid('usr1,32').
invalid('32,usr1').
invalid('-1,0').
invalid('10x,0').

alert(List, Alert) :-
    run(List, (prolog_alert_signal(X,X), print(X)), Output, exit(0)),
    term_string(Alert, Output).

run(List, Goal, Output, Status) :-
    format(atom(Opt), '--sigalert=~w', [List]),
    format(atom(GoalAtom), '~q', [Goal]),
    process_create(prolog(swipl),
                   [ Opt, '-f', none, '--no-packs',
                     '-g', GoalAtom, '-t', halt, '--', x
                   ],
                   [ stdout(pipe(Out)),
                     stderr(null),
                     process(Pid)
                   ]),
    read_string(Out, _, Output),
    close(Out),
    process_wait(Pid, Status).

:- else.

test_sigalert.

:- endif.
