/*  Hello world as a stand-alone application.

    This file is in the public domain.

    Run from source using

        swipl hello.pl [--greeting=Word] [Name ...]

    To create a stand-alone application in the directory `dist`, run one of

        swipl -o hello.exe --directory=dist -c hello.pl     (Windows)
        swipl -o hello --directory=dist -c hello.pl         (Linux, MacOS)

    After this, `dist` can be copied to a computer that runs the same OS
    but does not have SWI-Prolog installed.  Start the application using

        dist\hello.exe Bob                                  (Windows)
        dist/hello Bob                                      (Linux, MacOS)
*/

:- module(hello, []).
:- use_module(library(main)).
:- use_module(library(option)).

% Call main/0 if the program is started.  main/0 calls main/1 with the
% commandline arguments and terminates the process if main/1 is done.

:- initialization(main, main).

main(Argv) :-
    argv_options(Argv, Names, Options),
    option(greeting(Greeting), Options, 'Hello'),
    (   Names == []
    ->  greet(Greeting, world)
    ;   forall(member(Name, Names),
               greet(Greeting, Name))
    ).

greet(Greeting, Name) :-
    format('~w, ~w!~n', [Greeting, Name]).

% Define the commandline options.  Used for `hello --help`

opt_type(greeting, greeting, atom).
opt_type(g,        greeting, atom).

opt_help(help(header),   "Friendly demo application").
opt_help(help(usage),    " [options] [name ...]").
opt_help(greeting,       "Word used for greeting (default: Hello)").

opt_meta(greeting, 'WORD').
