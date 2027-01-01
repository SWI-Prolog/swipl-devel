\section{Declarative debugging}			\label{sec:ddebug}

The tracer (\secref{debugoverview}) shows what Prolog \emph{does}.  The
user must follow the execution, including backtracking, to find the step
where it goes wrong.  \jargon{Declarative debugging}, also called
\jargon{algorithmic debugging}, looks at \emph{results}: this goal has
this answer, that goal has no answer.  The user tells whether these
results are correct and Prolog finds the clause that is wrong.  This does
not require knowing the order in which things happen, but does require
knowing what the predicates are supposed to compute.

The declarative debugger answers two questions:

\begin{itemize}
    \item Why does my goal have this answer?  The answer may be wrong or
	  just surprising.
    \item Why does my goal not have the answer I expect?
\end{itemize}

It is started using ddebug/1.  This runs the goal and records how it was
proved.  Recording typically makes the program two to four times slower.
There is no need to load the program in a special way or to set spy
points.

\subsection{Finding the cause of a wrong answer}
\label{sec:ddebug-wrong}

Consider this faulty program for sorting a list.

\begin{code}
isort([], []).
isort([H|T], S) :-
    isort(T, S0),
    insert(H, S0, S).

insert(X, [], [X]).
insert(X, [H|T], [X,H|T]) :-
    X =< H.
insert(X, [H|T], [X|T1]) :-
    X > H,
    insert(X, T, T1).
\end{code}

\noindent
Below we debug a wrong answer.  To save space, the lines that separate
the goals and those that show the callers of the goal are left out.
First, ddebug/1 shows the query and the goals that were used to prove it
as if it were a clause.

\begin{code}
?- ddebug(isort([2,1,3],L)).
% Proof of the query.  Clause: isort.pl:2
isort([2, 1, 3], [2, 2, 3]) :-
    [1] isort([1, 3], [1, 3]),
    [2] insert(2, [1, 3], [2, 2, 3]).
Browsing the query:
\end{code}

\noindent
The answer is wrong.  We type \const{w} (wrong).  Prolog now moves to the
goals of the clause and asks whether these are correct.

\begin{code}
Browsing the query: % Wrong
% Proof of goal 1.  Clause: isort.pl:2
isort([1, 3], [1, 3]) :-
    [1] isort([3], [3]),
    [2] insert(1, [3], [1, 3]).
Is this correct?  (c)orrect, (w)rong, (i)nadmissible call
Judging goal 1: % Correct
% Proof of goal 2.  Clause: isort.pl:9
insert(2, [1, 3], [2, 2, 3]) :-
    [1] 2>1,
    [2] insert(2, [3], [2, 3]).
Is this correct?  (c)orrect, (w)rong, (i)nadmissible call
Judging goal 2: % Wrong
% Proof of goal 2.2.  Clause: isort.pl:7
insert(2, [3], [2, 3]) :-
    [1] 2=<3.
Is this correct?  (c)orrect, (w)rong, (i)nadmissible call
Judging goal 2.2: % Correct
% Proof of goal 2.  Clause: isort.pl:9
insert(2, [1, 3], [2, 2, 3]) :-  % wrong
    [1] 2>1,
    [2] insert(2, [3], [2, 3]).  % correct
% Found the bug
% This goal is wrong, but the goals it depends on are correct.
Found the bug.  Browsing goal 2: % Quit
L = [2, 2, 3] .
\end{code}

\noindent
Inserting 2 into \exam{[1,3]} is wrong, while inserting 2 into \exam{[3]}
is correct.  Thus, the clause on line~9 is wrong.  Indeed, the head should
be \exam{insert(X, [H|T], [H|T1])}.  Note that there are no questions
about \exam{2>1}: built-in and library predicates are trusted.

Goals are identified by a \jargon{path}.  For example, goal \exam{2.2} is
the second goal of the clause that was used to prove the second goal of
the query.

There are three possible judgements:

\begin{description}
    \definition{Correct}
The answer is what the predicate is supposed to compute for these
arguments.
    \definition{Wrong}
The answer is wrong.
    \definition{Inadmissible}
The goal should not have been called with these arguments, for example,
because an argument has the wrong type.  In this case the goal itself
cannot be blamed.  If the goals before it are correct, the clause that
calls it is wrong.
\end{description}

\subsection{Finding the cause of a missing answer}
\label{sec:ddebug-missing}

If there are no (more) answers, there is no proof to look at.  In this
case the goal is started again to record \emph{all} calls that were made,
including those that failed, with all their answers.  This also happens
if the goal raises an exception.  Below we use the correct version of the
above program, but without the first clause of \nopredref{insert}{3}.

\begin{code}
?- ddebug(isort([2,1],L)).
% No more answers
% Recording all calls
% All calls and answers of the query.  Predicate: isort.pl:1
isort([2, 1], _) :-  % failed
    [1] isort([1], _).  % failed
Browsing the query: % Wrong
% All calls and answers of goal 1.  Predicate: isort.pl:1
isort([1], _) :-  % failed
    [1] isort([], _),  % 1 answer
    [2] insert(1, [], _).  % failed
Should this fail?  (c)orrect, (w)rong, (i)nadmissible call
Judging goal 1: % Wrong
% All calls and answers of goal 1.1.  Predicate: isort.pl:1
isort([], _).  % 1 answer
% Answers
    (1) isort([], [])
Are the answers correct and complete?
  (c)orrect, (w)rong, (i)nadmissible call
Judging goal 1.1: % Correct
% All calls and answers of goal 1.2.  Predicate: isort.pl:6
insert(1, [], _).  % failed
Should this fail?  (c)orrect, (w)rong, (i)nadmissible call
Judging goal 1.2: % Wrong
% All calls and answers of goal 1.2.  Predicate: isort.pl:6
insert(1, [], _).  % wrong, failed
% Found the bug
% This call is wrong, but the calls it makes are correct.
% A clause of this predicate is wrong or missing.
Found the bug.  Browsing goal 1.2: % Quit
false.
\end{code}

\noindent
The goals are now shown as they were called.  Here, \emph{correct} means
that all answers are correct \emph{and} that no answer is missing.

A proof does not show everything an answer depends on.  Examples are a
condition of an if-then-else that failed, \exam{\Snot Goal} and findall/3.
If such a goal may be the cause, \program{ddebug} tells to use the command
\const{s}.  This records all calls that were made to prove the goal.

\subsection{Browsing}
\label{sec:ddebug-browse}

There is no need to judge goals.  One can also browse the goals in any
order to understand an answer.  The commands are single keys.  Type
\const{?} to get the commands that make sense for the current goal.

\begin{center}
\begin{tabular}{lp{0.7\linewidth}}
\hline
\bf Key & \bf Action \\
\hline
\const{c}, \const{w}, \const{i} & Judge the goal as correct, wrong or
				  inadmissible \\
\const{u} & Undo the last verdict \\
Up, \const{k} & Go to the caller \\
Down, \const{j} & Go to the first goal \\
Left, \const{h} & Go to the previous goal of the same clause \\
Right, \const{l} & Go to the next goal of the same clause \\
\const{1}-\const{9} & Go to the goal with this number \\
\const{d} & Go to a goal, asking for the number \\
\const{t} & Go to the query \\
\const{g} & Show the goals that lead here (backtrace) \\
\const{/} & Find a goal below this one that contains some text or matches a pattern (see \secref{ddebug-find}) \\
\const{m} & Show more goals and answers \\
\const{s} & Show all calls made by this goal, including failed ones \\
\const{v} & Go to the proof of an answer \\
\const{V} & Show the variables of the clause \\
\const{F} & Toggle showing large terms that appear more than once only
	    once \\
\const{e} & Edit the source \\
\const{L} & List the source \\
\const{n} & Ask for the next answer of the query \\
\const{b} & Run a nested toplevel \\
\const{a} & Abort \\
\const{q} & Quit.  This accepts the answer that is being shown \\
\hline
\end{tabular}
\end{center}

If the program runs in the Epilog terminal, the output has links.  The
number before a goal goes to this goal, the goal itself opens the source
where it is called and the verdicts below a question judge the goal.  Use
Control-click (MacOS: Command-click) to follow a link.

\subsection{Finding goals}
\label{sec:ddebug-find}

The command \const{/} of ddebug/1 and the field above the goals of gddebug/1
find goals.  If one types plain text, this finds the goals that contain this
text when printed.  White space is ignored and, if the text has no upper case
letters, so is case.  Otherwise the text is a prefix followed by a Prolog term
that is compared to the goal.  The prefix is one of

\begin{description}
\definition{\const{=}}{Find goals that unify with the term.}
\definition{\const{==}}{Find goals that are equal to the term.  As the variables
of the term are not the variables of the goal, this only finds ground goals.}
\definition{\const{=@=}}{Find goals that are a variant of the term, i.e., that
have variables at the same places.}
\end{description}

The module of the goal is ignored unless the term is \arg{Module}:\arg{Goal}.
In that case \arg{Module} is the module that defines the predicate.  The term
may be followed by a condition.  For example, this finds calls to member/2 on
a list that has more than 1,000 elements:

\begin{code}
= member(_,L), length(L,N), N > 1000
\end{code}

The condition is called after unifying the term with the goal.  It runs in the
module of the toplevel.  Only its first solution is used and the goal does not
match if this solution instantiates the goal.  So, the above does not find
partial lists.  A condition that raises an error because the goal is not
sufficiently instantiated or has arguments of the wrong type is false.  Other
errors, such as an unknown procedure, stop the search and are reported.  Note
that the goals in the proof of an answer are instantiated by that answer.  Use
\const{s} to see the goals as they were called.

Text that starts with white space or a longer symbol, such as \const{=:=}, is
plain text.

\subsection{Browsing in a window}
\label{sec:ddebug-gui}

If \pllib{xpce} is available, gddebug/1 is the same as ddebug/1, but shows
the goals in a window that is similar to the graphical debugger:

\begin{code}
?- gddebug(isort([2,1,3],L)).
\end{code}

The window shows a tree of goals, the source of the clause that was used to
prove the selected goal and the values of its variables.  Click a goal to
select it or use the arrow keys.  The icon tells whether the goal is true,
false, undefined (see \secref{WFS}) or raised an exception.  The icon of
goals for tabled predicates looks like a table.  Goals are coloured as in
PceEmacs, with the name of the predicate in bold.  The module is not shown.
Hover a goal to see it with its module.  The buttons tell their key.  The key
\const{n} asks for the next answer and, if there are no more answers, shows
all calls.  As in ddebug/1, \const{s} shows all calls made by the selected goal,
also if these are not part of the proof.  This adds a node \textsf{All calls} to the
tree.  Closing the window or using \const{q} accepts the answer that is
being shown.  This window only allows for browsing the goals.  Use ddebug/1
to find a bug by judging goals.

The source shows the clause that was used to prove the goal.  If there is no
such clause, e.g., because the goal failed, it shows what happened to the
clauses of the predicate.  Clauses whose head does not match the goal are
grey.  If a clause matches but gave no answer, the last goal that was called is
marked.  This is red if that goal failed.  It is marked as \emph{redo} if the
goal succeeded, but something after it failed.  Clauses that gave an answer
have their head marked.  The values of the variables are shown behind the line
where the variable first appears.  If a goal has no proof, this only shows the
values from calling the predicate and of goals that were called once and have
one answer.  In that case the results of the goals are also shown.  This text is
not part of the source.  Hover a variable or its value to see more of the value.
The tooltip of a variable without a value is \textsf{(unbound)}.
The popup menu opens the value in a window or copies it.  The key \const{v}
opens the value of the variable at the caret or, if there is none, the goal.  Use
\textsf{View goal} from the popup menu of a goal to see large arguments.  The line above the source tells what is shown.
Click \textsf{Called from} or use \const{c} to see the goal in the clause that
called it.  This is also shown if the predicate has no source, e.g., for
built-in predicates.

Type in the field above the goals or use \const{/} to filter the goals.  This
highlights the text in the goals that match and also shows the goals that
called them.  As large goals are abbreviated, the text may not be visible.  This
highlights each \const{...} that hides the text.  The menu left of the field tells how goals are compared and
inserts the prefix for a pattern.  See \secref{ddebug-find}.  A pattern is used
after hitting Return.  Return goes back to
the goals, keeping the filter, and Escape removes it.  Use \textsf{Filter
below this goal} from the popup menu of a goal to search only the goals below
it.  Note that we first see the \emph{proof} of an answer, which only holds the
goals that made it true.  After using \const{s} on a goal, the filter also searches
the calls made by this goal, such as goals that failed or were called by a
failure driven loop.  Likewise, the goals called by a tabled goal are searched
after going to this goal.

A program normally has many auxiliary predicates that only exist to implement
another predicate.  \const{K} or the first button left of the filter shows only
the goals of the other predicates, the \emph{key} predicates.  Goals between
these are hidden.  The key predicates are found from the source, starting with the
query: predicates that are exported or called from another file of the same
module, that are called through negation and that are used by more than one of
these.  Predicates that call each other are represented by one or more of them.
Predicates that only have facts are not shown.  This is most useful for programs
that use modules.

For programs that use tabling, \const{T} or the button left of the filter shows
only the tabled goals.  Goals between these are hidden.  The goals that decide
the result are opened, such as the undefined goals below an undefined goal and
the failed goals below a goal that failed.  If a goal depends on the negation of a tabled goal,
this goal is shown as \textsf{not} \arg{Goal} and the icon tells whether the
negation is true.  Each table is opened only once.  Other goals for the same
table are marked \textsf{seen}; click them to go to the open one.  \const{U}
shows only the tabled goals that are undefined, which shows the loops through
negation.  Use the same key again to show all goals.  The filter can be combined
with these.  It opens tables to find goals, up to a limit.

If a goal or one of its answers is undefined, \const{r} or \textsf{Residual
program} from the popup menu of the goal shows its residual program, i.e.,
the clauses for the tabled goals that make it undefined.  See
call_residual_program/2.  The program is shown in a PceEmacs buffer.  Each goal
has its own buffer, so one can compare them.

Two other entries of this menu show the predicate of the goal in its context.
\textsf{Show file call graph} opens the cross-referencer (see gxref/0) on the
call graph of the file that defines the predicate.  The predicate is marked with
a star.  For a large file this shows a summary in which the groups that hide the
predicate are opened.  \textsf{Show dependencies} shows what affects the predicate and what it affects.
For incremental tabling (see \secref{tabling-incremental}) this uses the
dependencies maintained for the tables of the thread that runs the goal.
For other tabled goals we find the tables and dynamic predicates that are used
by the table of the goal, directly or not, by running the clauses of these tables
again.  See table_dependencies/3.  Dashed red arrows are dependencies due to
negation, e.g., tnot/1.  Predicates with undefined answers are marked.  So, if a goal
is undefined, we can see the loops through negation.  As above, this can be
interrupted and asks for confirmation if creating the tables had side effects.

\subsection{What to be aware of}
\label{sec:ddebug-limits}

\begin{description}
    \definition{Side effects}
Goals may be started again, both for finding missing answers and because
large proofs are only partially kept in memory.  They run in snapshot/1,
so changes to the database are undone, and output is discarded.  If a
goal in a proof depends on, for example, reading input or changing a
global variable, ddebug/1 refuses to run it again.  See replay_hazard/2
for telling the system about user predicates.  If the query itself does
such things, ddebug/1 asks for confirmation before running it again to find
missing answers.  Use the option \term{mode}{proof} to never run the query
again.

    \definition{Trusted predicates}
Predicates that are defined in C or in a system or library module are
trusted.  We do not record how they work, but we do record the calls they
make to user predicates.  For example, the calls made by maplist/3 are its
goals.

    \definition{Tabling}
See \chapref{tabling}.  Going to a tabled goal runs its clauses again, using
the answers in the completed tables.  If tables depend on themselves or on
each other, the goal is explained using answers that were found before it.
This requires evaluating the goal once more, which is done in an engine using
its own tables (see \predref{proof_tables}{1}).
Going to \term{tnot}{Goal} or \term{not_exists}{Goal} shows the call to
\arg{Goal}, i.e., why it has no answers.

    \definition{Tables with modes}
See \secref{tabling-mode-directed}.  If the mode combines several results,
as \const{sum} and \const{lattice} do, going to an answer shows the results
that were combined.  If such an answer is wrong, a result may be wrong or
missing and Prolog continues with all calls made by the goal.  If the mode
selects a result, as \const{min} does, Prolog first looks at the proof of the
answer.  If this is correct a better result must be missing and Prolog also
continues with all calls.  If a table depends on itself and combining a result
twice matters, for example when counting paths, the answer may be reported, but
not explained.

    \definition{Undefined goals}
Goals that are undefined according to the well-founded semantics (see
\secref{WFS}) are marked \emph{undefined}.  Going to such a goal shows a
clause for which some goals are undefined and the others are true.  Following
the undefined goals leads to a loop through tnot/1.  If one judges an
undefined goal as wrong, Prolog asks whether it should be true or false.  If
it should be false, the cause is in the clause that is shown.  If it should be
true, Prolog continues with all calls made by the goal.  Goals that are
undefined because a table is incomplete due to a \jargon{restraint} are
reported, but not explained.

    \definition{Constraints}
Goals are shown using the values the variables have after completing the
proof.  Remaining constraints are shown below the goals.

    \definition{Threads and profiling}
Only the calling thread is recorded.  Recording cannot be combined with
profiling (\secref{profile}).
\end{description}

\subsection{Libraries for declarative debugging}
\label{sec:ddebug-libs}

The declarative debugger consists of several libraries that can be used to
write other tools for explaining or testing programs:

\begin{description}
    \definition{\pllib{prolog_ddebug}}
Provides ddebug/1 and ddebug/2.  See \secref{prologddebug}.

    \definition{\pllib{prolog_proof}}
Record how an answer was proved.  See record_proof/3 and
\secref{prologproof}.

    \definition{\pllib{prolog_proof_search}}
Record all calls and answers.  See record_search/3 and
\secref{prologproofsearch}.

    \definition{\pllib{prolog_table_dependencies}}
Find which tables depend on which other tables.  See table_dependencies/3 and
\secref{prologtabledependencies}.

    \definition{\pllib{prolog_diagnose}}
Uniform access to the above and finding bugs without a user, where another
program tells what is correct.  See dd_diagnose/4 and
\secref{prologdiagnose}.
\end{description}

The approach is described in ``On Feasibility of Declarative Diagnosis''
by Wlodek Drabent, \url{https://doi.org/10.4204/EPTCS.385.20}.
