# Browsing recorded runs in the GUI tracer

Status: agreed as a start.  Step 1 is done: `library(prolog_ddebug_session)`
and `dd_bindings/2`.  Step 2 is done: class `prolog_execution_view`.
Step 3 is done: `gddebug/1`.

Added to step 3 (2026-12-31):

  - **Filter** above the goals, also for a sub-tree.  `dd_filter/4` finds the
    goals in the thread that is debugged.
  - **Patterns** (2027-01-01) in the filter and for `/` in `ddebug/1`: a prefix
    `=`, `==` or `=@=`, a term and optionally a condition.  See `dd_query/3`.
    The prefix is part of the text, so this works the same in both tools.  A
    menu left of the field shows and inserts the prefix.  Only the debugged
    thread can compare goals, as the window only has their text.  So, the
    descriptions of the goals tell whether they match.  Patterns are used after
    Return because running half of a condition may be wrong or dangerous.
  - **Goals for key predicates only** (`K`), **tabled goals only** (`T`) and **undefined tabled goals only** (`U`).
    See `dd_outline/4` and [explain.md](explain.md).
  - **Residual program** of an undefined goal, in a PceEmacs buffer in Prolog
    mode, one for each goal.  See `dd_residual_program/2`.
  - **Other tools** (2027-01-01) from the popup of a goal: the call graph of
    the file in the cross-referencer and, for tabled goals and incremental
    predicates, the dependency graph.  For tables that are not incremental, the
    debugged thread finds the dependencies using `table_dependencies/3`. The
    viewer shows this graph instead of the IDG of a thread, with negative
    dependencies and undefined answers.  Side effects are only known if the
    tables were created while recording.  Both mark the predicate.  The descriptions of the goals
    have the predicate, because selecting a goal to open the popup makes the
    debugged thread busy.

The terminal version, `ddebug/1`, shows goals.  The GUI adds what a
programmer looks at: the source, with the clause, the goal and the values
of its variables.  This plan gives the GUI tracer a mode that shows a
*recorded* run.  It looks and feels like the tracer, but one can go in any
direction and nothing is executed.

## What the user sees

The debugger pane with its three views, a tool bar for this mode and a
line that asks the question.

    +--------------------------------------------------------------+
    | [up][down][prev][next] [correct][wrong][inadmissible][undo]  |
    | Is this correct?  insert(3,[1,2,4],[1,2,3,4])                |
    +------------------------------+-------------------------------+
    | Bindings                     | Goals                         |
    |   X  = 3                     |  isort([3,1,2,4],...)   wrong |
    |   T  = [2,4]                 |   > insert(3,[1,2,4],...)     |
    |   R  = [2,3,4]               |     isort([1,2,4],...)     ok |
    +------------------------------+-------------------------------+
    | Source                                                       |
    |   insert(X, [H|T], [H|R]) :- X > H, insert2(X, T, R).        |
    +--------------------------------------------------------------+

  - **Goals** replaces the call stack: a tree with the path to the current
    node opened.  Nodes show status and verdict.  Children are created
    when a node is opened, which may run a goal again.
  - **Source** shows the clause, with each goal of the body marked by its
    result: succeeded, failed, raised or not reached.  Clicking a goal goes
    to its node.
    Implemented: the clause of a proof.  For a call, the predicate, where
    `dd_clauses/4` tells what happened to each clause.  `c` switches to the
    call and back.  Not yet: marking all goals of the clause and clicking them.
    The bindings and, for calls, the results of the goals are behind the lines,
    using the xpce class `annotation_fragment`.
  - **Bindings** have no window (Jan, 2027-01-01).  The values are behind the
    lines.  Hovering a variable or its value shows more and the popup opens
    the value in the term viewer.  Large arguments of a goal without source are
    available from _View goal_ in the popup of the tree or `v`.
  - **Question line**: the text of the terminal version, and the bug if we
    found it.

## Reusing the tracer

Based on reading `packages/xpce/prolog/lib/trace`.

| Part | Now | For recorded runs |
|------|-----|-------------------|
| `prolog_source_view` | `->show_range` with file, range and style | as is |
| `prolog_bindings_view` | `->bindings` takes a list `[Name:Arg=Value]` | not used, see `prolog_value_annotation` in `recording.pl` |
| `prolog_stack_view` | nodes hold an integer frame reference | new tree view |
| `prolog_button_dialog` | a fixed set of buttons | make the set a method |
| `prolog_debugger` | layout, menus, waiting for an action, thread | split, see below |
| settings, portray, edit, term viewer | | as is |

There are about 60 calls to `prolog_frame_attribute/3,4` in this
directory.  Making recorded nodes look like frames behind this predicate
seems attractive, but many attributes (`pc`, `parent`, `hidden`,
`has_alternatives`, choice points) have no good equivalent, and the
buttons that control execution have no meaning.

**Proposal**: split `prolog_debugger` into

  - `prolog_execution_view`: the layout, source, bindings, menus, settings,
    waiting for an action and handling the thread.
  - `prolog_debugger`: the live tracer.  Behaviour does not change.
  - `prolog_recording_view`: recorded runs.

To the user it is a mode: both open as a tab in the window of the thread
that is debugged.

## Where the data lives

  - A proof is a term on the stacks of the thread that recorded it.  It is
    large, cyclic (nodes refer to their parent) and shares variables with
    the goal.  Copying it to the thread of the GUI is not an option.
  - A search is outside the stacks, but expanding a node runs a goal.
    This must be done in the original thread, to see its thread-local
    predicates and global variables and to keep the GUI responsive.

So we do what the tracer does.  The debugged thread waits for an action
and answers requests using `in_debug_thread/2`.  It keeps a table of nodes
and the GUI only has integer handles.  A request returns what must be
shown for a node in one message: goal as text (limited), status, verdict,
location and the number of children.

Expanding may take long.  Requests that may run a goal need a time limit
and a button to stop.

The logic to move, judge, undo and find is in
`library(prolog_ddebug_session)`.  It has two layers.  The first is a term
that holds the current node and verdicts, which is used by the terminal
version.  The second is a _shared session_: an integer that refers to an
engine that holds the recorded goal.  `dd_open/4`, `dd_request/3` and
`dd_close/1` control it and reply with a dict that only holds (limited) text
and numbers.  The GUI uses the stacks of the debugged thread
rather than an engine.  The engine does not see the global variables
of the thread that created it, and sees the thread-local predicates of the
thread that sends the request.

## A model as user (MCP)

A model needs the same as the GUI: nodes it can name and replies in text.
Paths (`2.s.1`) are readable and remain valid.  Uses:

  - **The model as oracle**.  It reads the source and documentation and
    judges the goals.  As the number of questions is small (about 30 for
    18 million calls), this fits in a conversation.
  - **The model as assistant**.  The user browses in the GUI and asks for
    advice on the current question.  Both use the same session, so the
    model sees what the user sees and can move the view.

A model may judge wrong, which leads to the wrong bug.  Verdicts must
therefore have an author and can be reviewed and undone.  For the
assistant, the verdict of the model is a proposal that the user confirms.

The server is in the `mcp` pack, branch `ddebug`.  Its `target_toplevel` server runs
the program in a child process, which is what we want: the model can kill
it if a goal does not terminate.  Tools, all thin wrappers:

| Tool | Calls |
|------|-------|
| `target_ddebug_open` | `dd_open/4` with a goal |
| `target_ddebug_move` | `move(path(Path))`, `next` |
| `target_ddebug_judge` | `judge(Verdict, Reason)`, `undo` |
| `target_ddebug_find` | `find(Term)` |
| `target_ddebug_close` | `dd_close/1` |

Running a goal has its side effects.  This is not different from the
existing `target_send` tool.

## Bindings

The recorder keeps goals, not the variables of a clause.  They follow from
unifying the head of the clause with the goal and each goal in the body
with the child that was called there.  A prototype gives:

    hs(X, Y, Z) :- S is X+Y, ( S > 2 -> half(S, H) ; H = S ),
                   T = f(H), out(T, Z), \+ bad(S, _Q).

    ?- hs(1,2,_).      X=1  Y=2  Z=1  S=3  H=1  T=f(1)

None of `S`, `H` and `T` is in the goal.  Limits:

  - A variable that only appears in inlined goals (unification, or
    arithmetic if the flag `optimise` is set) remains unbound.  The
    unifications on the path that was taken can be done as well.
  - For a call from a search, the children belong to different clauses and
    answers.  We first need an answer or a clause to look at.
  - These are the values at the *end* of the clause.  The search recorder
    also has the goal as it was called, so there we can show the values
    before and after each goal.  A proof has only the final values.
  - Without source, or if the source has changed, show the arguments as
    the tracer does.

This also needed a fix for the position of last calls that are compiled to
`i_tcall` or `i_lcall`, which were mapped to the first argument of the goal.

## Additional functionality

In order of value for the work, my judgement.

  1. **From recorded to live**: *Trace this goal* starts the tracer on the
     goal of a node.  This gives the details for the one call that
     matters.  Uses `replay/4`, so it checks hazards.
  2. **From live to recorded**: a button in the tracer that records the
     goal at the call port and shows the result.  An alternative to
     "skip", which tells *that* it failed, but not why.  The goal runs
     again if the user continues, so side effects need care.
  3. **Results in the source**: the marks described above.  Also shows the
     clauses that were tried and why they failed.
  4. **Where does this value come from?**  Select a variable or subterm and
     go to the goal that bound it.  Mercury has this as _subterm
     dependency tracking_ and uses it to ask fewer questions.  To read
     first: MacLarty et al. (AADEBUG 2005), not yet in
     [literature](literature.md).  In search mode we compare the goal at the call and at the
     answer.  In a proof this needs the call as it was made.
  5. **Overview**: the number of calls below each node as a chart, using
     `library(plot/hierarchy_chart)`.  Helps for large runs.
  6. **Make a test**: write the verdicts as plunit tests.  A goal judged
     wrong becomes a test for the fixed program and correct ones protect
     against regressions.  Both can serve as oracle for the next session.
  7. **Step back and forth** through the run in the order of execution.
     The recorder has the order of the calls, but not when a call exited
     or was retried.  This needs a sequence number for each answer.

## Steps

Each step is useful by itself.

  1. **Session** used by the terminal version, bindings of a node and the
     position of last calls.  No GUI.  *Done*.
     **MCP tools** in the `mcp` pack.  *Done* for the model as oracle.
     Sharing a session with the GUI needs step 4.
  2. **Split `prolog_debugger`**.  No visible change.  Test: the existing
     xpce tests, and using the tracer.  *Done*.  A subclass of
     `prolog_execution_view` defines `<-create_buttons`,
     `<-create_navigator`, `->quit`, `->refresh_bindings` and
     `->copy_goal`.  A subclass of `prolog_button_dialog` defines
     `<-button_specs`.
  3. **`prolog_recording_view`** with goals, source and bindings, started
     using `gddebug/1`.  Browsing only.  *Done*.  This is a navigator for
     `ddebug/2`, see the options `navigator` and `confirm`.  The debugged
     thread owns the session, waits as the tracer does and serves requests
     from the window.  Goals are identified by their path.  A request from
     a model can use the same queue.
  4. **Diagnosis**: verdicts, question line, answers and going from proof
     to search.
  5. **Results in the source**, *Trace this goal* and *Record this goal*.
     After this it is complete enough for daily use.
  6. Origin of values, overview, tests and stepping, as needed.

Steps 2-5 are in the xpce package.  Tests run without a display, driving
the view by calling its methods, as `test_tool_panes.pl` does.  Looks and
mouse handling are checked under Xvfb.

## Risks

  - Splitting `prolog_debugger` touches code that is hard to test
    automatically, notably with threads.  That is why it is a step by
    itself.
  - Goals with very large arguments: always send limited text.  Get the
    full term only for the term viewer.
  - Two users of one thread: the live tracer may be started from a
    recording (*Trace this goal*).  The recording must wait, as nested
    breaks do.

## Questions for Jan

  1. Split into a common superclass, or a separate tool that only shares
     the windows?  The latter does not touch the tracer, but duplicates
     menus, settings and handling threads.  I propose the split.
  2. Is it fine that `gddebug/1` blocks the thread until the user is done,
     as the tracer does?  I propose yes: expanding nodes needs the thread.
  3. Which of the additional functions do you miss, and is the order
     right?
