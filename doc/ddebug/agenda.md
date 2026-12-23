# Agenda

Status: agreed, 2026-12-23.

What we have: recorders for proofs and searches, finding the bug by asking
questions, and two users of this: `ddebug/1` in the terminal and the MCP
tools `target_ddebug_*`.  There is no GUI yet, only [a plan](gui.md).

All users share `library(prolog_ddebug_session)`.  A feature belongs there
unless it is about showing things.

## A. Tabling

*Goal*: explain answers of tabled predicates: true, false and undefined.
A tabled goal is a leaf when recorded and opened when the user goes to it.

  1. (*done*) Memoizing: tables that do not depend on themselves.
  2. (*done*) Recursion: find a proof that is not circular.
  3. (*done*) `tnot/1`.
  4. (*done*) Undefined answers (WFS).
  5. (*done*) Moded tabling.

Design: [tabling](tabling.md).  This is
mostly kernel work and independent of B-D.

## B. Terminal interface in Epilog

*Goal*: get the flow right: what do we show, what can one do next.  Cheap to
change, so we do this before the GUI.

  1. (*done*) Links (OSC 8) on children, callers, answers and verdicts.
     Locations already were links.  Uses `epilog:tty_link_hook/5`.  As
     `ddebug/1` is waiting for a key, a click sends the command to the
     terminal.
  2. (*done*) Links refer to a node by its path, so links in older output
     remain valid.  A verdict applies to the goal it was printed for.
  3. Use it on real bugs and adjust.  Candidates: go to the source
     automatically, less output for each step, a menu on a link with the
     verdicts.

The OSC 133 marks tell Epilog where prompts and output start.  They may be
of use to fold or skip older steps.

## C. GUI

*Goal*: the same flow with source and variables.  Steps 2-5 of
[the plan](gui.md).  Starts when B has settled the flow; the split of
`prolog_debugger` can be done before.

## D. Support by a model

  1. **The model runs the program.**  The model starts its own `swipl`,
     loads the program and uses the MCP tools.  Exists.  Next is to try it
     on real bugs and improve the descriptions and replies.
  2. **The model helps in the IDE.**  The user is debugging and asks about
     what is on the screen: a goal in `ddebug/1`, a frame in the tracer, a
     warning or a clause.  The model sees the user's process, may look
     further and may show things (open the source, go to a goal).

For 2, the user runs an agent such as Claude Code in an Epilog pane with an OS
shell (Jan).  This gives one window, while the agent deals with the
conversation, keys, providers and editing files.  The pane is a child of the
IDE, so we can tell the agent how to connect using its environment.  Needed:

  - An MCP server in the IDE.  A pane has its own terminal, so the server
    must use a socket rather than standard I/O.  Only for the user:
    local, with a secret that is passed to the pane.
  - A menu entry that opens the pane with the agent, connected.
  - Tools: what is on the screen, stack, variables, `ddebug` session, show a
    location or goal.
  - "Ask about this" on a goal, frame or warning types a question in the
    pane.  Epilog can already type in a terminal (`->inject`, `->send`).
  - Requests must run in the thread that is being debugged while it waits
    for the user.
  - What the agent may do without asking.

## Order

  1. B1-B2, and D1 on a few real bugs.  Both tell whether what we show is
     what one needs.
  2. A, in parallel with the interface work.
  3. C.
  4. D2.  Can start with `ddebug` sessions in the terminal and extend to the
     tracer after C.
