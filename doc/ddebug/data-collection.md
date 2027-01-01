# Collecting data for declarative debugging

Status: proof mode, including the budget and expansion, is implemented in
`src/pl-ddebug.c` and `library(prolog_proof)`.  The remainder is design.
Claims that still need a prototype are listed under
[To verify](#to-verify).

## Summary

  - **One recorder on the profiler hooks**, with its own node type.
  - It maintains a stack of *open calls* on the global stack.  That
    solves last-call optimisation, GC, stack shifts and backtracking.
  - **Proof mode** also keeps the finished calls on the global stack.
    Backtracking discards them; what remains is the proof tree.
  - **Search mode** copies calls and answers off the stacks, so they
    survive backtracking.  Used for one call and a limited piece at a
    time.
  - **Tabled calls are leaves** in both.  Their explanation comes from
    the tables, for which we add a 32 bit stamp to each answer.
  - What is not kept is obtained by running a goal again.

## Why these constraints

Best of 5 runs, seconds, pinned CPU.  `profile` is the profiler with
port counting disabled, the cheapest existing user of the hooks.

| Program | plain | profile | debug mode | M calls/s (plain) |
|---------|------:|--------:|-----------:|------------------:|
| nreverse | 0.060 | 0.108 (1.8x) | 0.390 (6.5x) | 166 |
| zebra | 0.094 | 0.112 (1.2x) | 0.213 (2.3x) | 31 |
| queens_8 | 0.229 | 0.321 (1.4x) | 0.860 (3.8x) | 58 |
| browse | 0.030 | 0.044 (1.5x) | 0.221 (7.4x) | 64 |
| chat_parser | 0.169 | 0.325 (1.9x) | 0.541 (3.2x) | 45 |
| json | 0.488 | 0.563 (1.2x) | 1.765 (3.6x) | 47 |

With the tracer and a hook that does nothing, small runs take 12-25x the
plain time; ddebug takes 40-110x (single runs of 1-3 ms, so only the
order of magnitude counts).

  - The hooks are cheap enough.  The tracer is not, and debug mode
    already costs more than we want before recording anything.
  - Keeping everything is impossible.  At about 120 bytes per finished
    call (below), nreverse fills the default 1 GB of stacks in 0.3 s.

## The hooks

All are reached only if `LD->alerted` is set, so there is no cost when
not recording.  In this state I_CALLLIGHT also falls back to a normal
call.  "Coverage" are the hooks of the coverage tool at the same places.

| Event | Existing site | Recorder |
|-------|---------------|----------|
| call | `depart_alerted`: `profCall()` | push open call |
| clause selected | `i_enter_alerted`, I_EXITFACT: `Coverage(UNIFY_PORT)` | set clause of open call |
| exit | `exit_profile`: `profResumeParent()` | close calls down to the parent |
| backtrack | `deep_backtrack`: `profFail()` | search mode: fail calls |
| definition replaced (autoload) | `profSetHandle()` | update predicate |
| call from C | `PL_open_query()`, I_EXITQUERY | as call and exit |
| continuation | `pl-cont.c`: node set to NULL | see tabling |
| exception | none | **new**: search mode, mark calls as raised |

Changes to the existing code:

  1. `Profile(g)` dispatches on a mode: profiler, proof or search.
     Recorder and profiler exclude each other, because both use
     `prof_node` in frames and choice points.
  2. `depart_alerted` passes the **PC of the call**.  For a last call the
     frame has been reused and only the PC register still points into the
     calling clause, until `depart_alerted` overwrites it.
  3. The exit hook is told whether the exit was deterministic.

## Open calls

LCO destroys the parent frames we need, so the recorder has its own
stack: a linked list of terms on the global stack.

    '$proof'(Goal, Module, Clause, PC, Children, Previous, Parent, Info, Id, Size)

  - `Goal` is built from the arguments in the frame.
  - `Id` is the number of the call since recording started.
  - `Clause` is a clause reference, set when the clause is entered.  This
    needs no trailing: once a clause is entered we cannot get back to a
    previous clause of the same call.  A raw pointer is not safe, as
    clause GC only considers predicates that are active.
  - `Previous` is the last finished sibling at the time of the call.
  - `Info` holds the depth and flags (trusted, leaf).
  - The state is a term `'$proof_state'(Open, Tip)`: the current open
    call and its last child.  It is assigned with trailing, so
    backtracking restores it, whatever caused it.  A state that is newer
    than the last choice point is updated in place.

**Frames hold a depth, not a pointer.**  `prof_node` is a union and holds
the depth of the open call of the frame if the flag `FR_PROOF` is set.
At an exit to a parent frame with depth D, all open calls deeper than D
have exited.  This is the logic of `profResumeParent()` and handles a
chain of last calls.  As it is a number, GC and stack shifts need not
know about it.  ddebug uses the frame reference instead and attaches
calls to the wrong parent when a frame address is used again.

**Which calls get an open call.**  *Trusted* predicates are those defined
in C and those in system and library modules.  A predicate property to
change this is still to be added.

  - A trusted predicate called by user code is recorded as a leaf.
  - Calls made by its implementation are not recorded.
  - User goals it calls are recorded below it.  So `maplist(foo, L)` has
    the foo/2 calls as children: the wrong clause can only be there.

A frame that is not recorded copies the depth of its parent, as the
profiler does for `P_NOPROFILE`.

## Proof mode

An open call and a finished node are the same term.  An exit only sets
`Children` to the tip and makes the node the new tip.  `Children` is the
last child, which links to the others through `Previous`.  This
assignment is trailed if there is a choice point: after backtracking the
value is not used, but GC must not find a pointer into discarded stack.

  - Failure needs no action.  Failed branches vanish with the stacks.
  - Goals are not copied.  At the end each node is an instance of the
    clause used, instantiated by the whole computation.  That may be more
    specific than at the exit, but it is still a consequence, and it is
    what must be judged for wrong answers.
  - Size: 11 cells plus arity+1 for the goal; 120 bytes for arity 3.
    Kept goals also keep alive terms
    that would have been garbage; this can dominate and is not
    predictable.

**From node to source.**  `Clause` and `PC` give the source location of
the call through `library(prolog_clause)`.

**Failed conditions are found from the PC.**  Example:

    1  c_ifthenelse(2,10)
    5  i_call(ok/1)
    14 l_nolco(5)            % start of else
    19 i_lcall(mk/1)

A child called from PC 19 proves that the condition failed.  Without a
child in the else branch: no finished child from the condition tells the
same, and conditions that only use inlined tests are evaluated again.
So no hooks are needed in the control instructions.  The node gets a
child *failed(Condition)*, expanded in search mode when asked for.
`\+ G` is handled the same way.

**All-solution predicates.**  `findall/3`, `forall/2`, `aggregate_all/3`,
... are trusted with the additional kind `solutions`.  Their children are
the answers of the goal *and* the claim that there are no more.  In proof
mode these are gone, so the node is expanded in search mode.  If the
goal is not ground at the call we copy it then, as later bindings would
change its meaning.

## Search mode

Records a call, all its answers and all calls below it down to a limit.
Implemented in `src/pl-ddebug.c`, `src/pl-ddsearch.c` (storage) and
`library(prolog_proof_search)`.  The data is stored in two arrays outside
the stacks, owned by a blob; links are 32 bit indexes.

    call:   goal (record), module, parent, clause+PC, first/last child,
            next, previous (answer of the preceding goal), first/last
            answer, number of answers, status, flags, depth, id,
            number of calls below that are not recorded
    answer: call, goal (record), clause, next, tip (answer of last goal)

  - `tip` and `previous` are the *contours* of Mercury: from any answer
    we can also walk its proof.  So a wrong answer inside a findall/3
    needs no second run.
  - The open calls are still the terms of proof mode on the global stack,
    which hold the index of the call.  So backtracking restores the
    current call and tip for free and choice points need no data.  The
    index is checked against `Id` as calls may be removed.
  - Goals are copied at the call and at each answer, unless the goal is
    ground.  *Not implemented*: store only the bindings, and do not copy
    terms above a size limit.  See [Measurements](#measurements).
  - The goal runs below a call to a predicate in a user module.  This call
    is the root.  It has the status and the answers of the goal, also if
    the goal is a control structure.
  - A failed condition, `\+ G` and `findall/3` in a proof are explained by
    `proof_search/2`, which runs the goal of the *parent* or the predicate
    itself in search mode.

**State of a call.**  Only a finished call says something about missing
answers:

| State | Meaning | Answers complete? |
|-------|---------|-------------------|
| failed | failed in the end, after 0 or more answers | yes |
| det | last exit left no choice point | yes |
| pruned | exited with choice points that were cut | unknown |
| raised | left by an exception | no |
| cut off | search limit reached | no |

`failed` needs no hook at the failure.  An exit sets `det` or `pruned` by
comparing the choice points to those at the call.  Backtracking makes all
calls that are open again active (`dd_redo()`), and a call that is still
active in the end has failed.  `dd_raise()` marks calls left by an
exception.

A call is thus `pruned` if it exited nondeterministically and we never
came back.  It matters for blame.  If the missing answer appears
when the child is run to its end, the child is right and the *clause
with the cut* is the culprit.

**Deterministic predicates.**  A predicate declared with `det/1` and a
goal called using `$/1` have exactly one answer, so an exit is complete
without asking.  Failing raises an error, as does calling a predicate
defined by `=>` rules of which none matches.  The call is then in state
*raised* and is wrong, or was called with wrong arguments.  Note that
`=>` says nothing about the number of answers: the body may fail or leave
choice points.  For other predicates that fail, the chain of failures can
be followed down before asking the first question.

**From missing to wrong.**  A goal may fail because one before it in the
clause gave a wrong answer.  That is the better diagnosis, as it leads to
a clause.  The `tip` and `previous` links give the answers left of the
failing goal, and the proof of each, without running again.

**Calls that never happened.**  Per clause tried, record how it stopped:
a child failed, an inlined unification or test failed, or a woken goal
failed.  Before blaming p, the analysis must check the remaining body
goals too (errata, see [literature](literature.md)).  Clauses whose head
does not unify are found from the goal without recording.

**Ask for the expected answer first.**  If the user can give the missing
answer A, run A instead of the original call:

  - *A fails.*  Search the tree of A, which is usually far smaller, and
    has fewer delays as more is bound.
  - *A succeeds.*  The logic is right, but the original call lost the
    answer.  The cause is control: a cut, a commit, a `var/1` test, a
    delay.  This deserves its own message, as no question about the
    intended meaning can find it.

## Collecting goals only

To find which tables and dynamic predicates a table depends on we run its
clauses again and only need the goals that are called.  Search mode is not
suitable: it copies all calls and answers and if these exceed the budget,
goals that are only called deep in the program are missing.  If the
`Search` argument of the root is a trie, `dd_call()` creates no nodes.  It
adds the variants of these goals to the trie:

  - Goals for tabled predicates, unless the implementation is called.
  - Goals for dynamic predicates, except for system and library ones.
  - `tnot/1` and `not_exists/1`, which tell that the goal is negated.

What is called by a tabled goal or negation is not collected.  Frames pass
this to the frames they call using `FRP_LEAF`.  This is used by
`library(prolog_table_dependencies)`.  Finding the 5,419 dependencies
between the 243 tables for `californiawine(_)` of `wine.P` (OpenRuleBench)
takes 2.3 sec; creating the tables takes 2.5 sec.  Using search mode, this
takes 16 sec and misses some of them.

## Scale: budget and expansion

  - **Budget in nodes** (`max_nodes(N)`, default 100,000), not a depth.
  - **Shedding.**  If the budget is exceeded, count the nodes per depth,
    choose the depth that keeps about half of the budget and cut below
    it.  A cut node keeps the number of calls below it.  Deeper calls are
    only counted from then on.  This finds a suitable depth in a single
    run, where Mercury needs statistics of an earlier one.  Each time
    halves the tree, so the total cost is linear.
  - The number of nodes is part of the state, so it is restored on
    backtracking.
  - Shedding only drops information, so it needs no trailing.
  - The goal and its direct children are always kept.  If these alone
    exceed the budget, it is not respected.
  - **Wide trees** (generate-and-test) defeat a depth limit.  In search
    mode a call keeps its first N answers and a count, and is marked as
    partial.  The number of calls cannot be limited that way.  If there
    are 10 times more nodes than the budget, the search ends with a
    resource error.  What was recorded remains available and the open
    calls are marked as raised.  *Not implemented*: with an expected
    answer A, only keep children that unify with what A requires.
  - In search mode goals are copied, so a node costs its size: one for each
    512 bytes.  Without this, 20,000 nodes took 4.5 GB for the json
    benchmark, which passes long lists around.  Now this is 96 MB.
  - Search mode sheds in the same way.  Calls that are open and too deep
    must stay until they exit.  Calls that fail are never seen again, so
    calls that are not recorded are counted at the call where we cut.
  - Sizes of cut trees allow divide-and-query without expanding.

**Expansion** of a cut node: run the goal of the node, instantiated as in
the answer, and record it.  Correct for logical code, but it may find
another proof.  The answer must be a variant of the original.  In search
mode the status, number of answers and the answers must be the same.  If
the call was pruned we stop at its last answer, as asking for the next
may not terminate.

An alternative that is not implemented is to run from the root to the
call with this `Id`.  This is exact if the program repeats itself.

Goals run inside `snapshot/1`, so changes to dynamic predicates are
undone, and output to `current_output` is discarded.  Dynamic predicates
that changed *during* the run are a problem: the goal sees the final
database.  The generation is available at each call and erased clauses
survive as long as a frame with an old generation is active, so running
in an old generation seems possible.

**Predicates that cannot be replayed** are flagged, with the reason:

| Reason | Example | Consequence |
|--------|---------|-------------|
| `database` | `assertz/1`, `retract/1` | undone by the snapshot, but the goal sees another database than in the first run |
| `global` | `nb_setval/2`, `flag/3` | could be saved and restored |
| `input` | `read/1`, `get_char/1` | the data is gone |
| `output` | `format/2` | harmless, but repeated: discard the output |
| `external` | files, sockets, processes, threads | gives another result, or changes something |
| `random` | `X is random(10)` | safe, may give another result |
| `unstable` | `get_time/1`, `X is cputime` | safe, may give another result |

These are predicate flags (`P_HAZARD_*`), set with `replay_hazard/2` of
`library(prolog_proof)`.  The last two are not side effects: running the
goal again is safe and is done by default.  If the result differs this is
an error.  Arithmetic functions report the hazard themselves.

  - A call that has a hazard marks all open calls, i.e., its parents.
    So failed calls count, and so do calls that are too deep to be
    recorded.  Walking up stops at a call that is already marked, which
    makes this cheap.
  - A declaration covers everything the predicate calls.  Otherwise
    `print_message/2` would make every program impossible to replay.
  - The hazard of writing depends on the stream: none for
    `format(atom(X), ...)`, `output` for the current output and
    `user_error`, else `external`.
  - By default a node with the hazard `global`, `input` or `external` is
    not expanded.  This raises a permission error with the reasons.

*Not implemented*: make `random` exact by saving the state of the random
generator (`random_property(state(S))`, about 2,500 bytes).  Saving it at
the start is enough for running from the root.  To run the goal of a node
we need the state at that call.  This can be found by running from the
root to the call with this `Id`, or by keeping the state at some calls.

*Not implemented*: keep the answers of `input` and `external` calls and
return these when running again.  This allows for expanding such nodes as
long as the calls come in the same order, which can be checked.

## Tabling and WFS

See [tabling.md](tabling.md) for the current proposal.

Tabled goals run as suspended and resumed continuations, so frames say
little about who called whom.  We do not need them: a completed table
*is* a search node, a call with all its answers.  The recorder makes a
tabled call a leaf that refers to its table, and does not record the
evaluation.

**Stamps.**  Take a counter and store its next value

  - in an answer, when it is added unconditionally or becomes
    unconditional by simplification;
  - in a table, when it is completed.

The first derivation of an answer can only use answers that were already
there, and negative literals of tables that were already complete.  So
all premises have a **lower stamp**, and following lower stamps cannot
loop.  This replaces the cycle check of PPDP 2000 and serves the purpose
of the heights in Souffle.  A `trie_node` has 36 bytes of fields, so on
64 bit machines there are 4 bytes of padding: a 32 bit stamp costs no
memory.

| Truth of A | Justification |
|------------|---------------|
| true | Run the clauses of the variant for A in proof mode, where tabled calls only return answers with a stamp below that of A.  The first proof found is the explanation; non-tabled predicates are recorded as usual. |
| false | A is not in the completed table.  Run the clauses for A in search mode; each fails on some goal.  A cycle of false tabled goals is a valid reason ("depends only on itself"). |
| undefined | The delay lists: the residual program of `library(wfs)`, reduced to the loop through `tnot`. |

This also covers what PPDP 2000 leaves open: programs that mix tabled
and normal predicates.

Consequences:

  - Compiled answer tries have no stamps, and nodes may be discarded
    after compilation.  With stamps enabled, keep the nodes and enumerate
    those.  Hence a flag, set before the tables are created.
  - Otherwise, or if the table was abolished: abolish and evaluate again
    with stamps.
  - Answer subsumption (`min`, `lattice`, ...): an answer is stamped on
    each update.  A premise may have improved after it was used, so the
    comparison is not exact.  Open.
  - Incremental tabling: answers kept by a re-evaluation need a new
    stamp.  Open.
  - An incomplete table (exception, abort) justifies nothing.

## Delays

A woken goal is called through `'$wakeup'/1`, below whatever predicate
happened to bind the variable.

  - **Proof mode: move it to where it belongs.**  The suspended goal is
    the *same term* as the argument of `freeze/2` or `when/2` (checked
    with `same_term/2`).  The recorder does not copy goals, so after the
    run the woken goal can be connected to the call that delayed it, for
    free.  This gives the proof tree of the program without coroutining.
  - **Pending goals** of a floundered answer are leaves.  The call to
    `freeze/2` or `when/2` is already recorded and has no woken goal
    connected to it.  A node with a pending leaf below it is searched
    first, see [literature](literature.md).
  - **Search mode: flag it.**  Per answer:
      - `woken`: a goal delayed before this call ran inside it (case i);
      - `pending`: a goal delayed inside has not run (case ii).

    A conservative version compares a counter of suspensions and wakeups
    at call and exit.  Neither flag set: the answers are exact.  Else
    Drabent's rules tell in which direction the node can still be used.
  - If a node is undecided: use the expected answer A, else run the call
    by itself with a time limit, else report *undecided*.

## Constraints

Solvers are trusted, so their propagation is not recorded.

  - *Wrong answers*: the constraints posted by the program are leaves of
    the proof, labelling is an ordinary trusted goal.
  - *Answers with constraints*: attributed variables are kept when goals
    are recorded, and shown as residual goals using `copy_term/3`.
  - *Missing answers*: a constraint that fails, when posted or when
    woken, ends the clause.  The culprit is a combination.  With the
    expected answer A: bind the variables to A and find the posted
    constraint that rejects it.  Without: remove constraints one by one
    until the rest no longer fails, which gives a minimal conflicting
    set.  This works for any solver and needs only the posted
    constraints, no explanations from the solver.

## Interface

    record_proof(:Goal, -Tree, +Options)     nondet, as Goal
    record_search(:Goal, -Call, +Options)    det
    proof_search(+Node, -Call, +Options)     det

    dd_kind(+Node, -Kind)                    proof, answer or call
    dd_goal(+Node, -Goal)
    dd_children(+Node, -Children, +Options)  expands if needed
    dd_clause(+Node, -Clause)
    dd_location(+Node, -FileLine)            clause or predicate
    dd_call_location(+Node, -FileLine)
    dd_call_locations(+Nodes, -Locations)    much faster for many nodes
    dd_property(+Node, ?Property)            trusted, cut, status(S), ...
    dd_hides_goals(+Node)                    depends on failed goals, etc.

    dd_next_question(+Node, +Children, :Judge, -Type, -Steps, +Options)
    dd_diagnose(+Node, :Oracle, -Bug, +Options)

These are in `library(prolog_diagnose)`.  Whether a node comes from a
proof, a search or (later) a table is hidden.  Navigator, viewer, agents
and search strategies use only these.  Not implemented: `trust(Specs)`.

**Diagnosis.**  `dd_next_question/6` takes the verdicts so far and tells
which node to ask next or what the bug is.  So a user interface only
stores verdicts.  Children are asked from left to right.  Hence, if a goal
is inadmissible, the goals before it are known to be correct and the
clause is wrong.  Trusted predicates are not asked, but their children
are, e.g., the calls made by `maplist/3`.

For a wrong node of a proof that calls `findall/3`, `\+` or has a
condition, all recorded goals may be correct while the cause is in a goal
that is not in the proof.  Then the diagnosis must continue in search
mode.  The navigator tells the user, who decides.

## Alternatives rejected

  - **The tracer** (ddebug): too slow, and debug mode changes the
    execution (no LCO).
  - **Program transformation** (online justification): needs all source,
    a second copy of the program, and care for cuts and meta-calls.
  - **A single full log** of all events, from which both trees follow
    (Mercury's annotated trace): copying all goals and answers is far too
    expensive in proof mode, which does not need it.  Search mode is this
    log, for a limited piece.
  - **Proof nodes outside the stacks**: GC would need them as roots, and
    backtracking must be tracked explicitly.
  - **Logging tabling events** (forest log): 70-80% overhead in XSB and a
    log as large as the computation, to derive what stamps give.
  - **Disabling LCO while recording**: needs memory for frames of
    predicates that we do not even record.

## To verify

In the prototype, before building on it:

  1. ~~Overhead of proof mode~~.  See [Measurements](#measurements).
  2. The effect of kept goals on GC time.  Shedding limits the number of
     nodes, not the size of the goals.
  3. ~~`depart_alerted` is entered more than once~~.  Handled: `FR_PROOF`
     tells that the call was recorded.
  4. ~~All ways to enter a clause pass a clause hook~~.
  5. The stamp argument for true answers in one SCC with simplification,
     by checking that every stamped answer of the tabling and WFS tests
     finds a proof.
  6. ~~Exits after an exception caught by `catch/3` in search mode~~.
     Handled: `dd_raise()`.

## Measurements

Proof mode, one tree per run, best of 5, pinned CPU.  The target was 3x.

| Program | runs | calls/run | plain (s) | proof (s) | |
|---------|-----:|----------:|----------:|----------:|--:|
| nreverse | 20,000 | 498 | 0.074 | 0.321 | 4.3x |
| zebra | 100 | 14,485 | 0.049 | 0.089 | 1.8x |
| queens_8 | 100 | 67,089 | 0.124 | 0.286 | 2.3x |
| browse | 5 | 389,727 | 0.031 | 0.098 | 3.2x |
| chat_parser | 80 | 75,720 | 0.160 | 0.331 | 2.1x |
| reducer | 40 | 21,452 | 0.023 | 0.045 | 2.0x |
| json | 1 | 828,467 | 0.035 | 0.044 | 1.3x |

This uses the default budget of 100,000 nodes.

**Scale.**  A Fibonacci program with one wrong fact, `bf(41,_)`:
197,995,506 calls, 8.4 s plain and 10.4 s recording (1.2x, single run).
Top-down search with an oracle needs 36 questions and 0.04 s, including
running goals again, and finds the wrong clause.  The global stack holds
4 MB; the stack limit is the default 1 GB.

**Search mode**, default budget.  Times in seconds.

| Program | calls | plain | proof | search |
|---------|------:|------:|------:|-------:|
| 8 queens, all solutions | 61,566 | 0.003 | 0.006 | 0.017 |
| nreverse, 400 elements | 80,601 | 0.000 | 0.002 | 0.313 |
| browse | 389,727 | 0.007 | 0.020 | 0.223 |
| chat_parser | 75,720 | 0.002 | 0.004 | 0.051 |
| json | 796,996 | 0.021 | 0.041 | 0.646 |
| Fibonacci (38) | 46,829,679 | 1.685 | 2.739 | 2.907 |

**Can we avoid copying goals?**  Search time if we leave out part of the
work.  This gives upper bounds, as the result is not usable.  No limit on
the number of nodes.

| Program | all | no copy at call | no copy at exit | no copies | also no ground check |
|---------|----:|----:|----:|----:|----:|
| nreverse | 0.363 | 0.261 | 0.166 | 0.051 | 0.005 |
| browse | 0.594 | 0.403 | 0.345 | 0.162 | 0.054 |
| chat_parser | 0.054 | 0.021 | 0.036 | 0.009 | 0.007 |
| queens_8 | 0.019 | 0.011 | 0.013 | 0.007 | 0.006 |
| zebra | 0.009 | 0.005 | 0.006 | 0.002 | 0.001 |

Data copied (KB), by how the call ended:

| Program | failed | det, one answer: call + answer | other: call + answers |
|---------|----:|----:|----:|
| nreverse | 0 | 52,634 + 102,698 | 0 |
| browse | 45,109 | 47,488 + 48,064 | 8,870 + 95,131 |
| chat_parser | 10,311 | 2,865 + 2,645 | 811 + 1,591 |
| zebra | 1,278 | 0 | 1,090 + 2,006 |

  - *Declared* determinism does not help here: none of these programs has
    `det/1` declarations and foreign predicates get small goals.  An exit
    without choice points tells the same at runtime.
  - A call that is det still needs its goal as it was called and its
    answer.  One copy of the two can be avoided, at best a factor two.
  - For calls that fail, the copy at the call is all there is.
  - *Promising*: store for an answer only the values of the variables of
    the call.  This avoids the second copy of all input arguments, also
    for calls with many answers.  Needs the variables of the goal, so the
    ground check becomes a full walk.
  - Neither changes that the cost is the size of the arguments for each
    call.  Limiting the budget by size does.

The programs do little more than calling, nreverse being the extreme.
Creating a reference to the clause for each call took 70% of the time of
nreverse; a small cache avoids this.
