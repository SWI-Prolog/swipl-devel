# Which part of the tree explains the result?

Status: study.  `dd_outline/4` and showing only tabled or undefined goals in
`gddebug/1` are implemented.  This uses the rules below to decide which goals to
_open_ (option `open(decisive)`).  It shows all tabled goals below a goal that is
open, so nothing is hidden if the rules are wrong.  Showing only goals for _key
predicates_ is implemented as well (2027-01-01), see below.

The tree of all goals is complete, but too large to read.  We want a small
tree that tells the user why the result is what it is.

## Tabled goals only

For programs that use tabling to define the problem (WFS), the tabled goals
are the concepts and the other goals are plumbing.  `dd_outline/4` skips the
latter.  Two things keep this finite and readable:

  - Open a table once.  Other occurrences refer to it.  Without this the
    tree of the DR-Prolog examples has millions of nodes.
  - Merge negation with its goal: `not overruled(...)`.

This is not enough if the program also uses tabling for plumbing, e.g., the
RDF rules of DR-Prolog: opening everything reaches the limit of 500 goals.

## Only goals that decide the result

Rules, where `not G` swaps true and failed:

| Result of the goal | Goals to keep below it                              |
|--------------------|-----------------------------------------------------|
| undefined          | the undefined ones                                  |
| true               | all; do not open the ones that are true themselves  |
| failed             | the failed and undefined ones, if some other goal   |
|                    | below it is true.  Else only the failed `not G`     |

The first rule is exact: the undefined goals are the body of the clause in the
residual program.  The rule for failed goals is a heuristic: if nothing below
the goal is true, there is no clause that came close and "there is no support
for this" is all there is to say.

Results for DR-Prolog (`tmp/explain/explain.pl`):

| Query                               | Result    | Goals |
|-------------------------------------|-----------|-------|
| `accept('IT1')`                     | failed    | 3     |
| `hasGun(a)`                         | true      | 4     |
| `hasGun(a)`, `--propagate`          | failed    | 5     |
| `publish(p1)`                       | undefined | 8     |
| `publish(p2)`                       | failed    | 12    |
| `accept('IT2')`                     | true      | 21    |
| `accept('IT2')`, `--propagate`      | failed    | 27    |

All of `accept('IT1')` is

    defeasibly(accept('IT1'))                failed
       definitely(accept('IT1'))             failed
       defeasibly(from('IT1',athens))        failed

Known weaknesses:

  - For `hasGun(a)`, `overruled(r4,hasGun(a))` is a leaf.  The interesting
    part is below it: `pacifist(a)` is ambiguous.  Nothing below
    `overruled/2` is true, so the rule for failed goals stops too early.
    `open(decisive)` also opens a failed goal if it is the only one, which
    solves this case.  It leaves a failed goal closed if there are several
    goals below it that all failed, e.g., the RDF rules.
  - `dd_outline/4` does not tell which goals belong to the same clause.  We
    need this to say "this clause failed because of this goal" and to drop
    failed goals from clauses that do not matter.
  - One program is not enough to conclude that the rules are good.

## Hide auxiliary predicates

Proposed by Jan (2026-12-31).  Implemented by `key_predicates/2` of
`library(prolog_key_predicates)` and the option `select(predicates(PIs))` of
`dd_outline/4`; `K` in `gddebug/1`.  The overview of the call graph
of a file hides predicates that only support another predicate.  P supports D
if all calls from the entry points of the file to P go through D, i.e., D
_dominates_ P.  The entry points are the exported and dynamic predicates and
those that are not called in the file.  See `file_dominators/2` in
`pce_call_graph.pl` (xpce).

In the tree we can use this as we use tabling: skip goals for auxiliary
predicates and show the goals they call, if these are not auxiliaries
themselves.  The auxiliaries are visible after expanding a goal, as in the
overview.

  - This does not need tabling, so it applies to programs such as `chat80`.
  - It adds little to showing only tabled goals, unless the auxiliaries are
    tabled.
  - The plain rule hides too much.  In `amb_metaprogram.pl` of DR-Prolog,
    `overruled/2` is only called by `defeasibly/1` and `defeated/2` only by
    `overruled/2`.  So `defeasibly/1` dominates both, while these are what
    explains the result.  Tabled predicates must thus not be auxiliaries.
    Possibly the same holds for predicates that (indirectly) call the
    predicate they support, but this also keeps `defeasibly_provable/1`.
  - It hides too little for predicates that are exported to be used in one
    other file, such as `supportive_rule/3` and `negation/2`.  This needs
    the dominators of the program rather than those of the file.
  - `file_dominators/2` is not exported and uses the model of the xpce tool.
    Done: the algorithm moved to `library(ugraph_dominators)`.

## Mutual recursion

Also proposed by Jan (2026-12-31), implemented as above.  Dominators do not hide
all auxiliaries of a loop: if a loop can be entered at two predicates, neither
dominates the other.  So, consider the loop (SCC of the call graph) as a unit
that is represented by one or more of its predicates and skip goals for the
others.

Not all loops are the same.  In DR-Prolog `defeasibly/1`,
`defeasibly_provable/1`, `overruled/2` and `defeated/2` are one SCC.  Hiding
all but one hides the explanation.  The difference is negation:

  1. Compute the loops using only calls that are _not_ below negation.  Now
     the only loop is `defeasibly/1` with `defeasibly_provable/1`.
  2. A predicate that is called through negation is an entry point, as is an
     exported one.  So `definitely/1`, `overruled/2` and `defeated/2` are not
     auxiliaries.
  3. A loop is represented by its predicates that are entry points or are
     tabled, here `defeasibly/1`.  If there are none, by the predicate through
     which it is entered.

By hand, this leaves `defeasibly/1`, `definitely/1`, `overruled/2` and
`defeated/2`, which is what we want, and it does not use that they are tabled.

`library(prolog_call_cycles)` computes the call graph and the SCCs without xpce,
also for all predicates that can be reached from a goal.  That graph is what we
need for exported predicates that are only used in one other file.  Its edges
hold the goal, which `library(prolog_auto_table)` uses to find calls through
tnot/1.  To check: how it reports calls through `\+` and not_exists/1.

Open: what to do with recursive goals for the predicate that represents the
loop.  For `defeasibly/1` each is a new question and must be shown.  For a loop
over a list, such as `isort/2`, one wants to see the first and expand it if this
is where the problem is.  Possibly: hide a recursive goal if its result is the
same (true, failed) and it was called without negation, but show the first
that failed.

### Results on two programs

Computed with a prototype (2026-12-31) from the call graph of a goal, without
running it.  All variants use the goal and the predicates that are called
through negation as entry points and handle loops as above.  They differ in how
they treat exported predicates.

| Exported predicates are entry points | chat80 (329) | DR-Prolog (29) |
|--------------------------------------|--------------|----------------|
| yes                                  | 79           | 14             |
| only if called from two other files  | 3            | 11             |
| yes, but hide predicates with only facts | 25       | 14             |

  - For `chat_process/2` of chat80 the last includes one predicate for each
    phase: `sentence/5`, `i_sentence/2`, `clausify/2`, `qplan/2` and
    `satisfy/4`.  The rest are mostly small helpers such as `conc/3`,
    `my_plus/3` and `terminal/5`.
  - The grammar is one loop of 30 predicates (`newg`) that is entered from
    `sentence/5`.  All of it is hidden, so this gives the phase that is wrong,
    but not the phrase.  Inside a phase we need something else.
  - Using the dominators of the whole program does not work for chat80, because
    most modules are used from one place.  It hides all phases.
  - For DR-Prolog all variants keep `defeasibly/1`, `definitely/1`,
    `overruled/2` and `defeated/2` without using that they are tabled.
    The other predicates are the access to the theory, e.g.,
    `supportive_rule/3`.

So, exported predicates that have rules are good candidates.  `key_predicates/2`
implements this (third row).  For `chat_process/2` the tree now opens with the
phases.  Notes:

  - This depends on the program using modules or several files.  For a program
    in one file without exports only the query and predicates called through
    negation remain, and the window tells there is nothing else to show.
  - It uses the static call graph, so predicates that are only reached by a
    call we cannot see in the source are not shown.
  - Goals inside goals that hide their calls, such as findall/3, are only found
    after `s`, as for all goals.
  - Goals of untabled predicates are never marked _seen_: the same goal may
    have another proof.

## Programs that do not use tabling

There are no goals that we know to be the concepts.  Candidates that can be
computed:

  - Goals for exported predicates or that cross a module boundary.
  - Hide deterministic goals on data structures: library predicates and
    recursive calls of the same predicate (show the first only).
  - Goals that share a variable or subterm with what the user asks about.
    This is slicing: "where does this value come from?".

The last needs an objective from the user.  "Why is this true/false" is an
objective we always have, which is why the rules above work without asking.

## Using an LLM

An LLM can use the names of predicates and the comments, which is what the
rules cannot.  It should *select* from recorded goals and not write the
explanation from memory, so we can verify what it shows:

  1. Input: the source of the predicates, the objective and the tree
     produced by the rules above, including paths.  If there are no rules
     that apply, the top of the tree.
  2. It uses requests of `dd_request/3` to go into parts of the tree.
  3. Output: a list of paths, each with an optional remark.
  4. The window shows these paths and the goals above them, using the code
     for the text filter.  A path that does not exist is an error for the
     LLM.  All goals, results and bindings come from the recorded data.

This needs a request for `dd_outline/4` in `dd_request/3` and a way to send a
list of paths to the window of a thread.  Both can use the queue that handles
the requests of the user.

## Next steps

  1. Provide the clause of each goal in `dd_outline/4` and use this in the rule
     for failed goals.
  2. Try the rules on more programs: win/1 on larger graphs, the programs in
     `tabling.md` and OpenRuleBench.  Compare to what a user needs to see.
  3. Done for `chat80` and DR-Prolog, see _Results on two programs_.  Next:
     count the goals that remain in recorded trees.
  4. Done: `K` in `gddebug/1`.  Next: get experience and adjust the rules.
  5. Do the LLM experiment on a program without tabling, e.g., `chat80`.
