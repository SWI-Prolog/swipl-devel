# Which part of the tree explains the result?

Status: study.  `dd_tabled/4` and showing only tabled or undefined goals in
`gddebug/1` are implemented.  The rules below are a prototype.

The tree of all goals is complete, but too large to read.  We want a small
tree that tells the user why the result is what it is.

## Tabled goals only

For programs that use tabling to define the problem (WFS), the tabled goals
are the concepts and the other goals are plumbing.  `dd_tabled/4` skips the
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
  - `dd_tabled/4` does not tell which goals belong to the same clause.  We
    need this to say "this clause failed because of this goal" and to drop
    failed goals from clauses that do not matter.
  - One program is not enough to conclude that the rules are good.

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

This needs a request for `dd_tabled/4` in `dd_request/3` and a way to send a
list of paths to the window of a thread.  Both can use the queue that handles
the requests of the user.

## Next steps

  1. Provide the clause of each goal in `dd_tabled/4` and use this in the rule
     for failed goals.
  2. Try the rules on more programs: win/1 on larger graphs, the programs in
     `tabling.md` and OpenRuleBench.  Compare to what a user needs to see.
  3. If this holds, add the rules as a third way to show goals.
  4. Do the LLM experiment on a program without tabling, e.g., `chat80`.
