# Explaining answers of tabled predicates

Status: proposal, 2026-12-23.  Nothing is implemented.  Elaborates
[data collection](data-collection.md#tabling-and-wfs) and replaces its
section on stamps where they differ.

Tabled goals are now leaves of a proof.  We want to open them:

    table_proof(+Table, ?Answer, -Proof)

Proof is a normal node of `library(prolog_proof)`.  Its tabled children are
leaves again, so a proof is small and proofs share sub proofs.  Answer is an
argument because we explain one answer; a table may have many.  This interface
(proposed by Jan as `table_proof(+Table, -Proof)`) hides where the proof comes
from, so we can change our mind.

## Where does the proof come from?

  - **Record**: record while evaluating the table and store a proof with each
    answer.  Proofs may be discarded: abolish the table and evaluate it again.
  - **Regenerate**: run the clauses again when the user asks for the proof,
    getting the answers of tabled goals from the completed tables.

Regenerating works today, without changes to the kernel, for tables that do
not depend on themselves:

    fib(5,5) :- 5>1, 4 is 5-1, 3 is 5-2, fib(4,3), fib(3,2), 5 is 3+2.

It is wrong if they do.  For left recursive `path/2` with edges 1-2, 2-2 and
2-3, and for `a(X) :- b(X).  a(1).  b(X) :- a(X).` we get

    path(1,2) :- path(1,2), edge(2,2).
    a(1) :- b(1).      b(1) :- a(1).

These are circular.  In the second example each step is fine by itself.  When
the user opens `b(1)` it is too late: we should have explained `a(1)` by its
fact.  So we need to know in which **order** answers were found.

|  | Record | Regenerate, with order |
|--|--------|------------------------|
| Circular proofs | impossible: only the first derivation of an answer is kept, and it uses answers that existed | avoided by only using older answers |
| Which proof | the one that happened | the first one found, may be another |
| Suspension | the open part of the proof must be saved with each continuation and restored for each answer | not involved: completed tables do not suspend |
| Side effects in clauses | not repeated | repeated, subject to `replay_hazard/2` |
| Memory for each answer | 384 bytes (`path/2`), 1,544 (`fib/2`), on 40-79 for the answer itself | 4 bytes, which are now padding |
| Work for each question | none | at most evaluating the clauses of one variant |
| Answer subsumption | the values that were used | open: a premise may have been improved later |

The memory was measured as term size on the global stack; records are more
compact.

## Proposal

Regenerate, using order.  Users look at tens of answers out of possibly
millions.  Recording pays for all of them and needs the most delicate part of
the kernel, continuations, to know about proofs.  A proof that was made can
be stored with the table, so we find the same one next time.

If regenerating turns out to be too slow or too often blocked by side
effects, recording can be added behind the same interface.

## Steps

### 0. Know the table

A leaf holds the goal *after* it was answered: `path(1,2)`, while the table is
for `path(1,_)`.  There may also be a table for `path(1,2)`, with another
history.  The leaf must therefore refer to its table.  The field for the clause
is not used for leaves.

### 1. Memoizing

`table_proof/3` from completed tables, for programs without recursion through
tables, and the same for "why is this not an answer": record a search of the
clauses.  This works today:

    path(1,A), edge(A,9)  [failed]
      path(1,_)  => path(1,2), path(1,3), path(1,1)
      edge(2,9) [failed]  edge(3,9) [failed]  edge(1,9) [failed]

Points to deal with:

  - Run the clauses for the *variant* and compare with the answer
    afterwards.  Running them for the answer calls other variants, which
    creates tables that the program did not make.
  - Detect that a proof depends on itself and say so, until step 2.
  - Tables that were changed or abolished, and data that changed since.
  - `ddebug/1`, sessions and the MCP tools follow if the leaves get children.

### 2. Recursion

Give each answer a 32 bit stamp when it is added.  While regenerating the
proof of an answer, tabled goals only return answers with a lower stamp.

  - The stamp needs the nodes of the answer trie.  These are discarded after
    compiling an answer trie, and restoring them does not restore stamps.  So
    we need a flag that keeps the nodes.
  - Tables made without the flag must be evaluated again.  Abolishing a single
    table is not enough: other tables that were completed with it still
    have answers derived from it, which brings the circular proofs back.
    Either abolish all tables or, better, evaluate in a separate, empty set
    of tables.  Then the tables of the program are not touched and we only
    evaluate what the goal needs.  To be verified; the private tables of a
    thread are reached through one pointer.  Shared tables are different.
  - *False* answers need no order: "depends only on itself" is a valid reason
    for being false.

### 3. tnot/1

`tnot(G)` is true because G is false, so its explanation is a search, as in
step 1.  In a proof it is a leaf that opens as a search node; in a search,
`tnot(G)` that failed opens as a proof of G.

Order matters here as well: "p is true as q is false" and "q is false as p is
true" explains nothing.  The stamp for q must be the moment it is *found* to be
false.  That can be before its table is completed, if both are completed
together.  This corrects data-collection.md, which uses completion.

### 4. Well-founded semantics

Three truth values, hence three explanations:

| Truth | Explanation |
|-------|-------------|
| true  | as above.  The stamp is set when the answer becomes unconditional, which may be after it was added |
| false | as above, where each clause has a false goal |
| undefined | for each clause no false goal and at least one undefined goal |

The conditions are available: `call_residual_program/2` gives for `win(4)`

    win(4) :- tnot win(5).
    win(5) :- tnot win(4).
    win(5) :- tnot win(6).
    win(6) :- tnot win(5).

Asking questions needs a third verdict.  The user expects true, false or
undefined; a goal is wrong if its truth value is not the expected one.  Now
`record_proof/3` does not tell that `win(4)` is undefined.  That must be
fixed first, as it presents an undefined answer as proved.

## Tests

For all tabling and WFS tests: each answer has a proof, following it always
ends, and re-checking the proof step by step gives the same truth value.
Then seed bugs by mutation, as we did for normal programs.

## Not included

Shared tables that are completed by another thread, monotonic tabling, and
incremental tables that are re-evaluated (an answer that is kept needs a new
stamp).

## To decide

  1. Regenerate or record?
  2. Evaluate again in separate tables or abolish?
