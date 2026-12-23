# Explaining answers of tabled predicates

Status: steps 1 to 3 are done, including `ddebug/1`.  The remainder is a
proposal.  Elaborates
[data collection](data-collection.md#tabling-and-wfs) and replaces its stamps.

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

## Order from the answer tries

Answer tries preserve the order in which answers were added, also if they are
compiled.  This is not enough:

  - It is the order for each *node*.  Adding `a-1, b-1, a-2` gives
    `a-1, a-2, b-1`.
  - It says nothing about answers in different tables, such as `a/1` and
    `b/1` above.
  - Moded answers are updated in place.  In `sp(_,_,min)`, `sp(1,2,2)` is
    based on `sp(1,3,1)`, but comes before it.

## Links from continuations

Tabling suspends a goal that calls an incomplete table and saves its
continuation (*suspension*) with that table.  Completion takes a suspension
and an answer of the table and runs the continuation.  This either adds an
answer or suspends again on the next tabled goal.  So we know the pair

    (suspension, answer)

that led to each new answer *and* to each new suspension.  Following these
links back from an answer gives all answers from incomplete tables that were
used, in the order of the calls.

  - The proof is the first one found.  It cannot be circular, as a pair only
    has an answer that already exists.
  - Goals that called a *completed* table are not in the links.  They need
    not be: that table does not depend on ours.
  - We need no continuation to follow the links, only the source table, the
    answer and the previous pair.  That is a few words for each answer and
    each suspension.

Prototype: `delim/4` and `completion_step/1` were redefined in Prolog to
remember the pairs.  Results, for edges 1-2, 2-2, 2-3 and 3-1:

| Program | Links |
|---------|-------|
| `path(X,Y) :- path(X,Z), e(Z,Y)` | `path(1,2)`: none; `path(1,3)`: `path(1,2)`; `path(1,1)`: `path(1,3)` |
| `dd(X,Y) :- dd(X,Z), dd(Z,Y)` | `dd(1,3)`: `dd(1,2), dd(2,3)` |
| `o(X,Y) :- o(Y,X)` | `o(2,a)`: `o(a,2)`; `o(a,2)`: none |
| `a(X) :- b(X).  a(1).  b(X) :- a(X)` | `a(1)`: none; `b(1)`: `a(1)` |
| `w(X) :- mv(X,Y), tnot(w(Y))` | `w(1)`: `tnot(w(2))` |

Running the continuations *afterwards*, as monotonic tabling can do, does not
give this.  From the saved continuations of a monotonic `m/2`, `m(1,2)`
leads to `m(1,2)`: circular again.  It also only shows the goals after the
tabled call.  The value is in the link, made when the answer was added.

## Alternatives

| | Proof with each answer | Stamp for each answer | Links |
|--|--|--|--|
| Circular proofs | impossible | avoided by using older answers | impossible |
| Which proof | first | any | first, except for choices between other goals |
| Suspension | save the open proof with each continuation | not involved | a link to the previous pair |
| Memory for each answer | 384 bytes (`path/2`), 1,544 (`fib/2`), as term | 4 bytes | a few words |
| Side effects in clauses | not repeated | repeated, subject to `replay_hazard/2` | same |
| Work for each question | none | run the clauses for a variant, trying all older answers | run the clauses, where each tabled call has one answer |

**Proposal**: links, and create the proof from them by running the clauses
when the user asks.  Such a proof can be stored with the table.

## Steps

### 1. Memoizing

(*done*) `table_proof(+Table, ?Answer, -Proof)` runs the clauses again, using
the completed tables.  It avoids the answer itself as premise, but proofs of
tables that depend on each other can be circular if one follows them.  It
refuses incomplete tables.  For undefined answers, see step 4.

It runs the clauses for the *variant* and compares the answer afterwards.
Running them for the answer calls other variants, which creates tables that
the program did not make.

Users of proofs and searches must *open* a tabled goal: `proof_open/3` and
`search_open/3`.  `library(prolog_diagnose)` does this if the user goes to such
a goal or if it is wrong.  `proof_children/2` does not, because walking a
tree may then not terminate.

  - A leaf holds the goal after it was answered, `path(1,2)`, while the table
    is for `path(1,_)`.  We do not store the table with the leaf.  Any
    complete table that has the answer gives a valid proof, so we search for
    one when the goal is opened.
  - Why is this *not* an answer: `search_open/3` runs the clauses in search
    mode.
  - The table may not be able to explain the answer: it was abolished, it is
    not complete or a restraint made the answer undefined.  The user is told.
  - A call that is wrong often depends on itself.  This must be ignored when
    searching for the cause.  If several wrong calls depend on each other
    we cannot tell which one is the cause, and say so.

Open:

  - Side effects: we have no recorded hazards for a table, so the clauses are
    run without checking `replay_hazard/2`.
  - Going to a tabled *call* runs its clauses each time.

### 2. Recursion

(*done*) `'$tbl_links'(-Old, +New)` makes the kernel remember links for the
tables created by this thread or engine.  `'$tbl_answer_link'/4` gets the
premises of an answer.

  - *Storage.*  An array of links (source table, copy of the answer, target
    table, previous link) and two hash tables: answer node to link and suspension
    to link.  Thus the normal data structures do not change.  The answer is a
    copy because moded answers are replaced.
  - *Current link.*  A trailed global, as the current IDG node.  It only applies
    to answers and suspensions of its target table, so a table that is called by
    the continuation starts without links.
  - *Cost.*  Not enabled: < 0.1% more instructions (path, double recursion, fib,
    shortest path).  If enabled, answer tries are not discarded and
    intermediate tables are not dropped.
  - Answers are numbered in the order in which they become true.

`proof_tables(-Tables)` creates the **engine**, used with the option
`tables(Tables)` of `proof_open/3` and `table_proof/4`.  `dd_session/3` does so
by default.  The engine evaluates a goal in `snapshot/1` when it is first
explained and keeps the tables.

The clauses are not run with the answers from the links, as proposed above.
We run them as in step 1, and take the first proof where

  - the tabled goals include the premises from the links, in this order; and
  - all other tabled goals have a lower number than the answer.

The second alone guarantees that proofs are not circular, also if we follow
them.  If several tables have the answer, we use the one that found it first.
This needs no support to intercept calls.  It may have to try many proofs of
the clause, each requiring a call to the engine for goals not in the links.

Restrictions:

  - If there is no such proof we use step 1.  This happens for moded tables if
    a premise was replaced by a better value later.  See also step 5.
  - The engine does not see thread-local clauses, global variables, nor
    uncommitted changes of a transaction or snapshot of its creator.  Shared
    tables are shared with the engine, so they have no links unless the engine
    creates them.  See [engines](../engines.md).
  - `dd_diagnose/4` needs the option `tables(Tables)`.  It has no default.

### 3. tnot/1

(*done*) `tnot(G)` is true because G is false, so its explanation is a search.
Its only child is a node of kind `call` for G.  It has no answers if `tnot(G)`
is true, and shows why each clause fails.  If `tnot(G)` failed, G has an answer
that opens as a proof.  `not_exists/1` is handled the same way.  See
`search_negated/3` and `dd_children/3`.

Negation can make proofs circular as well:

    win(X) :- move(X,Y), tnot(win(Y)).      with 1->2, 1->4, 2->1

`win(1)` is true because `win(4)` is false.  Afterwards `win(2)` is false
because `win(1)` is true.  Running the clauses with the completed tables first
finds `tnot(win(2))`.  So we must also know *when* a goal became false:

  - Within a component, `tnot(G)` first makes the answer conditional.  An answer
    that becomes unconditional gets a new number and keeps its link.
  - A table gets a number when we know that it is false:  if it has no answers
    when we start simplifying the component, when its last answer is removed or
    when it is completed.  See `'$tbl_false_serial'/2`.
  - Tables that become false without an answer becoming true in between get the
    same number, as they may depend on each other.
  - Answer completion finds several false goals before it deletes their
    answers.  With links, it deletes them in the order in which it derived that
    they are false.
  - All tabled goals of a proof, including `tnot(G)`, must have a lower number
    than the answer.  This now also holds for the premises from the links: if
    there are several sets of conditions the link may be of another set.  If
    there is no such proof with these premises, any proof with lower numbers
    is accepted.

False answers need no order among themselves: "depends only on itself" is a
valid reason.  A search may thus show the same goal again below itself.

*Verified* on 21,000 random programs with positive and negative loops: each
true goal has a clause with only lower numbers, and each clause of a false goal
has a goal that is false for a reason with the same (positive goals) or a lower
number.  `tests/tabling/test_table_links.pl` does this for 40 programs.

### 4. Well-founded semantics

(*done*)

| Truth | Explanation |
|-------|-------------|
| true  | as above |
| false | as above, where each clause has a false goal |
| undefined | for each clause no false goal and at least one undefined goal |

An answer may be added with conditions and become true by simplification.  It
can have several sets of conditions, each from its own pair.  So links belong
to the set of conditions, and we keep the link of the set that became true.

The conditions of undefined answers are available: `call_residual_program/2`
gives for `win(4)`

    win(4) :- tnot win(5).
    win(5) :- tnot win(4).
    win(5) :- tnot win(6).
    win(6) :- tnot win(5).

*Recording*: a goal is undefined if the delay list grew between its call and
its exit.  The recorder stores this with the node and with each answer of a
search.  See the property `undefined`.

*Proof*: a clause whose body is undefined.  `a :- b.  b :- a.` does not make `a`
undefined, so a proof may not lead back to the answer without passing `tnot/1`.
We do not need links for this.  The residual program gives each answer a rank:
1 if some set of conditions has only negated goals and otherwise one more than
the highest rank in the set.  The undefined goals of the proof that are not
negated must have a lower rank.  Loops through `tnot/1` remain: they are why the
goal is undefined.  Answers that are undefined due to a restraint
(`max_answers`, ...) are not explained.

*Judging*: false < undefined < true.  Asking whether a goal is correct is not
enough; if it is undefined and wrong we ask what it should be.

  - *More* true than it should be: the cause is in the proof.
  - *Less* true, i.e., undefined while it should be true: no clause is true, so
    any clause may be to blame.  We go to all calls made by the goal, as for a
    missing answer.

*Verified* by changing one fact in 9,600 random programs and using the original
program as oracle: all wrong goals we diagnosed lead to the changed fact.

### 5. Moded tabling

(*done*) There are two kinds.

  - *Selecting* (`min`, `max`, `first`, `last`, `po`): the answer comes from
    one derivation, so `table_proof/3` works as for normal tables.
  - *Combining* (`sum`, `lattice`, or several arguments with a mode): the answer
    may come from several derivations.  `cnt(1,6)` is the sum of `5` and `1`; no
    clause gives 6.

*Proof*.  We do not need to keep all links.  We run all clauses using the
completed tables and combine the results with the update predicate of the table.
If this gives the answer, the proof is a node with property `combined` that has
the results as children (property `contribution`).  A result that does not
change the combined value is dropped.  If one result remains, it is the proof.

The order matters if tables depend on each other.  In

    reach(X, S) :- edge(X, Y), reach(Y, S).       % lattice(union/3)
    reach(X, [X]) :- edge(X, _).

all nodes of a cycle have the same set.  Using a single derivation explains each
set by the next one and never shows where a member comes from.  So we first
combine results that do not use tables, then the ones that use answers with a
lower number and finally, if needed, the others.

*Judging*.

  - A selected answer that is wrong can have a correct proof: a better result is
    missing.  If everything in the proof is correct we continue with all calls
    made by the goal.
  - A combined answer that is wrong may have a wrong result or miss one.  We
    go to all calls immediately.
  - A result is not an answer, so its verdict is kept apart from the one of an
    answer for the same goal.
  - If all calls are correct, the predicate that combines them can be wrong.

A call on such a table is opened with the moded arguments unbound.  Its answers
are all results.  Tabling does not allow for calling with these arguments bound.

*Not explained*: tables that depend on themselves where combining a result
twice matters, such as counting paths using `sum`.  These use values that were
replaced later.  Running the clauses with the final values gives another
answer.  This is reported as `replay(different)`.  The user can still go to all
calls.  A solution needs all links, holding the values that were replaced.

*Verified* on 32,000 random programs with nested sums, recursive `min` and
`max`, unions over cycles and two modes, changing one fact and using the
original program as oracle.  All answers have a proof and all 717,000 wrong goals
lead to the changed fact.

## Tests

For all tabling and WFS tests: each answer has a proof, following it always
ends, and re-checking the proof step by step gives the same truth value.
Then seed bugs by mutation, as we did for normal programs.

## Not included

Shared tables that are completed by another thread, monotonic tabling, and
incremental tables that are re-evaluated (an answer that is kept needs a new
stamp).
