# Declarative debugging: literature

"Read" says how well the source was studied: *full*, *part*, or
*second-hand* (abstract or as described by another paper).

| Source | Read | Taken from it |
|--------|------|---------------|
| Drabent, On Feasibility of Declarative Diagnosis, ICLP 2023 ([arXiv](https://arxiv.org/abs/2308.15867)), [errata v3](https://home.ipipan.waw.pl/w.drabent/errata.ICLP2023.pdf), mail of 2026-12-22 | full | both trees, two specifications, the delay problem |
| Drabent, The Prolog Debugger and Declarative Programming, 2019 ([arXiv](https://arxiv.org/abs/1906.04765)) | part | definition of the top-level traces |
| MacLarty, Practical Declarative Debugging of Mercury Programs, MSc thesis ([pdf](https://mercurylang.org/documentation/papers/maclarty-masters.pdf)) | part: ch. 2.3, 3.5, 4.3, 5, 7.2 | scale, negation, `solutions`, I/O |
| Roychoudhury et al., Justifying Proofs using Memo Tables, PPDP 2000 ([page](https://www3.cs.stonybrook.edu/~cram/Papers/RRR_PPDP00/index.html)) | part: §2 | true, false and undefined from tables |
| Zhao, Subotic, Scholz, Provenance for Large-scale Datalog, 2019 ([arXiv](https://arxiv.org/abs/1907.05045)) | part | annotate answers, build proofs on demand |
| Ferrand, Lesaint, Tessier, Declarative diagnosis of constraint programs over finite domains, 2003 ([arXiv](https://arxiv.org/abs/cs/0309032)) | part | explanation trees of value removals |
| Caballero et al., missing answers in CFLP(D), FLOPS 2008 ([pdf](https://rafaelcaballero.github.io/papers/flops08.pdf)) | part | answers are constraint stores |
| Pemmasani et al., Online Justification, 2003/2004 | second-hand | the program transformation alternative |
| Swift, Forest Logging, 2015 | second-hand, see [debugging-tools.md](../tabling/debugging-tools.md) | cost of logging all tabling events |
| Barbour, Naish, Declarative Debugging of a Logical-Functional Language, TR 94/28, Melbourne 1994 | full | Naish's algorithm, wrong before missing, deterministic predicates |
| Naish, Declarative Diagnosis of Missing Answers, 1992 (TR 88/9) | second-hand (Drabent, Barbour) | not on [Naish' page](https://lee-naish.github.io/papers/index.html); its algorithms for coroutining are still unknown to us |
| Naish, A Declarative Debugging Scheme, 1997 | part (Prolog) | one tree for wrong and missing answers |
| Naish, A Three-Valued Declarative Debugging Scheme, 2000 | part (up to types) | inadmissible calls |
| Naish, Declarative Diagnosis of Floundering, 2007/2012 | full | floundered answers, partial proof trees |
| Naish, Dart, Zobel, The NU-Prolog Debugging Environment, 1989 | part (missing answers, loops, floundering) | reducing the number of hard questions |
| Naish, Probabilistic Declarative Debugging, 2008 | abstract | search strategy; for step 6 |

## The two trees (Drabent)

**Wrong answers.**  Search the proof tree: a node is an answer, its
children are the answers of the body goals of the clause used.  A wrong
node whose children are all right is an instance of a wrong *clause*.

**Missing answers.**  A node is a call with *all* its answers.  Its
children are all calls made directly from the clause bodies tried for
it, each with all its answers.  A node that misses a required answer
while no child does, points at the *predicate*.  Nothing more precise is
possible: there is no wrong clause to point at.

**Two specifications.**  Users do not know the exact intended relation:
what should `insert(2, [3,1], L)` do?  So use one specification of what
*may* be computed (for wrong answers) and one of what *must* be computed
(for missing ones).  Drabent considers the lack of this the main reason
declarative debugging was never accepted.  Under negation the two swap
roles, and a wrong `\+ A` continues as a missing answer for A.

**Order of the search.**  An algorithm that dictates the questions works
poorly.  Let the user look around, postpone questions and revise
answers.

## Delays are the hard part (Drabent, errata, mail)

Wrong answers are unproblematic: at the end no goals are delayed and the
proof tree is an ordinary one.

For missing answers, what we see at the exit of p(u) is only a
*pseudo-answer*:

  - (i) A goal delayed *before* p(u) may be woken inside it.  The
    answer is then too specific, or absent, and p is not to blame.
  - (ii) A goal delayed *inside* p(u) may still be pending.  The answer
    is then too general, or not an answer at all.

If (i) did not happen for any answer, a required answer that is not
covered proves that something is missing.  If (ii) did not happen and all
required answers are covered, nothing is missing.  Otherwise the node
does not decide.  Remedies: run the call by itself under a time limit, or
rebuild the most general answer from the clauses in the pseudo-proof.

The errata add (iii): a woken goal may fail *before* the next body goal
is called.  In `p(X,Y) :- X = a, q(Y)` a goal woken by `X = a` may fail,
so q/1 never appears as a child and p is blamed for an error in q.
**Children that were never called must be considered as well.**

## Missing answers in practice (Barbour and Naish)

The report describes a debugger for NUE-Prolog, NU-Prolog with lazy
functions.  For missing answers it assumes left to right execution and
refers to Naish (1992) for coroutining, so it does not help with the
previous section.  What it does offer:

  - **Naish's algorithm.**  For a conjunction `(A,B)`: for each answer of
    A look for a missing answer in B, and then in A itself.  For a goal
    that misses an answer: look in the bodies of the matching clauses; if
    nothing is found there, the goal is the *uncovered atom*.
  - **Look for wrong answers first.**  If A gives a wrong answer instead
    of the right one, B fails.  Both a missing and a wrong answer of A
    explain this, but the wrong one leads to a wrong *clause*, which is
    more precise than a predicate.  So also ask whether the answers left
    of a failing goal are right.
  - **Deterministic predicates are easier.**  If a predicate must
    succeed exactly once:
      - The question becomes "is it right that this failed?", which is
        far easier than "is this set of answers complete?".
      - Any failure is suspect.  Follow the chain of failures down to the
        last one before asking the first question.
      - If a clause was selected, that clause is wrong, rather than the
        predicate.
  - **Remember the answers of the oracle.**  An instance of a valid atom
    is valid, and an atom that has an invalid instance is invalid.  A
    specification can be a predicate, e.g., `sort/2` for a quicksort.
  - **Running again** costs O(N) between two questions and O(N^2) in
    total in the worst case, for a computation that takes N.  They
    consider this acceptable.
  - Reports of the form "failed here" can be treated as a wrong answer
    with a special value.  They need this for bugs in lazy evaluation,
    which do not concern us.

## Inadmissible calls and floundering (Naish)

  - **Three verdicts**: correct, erroneous and *inadmissible*.  The last
    says that the call should not have been made: an argument has the
    wrong type, a list is not sorted or a variable is unbound.  Users
    cannot sensibly answer whether `oset_max([2,3,1],1)` is true.
  - This gives two kinds of bugs.  An erroneous node is
      - an *e-bug* if all its children are correct: the clause is wrong;
      - an *i-bug* if it has an inadmissible child and no erroneous ones:
        the clause makes a wrong call.
    An erroneous sibling goes first, as it may have caused the
    inadmissible call.
  - **One tree** can mix nodes for wrong and missing answers.  A node for
    a missing answer has the answers left of the failing goal as children
    of the first kind; `\+ G` switches the kind.
  - **Floundering.**  An answer with pending goals has a *partial proof
    tree*: goals that were delayed and never woken are leaves.  A node
    with such a leaf below it is never correct.  So follow the path to a
    pending leaf first.  The culprit is a wrong delay condition (the leaf
    is admissible), a wrong call (the leaf is inadmissible) or an
    ordinary logical error.
  - **Order does not matter.**  Whether a goal flounders and the final
    bindings depend on the delay conditions, not on the order in which
    callable goals are run.  This needs that a goal that can run can also
    run if it is more instantiated, which holds for `freeze/2` and
    `when/2`.  It justifies moving a woken goal in the proof tree to the
    call that delayed it.
  - Ask for an instance that should be true only as a last resort: run
    the goal and ask whether the answer it gives is right.

## Scale (Mercury)

Mercury's debugger is the only one we know that was used on a large
program, the Mercury compiler: hundreds of millions of events.

  - The full trace cannot be stored.  Nodes take 3-10 words plus 5 words
    per argument, but the real problem is that they keep terms alive
    that would otherwise be garbage.
  - It keeps the tree to some depth and **runs a call again** to get what
    is below it.  Either all children of a node are present or none.
  - A fixed depth limit fails on both wide and deep, stick-like trees.
    Limiting the *number of nodes* works.  In the
    benchmarks the best limit is between 5,000 and 500,000 nodes per run,
    depending on the program.
  - Known weak spot: generate-and-test, as all events of a long
    backtracking loop have the same depth.  Rare in Mercury, **normal in
    Prolog**.
  - I/O is made repeatable by tabling it.
  - The answer to `solutions/2` has *all* answers of its goal as
    children, plus the claim that there are no more.
  - If the condition of an if-then-else fails, the failed calls in it are
    premises of the answer of the else branch.
  - Marking the wrong *sub term* of an answer and jumping to the call
    that made it needs far fewer questions than divide-and-query.  It
    relies on modes, which Prolog lacks.

## Tabling and WFS

PPDP 2000 derives explanations from completed tables afterwards:

  - *true*: a clause instance whose body is true.  Must not be cyclic.
  - *false*: for every matching clause the first false body goal.
    Cycles are allowed: they are what makes a positive loop false.
  - *undefined*: for every matching clause a false goal, or only true and
    undefined ones.

There are two costs: avoiding cycles for true answers, and solving the
clause bodies again.  It requires that all predicates are tabled.
Combining it with a trace of the non-tabled ones is named as future work;
Prolog programs need exactly that.

Souffle avoids the cycles.  Each tuple gets the rule number and the
height of its smallest proof, which are used to rebuild one level of the
proof on demand.  Average cost: 1.27x time and 1.45x memory, for tens of
millions of tuples.  This suggests a small stamp per answer rather than a
log.  For comparison, forest logging costs 70-80% and yields a log as
large as the computation.

## Constraints

Ferrand et al. explain why a value was removed from a domain by a tree of
earlier removals.  This needs support inside each solver.  Caballero et
al. treat the constraint store as part of the answer.  Drabent expects no
problem from delays internal to a solver, "but this opinion is
quick/superficial".

SWI-Prolog has several solvers, all built on attributed variables.  We
therefore treat a solver as trusted and explain at the level of the
constraints that the program posted.

## What ddebug misses

Checked on 11.1.2:

| Program | ddebug's tree |
|---------|---------------|
| `(ok(X) -> R=big ; mk(R))`, ok(X) fails | only `mk(R)`; the failed `ok(X)` is lost |
| `\+ ok(X)` | the same |
| `findall(X, gen(X), L)` | leaf; the answers of gen/1 are lost |
| tabled predicate | leaf `start_tabling(...)` |
| goal woken by `member(X,[1,2])` | child of `member/2`, not of `freeze/2` |
| `maplist(s, [1,2], L)` | `s(2,3)` is a child of `s(1,2)` instead of its sibling |

The first two matter most: a wrong answer caused by a condition that
failed wrongly cannot be diagnosed.  The last one is probably because
ddebug identifies a call by its frame reference, which is used again
after the first call exits.
