# Declarative debugging and explanations: plan

Status: the recorders, diagnosis and a terminal interface (`ddebug/1`)
are implemented, see [Steps](#steps).  Elaborates §2b of the strategy note.  Threads are out of
scope: we record one goal in one thread.

| Document | Contents |
|----------|----------|
| [literature.md](literature.md) | What is known, and what we take from it |
| [data-collection.md](data-collection.md) | Design of the recorders |
| [tabling.md](tabling.md) | Proposal for explaining answers of tabled predicates |
| [agenda.md](agenda.md) | Where we are and what is next |
| [gui.md](gui.md) | Plan for browsing recorded runs in the GUI tracer |
| [explain.md](explain.md) | Study: which part of the tree explains the result |

## Questions to answer

| Question | Tree to search | Source of the data |
|----------|----------------|--------------------|
| Why is A an answer? (right or wrong) | proof tree | proof recorder |
| Why is A *not* an answer? | calls with all their answers | search recorder |
| Same, for a tabled predicate | the same trees | the tables |
| Why is A undefined (WFS)? | loop through negation | delay lists in the tables |

Explaining and diagnosing use the same trees.  An explanation shows the
tree; diagnosis searches it for a node that is wrong while all its
children are right.

## Principles

  1. **Collect trees, do not build a dialogue into the recorder.**  The
     user, a model, assertions or a reference program all search the same
     tree (Drabent's "non-algorithmic" diagnosis).
  2. **Counting is cheap, keeping terms is not.**  Keep a budgeted part
     of the tree and get the rest by running a sub goal again (Mercury).
  3. **Do not record what we already have.**  Completed tables hold
     calls with all their answers.
  4. **Separate specifications for correctness and completeness.**  "Is
     this answer acceptable?" and "is an answer missing?" are different
     questions, and "don't care" is a valid reply to both.
  5. **Say what is not known.**  Pruned, delayed or cut-off nodes are
     marked, never presented as complete.

## Steps

Each step is useful by itself.

  1. (*done*) **Proof recorder** in C on the profiler hooks, with ddebug's
     navigator on top.  Replaces its use of the tracer.  Test: the same
     tree as ddebug on small programs; overhead on the benchmark set.
  2. (*done*) **Budget and expansion**: shed deep sub trees, run a goal again to
     expand a node.  Test: diagnose a bug in a run of over 100M calls
     within the default stack limit.
  3. (*done*) **Search recorder** for missing answers, negation, `findall/3` and
     failed conditions.
  4. **Tabling**: stamp answers, justify true, false and undefined.
  5. **Delays and constraints**: connect woken goals to where they were
     delayed, flag uncertain answers, minimal sets of conflicting
     constraints.
  6. **Users of the trees**: terms for MCP and agents, an xpce viewer,
     the search strategies (top-down, divide-and-query) and oracles.
      - (*done*) `library(prolog_diagnose)`: the interface to nodes for all
        users, and top-down search using any oracle.
      - (*done*) `library(prolog_ddebug)`: `ddebug/1` for the terminal.
      - A mode for the GUI tracer to browse recorded runs, using
        `library(prolog_diagnose)`.  See [gui.md](gui.md).

Steps 1-3 are sequential.  Step 4 needs only 1, and 5 needs 3.

**Evaluation.**  Take correct programs, seed one bug by mutation and let
the original program act as the oracle.  Diagnosis is then automatic, so
we can measure over many bugs whether the right predicate is found, the
number of questions, and time and memory.

## Decisions

Taken by Jan, 2026-12-22:

  1. Recorder and profiler exclude each other.
  2. Goals may be run again.  Side effects are the problem: predicates
     that cannot be replayed are to be flagged with a reason (database,
     external state, ...).  Programs whose output is not reproducible,
     such as using random numbers, get a flag as well.  See [data collection](data-collection.md).
  3. The recorder starts in the kernel (`src/pl-ddebug.c`) as that is the
     simplest.  If it grows it may become a plugin on kernel hooks.
