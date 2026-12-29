# Overhead of creating a table

Status: implemented (d4dfa7403), candidates open.  The chain of
predicates described here was later merged into a single frame.  See
[Running the leader of a new table in one frame](leader-frame.md).

## Measurement

Creating a new trivial table (`:- table p/1. p(_).`, calling `p(I)` for
300,000 values of I) cost 1.2us in SWI-Prolog and costs 0.1us in XSB.
This matters for programs with many small tables, e.g., bintree18
creates 262k tables.

Instructions are measured with callgrind as (run(N) - run(0))/N, where
run(N) creates N tables.  The time is the best of 5 runs of 300,000
tables.

| Step | Commit | Instructions | Time (us) |
|------|--------|-------------:|----------:|
| Start | 8e1bc1110 | 19,000 | 1.20 |
| Call internal det foreign predicates directly | d4dfa7403 | | 1.08 |
| Module lookup cache | 473dd31c1 | 17,467 | 1.07 |
| No term_t validation in internal FLI calls | d99524f81 | | |
| No catch/3 for private tables, merged steps | d4dfa7403 | 14,174 | 0.92 |
| '$tbl_leader'/5 with a C cleanup | d4dfa7403 | 12,396 | 0.86 |
| Fewer steps for running a leader | d4dfa7403 | 11,342 | 0.76 |
| Return zero or one answer directly | d4dfa7403 | 10,846 | 0.71 |
| Reuse components, worklists and clusters | d4dfa7403 | 10,610 | 0.69 |

The steps were separate commits during development; on master they are
squashed into the commits listed.

The Prolog code path is `start_tabling/3`, `'$tbl_variant_table'/6`,
`create_table/6`, `'$tbl_leader'/5`, `run_leader/6`, `delim/4`,
`reset/3`, the worker, `'$tbl_wkl_add_answer'/4`,
`'$tbl_pop_worklist'/2`, `'$tbl_leader_complete'/4` and
`done_leader/3`.

## Constraint

C must not call the user's Prolog code: the stack between the leader
and the worker must remain flat to allow for shift/1 (suspension),
yielding, etc.  We can merge Prolog steps and replace Prolog steps by
C, but the worker must be called from Prolog.

## Calling foreign predicates

The VM side of calling a deterministic foreign predicate costs about 60
instructions more than calling a trivial Prolog predicate (194 vs 136
for `is_list([])` vs `t([])`, including the 30 of is_list/1 itself):
opening the FLI frame, setting up the control context, saving and
restoring the VM registers (which recomputes the query frame from the
engine as the stacks may have been shifted), closing FLI frames left
open and checking the return code and exception.  We see no
significant savings there.  Most of the cost is in the foreign
predicates and the FLI functions they use.

*Done:* the exported FLI functions validate their term_t arguments
(cmake option `VALIDATE_API`, default on).  Internal callers use the
`___LD` version without validation (`API_STUB`).  `PL_get_blob()` and
`PL_get_pointer_ex()` validated for internal callers as well: 9 calls
per table at 30 instructions.  -415 instructions per table.

*Done:* build the `fresh(SCC, WorkList)` status term directly instead
of using `PL_unify_term()` (230 instructions).

Remaining: `PL_unify_atom()` (7 calls per table).  Later work removed
two other items: a private table only creates the atom for its answer
trie (`trie_symbol()`, 340 instructions) when Prolog asks for a handle
(2125e7114), and worklists and components are integer handles instead
of blobs (fddce0916), replacing most `PL_get_blob()` calls.

## Cheaper setup_call_catcher_cleanup/4

*Rejected: replacing setup_call_catcher_cleanup/4 by catch/3 plus
explicit restores.*  If the SCC is merged, `run_leader/6` suspends using
shift/1 and the cleanup runs when the frames are discarded later.  Also,
a catch/3 that catches all exceptions makes the debugger consider all
errors in tabled code as caught.

*Done:* `callProlog()` (used by sig_atomic/1 for the setup) and
`call_term()` (used to run the cleanup) call internal deterministic
foreign predicates (module system, name starting with `$`, not
transparent) directly rather than opening a query
(`call_internal_det_foreign()`).  The predicate has no frame of its own,
which affects the context of errors; hence the restriction to internal
predicates.  This applies to all uses of setup_call_cleanup/3 and
friends.  1.20us -> 1.08us.

*Done: `'$tbl_leader'/5`.*  setup_call_catcher_cleanup/4 still cost
2,500 instructions per table: qualifying and stripping the four meta
arguments (590), sig_atomic/1 calling the setup (450), the cleanup
handler (390), resolving the setup, goal and cleanup (380) and the VM
(610).  Without it, a table costs 11,660 instead of 14,180 instructions.

`'$tbl_leader'(SCC, Goal, Wrapper, OldCurrent, Trie)` uses the same VM
instructions as setup_call_catcher_cleanup/4 (`'$call_cleanup'`).
These determine the predicate by its arity.  For arity 5, the cleanup
is the C function `tbl_leader_finished()`, called directly by
`callCleanupHandler()`.  The setup is a plain call before
`'$call_cleanup'`: the current IDG node is a backtrackable assignment,
so an exception before the cleanup is active restores it.  -1,784
instructions.

## Merging steps

  - *Done:* only a shared table runs its leader in catch/3 for the
    `deadlock` exception, which is raised when claiming a shared table.
    The tables we own are shared, so restarting a private leader cannot
    resolve a deadlock.  A fresh shared table has the status
    `fresh_shared(SCC, WorkList)`.  -920 instructions.
  - *Done:* the cleanup of the leader destroys a completed root
    component rather than done_leader/3.
  - *Done:* completion does not enter the completion loop if the
    worklist is empty.
  - *Done:* start_tabling/3 handles complete and fresh private tables
    itself; run_leader/6 inlines activate/3 and the completion loop.
  - *Done:* `'$tbl_leader_complete'/4` tells whether the answers come
    from the trie or its compiled clause.  done_leader/3 dispatches on
    this using clause indexing, replacing leader_answers/2 and is_trie/1.
  - *Done:* if the uncompiled answer trie has a single answer,
    `'$tbl_leader_complete'/4` unifies it with the skeleton, and if it
    has no answers it says so, rather than done_leader/3 enumerating
    the trie.  Most leaders, e.g., all leaders of naive reverse, have
    zero or one answer.  -496 instructions.

## Qualifying and resolving meta arguments

  - Qualifying and stripping meta arguments: about 870 instructions per
    table before '$tbl_leader'/5, plus module lookups (`htable_get()`,
    520 instructions).  *Tried: declaring the Worker of
    start_tabling/3 as `+` (it calls a closure blob, so its module is
    irrelevant): no measurable gain.*
  - *Done:* a per-thread direct-mapped cache of 8 entries in
    isCurrentModule()/lookupModule(), flushed when a module is destroyed
    (`GD->modules.generation`).  Saves about 310 instructions per table
    (1.8%, not visible in the timing) and 10% of the instructions of
    calling a module-qualified goal (506 -> 454 per call).
  - *Delayed: caching procedure resolution.*  Each meta call resolves
    its procedure with `resolveProcedure()`, which searches the module
    and its import modules: about 115 instructions, and two hash lookups
    for a system predicate called from a library module.  A cache needs
    invalidation when a procedure is defined, imported or a system
    predicate is redefined.

## Allocation

*Done:* creating and completing a table allocated and freed a
component, two worklist sets, a worklist and an answer cluster (5
malloc() and 5 free() calls).  Each thread keeps up to 16 freed objects
of each kind, linked through their first word, which are released by
clearThreadTablingData().  Objects freed by another thread go to that
thread's lists.  -236 instructions: with tcmalloc a malloc()/free()
pair is only about 50 instructions.

The remaining allocations per table are the answer trie and its symbol
(blob) and the variant trie node, which live as long as the table.

## Remaining

The VM is about 6,000 of the 10,846 instructions: argument passing
through the chain of predicates, frames, choice points of the
failure-driven loops and the meta calls of the goal of
'$tbl_leader'/5 and of the worker by reset/3.  Candidates:

  - Avoid building and meta-calling the `run_leader/6` goal of
    '$tbl_leader'/5 (about 500 instructions).
  - Cache procedure resolution (see above).
