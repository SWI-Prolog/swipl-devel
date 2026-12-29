# Running the leader of a new table in one frame

Status: implemented.  Follow-up of [Overhead of
creating a table](table-overhead.md).

## Summary

Running the worker of a new table used four Prolog frames and two choice
points.  Now it uses one of each: `create_table/6`, `'$tbl_leader'/5`,
`run_leader/7` and `'$tbl_reset'/6` were merged into `'$tbl_run'/9`
(boot/init.pl), using three new VM instructions.

For a trivial private table:

| | Before | Expected | Result |
|---|---:|---:|---:|
| Instructions per table | 8,550 | 6,000 - 6,700 | 5,680 |
| Local stack per level, tabled call | 658 bytes | 250 bytes | 218 bytes |
| Local stack per level, tnot/1 | 690 bytes | | 378 bytes |
| Extra environments in the continuation of a merged leader | 2 | 0 | 0 |

Best CPU time in seconds (non-PGO, `-O`, pinned; before and after were
measured in separate runs on a partly busy machine):

| | Before | After |
|---|---:|---:|
| 1,000,000 small tables | 0.71 | 0.52 |
| `win`, stratified, 250,000 nodes | 0.61 | 0.53 |
| `win`, one cycle of 250,000 nodes | 1.39 | 1.14 |
| `sg` | 0.69 | 0.69 |
| `wine` | 2.60 | 2.53 |

This does **not** close the gap with XSB, which is still 3 to 4 times
faster on the small tables.  See [What remains](#what-remains).

The remainder of this document is the original design.  The
implementation differs from it as follows:

  - `'$tbl_run'/9` has no argument for the old IDG node.  The current
    node and the delay list are assigned after creating the choice point
    of the second branch, so backtracking restores them.
  - Status and Clause are returned in the arguments Ball and Cont, which
    are unbound again after backtracking.  The frame has no choice points
    at that moment, so they can be assigned.
  - If there is work, `'$tbl_complete'` binds Ball to `work`, Prolog runs
    the completion loop and executes `'$tbl_complete'` a second time.
  - Return is `answers` or a variable that is unified with the status.
  - Subgoal abstraction and shared tables use it as well.  Only moded
    tabling still uses `'$tbl_leader'/5`.
  - The choice point CHP_CATCH is indeed not needed.
  - Nested shift/1 needs no support: Ball is unbound while the worker
    runs, so any shift/1 stops at the nearest leader, as it did.

The tests are in tests/tabling/test_tabling_leader.pl.

## Where the instructions go

Measured on 91ce24289 (non-PGO, `-O`) with callgrind for
`:- table p/1. p(_).`, comparing 5,200 and 200 calls and subtracting the
same loop calling a predicate that is not tabled.

| Part | Instructions |
|------|-------------:|
| VM (`instr_*`, `helper_*`) | 4,137 |
| C functions | 4,513 |
| **Total** | **8,650** |

An estimate of what can be saved:

  - *Shape of the chain: 1,410 (measured on a mock-up).*  The mock-up has
    the same frames, choice points, meta calls and number of foreign
    calls, but does no tabling.  The current chain costs 2,680 and the
    proposed one 1,270 instructions.
  - *VM work not in the mock-up: about 500 (guess).*  `'$call_cleanup'`
    and the reset instructions.
  - *C glue: 500 - 800 (estimate).*  Decoding handles, qualifying and
    stripping modules, unifying status atoms and `callCleanupHandler()`
    are about 800 instructions.  Some of this remains.

The other C functions do the real work (variant trie, answer trie,
component, completing the table) and are not affected.

## Current structure

    p(X)                                    wrapper, start_tabling/3
      create_table/6
        '$tbl_leader'/5                     FR_CLEANUP, CHP_CATCH
          run_leader/7                      meta called; CHP_JUMP (;)
            '$tbl_reset'/6                  FR_INRESET
              worker

If the component is merged into its parent, `run_leader/7` calls shift/1.
At that point `'$tbl_leader'/5` must still run its cleanup and
`create_table/6` must still call done_leader/3.  Therefore both become
part of the continuation, although they have nothing left to do.  For

    a(X) :- b(X), g(X).
    b(X) :- a(X), h(X).

calling `a(1)` stores this suspension with `b(1)`:

    '$tabling':'$tbl_leader'/5   pc=8    5 slots
    '$tabling':create_table/6    pc=25   8 slots
    user:a/1                     pc=4    1 slot

The first two are copied to the worklist and pushed again when resuming.
tnot/1 does not have this problem: it does not suspend on the leader but
calls `negation_suspend/3` afterwards.

## Proposed structure

    p(X)
      '$tbl_run'/N                          FR_CLEANUP|FR_INRESET, CHP_JUMP (;)
        worker

```prolog
'$tbl_run'(_Worker, Ball, Cont, WorkList, Skeleton, Delays,
           SCC, _OldCurrent, _Trie, Suspend, Status, Clause) :-
    (   '$tbl_run',                         % I_TBL_RUN, I_TBL_ANSWER
        delim_suspended(Ball, Cont, Skeleton, WorkList, Delays),
        fail
    ;   '$tbl_complete',                    % I_TBL_COMPLETE
        run_complete(Status, ...)           % uncommon cases
    ).
```

The first six arguments are those of `'$tbl_reset'/6`, so `findReset()`
and `tbl_reset_add_answer()` can be shared.  The choice point is the
normal one of `;`, so backtracking, GC marking and decompilation of the
control structure need no new code.

**I_TBL_RUN** sets the current IDG node (saving the old one in the
frame), clears the delay list, sets `FR_CLEANUP|FR_INRESET`, clears
`LD->tabling.fresh_component` and calls the closure of the worker.  This
is `'$idg_set_current'/2`, `'$tbl_set_delay_list'/1`, `I_CALLCLEANUP` and
the part of `I_RESET` for closures.

**I_TBL_ANSWER** follows it.  The worker succeeded: add the answer and
fail, as `I_EXITRESET` does for `'$tbl_reset'/6`.

**I_TBL_COMPLETE** is reached if the worker has no more solutions.

  - If the component has no work, complete the tables, run the cleanup
    directly, clear `FR_CLEANUP` and act on the result:
      - no answers: fail the frame;
      - one answer: it is unified with the skeleton; exit the frame;
      - otherwise: bind Status and Clause and continue.
  - If there is work or the component was already merged, bind Status and
    continue.  The remainder of the body is Prolog: the completion loop,
    `'$tbl_leader_complete'/4` and suspending a merged leader.

Thus, all less common cases remain in Prolog and the C code of the
instructions is limited to calling existing functions.

For a merged leader the cleanup runs *before* shift/1, which is then the
last call.  `put_continuation()` skips environments that have nothing
left to do, so the continuation starts in `a/1`.

The constraint of [table-overhead.md](table-overhead.md) is respected: C
does not call Prolog.  The instruction arranges for the VM to call the
worker, as `I_RESET` does, and the stack remains flat.

## Points that need care

  1. **Return address of shift/1.**  `shift()` returns to the parent of
     the reset frame.  Here it must continue *in* the reset frame, after
     `I_TBL_ANSWER`.
  2. **Early completion.**  If an answer completes the table,
     `I_EXITRESET` prunes all choice points after its frame.  Here this
     would also remove the choice point of `;`.  We must prune up to and
     excluding that one.
  3. **Cleanup.**  `callCleanupHandler()` recognises the predicate by its
     arity.  It must check for the predicate instead.  It must run
     exactly once, also if the completion loop raises an exception.
  4. **No CHP_CATCH.**  Failure and exceptions find the frame through
     `FR_WATCHED` when leaving or discarding it.  From reading the code
     the choice point is not needed; this must be verified, notably for
     exceptions while the second branch runs, when the frame has no
     choice point.
  5. **GC.**  The walker must mark the arguments used by the three
     instructions.  Before the first instruction completes, OldCurrent is
     unbound.
  6. **Nested shift/1.**  Plain delimited continuations may capture
     through a leader of an inner table.  `env3_predicate()` handles
     `'$tbl_reset'/6`.  Decide whether to support this or raise an error,
     after checking what happens now.
  7. **Interrupts between creating the table and I_TBL_RUN.**  Handled by
     `fresh_component` (Issue #1670).  The window becomes smaller.
     tests/tabling/test_leader_interrupt.pl must still pass.
  8. **Debugger and profiler.**  The internal predicates are hidden.
     Check the ports, the graphical debugger and the profile of a tabled
     program.
  9. **VM signature.**  New instructions invalidate `.qlf` files and
     saved states.

## Who uses it

| User | Plan |
|------|------|
| start_tabling/3, private | yes |
| tnot/1 | yes, Suspend is `false`; needs Status instead of answers |
| Shared tables | same predicate, called inside the existing catch/3 |
| Subgoal abstraction | later: the skeleton differs |
| Moded tabling | later: other skeleton and completion |
| `delim/4`, `completion_step/1` | no, they keep `'$tbl_reset'/6` |

## Steps

Each step is a commit that passes the full test suite, and the tabling,
GC and exception tests using the debug and ASAN builds.

  1. Tests first: exceptions, cuts, abort and signals in each phase
     (worker, completion loop, after merging), and stack shifts and GC in
     each phase.
  2. Merge the predicates and add the instructions, for private variant
     tables only.
  3. Use it for tnot/1 and shared tables.
  4. Handle the suspension of the worker (`delim_suspended/5`) in C: in
     the common case it only calls two foreign predicates.  This also
     applies to `'$tbl_reset'/6`, so resumed goals profit as well.

**Decision point after step 2:** if creating small tables is not at least
15% faster in time, drop the change.  Benchmarks: small tables, `win`
(both versions), `sg`, `wine` and the tabling benchmark suite.  Effects
on `wine` and the suite are unknown.

## Alternatives

  - *Only avoid the meta call of `run_leader/7`*, by giving
    `'$tbl_leader'/5` its arguments.  Little risk, but this saves only
    about 500 instructions (estimate in table-overhead.md) and keeps most
    of the stack usage.
  - *Do everything in C, calling the worker using PL_next_solution().*
    Rejected: suspending requires a flat stack.
  - *A supervisor instruction that also creates the table*, extending
    `S_TABLED`.  This would also avoid start_tabling/3.  It can be added
    later and does not change the design above.

## What remains

Some 5,700 instructions per table, of which most in C (estimate).  To get closer to
XSB we must reduce that part.  The largest functions are
`table_complete_all()` (342), `trie_lookup_abstract()` (301),
`unify_fresh()` (220), `insert_child()` (195) and `get_answer_table()`
(173).  There is no single dominant one.

Step 4 is implemented as `'$tbl_suspend'/5`.  It adds the suspension and
fails, so `delim_suspended/5` is gone and Prolog only continues for
monotonic tabling (`delim_monotonic/5`).  This saves about 3% of the
instructions on `win` for a cycle of 250,000 nodes and 1% on `wine`.
Storing the suspension still copies the term twice: first to the global
stack and from there to the record (`term_to_fastheap_ex()`).
