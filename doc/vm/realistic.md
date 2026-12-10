# Realistic workloads (2026-12-10)

`tmp/realistic/work.pl` runs 12 small workloads that are dominated by
built-ins rather than by the VM: reading library files, xref, JSON,
format/2, atom and string built-ins, assert/retract, findall/sort,
DCG, assoc, exceptions and nb_getval/2.  `cmp.sh A B` gives best of 5
per workload.  Compared to the stable build (10.0.x), VM work since
then shows up only as noise in these workloads (−13% to +16%).

## Done: forall/2 with a control-structure action

`forall(C, (A,B))` meta-called `\+ (A,B)` for each solution of C,
compiling the conjunction to a local clause every time
(`analyseVariables2()`/`compileClause()` took 16–35% of the
workloads).  forall/2 now meta-calls the whole `\+ (C, \+ A)` once if
A is a control structure.  nb −73%, atoms −50%, string −38%.  A
forall/2 with a simple action pays ~10 ns for the test.

## Measured and not pursued

* **Hazard-pointer barriers.**  Every hash-table lookup
  (`acquire_kvs()`), functor lookup and `PUBLISH_HAZARD()` executes a
  full barrier (`lock or`/`xchg`).  perf attributes 40–60% of the
  cycles of a throw/catch loop to the instruction after it, but making
  them compiler-only barriers (unsafe) gained −14% on throw/catch and
  0–4% on the workloads.  A safe version needs asymmetric fences
  (`membarrier(MEMBARRIER_CMD_PRIVATE_EXPEDITED)` at every hazard
  scan).  Each meta-call of a system predicate from `user` does two
  lookups (`user`, then `system`).
* **Stream locks.**  perf shows `Slock`/`Sunlock` at 25–28% of
  format/2 to a string; making the stream reference counts non-atomic
  gained nothing.  perf's cycle attribution next to locked
  instructions misleads on this machine; check with an experiment.
