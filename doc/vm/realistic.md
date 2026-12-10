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

## Done: meta-call cache

Resolving the procedure of a meta-called goal costs a hash lookup per
module on the import path (2 for a built-in called from `user`), each
with a full barrier (`acquire_kvs()`), plus a functor lookup for
`call/N`.  Each thread now caches the last 4 resolutions (see
`resolveMetaCallProcedure()` in pl-proc.c).  Best of 7, seconds:

| loop (1M calls) | before | no barriers (unsafe) | cache |
|---|---:|---:|---:|
| `G = p(1), call(G)` | 0.053 | 0.052 | 0.049 |
| `call(p, 1)` | 0.062 | 0.058 | 0.043 |
| `catch(p(1), _, true)` | 0.064 | 0.059 | 0.050 |
| `maplist(succ, L, _)` | 0.055 | 0.051 | 0.042 |
| `maplist(p, L)` | 0.027 | 0.025 | 0.019 |

Hit rates, 2 against 4 entries: json 0.7% / 95%, assoc 25% / 98%,
exceptions 40% / 99%, findall 69% / 70%.  Time differs only for the
exceptions workload (−17% with 4 entries; the rest within noise).
Loading misses: each new clause invalidates the caches.

Invalidation was verified by running the full test suite with every
hit checked against a full resolution.  That found two missed cases:
`autoImport()` linking a definition into an undefined procedure, and
abolish of a pinned procedure (a procedure that becomes *undefined*
must also invalidate: calling it raises an existence error rather
than resolving through the import modules).

## Measured and not pursued

* **Hazard-pointer barriers.**  Every hash-table lookup
  (`acquire_kvs()`), functor lookup and `PUBLISH_HAZARD()` executes a
  full barrier (`lock or`/`xchg`).  perf attributes 40–60% of the
  cycles of a throw/catch loop to the instruction after it, but making
  them compiler-only barriers (unsafe) gained −14% on throw/catch and
  0–4% on the workloads.  A safe version needs asymmetric fences
  (`membarrier(MEMBARRIER_CMD_PRIVATE_EXPEDITED)` at every hazard
  scan).  The meta-call cache (above) removes them from the
  meta-call without OS support.
* **Stream locks.**  perf shows `Slock`/`Sunlock` at 25–28% of
  format/2 to a string; making the stream reference counts non-atomic
  gained nothing.  perf's cycle attribution next to locked
  instructions misleads on this machine; check with an experiment.
