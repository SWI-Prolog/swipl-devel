# Realistic workloads (2026-12-10)

`tmp/realistic/work.pl` runs 12 small workloads that are dominated by
built-ins rather than by the VM: reading library files, xref, JSON,
format/2, atom and string built-ins, assert/retract, findall/sort,
DCG, assoc, exceptions and nb_getval/2.  `cmp.sh A B` gives best of 5
per workload.  Compared to the stable build (10.0.x), VM work since
then shows up only as noise in these workloads (−13% to +16%).

## Reverted: forall/2 with a control-structure action

`forall(C, (A,B))` meta-called `\+ (A,B)` for each solution of C,
compiling the conjunction to a local clause every time
(`analyseVariables2()`/`compileClause()` took 16–35% of the
workloads).  For a while forall/2 meta-called the whole
`\+ (C, \+ A)` once if A is a control structure: nb −73%, atoms
−50%, string −38%.  This is reverted now that `compile_meta_arguments`
defaults to `optimise`: under -O the action is compiled to an aux
predicate at compile time, so forall/2 calls a simple goal.  Without
-O the action is still compiled for each solution of C.  Meta-calling
the whole goal for every forall/2 call costs 170–250 ns more if the
action is simple.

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

## Done: I_CALLCATCH

`catch(p(1), _, true)` cost 921 instructions over the loop against 95
for `p(1)`: qualifying Goal and Recover (`S_MQUAL`, `S_LMQUAL`, about
200, plus GC of the `:/2` terms) and stripping them again in the
meta-call (130), the meta-call itself (130) and the catch/3 VMIs (90).
The compiler now emits `I_CALLCATCH catch3proc goalproc` if Goal is a
call to a known predicate (not a variable, control structure or
qualified goal) in a predicate that is not transparent.  It builds the
catch/3 frame, clause and `CHP_CATCH` choicepoint and calls goalproc
returning to `I_EXITCATCH`.  Goal and Recover stay unqualified: catch/3
is transparent, so its context module is that of the caller.  Only
`b_throw_resume` must qualify Recover when wrapping it in
`'$recover_and_rethrow'/2`.  Alerted (debugger, profiler, ...) it is a
plain call of catch/3.

| 3M iterations | seconds |
|---|---:|
| `p(1)` | 0.020 |
| `catch(p(1), _, true)` before | 0.109 |
| `catch(p(1), _, true)` I_CALLCATCH | 0.044 |

A catch/3 around a control structure still meta-calls a temporary
clause: 3440 instructions over the loop for `catch((p(1),p(1)),_,true)`.
With the flag `compile_meta_arguments` set to `control`, the conjunction
becomes an aux predicate, a known goal for I_CALLCATCH: 394.  The new
default of this flag, `optimise`, does so for code compiled with the
flag `optimise` (as the libraries are); boot files are compiled
without it (aux clauses need the full system), so write aux
predicates by hand there where it matters.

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
