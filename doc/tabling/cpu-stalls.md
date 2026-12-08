# Load stalls, cache misses and the frontend

A survey over the whole system, after store-to-load forwarding stalls
were found in `pushArithStack()` (4d95a6a20) and `put_fastheap()`
(6160f7711).  Workloads: bench/ (`run(1)`) and the tabling suite.  CPU:
AMD Ryzen AI Max+ 395 (Zen 5), pinned.

## Tools

IBS (precise sampling with load latency, `perf mem`) needs system-wide
recording and `perf_event_paranoid` <= 0; call graphs are not available
either at the default setting.  Per-process sampling of ordinary events
works; the sample lands on the instruction after the stalled one.
Branch stacks (`perf record -b`) work and give the caller of e.g.
`memmove()`.

Useful events:

  - `ex_no_retire.load_not_complete`: cycles in which the oldest
    instruction is a load that did not complete.
  - `ls_bad_status2.stli_other`: loads that cannot be forwarded from an
    older store (store-to-load forwarding failures).
  - `ls_dmnd_fills_from_sys.{local_l2,local_ccx,dram_io_all}`: data
    cache fills from L2, L3 and memory.
  - `ic_cache_fill_l2`, `op_cache_hit_miss.op_cache_miss`: instruction
    side.
  - `perf stat -M PipelineL1,PipelineL2`: top-down breakdown.

[tools/perf-hot.py](tools/perf-hot.py) aggregates the samples of one
event per instruction and maps them to source lines.

## Top-down breakdown

Percent of dispatch slots (release build at 4d95a6a20):

| Workload        | Retiring | Frontend | (latency) | Backend memory | Bad spec. |
|-----------------|---------:|---------:|----------:|---------------:|----------:|
| bench/          |       49 |       37 |        20 |             11 |         3 |
| 50000shuttle    |       47 |       41 |        23 |             11 |         3 |
| 50krecognize    |       40 |       46 |        23 |             11 |         3 |
| testJoins       |       48 |       35 |        18 |             12 |         5 |
| mondial         |       52 |       28 |        14 |             18 |         2 |
| 200pDoubleFirst |       65 |       11 |         6 |             24 |         1 |
| bintree18       |       31 |       28 |        13 |             39 |         2 |

Data cache misses are rare except for bintree18 (DRAM) and the answer
tries of 200pDoubleFirst: on bench/ there are 1.5 L1 data misses per
1,000 instructions and practically no L3 or memory fills.  Stalls on
loads (including forwarding failures) are part of the 11% backend
share.  The largest loss is the frontend.

## Store-to-load forwarding failures

On bench/ there are 1.2-1.4G forwarding failures per run (58G cycles).
The two largest sources (42% together):

  - `ch->value.clause = chp` after `firstClause()`: the 16-byte struct
    copy reads the `struct clause_choice` that `firstClause()` has just
    written field by field.  31% of the `load_not_complete` samples.
  - `memmove()` of the choice point in redo when the next clause needs
    a frame of a different size, right after `nextClause()` updated it.

4d95a6a20 copies these with scalar moves (`copyWordsScalarUp()`,
`copyClauseChoice()` in pl-incl.h).  The empty asm per word stops GCC
from merging the moves; a plain field-by-field copy is turned back into
a vector move.  Result: 40% fewer forwarding failures, but only 0.5%
fewer cycles and 1% less time on bench/ (boyer 91%, zebra 93%, qsort
93%, pingpong 110%).  The `load_not_complete` samples at the site moved
to other loads; total load-stall cycles dropped by 5%.

Shuttle, recognize and pingpong became 6-12% slower with this commit:
fewer instructions, but 24% more L1-icache misses and 34% more op cache
misses (code layout).  The same happened with scalar loads in `Mark()`
(see [cost-breakdown.md](cost-breakdown.md)).

Also found, not changed:

  - `Mark()` is compiled into 16-byte loads of `tTop`/`gTop` in
    `unify_trie_term()`, `unify_with_occurs_check()`, `unifiable/3`,
    `numberVars()` and `get_answer_table()` (not in the VM).
  - `ls_bad_status2.stli_other` varies by a factor 2-3 between runs of
    the same binary due to ASLR, without a visible effect on cycles.

## Lessons

  - On this CPU the sample of a stalled load marks where the core
    waits, not what fixing it saves.  The out-of-order engine overlaps
    most of these stalls: removing the stall at one site moves the wait
    to the next load.  This happened for every site tried
    (`put_fastheap()`, `Mark()`, `clause_choice`, the atomic
    `TRIE_STAT_INC()`).
  - The hottest load of 200pDoubleFirst (59% of its `load_not_complete`
    samples, 41% of its L2 fills) follows `TRIE_STAT_INC(trie,
    lookups)`, a locked increment, in `trie_insert_flat()`.  Making the
    statistics non-atomic gave no gain (100%): the wait is the cache
    miss on the trie root loaded next.  Rejected.
  - Judge by time (cmp.sh, benchcmp) and check icache counters before
    attributing a change in cycles to the code.

## The frontend

The L1 instruction cache misses on about 13% of the fetches.  These
are served from L2 (`ic_cache_fill_l2`: 210M per 18G cycles on bench/,
about 2.7 per 1,000 instructions), which matches the 19% of the slots
lost to frontend latency.  iTLB misses are negligible.  65% of the
misses are in `PL_next_solution()`, a 93Kb function.  Over all of
bench/, 95% of the VM's cycle samples are in 24Kb of code and 99% in
50Kb, against a 32Kb L1-icache: the hot code is interleaved with cold
code (debugger, exceptions, GC and stack-shift paths).

PGO (trained on bench/ as configured in cmake/PGO.cmake, a core-only
build of 4d95a6a20):

| | PGO / Release |
|-|--------------:|
| 50000shuttle, 50krecognize, 20kpingpong | 81-82% |
| 200pDoubleFirst, testJoins, 10kfib | 91-92% |
| pyramid500, mondial, 1000naiveReverse, bintree18 | 93-97% |
| accVariants, accManyComp | 99-101% |
| bench/ total | 101% (pingpong 79%, sendmore 134%, qsort 114%) |

PGO reduces the frontend share of bench/ only from 37% to 33%.

### Cold paths out of the hot code (bf1a0a2a6)

Branch-stack sampling (`perf record -b`) over bench/ and the tabling
suite gives the executed byte ranges of the VM: the code between the target
of one taken branch and the source of the next ran.
[tools/lbr-cov.py](tools/lbr-cov.py) computes this coverage per
function, [tools/lbr-cold.py](tools/lbr-cold.py) attributes the
never-executed bytes in executed cache lines to source lines and
[tools/lbr-calls.py](tools/lbr-calls.py) lists the calls in executed
and never-executed code.  Before: 70% of the
93Kb of `PL_next_solution()` never executed; the executed code touched
641 cache lines (40Kb) holding 27Kb of executed bytes.  GCC had moved
only 1.3Kb to the `.cold` part.  The never-executed code mostly calls a
few slow-path functions: `raiseStackOverflow()` (80 sites, none
executed), `f_ensureStackSpace()` (54), `growLocalSpace()`,
`PL_error()`, `grow_trail_ptr()`, `growArithStack()`, `tracePort()`, etc.

bf1a0a2a6 adds `COLD` (`__attribute__((cold))`, pl-incl.h) and puts it
on the prototypes of these functions (not on public API such as
`PL_raise_exception()`, nor on functions that are hot in other
workloads, such as `bind_attvar_const()` or `callCleanupHandler()`).
GCC then moves the calling blocks to `.cold`: the hot part shrank from
92.9Kb to 74.2Kb, `.cold` grew from 1.3Kb to 21.3Kb.

| | Release / before |
|-|------------------:|
| 50000shuttle | 81% |
| 50krecognize | 87% |
| accVariants | 85% |
| 20kpingpong | 92% |
| other tabling | 98-101% |
| bench/ total | 98% (nreverse 87%, ops8 91%, zebra 114%, queens_clpfd 106%) |

On shuttle, L2 icache fills dropped from 47.8M to 14.7M and frontend
latency from 28% to 9% of the slots.  zebra became slower due to twice
as many mispredictions of one branch in `do_unify()`
(pl-termwalk.c:343, the loop over the arguments), which did not change:
branch predictor aliasing.

On bench/ the frontend latency share did not change (19.6%), although
L2 icache fills dropped by 26%.  Branch prediction is good there (46M
mispredicts on 78G instructions; 17.6M of 1.9G indirect branches), but
the op cache misses once per 42 instructions: the executed code of the
VM plus its helpers is larger than the op cache (about 6K ops).  The
remaining cold code inside executed cache lines (11Kb) is spread over
about 200 VMIs, a few dozen to a few hundred bytes each.

### Tail-calling VMI functions

Each VMI is a function and `NEXT_INSTRUCTION` is a guaranteed tail call
of the next one, as in CPython 3.14.  Implemented in 7f98a32f0 and
46602a58c, default for GCC since fe54ef75b; see
[tailcall-vm.md](tailcall-vm.md).

Candidates:

  - *Done:* the tail-calling VM, above.
  - PGO with a training set that includes tabling.
  - Data side: the answer trie roots (200pDoubleFirst) and bintree18;
    see [node-allocation.md](node-allocation.md).
