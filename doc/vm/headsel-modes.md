# Head selection: learning the call mode

This note records what we try to stop the head selection trees
(headsel.md) from switching on arguments that calls leave unbound, and
how the attempts compare.  headsel.md §14 found that such switches cost
more than the choicepoint they save: in the derive family (`derive`,
`log10`, `times10`, `divide10`, `ops8`) the tree executes 2-14% fewer
instructions but runs 8-13% slower in bt mode, because each switch is a
chain of dependent loads (about 19 cycles per call).

## 1. Prior art: YAP's just-in-time indexing (JITI)

Sources (text in `tmp/jiti/`):

  - V. Santos Costa, K. Sagonas, R. Lopes.  *Demand-Driven Indexing of
    Prolog Clauses.*  ICLP 2007, LNCS 4670.
  - V. Santos Costa.  *On Just in Time Indexing of Dynamic Predicates
    in Prolog.*  EPIA 2009.
  - V. Santos Costa, R. Rocha, L. Damas.  *The YAP Prolog System.*
    TPLP 12(1-2), 2012, §6.

The mechanism:

  - A `dindex_on_*` instruction stands for a switch on one argument
    that was not built yet.  If the argument is unbound, execution
    falls through to the next instruction (the next argument, finally
    a try/retry/trust chain).  If it is bound, the VM collects the
    symbols of the candidate clauses by walking their code, builds the
    table and overwrites the instruction with the `switch_on_*`.  Only
    the bucket that is taken is expanded further; a bucket with one
    clause is a `jump`, with no further indexing.
  - Arguments are tried in a fixed order (1..n in YAP).  YAP builds all
    indexing code on demand, starting from the first call: "it
    generates multi-argument indices based on the indexing patterns for
    the first call of a predicate" (EPIA §2).  Nodes waiting for an
    argument to be bound are *wait nodes*, also in the unbound case of
    a type switch.
  - A call that reaches a wait node with the argument bound expands
    that subtree only.  `expand_index` does not know where it is: it
    re-walks the tree from the root to find the candidate clauses.
  - Construction is at most once per table and at most doubles the
    cost of the call that triggers it; it turns O(n) clause selection
    into O(1).  Speedups 16-577x on ILP and program analysis data;
    overhead in the noise where it does not help.
  - Dynamic code: a stable tree structure, local updates, logical
    update view by reference counts and deferred freeing.

SWI-Prolog's clause indexes (`pl-index.c`) already cover the large
predicates JITI targets: hash indexes on any argument, deep and
multi-argument, built on demand from the bound arguments of a call.
What head selection takes from JITI is that a tree only switches on
arguments calls actually bind.

## 2. Design (J1)

  - **First call.**  `S_VIRGIN` passes the arguments of the call to
    `createSupervisor()`.  `hselSupervisor()` records the arguments that
    call binds, plus those mode/1 declares `+`, as `bound` (a bitmask of
    the first 64 arguments; later ones always count as bound).
    `choose_path()` only considers paths in these arguments.  Without a
    call (`S_WRAP`, thread-local copies), all arguments count as bound,
    as before: the supervisor of a wrapped predicate cannot be replaced
    from the tree.
  - **Wait leaves.**  A leaf with several candidates that a test on an
    excluded argument could split starts with
    `S_HSEL_WAIT Args Record Jump`.  It checks the arguments in Args;
    if all are unbound it continues at the leaf.  If one is bound, it
    counts the call in its record and runs the call through `S_STATIC`,
    whose clause indexes use the bound argument: until the tree is
    rebuilt, such calls are no worse off than without head selection.
    This mattered: with the tree's leaf instead, `cdet2` in
    `test_det_decl.pl` left a choicepoint.
  - **New mode.**  After `HSEL_MODE_CALLS` (8) such calls,
    `hselNewMode()` rebuilds the tree with the arguments of that call
    added to `bound`, kept in the table header (next to the hot leaves,
    which were removed later: headsel.md §15).  At most
    `HSEL_MAX_REBUILDS` (8) rebuilds; once used up, no waits are
    emitted.
  - **Root.**  If no argument the first call binds can split the
    clauses, the tree is just `S_HSEL_WAIT` and a leaf.  Waits and counts
    are emitted before their leaf, so the root is always the entry.

Differences from YAP:

  - We replace the whole tree instead of patching a node.  The
    rebuild is cheap (at most 32 clauses), and the machinery exists for
    hot leaves (headsel.md §14).
  - A threshold of 8 calls instead of the first one: a single odd call
    should not fix an argument for good.  `S_STATIC` covers the calls
    in between.
  - `bound` is per predicate, not per node.

## 3. Variants

| id | change | commit |
|---|---|---|
| B0 | baseline: headsel.md §14 (all paths, hot leaves, occurs leaves) | 7f4376006 |
| J1 | switch only on arguments calls bind (§2) | 046bc394b |
| J2 | J1, and the leaf after `S_HSEL_WAIT` knows the waited arguments are unbound | 2ca123ac9 |
| J3 | J2, with a second leaf for attributed variables instead of `S_STATIC` | 5319a3c87 |
| J3b | J3, choosing that leaf by a branch instead of a select | 9eac55ca3 |

**J2.**  `S_HSEL_WAIT` only continues at its leaf if the arguments it
waits for are unbound, so the leaf is computed with these arguments
known to be unbound (`wait_unbound()`).  This restores what the switch
on the output argument gave B0 (a head that repeats a variable in the
output is certain, see `S_HSEL_OCCURS`), without its dependent loads.
For this, a call passing an attributed variable for a waited argument
also goes to `S_STATIC` (not counted as a new mode): binding it may
fail.

**J3.**  The selection statistics of J2 (§5) showed
`dif:dif_c_c_l(Unifier, OrNode)` going from 0 to 20K events in Alpino.
Its first clause is `nonvar(OrNode), !`, and OrNode is usually an
attributed variable.  B0 switched on it and its attvar case excluded
the first clause; J2 sent these calls to `S_STATIC`, which tries the
first clause and retries.  `S_HSEL_WAIT Args Record Var AttVar` now
continues at a second leaf if one of the waited arguments is
attributed, computed with them known to be attributed: as the attvar
case of a switch, it may drop clauses whose guard needs them bound but
does not trust a clause that binds them.

**J3b.**  J3 chose the jump as `PC[attvar ? 3 : 2]`.  The compiler
makes that a conditional move, so the address of the next instruction
depends on the tag of the argument: the same dependent chain the switch
on the output argument had.  J3 executed the instructions of J2 but took
5-8% more cycles in the derive family.  The attributed case is now a
branch inside the unlikely path.

## 4. Results

Benchmarks: `tmp/vm-guard/base` (`run.sh`, `cmp.sh`), `build.core`,
best of 5 on a pinned core; instructions are exact, times vary by up to
±8% between runs of identical code (`nreverse`, `qsort` with 0.0%
instruction change), so only consistent changes in time count.  Mode
declarations are in effect in all runs (`nand`, `log10`, `eval`, `mu`
declare modes; the B0 numbers in headsel.md §14 had them broken).
Comparisons in `tmp/jiti/cmp-*.txt`.

Against B0 (instructions / time bt / time det):

| program | J1 | J2 | J3b |
|---|---|---|---|
| derive | +11.2% / −4.8% / +1.4% | +2.8% / −6.9% / −6.5% | +2.2% / −6.7% / −4.7% |
| times10 | +22.4% / −7.3% / +9.7% | +2.8% / −8.2% / −5.9% | +2.2% / −8.6% / −6.2% |
| divide10 | +7.2% / −4.7% / +0.2% | +2.4% / −3.0% / −5.2% | +1.9% / −5.9% / −4.4% |
| ops8 | +8.7% / −2.4% / +1.0% | +2.7% / −4.9% / −3.2% | +2.1% / −5.1% / −2.1% |
| log10 (`mode(d(+,?,-))`) | −0.0% / +1.3% / −0.6% | −0.0% / −0.9% / −1.0% | −0.0% / −0.3% / −1.2% |
| fast_mu | −1.8% / −8.7% / −8.1% | −1.6% / −8.8% / −10.5% | −1.7% / −10.6% / −9.5% |
| **classic suite** | +2.2% / −1.6% / −0.1% | +0.5% / −2.3% / −2.2% | +0.4% / −3.1% / −2.0% |
| **new suite** | +0.2% / −0.2% / −0.3% | −0.0% / −0.9% / −1.0% | −0.0% / −0.8% / −1.2% |

J1 removes the switches on the output argument of `d/3`: fewer cycles
in bt mode, but the choicepoints are back (instructions +7..+22%,
`times10` det +9.7%).  J2 gets most instructions back while keeping the
time: the derive family is now faster than B0 in both modes.  `log10`
does not change: its mode declaration already kept argument 3 out of
the tree, which is what J1 learns for the others.  J2 and J3b still
execute about 2% more instructions than B0 in the derive family: the
leaves are the same, but `S_HSEL_WAIT` (a loop over the waited
arguments) does more than the `S_HSEL_KEY` it replaces; it costs no
cycles.  J3 is not in this table: its suite run was 7-12% slower than
J2 on the derive family at equal instructions (see J3b in §3).

Cycles and instructions of the derive family in bt mode (`perf stat`,
best of 3, `tmp/jiti/cyc.sh`, `tmp/jiti/cyc-*.txt`):

| program | cycles B0 | J2 | J3 | J3b |
|---|---:|---:|---:|---:|
| derive | 1.56G | 1.48G | 1.61G | 1.45G |
| ops8 | 1.41G | 1.39G | 1.49G | 1.37G |
| times10 | 1.78G | 1.70G | 1.80G | 1.63G |
| divide10 | 1.88G | 1.83G | 1.93G | 1.83G |

| program | instructions B0 | J2 | J3b |
|---|---:|---:|---:|
| derive | 7.19G | 7.41G | 7.36G |
| ops8 | 6.64G | 6.82G | 6.78G |
| times10 | 8.31G | 8.56G | 8.51G |
| divide10 | 9.34G | 9.59G | 9.54G |

For comparison, `log10` took 1.55G cycles before headsel.md §14, 1.78G
with B0 when its mode declaration was broken, and 1.59G with it.

## 5. Selection statistics

Events (choicepoints + retries) per call, from the `sel-stats` build
(guards.md §4; `tmp/vm-guard/dyn`, `hselcmp.pl`), with head selection
off, B0 (`out-step3`), J2 and J3 (`out-j2`, `out-j3`):

| workload | off | B0 | J2 | J3 |
|---|---:|---:|---:|---:|
| alpino | 0.85 | 0.65 (−24%) | 0.64 (−24%) | 0.64 (−24%) |
| ape | 1.24 | 0.74 (−40%) | 0.73 (−41%) | 0.73 (−41%) |
| chat80 | 1.03 | 0.67 (−35%) | 0.67 (−35%) | 0.67 (−35%) |
| chr | 1.16 | 1.04 (−10%) | 1.05 (−9%) | 1.04 (−10%) |
| clpfd | 0.43 | 0.25 (−43%) | 0.24 (−44%) | 0.24 (−44%) |
| eye | 1.15 | 0.69 (−40%) | 0.67 (−41%) | 0.67 (−41%) |
| scasp | 1.19 | 0.86 (−27%) | 0.86 (−28%) | 0.86 (−28%) |
| xref | 1.63 | 1.14 (−30%) | 1.14 (−30%) | 1.14 (−30%) |
| bench reader | 1.31 | 0.85 (−35%) | 0.84 (−36%) | 0.84 (−36%) |
| bench xref | 0.32 | 0.18 (−45%) | 0.14 (−55%) | 0.14 (−55%) |
| bench nlp | 0.91 | 0.63 (−31%) | 0.62 (−31%) | 0.62 (−31%) |
| bench writer | 1.07 | 0.30 (−72%) | 0.30 (−72%) | 0.30 (−72%) |
| bench rules | 0.34 | 0.15 (−56%) | 0.15 (−56%) | 0.15 (−56%) |
| bench meta | 0.67 | 0.43 (−35%) | 0.43 (−35%) | 0.43 (−35%) |
| bench chrlike | 0.96 | 0.81 (−16%) | 0.80 (−16%) | 0.80 (−16%) |
| bench json | 0.59 | 0.47 (−21%) | 0.47 (−21%) | 0.47 (−21%) |
| bench compiler | 0.50 | 0.25 (−50%) | 0.25 (−51%) | 0.25 (−51%) |
| bench symbolic | 1.94 | 0.40 (−79%) | 0.39 (−80%) | 0.39 (−80%) |
| bench datastruct | 0.35 | 0.06 (−83%) | 0.05 (−85%) | 0.05 (−85%) |

Per predicate (`worse.pl`):

  - J2 against B0 lost `bool:neg___2__0/3` in CHR (+30K) and
    `dif:dif_c_c_l/2` in Alpino (+20K): calls with an attributed
    variable in a waited argument went to `S_STATIC`.  J3 fixes both.
  - J3 has no predicate with more events than with head selection off
    or than B0.  APE's `tokenizer:expand_contracted_forms/2` (+9.5K
    against off in B0) is gone.
  - Largest gains of J3 over B0: `scasp_solve:mkgoal/3` (6.6M → 0),
    EYE `getnumber/2` (394K → 0), `bench:decl_pi/2` (275K → 0),
    `bench:balance/6` (959K → 778K), `alpino_lc_in:predict_/7` (449K →
    290K), APE `grammar_words:get_position/3` (134K → 0); not analysed
    one by one.

The statistics count `S_HSEL_WAIT` at the root as a call, and a call it
passes to `S_STATIC` once.


## 6. Where we stand (J3b)

### Memory

Supervisor sizes at the end of each workload (`'$supervisor_size'/3` in
`sel-stats`, `tmp/jiti/mem/mem.pl`):

| workload | predicates | trees | tree bytes | avg | max | all predicates | trees/predicates |
|---|---:|---:|---:|---:|---:|---:|---:|
| alpino | 9,935 | 807 | 650,904 | 807 | 32,528 | 171,940,448 | 0.4% |
| ape | 4,229 | 350 | 360,160 | 1,029 | 15,040 | 14,977,640 | 2.4% |
| chat80 | 4,163 | 333 | 194,608 | 584 | 31,824 | 6,201,632 | 3.1% |
| chr | 4,050 | 335 | 130,856 | 391 | 3,568 | 6,200,880 | 2.1% |
| clpfd | 3,672 | 192 | 75,960 | 396 | 4,264 | 5,176,888 | 1.5% |
| scasp | 6,381 | 298 | 122,016 | 409 | 4,856 | 8,297,616 | 1.5% |
| xref | 9,845 | 386 | 186,312 | 483 | 3,240 | 23,846,272 | 0.8% |
| bench (11 programs) | ~3,700 | 136-195 | 48-95K | 355-486 | 2,880-10,192 | 5-7M | 0.9-1.6% |

Trees cost 0.4-3.1% of the memory of all predicates.  Most are a few
hundred bytes; the largest (20-32KB) belong to predicates of 18-32
clauses with many keys, e.g. `newdic:verb_form/4` (31.8KB of its 39.4KB)
and `alpino_unknowns:potential_name_fsa_not_begin/6` (32.5KB).  Every
switch table reserves 9 words for the unbound, attributed and class
targets, and hashed tables use 2 slots per key.

### Time

Share of cycles (`perf record`, `tmp/jiti/perf`, `classify.py`) in
clause selection: supervisor VMIs except `S_TRUSTME` (which is also the
entry of every single-clause predicate), clause index lookup and
building (`pl-index.c`), tree building (`pl-headsel.c`) and shallow
backtracking.  Not included: head unification of clauses that fail,
which runs in the `H_*` VMIs.  Profiles are not pinned; total cycles
vary by a few percent (`b_chrlike` +5.5% is noise: pinned it is 0.7%).

| workload | selection off | selection on | of which tree | cycles on vs off |
|---|---:|---:|---:|---:|
| alpino | 9.3% | 7.5% | 2.0% | -0.8% |
| ape | 14.1% | 12.6% | 5.6% | -2.6% |
| chat80 | 13.9% | 18.2% | 9.0% | +0.0% |
| chr | 18.8% | 18.5% | 1.2% | +0.4% |
| clpfd | 12.8% | 7.7% | 5.4% | -2.6% |
| scasp | 17.8% | 14.2% | 4.9% | -3.7% |
| xref | 13.3% | 13.8% | 5.7% | -0.2% |
| b_chrlike | 2.0% | 2.4% | 0.1% | (noise) |
| b_compiler | 14.2% | 8.4% | 3.7% | -7.6% |
| b_datastruct | 11.0% | 5.6% | 3.8% | -2.1% |
| b_json | 27.3% | 17.7% | 10.8% | -10.6% |
| b_meta | 32.1% | 22.8% | 12.3% | -8.1% |
| b_nlp | 20.3% | 17.1% | 7.0% | +0.0% |
| b_reader | 29.3% | 23.5% | 7.2% | -6.2% |
| b_rules | 12.6% | 8.6% | 5.6% | -4.5% |
| b_symbolic | 30.1% | 17.8% | 15.5% | -13.2% |
| b_writer | 22.9% | 15.5% | 4.8% | -3.2% |
| b_xref | 14.1% | 7.6% | 5.2% | -0.9% |

chat80 is a short run (0.2s) in which building trees takes 1.3%.

The samples in the tree VMIs are mostly not their own work: a VMI that
dispatches on data (a switch to the next node, a wait or a leaf to the
clause) is charged the misprediction of that indirect jump.  In `derive`
35% of the samples land in `S_HSEL_SWITCH` and `S_HSEL_WAIT`.

### What remains

  - **SSU predicates** get no tree (done since, see §8).  `lists:member_var_/3` is called
    11.5M times in the CHR workload (of 14.6M calls) with one event
    each, 2.5M times in Alpino.
  - **More than 32 clauses**: `alpino_lc_in:lc_vc/46` (373 clauses)
    has 8.1M events in 1.3M calls; most of Alpino's remaining head-fail
    retries (0.15/call) are in such predicates.
  - **No head test**: e.g. `hdrug_flag/2` (4M calls, 1 event each) and
    `apply_macros/0` (2 events per call) select on body calls
    (`current_prolog_flag/2`, `local_flag_value/2`), which no tree can
    test.
  - **Dispatch chain**: switch → `S_HSEL_WAIT` → leaf → clause are up
    to four data-dependent indirect jumps per call.  Leaves of one
    clause could be folded into the switch table (jump to the clause
    code directly) and `S_HSEL_WAIT` into its leaf.
  - **Table size**: the 9 fixed slots per switch could be dropped for
    switches whose class targets are all equal (`HSEL_CLASSES` unset).

## 7. Shortening the dispatch chain

A call through a tree takes up to five dispatches: switch, wait, occurs
test, leaf, clause.  Measured A/B in one build directory
(`tmp/jiti/ab.sh`, `perf stat` cycles; the derive family, bt).

### F1: fuse the wait with a leaf of one clause (kept, 34bdd99a0)

`S_HSEL_WTRUST Args Record Clause AttVar` waits and trusts Clause.
`S_HSEL_WTRUST_OC` trusts it only if occurs_check is false and falls
through to the leaf for occurs_check true otherwise, which also replaces
`S_HSEL_OCCURS` there (instructions have at most 4 operands).  `d/3` of
derive shrinks from 124 to 93 codes.

| program | instr J3b | F1 | cycles J3b | F1 |
|---|---:|---:|---:|---:|
| derive | 7.361G | 7.280G (-1.1%) | 1.42-1.47G | 1.38-1.39G (-4%) |
| ops8 | 6.777G | 6.719G (-0.9%) | 1.35G | 1.29G (-4.6%) |
| times10 | 8.508G | 8.431G (-0.9%) | 1.65-1.68G | 1.60-1.63G (-2.5%) |
| divide10 | 9.536G | 9.459G (-0.8%) | 1.81-1.82G | 1.68-1.72G (-6%) |

Over the suite: instructions -0.2% (classic), 0 (new); times within
noise.  callgrind on derive: the selection VMIs drop from 55.9M to 50.2M
instructions per 1M calls.

### F2: let the switch run a leaf of one clause (rejected, reverted)

`S_HSEL_SWITCH` and `S_HSEL_KEY` tested whether the target is
`S_TRUSTME` and trusted the clause without dispatching it.  The test
runs on every switch, also where no such leaf is reached (derive):
instructions +0.9% (classic) and +0.5% (new), no time gained.  Folding
the clause into the switch table itself (a tagged target) would avoid
the load and compare, but still costs a test per switch.

## 8. SSU predicates

An SSU clause (`Head => Body`, `Head, Guard => Body`, and `?=>` as
stored) starts with `I_CHP`, which makes sure the frame has a
choicepoint, unifies the head and then fails in `I_SSU_COMMIT` or
`I_SSU_CHOICE` if the trail grew since that choicepoint: the head bound
a variable of the call.

### S1: trees for SSU predicates (1f56bdecc)

  - A clause is excluded where one of its head tests passes through a
    subterm the call left unbound (or attributed).  This is needed for
    soundness, not only for pruning: without it a clause that binds the
    caller's variable could count as certain and commit (mutation: the
    tests of plunit itself fail with "No rule matches").
  - Repeated head variables never make a clause certain
    (`HSEL_CERTAIN_NOOC` does not apply).
  - `I_SSU_COMMIT`, and a guard of type tests ending in the cut after
    `I_SSU_CHOICE`, count as a commit.
  - `isHselSupervisor()` looks past the `S_SSU_DET` (and `S_DET`,
    `S_MQUAL`) prefix.

`lists:member_var_/3` gets the ideal tree: `[_|_]`, `[]`, unbound and
any other value each go to one clause.

### S2: no choicepoint for a certain SSU clause (991cbc6c3)

The leaf still entered the clause at `I_CHP`, so each call made a
choicepoint that the commit removed.  A leaf whose single clause is SSU,
certainly matches and commits now uses `S_SSU_TRUSTME`, which enters the
clause after `I_CHP`.  `I_SSU_COMMIT` and `I_SSU_CHOICE` only test the
trail and pop the choicepoint if `BFR` belongs to the frame.  A wait is
not fused with such a leaf (F1): the choicepoint costs more than the
dispatch.

CHR workload (`tmp/jiti/abw.sh`, build/, 2 rounds each):

| | instructions | cycles |
|---|---:|---:|
| before (7ca708eaa) | 20.58G | 4.81-4.84G |
| S1 | 20.38G (-1.0%) | 4.82-4.87G |
| S2 | 19.84G (-3.6%) | 4.81-4.82G (-0.5%) |

Suite (F1 → S2): `det` -15.9% instructions, -21% time; classic total
-0.6% instructions, new 0; no regressions.  The cycles gain on CHR is
small: creating and discarding the choicepoint has a high IPC.
