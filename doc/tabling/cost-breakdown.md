# Where the time goes: cost breakdown of the benchmark suite

Status: analysis, started at d4dfa7403 (2026-10-15).  The steps taken
are in a88068028, 239321342, 3788a0c8a, dd79d15cf, 6403c708a,
4d95a6a20 and 6160f7711; the hashes cited for each step below are of
these squashed master commits.

Halving the cost of creating a table ([table-overhead.md](table-overhead.md))
hardly showed in the benchmark totals.  This document breaks down the
cost of each benchmark to decide what to work on next.

## Method

  - `tools/cgbench.sh` runs callgrind on the timed goal only, using
    `cg/1` (a personal library(valgrind) that toggles instrumentation
    with `callgrind_control`).  Loading the program is excluded: for
    bintree18 it is about half of the process time.  The build uses
    `-DVMI_FUNCTIONS=ON` (`build.vmif`), so each VMI is a function.
  - `tools/cgcat.py` charges the exclusive cost of each function to a
    category.  Roots are the tabling foreign predicates, the VMIs, GC
    and malloc.  Other functions pass their cost to their callers in
    proportion to the call costs (gprof style) until it reaches a root.
    `--counts` prints the call counts of key functions; `--top N` shows
    the main functions per category.
  - `tools/counts.pl` counts tables, answers and inferences (native run).
  - `tools/cmp.sh` compares two builds using the best of N runs
    (`PIN=<cpu>` pins both to a CPU).
  - `perf stat` with and without running the goal for cycles, cache
    misses and page faults.
  - The Prolog profiler (`profile/2`) takes too few samples (16 ticks in
    112ms for 200pDoubleFirst) to be useful.

Categories (percentage of the instructions):

| Category | Roots |
|----------|-------|
| VM | VMIs other than below, `PL_next_solution()`: user code and the Prolog part of the tabling library |
| ins | `'$tbl_wkl_add_answer'/4`: answer insertion, including duplicates |
| ret | `T_*` VMIs and `trie_gen/2`: answers from complete tables |
| wkl | `'$tbl_wkl_work'/6`, `'$tbl_pop_worklist'/2`: pairing answers with suspensions |
| susp | `reset/3`, `shift/1`, `call_continuation/1` |
| var | `'$tbl_variant_table'/6`: variant lookup and creating the table |
| cmpl | completing a table (excluding compiling the trie) |
| ctrie | compiling answer tries and discarding their nodes |
| GC | GC and stack shifts |

## Results

Times are from times-10.1.18-52-g5d9f51e16.csv (d4dfa7403) and
xsb@owly.csv.
"Add answer" is the number of calls to `'$tbl_wkl_add_answer'/4`,
"Instr/add" the instructions per call.

| Benchmark | SWI ms | XSB ms | Gap ms | Instr (M) | Instr/ns | Add answer | Answers | Instr/add | VM | ins | ret | wkl | susp | var | cmpl | ctrie | GC |
|---|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|--:|
| bintree18 | 1306 | 446 | 860 | 19,168 | 14.7 | 8,126,470 | 8,126,470 | 2,359 | 47 | 26 | 11 | 0 | 3 | 3 | 1 | 7 | 0 |
| 500pDoubleFirst | 1691 | 849 | 842 | 46,178 | 27.3 | 41,293,746 | 249,001 | 1,118 | 52 | 28 | 14 | 1 | 5 | 0 | 0 | 0 | 0 |
| 100pDblFstLoop | 162 | 39 | 123 | 4,606 | 28.4 | 1,950,498 | 19,602 | 2,362 | 44 | 14 | 3 | 26 | 13 | 0 | 0 | 0 | 0 |
| mondial | 256 | 180 | 76 | 5,813 | 22.7 | 2,455,554 | 2,664 | 2,367 | 54 | 32 | 12 | 0 | 2 | 0 | 0 | 0 | 0 |
| 200pDoubleFirst | 112 | 52 | 60 | 3,052 | 27.2 | 2,607,496 | 39,601 | 1,170 | 52 | 27 | 14 | 2 | 5 | 0 | 0 | 0 | 0 |
| 50000shuttle | 40.5 | 7 | 34 | 931 | 23.0 | 100,001 | 100,001 | 9,311 | 41 | 6 | 0 | 31 | 22 | 0 | 0 | 0 | 0 |
| 1000naiveReverse | 40.1 | 12 | 28 | 812 | 20.2 | 1,001 | 1,001 | 810,747 | 27 | 16 | 20 | 0 | 0 | 16 | 0 | 17 | 2 |
| testJoins | 66.1 | 42 | 24 | 1,544 | 23.4 | 371,293 | 371,293 | 4,157 | 75 | 23 | 0 | 0 | 1 | 0 | 0 | 0 | 0 |
| 50krecognize | 27 | 4 | 23 | 566 | 21.0 | 50,001 | 50,001 | 11,328 | 46 | 5 | 3 | 27 | 18 | 0 | 0 | 0 | 0 |
| 50pDblFstLoop | 21.8 | 5 | 17 | 591 | 27.1 | 237,748 | 4,802 | 2,485 | 43 | 14 | 3 | 26 | 13 | 0 | 0 | 0 | 0 |
| 100pDoubleFirst | 21.4 | 6 | 15 | 403 | 18.8 | 318,746 | 9,801 | 1,264 | 51 | 25 | 13 | 4 | 6 | 0 | 0 | 0 | 0 |
| 20kpingpong | 14.9 | 0 | 15 | 281 | 18.9 | 40,002 | 40,002 | 7,023 | 44 | 9 | 0 | 26 | 20 | 0 | 0 | 0 | 0 |
| 20000shuttle | 15.9 | 3 | 13 | 374 | 23.5 | 40,001 | 40,001 | 9,360 | 41 | 6 | 0 | 31 | 22 | 0 | 0 | 0 | 0 |
| pyramid500 | 19.9 | 7 | 13 | 419 | 21.0 | 248,752 | 186,751 | 1,684 | 43 | 32 | 14 | 0 | 3 | 0 | 0 | 7 | 0 |
| 20krecognize | 10.7 | 1 | 10 | 227 | 21.2 | 20,001 | 20,001 | 11,349 | 46 | 6 | 3 | 27 | 18 | 0 | 0 | 0 | 0 |
| 10kpingpong | 9.1 | 0 | 9 | 141 | 15.5 | 20,002 | 20,002 | 7,042 | 44 | 9 | 0 | 26 | 20 | 0 | 0 | 0 | 0 |
| 500naiveReverse | 10 | 3 | 7 | 203 | 20.3 | 501 | 501 | 405,822 | 28 | 16 | 20 | 0 | 0 | 16 | 0 | 16 | 1 |
| 5000shuttle | 4.2 | 1 | 3 | 94 | 22.4 | 10,001 | 10,001 | 9,400 | 41 | 7 | 0 | 31 | 22 | 0 | 0 | 0 | 0 |
| 50pDoubleFirst | 2.3 | 0 | 2 | 56 | 24.5 | 38,121 | 2,401 | 1,477 | 50 | 22 | 12 | 6 | 8 | 0 | 0 | 1 | 0 |
| 2000shuttle | 1.6 | 0 | 2 | 38 | 23.5 | 4,001 | 4,001 | 9,399 | 41 | 6 | 0 | 30 | 22 | 0 | 0 | 0 | 0 |
| 10kfib | 28.7 | | | 271 | 9.4 | 10,001 | 10,001 | 27,084 | 38 | 8 | 2 | 0 | 1 | 8 | 4 | 8 | 26 |

The total gap to XSB is 2,176ms (SWI 3,833ms, XSB 1,657ms).  By regime:

| Regime | Benchmarks | Gap ms | Share |
|--------|------------|-------:|------:|
| Duplicate answers | pDoubleFirst, mondial | 996 | 46% |
| Many tables and answers | bintree18, pyramid500, naiveReverse | 908 | 42% |
| Answer propagation through continuations | shuttle, pingpong, recognize, pDblFstLoop | 248 | 11% |
| Joins | testJoins | 24 | 1% |

Table creation (var + cmpl) is only significant for naiveReverse, fib
and bintree18.  In bintree18 it is now about 180ms of 1,306ms.

## Findings

### Duplicate answers

pDoubleFirst calls `'$tbl_wkl_add_answer'/4` 166 times per answer and
mondial 920 times.  Both run at a high IPC (500pDoubleFirst: 4.5, 68M
L1 misses for 46G instructions), so this is instruction count.  Per
call (500pDoubleFirst, 1,118 instructions):

  - VM, about 590: backtracking into the compiled answer clause of the
    complete table (`helper_deep_backtrack` 122), `I_EXIT` (87), calling
    the foreign predicate (`I_FCALLDETVA` 81), the clause body.
  - Insertion, about 310, almost all finding the existing answer:
    `trie_insert_flat()` 146, `follow_node()` 87,
    `pl_tbl_wkl_add_answer4_va()` 55, `PL_get_pointer()` 19.
  - Returning answers, about 160: `T_*` VMIs and `TrailAssignment()`
    for the trie arguments.

XSB performs the same number of answer checks: its `statistics/0`
reports 2,607,500 answer check/insert operations for 200pDoubleFirst
(39,605 unique, 2,567,895 redundant), against 2,607,496 calls of
`'$tbl_wkl_add_answer'/4`.  On this machine XSB needs about 20ns per
check and SWI-Prolog 41ns, so the gap is the cost per check.

*Done (a88068028): add the answer when the worker exits.*  delim/4 ran
the worker using reset/3 and, if it succeeded, called
`'$tbl_wkl_add_answer'/4` and failed unless the answer completed the
table.  `'$tbl_reset'(Goal, Ball, Cont, WorkList, Skeleton, Delays)` is
reset/3 with three extra arguments.  For this predicate, `I_EXITRESET`
adds the answer itself and fails unless the answer completes the table,
in which case Cont is 0.  This avoids, per answer, returning to delim/4,
the if-then-else, the frame of the foreign predicate and the test on its
result.  shift/1 treats `'$tbl_reset'/6` as reset/3 (`findReset()`, and
a captured frame becomes `call('$tbl_reset'(call_continuation(...),
...))`).  GC marks the three extra arguments at `I_EXITRESET`.  Since
d8946d5af builds with `prolog_debug` use `'$tbl_reset'/6` as well.

200pDoubleFirst went from 1,170 to 902 instructions per answer check.
Best of 5 against d4dfa7403: 500pDoubleFirst 76%, 200pDoubleFirst 77%,
pyramid500 84%, mondial 89%, 100pDblFstLoop 91%, bintree18 92%,
testJoins 96%, others 96-102%.  Remaining per check (200pDoubleFirst):

| Part | Instructions |
|------|-------------:|
| Trie lookup (`trie_insert_flat()` 146, `follow_node()` 88) | 234 |
| `tbl_add_answer()`, `tbl_reset_add_answer()`, `PL_get_pointer()` | 101 |
| Returning the answer from the compiled trie (`T_*`, `TrailAssignment()`) | 163 |
| Deep backtracking into the trie clause | 108 |
| `I_EXITRESET` and its foreign frame | 111 |
| `I_EXIT` | 59 |

mondial's answers contain floats.  Inserting a float key interns it in
the indirect table of the trie (`intern_indirect()`, `MurmurHashAligned2()`,
`memcmp()`): about 290 of the 775 instructions of answer insertion per
check.

### Many tables and answers (bintree18)

bintree18 has 262k tables and 8.1M answers without duplicates (414Mb
table space), at 2,359 instructions per answer.  It is memory bound: in
the timed part the IPC is 2.7 (7.0G cycles, 18.8G instructions), with
99M L1 misses, 10.6M LLC misses, 1.55M dTLB misses and 267k page faults
(about 1Gb of fresh memory; the system time is not part of the reported
time).  The LLC misses are spread: `follow_node()` 10%,
`compile_trie_node()` 9%, `set_trie_value_word()` 8%, `memmove()` 7%,
`free_component()` 6%, `I_EXIT` 6%, `lookupBlob()` 4% (atom of the
answer trie), `compile_trie()` 3%.

### Answer propagation through continuations

shuttle, pingpong and recognize cost 7,000-11,300 instructions per
answer, while their user code is trivial.  For 50000shuttle each answer
is passed to 2 suspensions, about 4,650 instructions per pair:

  - `'$tbl_wkl_work'/6` (31%): `put_fastheap()` (restoring the
    continuation, 335 per pair), the foreign predicate itself, unifying
    the answer (`do_unify()`, `unify_key()`, `unify_trie_term()`).
  - Calling the continuation (22%): `push_continuation()` (300 per
    pair), the meta call of `call_continuation/1` (`stripModule()`,
    `resolveProcedure()`, `htable_get()`), `reset/3`.
  - VM (41%): the Prolog completion loop and `delim/4`.

XSB is 5-10x faster on these, but the absolute gap is small.

Implemented (239321342):

  - If the goal of `'$tbl_reset'/6` is
    `call_continuation(List)`, I_RESET calls
    `system:call_continuation/1` directly instead of through the meta
    call (455 → about 80 instructions per pair).  Time: shuttle 76%,
    recognize and pingpong 82%, DblFstLoop 84%; more than the 7.5% of
    instructions, presumably due to cache misses of the procedure
    lookup.
  - `'$tbl_wkl_work'/6` unifies the answer trie directly into
    the source skeleton of the dependency instead of building the answer
    and unifying it with `PL_unify()`.  If the skeleton has attributed
    variables (detected by `put_fastheap()` registering attvars), or
    the answer was already needed to filter the suspensions, the old
    path is used.  Time: 89-96%.

After these, 50000shuttle costs 4,040 instructions per pair: VM 1,700
(the completion loop, `delim/4`, `call_continuation/1`, spread over
about 60 VM instructions), `'$tbl_wkl_work'/6` 1,260 (of which
`put_fastheap()` 337, 18 relocations per copy at about 13 instructions
each), resuming 810 (`push_continuation()` 200 per frame) and adding
the answer 275.  None of the remaining C parts is worth more than 2%;
a larger gain requires driving the completion loop from a VM
instruction rather than through four Prolog predicates.

Towards that (also 239321342; A/B against the previous step, best of
7, pinned):

  - I_RESET pushes all environments of the continuation
    list at once (`push_continuation_list()`) instead of running
    `call_continuation/1`.  A list containing `call(Goal)` (a nested
    reset) still uses `call_continuation/1`.  shuttle 89%, recognize
    88%, pingpong 90%, 200pDoubleFirst 86%.
  - On an answer that completes the table, I_EXITRESET
    prunes the choice points of the goal and fails, so
    `'$tbl_reset'/6` only exits on suspension and `completion_step/1`
    calls it without `delim/4`.  6% fewer instructions on shuttle, but
    no gain in time: L1-icache misses doubled (code layout).
  - `'$tbl_reset'/6` is no longer a meta-predicate (its goal
    is qualified by the library or a continuation), avoiding `S_LMQUAL`
    on every resumption.  95-97%.

Not done: folding the iteration of `'$tbl_wkl_work'/6` into the
instruction.  This requires a VM choice point that frees the C state
(`wkl_step_state`, `wl->executing`) when it is pruned, which is what the
foreign predicate interface does now.  After the above, the VM is 22% of
the cycles of 50000shuttle and the foreign redo is only part of it.

### Atomic flags on local frames

`set()` and `clear()` (pl-incl.h) are atomic since f4047d6bb.  The VM
uses them on local frames, e.g., `clear(FR, FR_INBOX)` on every
non-deterministic exit and in `I_SSU_COMMIT` and `I_CUT`.  With about 5
instructions per cycle, these locked instructions were a large part of
the cycles of the VM.  6403c708a adds `setLocal()`/`clearLocal()` and
uses them for frames in pl-vmi.c and pl-wam.c.  Tabling suite 91-99%
(mondial 91%); bench/ 97% overall, det 65%.  On 50000shuttle the VM dropped from 47%
to 23% of the cycles.

### Cycles versus instructions

At this IPC, instruction counts poorly predict time.  `perf record` on
50000shuttle (after the above): VM 23%, `put_fastheap()` 15%,
`ar_func_n()` 10%, `unify_trie_term()` 9%, `push_continuation()` 7%,
`trie_insert_flat()` 7%, `set_trie_value_word()` 6%.  `ar_func_n()`
(for `X is -Y-1`) stalls on the structure copy of the result in
`pushArithStack()`, apparently a failed store-to-load forward of the
`number` just written by the function.  The trie and copy functions
touch memory that is not in the cache.

Fixed in 4d95a6a20:
`moveNumber()` copies only the type and the 8-byte value for small
integers and floats; the structure copy loaded the 40-byte `number` in
16-byte chunks overlapping the separate 4-byte and 8-byte stores that
had just created it.  `ar_func_n()` dropped from 9.9% to 0.9% of the
cycles of 50000shuttle (6% fewer cycles, same instructions).  bench/ is
unchanged overall (eval 93%): the common integer operations do not take
this path.

### Restoring suspensions (`put_fastheap()`)

`perf record` after 4d95a6a20: `put_fastheap()` is 11-16% of the
cycles of shuttle, pingpong and recognize, and 85% of it on a single
load: the relocation pass read back the cells that `memcpy()` had just
written with vector stores, which cannot be store-forwarded.  The
records are small (32-55 cells, 18-33 relocations), but are restored
very often: 2 records 100,000-200,000 times on shuttle and recognize.

Implemented (6160f7711): the record no longer has a list of
relocation points.  Its term part holds only tagged cells
(`duplicate_term()` shares indirects; these follow in a separate part),
so a cell is relocated iff it has `STG_GLOBAL` storage and is not a
functor, using a mask table.  Restoring is a single branch-free pass;
attvars and atoms get a post-pass only if the record holds them (atoms
only while AGC runs).  Suspension records are about 40% smaller.

`put_fastheap()` dropped to 6-9% of the cycles, but time is unchanged
(cmp.sh, best of 9: shuttle 101%, pingpong 103%, recognize 99%,
200pDoubleFirst 98%).  The wait moved to the next reader:
`unify_trie_term()` went from 9.5% to 14.7%, 75-80% of it on `Mark()`,
which GCC's SLP vectorizer compiles into 16-byte loads of `tTop`/`gTop`
that cannot be forwarded from the 8-byte store that just updated
`gTop`.  Reading these with scalar loads (a `volatile` access or an
empty `asm`) removed that site too, but did not improve time either;
the `volatile` variant increased L1-icache and op-cache misses and made
shuttle 15% slower.  Not kept.  Note that `ls_bad_status2.stli_other`
varies 8.7-24M between runs of the same binary due to ASLR, without a
visible effect on cycles.

Not done: avoiding the copies.  `'$tbl_wkl_work'/6` pairs one answer
with each suspension of the cluster and restores the suspension per
pair; backtracking into it discards the copy.  recognize makes 25,001
calls of 1 answer and 2 suspensions, shuttle restarts within one call
with each new answer, so no single call can reuse a copy.  Reuse would
require keeping restored suspensions below the choice point of the
completion loop, i.e., sharing one copy of the continuation between
answers.  That changes the semantics of `nb_setarg/3` on terms of the
continuation, and saves at most the 6-9% above.

Later implemented for a suspension that gets multiple answers in one
call.  See [completion order](completion-order.md).

### Variant answers (500pDoubleFirst)

bintree18 and 500pDoubleFirst are 62% of the total time of the suite.
`a(X,Y) :- a(X,Z), a(Z,Y)` derives each answer many times: on
200pDoubleFirst 2.6M answers are added for about 20k distinct ones.
The run executes 6.7 instructions per cycle and has almost no L2 or L3
fills: it is not memory bound.  The cycle samples on a single load in
`trie_insert_flat()` (after the atomic `TRIE_STAT_INC()`) and later in
`I_EXITRESET` are attribution artifacts; callgrind gives the cost (per
answer, all of the run): 737 instructions, of which trie insertion
230, the answer path (`I_EXITRESET`, foreign frame,
`tbl_reset_add_answer()`, `tbl_add_answer()`, `PL_get_pointer()`) 190,
enumerating the complete `a(k,_)` tables using compiled tries 150 and
backtracking 105.  Implemented (3788a0c8a, dd79d15cf):

  - `trie_insert_flat()` dereferences the arguments once
    and calls `get_child()` inline, `insert_child()` only for a new
    key; `TRIE_STAT_INC()` is a relaxed non-atomic increment.  Trie
    insertion 230 -> 203.  500pDoubleFirst 97%.
  - Variant answers are added without a foreign frame:
    `tbl_reset_add_answer()` decodes the worklist inline and calls
    `trie_insert_flat()` itself; only for a new or conditional answer
    it opens a frame and continues with the node in
    `tbl_add_answer_found()`, so new answers are not looked up twice
    (bintree18 101%).  737 -> 643 per answer; 500pDoubleFirst 83%.
  - `T_TRY_*` saves `TrieOffset` in the `CHP_JUMP` choice
    point (`value.jump.trie_offset`) instead of trailing it; shallow
    and deep backtracking restore it.  643 -> 601 per answer;
    500pDoubleFirst 93%, accManyAtom 88% (-14% instructions).
    accVariantsComp 106% with unchanged instructions and 33% more op
    cache misses (layout).

Suite after these: total 45%, avg 48%.  Remaining per answer: trie
insertion 200 (two hashed child lookups of about 25 each), enumeration
of the compiled tries (choice point per answer, deep backtracking into
the trie clause) and `I_EXITRESET`/`tbl_reset_add_answer()` 98.

### Access to completed tables (acc*)

The acc* benchmarks enumerate completed tables through the compiled
trie (`T_*` instructions).  On accManyComp, 72% was answer return and
23% `TrailAssignment()`: the trie VM kept its state in three frame
slots and trailed every update, about 10 trailed assignments (290
instructions) per answer, plus undoing them in `helper_deep_backtrack`.

Implemented (dd79d15cf): each slot is trailed at most once
per choice point.  `T_TRY_*` trails the argument offset; the current
term and the argument stack are trailed on their first change after a
choice point, recorded in a new frame slot.  Trailing all three slots
in `T_TRY_*` made flat tries (accManyAtom, one `T_TRY_*` per answer)
21% slower, as these did only one trailed assignment per answer.

| Benchmark       | before (ms) | after (ms) |      |
|-----------------|------------:|-----------:|-----:|
| accManyArgs     |        90.7 |       67.8 |  75% |
| accManyComp     |        77.5 |       60.1 |  78% |
| accOneComp      |       143.6 |       90.3 |  63% |
| accVariantsComp |       111.4 |      105.3 |  95% |
| accManyAtom     |        53.3 |       52.2 |  98% |

(best of 7, pinned; other benchmarks unchanged)

### Other

  - fib spends 25-34% in stack shifts (`growStacks()`,
    `update_environments()`) due to the deep recursion.  The benchmarks
    take 1-29ms.
  - testJoins is 75% VM, mostly user code.

## bintree18 compared to XSB

XSB performs the same work: 262,147 tables and 8,126,474 answer
inserts without duplicates, and 524,287 variant calls (each table is
also called by the top-level enumeration of `path(_,_)`).  Its table
space is about the same (477Mb against 414Mb).  Per answer in the timed
part (perf stat with and without the goal; SWI-Prolog at a88068028):

| | Instructions | L1 misses | LLC misses |
|-|-------------:|----------:|-----------:|
| XSB | 855 | 5.3 | 0.57 |
| SWI-Prolog | 2,008 | 12 | 1.3 |

The SWI-Prolog cost is spread: inserting the answer 643 (`follow_node()`
for the new node 187, `trie_insert_flat()` 147), the VM 543 (3 `I_EXIT`
per answer, 90), returning answers from the trie of the completed child
252 (`trie_gen/2`: the tables have fewer than
`table_compile_threshold` nodes per answer), `I_EXITRESET` and
backtracking 249 and compiling the trie on its second call 171.
Enumerating the trie on the second call rather than compiling it would
save about 60 per answer (compiling and running the clause, 240, against
enumerating, 180) but would keep the nodes, which use more memory than
the clause.

## Candidates

In order of the gap they address:

  0. *Done (a88068028):* `update_delay_list()` handles unconditional
     answers without delay information inline, and tries no longer
     maintain reference counts for built-in atoms (the value `trienode`
     of each answer).  bintree18: -46 instructions per answer (-1.2%).
  1. Duplicate answers: *done* for the path from the worker to the
     answer trie (see above).  Remaining: a cheaper lookup of indirect
     keys (floats, mondial) and deep backtracking into the trie clause.
     `tbl_reset_add_answer()` no longer uses `PL_get_pointer()`:
     worklists are integer handles since fddce0916.
  2. bintree18: memory locality and volume of answer tries
     (`set_trie_value_word()`, compiling at completion,
     `free_component()`).  The atom per answer trie is gone for most
     private tables since 2125e7114.
  3. Answer propagation: `put_fastheap()`, `push_continuation()` and the
     meta call of the continuation.
