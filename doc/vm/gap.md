# Where does the gap with Ciao come from?

Ciao runs the suite about 1.6x faster than SWI-Prolog (`comparison.md`
§1).  This note asks *what kind* of problem that is:

* argument passing over the stack;
* too many features wired into the VM;
* data representation;
* something else.

It combines four measurements:

* callgrind with cache simulation over all 46 suite programs;
* ablation builds that switch VM features off;
* VMI counts per call (`O_CALLSTATS`);
* a study of the Ciao engine, in `tmp/gap/ciao.md` with data in
  `tmp/gap/ciao/`.

Machine and build as in `comparison.md`: `build/`, RelWithDebInfo,
VMI_FUNCTIONS, `-O`.

**Short answer.** No single feature or representation choice explains
the gap.

* **Number of VMIs.** SWI-Prolog executes 2–3 times as many VM
  instructions per inference as Ciao: 14 VMIs per call (geometric mean,
  10–30) against 4–9 for Ciao.
* **Cost per VMI is the same.** SWI's VMIs cost 18–40 machine
  instructions each including dispatch; Ciao's cost ~29.
* **The call protocol.** Creating the frame, selecting the clause,
  entering the body, the LCO moves and the exit take **31% of all
  instructions** over the suite.
* **Argument building.** Copying every argument into the new frame
  takes another **11–13%**.
* **Features are cheap.** Switching off signal handling, the inference
  counter, the debugger hooks and attributed-variable tests saves 1.8%.
* **Memory traffic** per machine instruction is the same as Ciao's.
  Ciao keeps its argument registers in memory too.
* **Data representation** costs roughly 10–15% on list-heavy code (§5)
  and less elsewhere.  That is real, but secondary.

## 1. Method

* **Callgrind.** `tmp/gap/swi/cgrun.sh` runs every suite program under
  `valgrind --tool=callgrind --cache-sim=yes` with N iterations
  (factor 0.3) and with 0 iterations, and subtracts the two.  Over the
  46 programs that takes about 3.5 CPU-hours.
* **Attribution.** `tmp/gap/swi/fnstats.py` attributes the cost to
  functions: each VMI is a function under VMI_FUNCTIONS, and each `VMH`
  a `helper_*` function.  `tmp/gap/swi/categories.py` maps those to
  categories.
* **Per LI.** Figures per LI use the LI count from the Ciao study:
  SWI-Prolog's inferences under `-O`, i.e. calls of user predicates.
* **Ablations.** `tmp/gap/ablate.patch` adds `ABL_*` macros to a
  worktree.  `tmp/gap/ablate.sh` builds one variant per macro and
  measures `perf stat instructions:u` over the suite, N minus
  0 iterations.
* **VMI counts.** `tmp/callstats/` (`O_CALLSTATS`) provides the counts.

## 2. The overall picture: where SWI-Prolog's instructions go

Each figure is a share of the machine instructions of the timed part,
as a mean over the 46 programs.  The full per-program table is in
`tmp/gap/swi/categories.txt`.

| category | share | what is in it |
|---|---:|---|
| call | 12.1% | `I_CALL`, `I_DEPART`, `I_TCALL`, `depart_or_retry_continue`, `I_ENTER`, `L_NOLCO`, `I_CONTEXT` |
| exit | 2.6% | `I_EXIT`, `I_EXITFACT`, `exit_continue` |
| LCO moves | 2.6% | `L_VAR`, `L_*` |
| clause selection | 13.7% | `S_*` supervisors, indexing, `visibleClause` |
| backtracking and cut | 8.8% | choicepoints, `discardChoicesAfter`, shallow/deep backtrack, `I_CUT`, `C_*` |
| head unification | 18.4% | `H_*` |
| argument building | 10.8% | `B_*` except the unify instructions |
| body unification | 6.6% | `B_UNIFY_*`, `B_EQ_*`, `do_unify`, compare |
| arithmetic | 10.8% | `A_*` and the C arithmetic |
| foreign and builtins | 3.5% | `I_FCALL*` and C predicates |
| GC | 2.4% | |
| other | 7.4% | meta-calls, `arg/3`, tries (tabling), assert |

The call protocol is call + exit + LCO moves + clause selection:
**31%**.  Argument building adds another 11%, so **42% of all
instructions** go to transferring control and data between
predicates.  Head unification takes 18%.

**Memory traffic** is the same as Ciao's per machine instruction:

| | Dr/Ir | Dw/Ir |
|---|---:|---:|
| SWI-Prolog, all programs | 0.23–0.29 | 0.08–0.16 |
| Ciao, nreverse | 0.29 | 0.08 |
| Ciao, tak | 0.30 | 0.14 |
| Ciao, derive | 0.30 | 0.12 |

SWI-Prolog does *more* of everything, not more memory traffic per unit
of work.  Per LI:

| program | SWI Ir | SWI Dr | SWI Dw | Ciao Ir | Ciao Dr | Ciao Dw |
|---|---:|---:|---:|---:|---:|---:|
| nreverse | 264 | 67 | 24 | 124 | 36 | 10 |
| tak | 441 | 111 | 53 | 338 | 102 | 47 |
| derive | 569 | 130 | 56 | 328 | 98 | 41 |

On nreverse, writes differ the most (2.4x).  That fits the frame
bookkeeping: Ciao writes nothing per call except the continuation.

## 3. Hypothesis: features wired into the VM

**Ablations.** Each `ABL_*` macro removes one feature from the hot
paths.  A removed feature makes the system incorrect.

| ablation | removes | geomean | largest |
|---|---|---:|---|
| `ABL_SIG` | inference counter; `LD->alerted` tests in depart, `I_ENTER`, `I_EXIT`, `I_EXITFACT` | −0.36% | poly_10 −14% (*) |
| `ABL_DBG` | `FR_WATCHED` test in `I_TCALL`, `HIDE_CHILDS` propagation, `last_call` flag test in `L_NOLCO` | −1.06% | nreverse −4.3% |
| `ABL_ATTVAR` | the attvar test in `bindConstVM()` | −0.33% | query −1.4% |
| all three | | **−1.80%** | poly_10 −15.6%, det −9.2%, nreverse −7.5% |

(*) The poly_10 figure is GC that no longer runs: without the
`alerted` test, GC requests are never handled.  The real cost of the
signal checks is below 0.36%.

**Not measured.** Three more ablations would not boot:

* `ABL_GEN`: no LUV generation in the frame for static code;
* `ABL_PROF`: no `prof_node` reset;
* `ABL_FRAME`: no `level`, no `clause = NULL`.

The system depends on these fields.  Statically:

* `setGenerationFrame()` is ~7 instructions per call.  It contains a
  transaction test and a 64-bit read loop of `GD->generation`.
* `FR->prof_node = NULL` is 1 store.
* `level` (load, add, store) and `clause = NULL` are 4 instructions.
* `flags` (load, mask, store) is 3 instructions.

At the median of ~460 instructions per call (`tmp/callstats`), that is
≤ 3%.

**Conclusion: features cost about 4–5% in total.**  This is not the
gap.  Ciao has none of these costs: its debugger uses interpreted code
and its profiler is a separate engine build.  Even removing them all
would close only a small fraction of a 1.6x difference.

## 4. Hypothesis: argument passing over the stack

Ciao's X registers are not machine registers either.  They are
`w->x[]`, an array in the worker struct, addressed through byte
offsets precomputed in the bytecode.  Memory traffic (§2) does not
separate the two systems.  What differs is *how many* moves are
needed and *what each move costs*.

* **Moves.**
  * SWI-Prolog builds each call's arguments with one `B_*` per
    argument, into the new frame.
  * Ciao's compiler allocates registers so that values are already
    where the next call needs them.
  * For app/3, `unify_x_variable(0)` writes the tail straight into A1,
    so there are 0 moves for Ciao against 27 instructions of `L_VAR`
    for SWI.
  * On tak, `B_*` costs 86 instructions per LI against 13 for Ciao's
    `put`.
  * Over the suite, argument building is 10.8% and LCO moves 2.6%.
* **Cost per move.**
  * `B_VAR` is not a register move.  It dereferences the variable,
    *globalises* an unbound local variable, and turns a variable into
    a reference (`makeRef`).
  * The fast path is ~13 machine instructions.
  * `put_x_value` is 1–3 instructions.
  * The globalisation is the price of SWI-Prolog's frame-based argument
    passing: an argument may not point into the frame that LCO will
    overwrite.

**Conclusion: argument passing costs 11–13% of all instructions**,
against ~3–4% in Ciao.  It is not the memory: SWI has no register
allocation, so it moves every argument, and each move is a deref +
globalise rather than a copy.

## 5. Hypothesis: data representation

Representation costs from the disassembly of hot VMIs:

| item | SWI-Prolog | Ciao |
|---|---|---|
| unbound variable | 0; copying a cell needs `needsRef(*p) ? makeRef(p) : *p` | self-reference, so a copy is a copy |
| reference decode | `shr $8` per deref step | relative pointer, plain load |
| make reference | `shl $8; or $0xf` | store the address |
| tag test | `and $7; cmp $k` (low bits) | sign test or one-bit test (high bits) |
| read/write mode | `UMODE` in memory, load + compare in every `H_*` that can see write mode | encoded in the program counter (two dispatch loops), `H` kept in a register in write mode |
| building on the global stack | `ENSURE_GLOBAL_SPACE` checks global *and* trail space (2 subtractions, 2 compares) per `H_RLIST`, `H_LIST_FF`, `H_FUNCTOR` | none in the head; one check per call against a margin |
| binding | attvar test, then trail test | trail test only (attributed variables have their own deref branch) |

Tallied over app/3 (5 head instructions, 2 dereferences, 3 references
made):

* mode tests: ~3 × 4;
* space checks: ~8;
* pointer encoding: ~6;
* needsRef: ~6;
* attvar test: ~2.

That is about **30–40 of 264 instructions per LI on nreverse (12–15%)**.
On code that is not list or term-construction heavy it is much less.

Changing the representation of unbound variables or of references
would touch every C file in the system.  Some items can be had locally:

* read/write mode by code (no `UMODE` variable);
* one global-space check per clause body rather than per head
  instruction.  The compiler knows the maximum a clause head can build,
  as Ciao's `heapmargin_call`;
* a combined space-and-alert check per call.

## 6. The real difference: VM granularity and the call protocol

VMIs per call and cost per VMI (`tmp/callstats/r1`, instructions from
`perf`, `-O`):

| | VMIs per call | instructions per VMI | instructions per call |
|---|---:|---:|---:|
| SWI-Prolog, geomean of 46 programs | 14.0 | 35.7 | 500 |
| SWI-Prolog, nreverse | 10.9 | 23.8 | 260 |
| Ciao, nreverse | 4.3 | 29 | 124 |
| Ciao, tak | 7.3 | 46 | 338 |
| Ciao, derive | 9.1 | 36 | 328 |

A Ciao dispatch is *more* expensive (~8.5 instructions: a switch with a
bound check and the opcode read twice) than a SWI-Prolog VMI transfer
(`jmp *8(%r13)`, 1–2 instructions).  An earlier measurement confirms
dispatch is not the issue: the goto-based VM (`VMI_FUNCTIONS=OFF`) costs
2.4% *more* instructions.  Ciao wins by executing fewer, fatter
instructions.

app/3 in nreverse, per LI (SWI-Prolog from callgrind; Ciao from the
hand trace in `tmp/gap/ciao.md` §2.1):

| part | SWI-Prolog | Ciao |
|---|---:|---:|
| call | `L_NOLCO` 7 + `I_TCALL` 13 + depart 18 + `I_ENTER` 8 = **46** | `execute` + event check 8, pred-kind switch 7 = **15** |
| clause selection | `S_LIST` **35** | index 13 + try 9 = **22**; the index *also* does the first `get_list` |
| argument moves | `L_VAR` **27** | **0** |
| head | `H_LIST_FF` 37, `H_RLIST` 47, `H_VAR` 27, `H_FIRSTVAR` 10, `H_VOID` 4 = **125** | 48 |
| dispatch | inside the above | 33 |
| **total** | ~**240** of 264 | **118** |

What each part does:

* **Call.**
  * `I_CALL` is 23 instructions: it writes parent, predicate, program
    pointer, `clause = NULL`, level and flags, stores the environment
    and `DEF` in memory, and checks local-stack space.
  * `depart_or_retry_continue` (18–21) sets the generation, clears
    `prof_node`, counts the inference, tests `alerted`, loads the
    supervisor and jumps.
  * `I_ENTER` (7–10) sets `ARGP` and tests `alerted` again.
  * Ciao: `execute` sets P, compares the heap against
    `heap_warn_soft` (which also signals events) and switches on the
    predicate kind.  An environment exists only for clauses with
    permanent variables.
* **Clause selection.**
  * `S_LIST` dereferences the first argument, picks the clause, stores
    `FR->clause`, computes `lTop` and checks local-stack space.  Then
    `H_LIST_FF` dereferences the same argument *again*.
  * Ciao's indexing leaves `S` on the list cell's arguments and enters
    the clause after its `get_list_x0`.
* **Choicepoints.**
  * Ciao's are shallow: the header only, with the arguments saved at
    the neck, and only if the clause commits there.
  * SWI-Prolog's choicepoint is cheap to create, but each call that
    leaves one goes through `discardChoicesAfter()` or a full
    backtrack.
  * On tak, clause selection plus backtracking and cut take 122
    instructions per LI (`S_STATIC` 58, the rest 64).  Ciao's try,
    choicepoint and shallow fail take 45, plus the neck that completes
    the choicepoint, which is part of its 81 for call.
* **Fusion.** SWI-Prolog has a few fused head instructions (`H_LIST_FF`
  and others).  Ciao has ~260 opcodes with fused unify pairs,
  `put+call`, `deallocate+execute`, `cut+neck+proceed` and
  `get_constant+neck+proceed`.

## 7. What would close the gap, ranked

The estimates are instruction savings over the suite and are rough.
Cycles improve less than instructions: SWI-Prolog's IPC is higher than
Ciao's (4.7 against 3.7 on nreverse).

1. **A leaner call protocol: 10–15%.**
   * Merge `I_ENTER` into the clause entry.
   * Let a supervisor that has dereferenced the first argument enter
     the clause *after* the first head instruction, as Ciao's
     `emul_p2` does.
   * Stop writing per-call fields that only the debugger, profiler or
     database need.  Each needs a design for keeping that information
     reconstructable:
     * `level` can be derived when needed;
     * `clause = NULL` is needed only for atom GC safety;
     * `prof_node` is needed only when profiling;
     * the generation is needed only for dynamic code.
   * Fold the `alerted` and local-stack checks into one compare per
     call, as Ciao's `heap_warn_soft` does.
2. **Fewer argument moves: 5–8%.**
   * In SWI-Prolog the frame *is* the argument area.  The compiler can
     still allocate a variable whose first occurrence is in the head
     to the slot of the last call where it is needed, so no `L_VAR`
     move remains: Ciao's `unify_x_variable(0)`.
   * This is *not* a compiler-only change.  A clause choicepoint does
     not save the arguments: the next clause reads them from the
     frame.  Ciao's choicepoints save the argument registers.  As
     implemented (`choose_arg_slots()`, only with `optimise`), a clause
     that is started while there is a choicepoint for its frame saves
     the arguments it replaces (a mask in the clause flags, at most
     the first 16) in the slots after the arguments
     (`saveArgsFrame()`).  The choicepoint becomes `CHP_CLAUSE_ARGS`,
     so backtracking restores only into frames that saved; plain
     clause choicepoints pay nothing.  Deterministic calls pay
     nothing.  The debugger shows replaced arguments of frames
     without saved arguments as `'<optimised>'`.
   * Measured (instructions, 46 programs, geomean): -0.56% for the
     whole change; saving all arguments instead of the replaced ones
     only was 0.14% worse.  Nreverse -11%, mu -4.5%, json -3%.
     Programs that try many reuse clauses with alternatives left
     still lose up to 1.4% (nand, chat_parser): the save costs about
     as much as the `L_VAR` moves it avoids.
   * For body calls, avoid the globalise test when the compiler knows
     that the variable is already global or bound.
3. **Cheaper head unification: estimated 5–8%, measured at most
   1–3% (2026-12-09).**
   * Callgrind line costs of all `ENSURE_GLOBAL_SPACE`/`hasGlobalSpace`
     lines and all mode tests (`IF_WRITE_MODE_GOTO`, `UMODE ==`) in
     `pl-vmi.c`, head and body instructions together:

     | program | space checks | mode tests | dereferencing |
     |---|---:|---:|---:|
     | nreverse | 1.5% | 1.4% | 7.1% |
     | browse | 0.6% | 0.8% | 3.0% |
     | chat_parser | 0.8% | 0.7% | 1.6% |
     | boyer | 0.8% | 0.2% | 1.4% |

     Removing them entirely is the upper bound; a per-clause space
     check and mode-in-code would recover part of it.  Mode-in-code
     means compiling each head compound twice (read and write stream)
     and touches the decompiler, `clause_info/4` and the head
     selection and argument reuse code.
   * Rejected: passing `UMODE` as a sixth VMI argument (register).
     The mode test is a single `cmpl $1,(%r15)` either way, while the
     extra argument must be saved around every C call in a VMI:
     +2–4% instructions (nreverse +3.1%, qsort +4.0%).
   * Fused head instructions remain, driven by the counts in
     `tmp/callstats/` (`h_firstvar` 5.2%, `h_var` 3.5%, `h_rfunctor`
     2.9%, `h_pop` 2.5%, `h_void` 2.4% of executed VMIs).  Head
     instructions are 26% of all executed VMIs.
   * **Instruction pairs (2026-12-09).**  Counted with a build that
     records consecutive VMIs within straight-line code
     (`tmp/callstats/r2`, `pairs.py`).  The distribution is flat: the
     most frequent pairs are `l_nolco+l_var` 2.1%, `h_firstvar+h_pop`
     2.1%, `b_var+b_var` 1.8%, `l_var+i_tcall` 1.7%,
     `h_rfunctor+h_firstvar` 1.6% of executed VMIs.
   * Ciao's merged instructions (`absmach_def.pl`, 203 entries) cover
     the same groups: `u2` pairs of unify-argument instructions
     (`un_var+un_var`, ...), move pairs (`revmove`, `init2s`),
     `deallocate+execute` and one `heapmargin_call` per clause.
   * The dispatch is not the bottleneck: IPC is 4.7–5 and there are
     15–25 branch mispredictions per 1000 VMIs (nreverse, boyer,
     queens_8, browse, tak); chat_parser's 131 come from failing
     unifications.  Each VMI has its own indirect jump, so merged
     instructions save executed instructions (dispatch, PC update,
     repeated tests: ~4 of 25–39 per VMI), not pipeline stalls.
   * Estimate for merging all these groups: −3.5% geomean (up to −7%:
     datastruct, xref, rules).  `put` pairs −1.0%, head argument pairs
     −0.6%, functor+argument −0.5%, the rest ≤ 0.35% each.  About 30
     code walkers (pl-comp.c, pl-gc.c, pl-index.c, pl-headsel.c,
     pl-dict.c) decode these instructions and must learn each merged
     one.
   * **Done: fused instructions (2026-12-09).**  `FUSE(A, B)` in
     `pl-vmi.c` makes mkvmi generate `F_A__B` from the bodies of A and
     B (`vmi-fused.ih`): A's `NEXT_INSTRUCTION` continues in B's body
     when it reaches B.  The code keeps B's opcode word; only A's opcode
     is replaced, by a pass over finished clause code
     (`fuseClauseCodes()`, also after loading `.qlf`).  Therefore A's
     slow exits (write mode `VMI_GOTO`, the globalise and alerted
     helpers, the overflow call) and jumps into B work unchanged, and
     `decode()` maps `F_A__B` to A, so no code walker had to change.
     Dropping B's opcode would have broken those exits.  A breakpoint
     on B restores A (`unfuseBefore()`).  Not part of the VM
     signature.
   * 20 pairs from the counts above.  Instructions: −1.46% geomean
     (46 programs; mu −3.6%, chrlike −3.1%, qsort −2.8%, nreverse
     −2.6%, worst sieve +0.1% loop-only).  Time, same binary with and
     without fusing, best of 7 loop times: nreverse −17.5%, derive
     −12.8%, chat_parser −12.5%, chrlike −11.4%, mu −11.1%, rules
     −9.6%, browse −8.0%, qsort −7.6%, boyer −6.0%, tak −4.3%, crypt
     −1.6%, sieve −0.8%.  A dispatch costs far more cycles than its
     ~4 instructions.  Fusing costs ~1.5% of the instructions of
     startup (`boot.prc` and `.qlf` loading).
   * More pairs, chosen by time (2026-12-09).  Single pairs (0.1–0.5%)
     are below the ±2–3% per-program noise, so the next pairs by count
     were timed as groups, on one binary with a temporary per-pair
     switch (loop CPU time, best of 5, 46 programs):
     - 48 more pairs (68 in all): −3.16% geomean; tak −10.7%,
       chat_parser −9.9%, datastruct −8.5%, chrlike −7.4%, poly_10
       −7.1%.  The 68 fused instructions take 39 KB of code.
     - 49 more (117 in all): −0.88% geomean, so returns are falling
       off and we stopped there.
     mkvmi cannot fuse instructions whose body is a macro, which
     rejected 19 frequent candidates (`A_VAR*`, `A_FUNC2`, `A_LE_VV`,
     `A_NE_VV`, `H_SMALLINT`, `H_ATOM`, `B_UNIFY_VAR`).  These sit in
     hot arithmetic and need a VMI source description that mkvmi can
     expand.  Two places broke once pairs were added: `skipArgs()`
     compared a raw opcode, and the `.qlf` loader fused before
     re-sorting dict keys, which split fused pairs.
   * Chains (2026-12-09).  `FUSE(Level, A, B, C, ...)` fuses up to 8
     instructions; the fusing pass picks the longest matching chain.
     Only a chain saves the dispatch between its 2nd and 3rd
     instruction: with overlapping pairs A+B and B+C, `F_A__B` runs B's
     own body and then dispatches C.  Counting instruction triples
     gave 23 that save ≥ 0.3% of dispatches each, all made of two
     fused pairs (`l_nolco+l_var+l_var`, `h_firstvar+h_pop+i_enter`,
     `i_enter+l_nolco+i_tcall`, ...).  Loop time: −0.80% geomean;
     nreverse −9%, chrlike −9%, ops8 −3.9%.
   * Layout noise: in one binary the chains made tak 13% slower, which
     held over reruns; after an unrelated change in pl-comp.c (not VM
     code) they made it 1% faster.  A single program can swing more
     than 10% on code layout alone, so only the geomean over the suite
     says something.
   * Levels: `FUSE()` declares a level and the CMake setting
     `VMI_FUSE_LEVEL` (0 ... max) selects the size of the VM: 0 has no
     fused instructions; 1 adds the first 20 pairs, 2 and 3 the two
     timed groups of pairs, 4 the chains.  The fused instructions are
     not part of the VM signature, so `.qlf` files are compatible
     between levels.
   * Done: no AGC marking for atoms from clause code (2026-12-09,
     25c9a981f).  `H_ATOM`, `B_ATOM`, `L_ATOM` and `T_ATOM` called
     `pushVolatileAtom()`, a store into `LD` and a test of
     `GD->atoms.gc_active`, to protect the atom from a running AGC that
     had already scanned the stack.  That is not needed: the clause
     (also a compiled trie) holds a reference to its atoms and is only
     freed after no frame runs it.  If AGC runs at that moment,
     `PL_unregister_atom()` marks the atom; otherwise AGC starts later
     and finds the atom on the stacks.  Instructions: −0.49% geomean
     (46 programs; query −1.9%, chat_parser −1.6%, nlp −1.6%, xref
     −1.3%; the atom instructions are 1.65% of the executed VMIs, up
     to 7% in query).
     - `pushVolatileAtom()` also overwrote `LD->atoms.unregistering`,
       the slot through which `PL_unregister_atom()` protects an atom
       from an AGC that starts during the decrement.  Without these
       calls the last unregistered atom stayed in the slot and
       survived the next AGC (found by `xpce:object_reference`).
       `PL_unregister_atom()` now clears the slot if AGC is still not
       running after the decrement.
     - A stress test (`tmp/agc-stress/stress.pl`: atoms only
       referenced by a clause reach the stack through the head and
       body, the clause is retracted and freed while another thread
       runs AGC continuously) passes, but also passes when the marking
       in `PL_unregister_atom()` is removed: it does not hit the
       window.  The change rests on the argument above.
     - `H_ATOM` still ended in `VMH_GOTO(h_const)`, so it could not
       be the first instruction of a fused chain (see below).
   * Done: `h_const` inline in `H_ATOM` and `H_SMALLINT`, so both can
     start a fused chain (2026-12-09).  The question was the trade-off
     between fewer instructions and a larger VM.  Measured against the
     previous commit (46 programs, loop time best of 7, CPU 6):
     - Inline only: `pl-wam.o` text +2.2 KB (each instruction now
       ~600 bytes instead of a 37-byte jump to the 566-byte helper),
       loop time −0.21% geomean.  The hot path (argument already
       equal) is ~100 bytes, two cache lines; the rest is the binding
       path and `.cold` code, which does not compete for i-cache.  No
       cost measurable.
     - Plus 5 pairs at level 5 (`H_SMALLINT`+`I_EXITFACT`,
       `H_SMALLINT`+`I_ENTER`, `H_ATOM`+`I_ENTER`,
       `H_ATOM`+`I_EXITFACT`, `H_ATOM`+`H_SMALLINT`; together 1.2% of
       the executed VMIs): text +5.5 KB more, loop time −0.25%,
       instructions −0.22% (query −1.9%, nlp −1.1%, boyer −0.9%).  The
       pairs add nothing measurable to the inlining in time.
     So at this size the i-cache cost does not show; the gain is also
     at the noise floor.  The pairs are kept at their own level, so
     `VMI_FUSE_LEVEL=4` drops them.  The inlining is unconditional.
   * Done: fuse lazily (2026-12-09).  Fusing every clause at compile
     time and `.qlf` load cost 3.7% of the time to load a set of large
     libraries from `.qlf` (perf).  Now the first call of a predicate
     fuses its clauses (`S_VIRGIN` → `setDefaultSupervisor()` →
     `fuseDefinition()`, which sets `P_FUSED`) and clauses added to a
     `P_FUSED` predicate are fused before they are published.  In one
     binary, eager against lazy: `.qlf` load −4.3% instructions, −5.3%
     time; source load −0.6%; startup −3.4% instructions, 29.3 → 24.9
     ms.  Loop instructions are the same (xref +0.004%, boyer +0.03%;
     sieve −1.5%, as it asserts clauses that are never called).
     - `fuseDefinition()` holds `L_BREAK`, as running clauses may get
       a breakpoint meanwhile, and skips clauses with breakpoints:
       `stepPC()` over a `D_BREAK` takes `L_BREAK`, which first
       deadlocked the debug tests.
     - Static predicates reset to `S_VIRGIN` on each added clause;
       `P_FUSED` stops re-fusing all clauses each time.
   * Done instead: an instruction per arithmetic comparison
     (`A_LT_VV` ... `A_NE_VI`), removing the `switch` on the operator
     (326c5a33c): −0.41% geomean, sendmore −5.5%, tak −2.6%.  The VM
     now has more than 255 instructions.
4. **Shallow choicepoints: 2–4% on programs with many failing heads
   or guards**, such as tak, derive and qsort.
5. **Data representation (self-referencing variables, high-bit tags,
   unshifted pointers): ~5% at most, and a very large change.**  Not
   recommended.  This is what is left of §5 after the mode and space
   checks, which item 3 covers.

Items 1–3 attack the 42% control and data transfer plus the 18% head
unification.  Together they could plausibly bring SWI-Prolog to within
1.2–1.3x of Ciao on the suite, but not to parity.  Parity needs a
compiler that allocates registers across clause bodies, which is a
different VM design.

## 8. Side findings

* **Pending clause GC during loading.**
  * While `load_files/2` runs inside `sig_atomic/1`, `SIG_CLAUSE_GC`
    can stay pending: `criticalClauseGC()` clears it only if there is a
    gc thread or no dirty predicate.
  * Every call then takes `depart_alerted`.  Loading the benchmark
    programs costs ~260M instructions in `helper_depart_alerted` plus
    ~120M in `handleSignals`, about 11% of the 3.3G instructions of
    start-up plus loading.
  * Plain start-up and `[run]` are not affected.
* **The tak figures in `comparison.md` §2 look wrong.**  The Ciao study
  measures Ciao 308 and SWI 384 instructions per call of tak/4 for the
  same micro benchmark; §2 gives about half of that (154 and 296).  §2
  probably counted `is/2` and `=</2` as LI.  The nreverse figures agree.
* **`A_CMP_VV` on tak costs ~48 instructions per LI** (≈1.5
  comparisons per LI), even though small integers take a fast path.
  The failure path, which leads into backtracking, is part of that.
  The inlined comparison is no cheaper than Ciao's C call to
  `bu2_numle` (~40).
