# What could a JIT gain?

Status: **Step 1 done** (measurement, no code changes).  This note asks
how much an LLVM-based JIT could speed up SWI-Prolog, before anything is
built.  See `comparison.md` for the earlier per-VMI analysis of `app/3`
and `tak/4`.

Measured 2026-12-01 on af385e3e7, `build/` (RelWithDebInfo, GCC 16,
`VMI_FUNCTIONS=ON`, no PGO), `-O`, Zen 5, pinned to core 6.  Scripts and
raw data are in `tmp/vm-jit/` (not under version control):

  - `run1.sh`, `classify.py`, `analyze.py`: callgrind with
    `--dump-instr=yes` on each `bench/` program (factor 0.1), minus a
    zero-iteration run.  Each executed machine instruction is classified.
  - `othersys3.sh`, `compare.py`: `perf stat instructions:u,cycles:u` per
    program for SWI-Prolog, SICStus 4.8 (native code), Ciao, YAP and XSB
    with the same iteration count (factor 0.5), minus a zero-iteration
    run.  Counts are per *SWI-Prolog* logical inference (LI), so the
    systems are compared on the same work.

`perf stat` and callgrind agree on SWI-Prolog to within 1% (nreverse:
262 instr/LI in both).  The SICStus count for nreverse, 39 instr/LI,
matches the earlier micro benchmark.

## 1. Where SWI-Prolog's instructions go

The VMI functions use fixed registers: `r12` = LD, `r13` = PC, `r14` =
FR, `r15` = register file (`UMODE` at offset 0), `rdi` = ARGP.  That
allows classifying each executed instruction of a VMI by its pattern.
Code outside the VMIs is classified by function and source file.

Mean share of all instructions over the 35 programs:

| category | share | what it is |
|---|---:|---|
| VMI "work" | 48.9% | tag tests, deref, cell stores: the actual operation |
| PC / operand decoding | 7.9% | loads via PC, PC updates |
| frame slots | 4.1% | loads and stores of `FR` slots |
| dispatch | 3.3% | the indirect `jmp` to the next VMI (≈15 per LI) |
| VMI C frame | 3.0% | push/pop/rsp of VMIs that call C |
| space checks | 2.0% | global/trail/local limit tests |
| LD mode tests | 2.0% | debug mode, profiler, … flags in LD |
| alerted / inferences | 1.8% | |
| `UMODE` | 1.5% | read/write mode in the register file |
| register file | 1.5% | other register-file fields |
| intra-VMI jumps, nops | 2.3% | layout; executed alignment nops |
| trail test | 0.7% | |
| C outside the VMIs | ~22% | builtins 5.8, unify/compare 4.8, arith 2.2, tabling 2.2, clause selection 2.0, GC 1.1, … |

The same cost grouped by the role of the VMI (mean share):

| clause selection + backtracking | head unification | call/exit | arithmetic | builtins | arg moves | unify/compare (C) | body construction | cut/control | tabling | GC |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 23.7% | 18.0% | 13.3% | 10.2% | 9.7% | 8.8% | 4.8% | 3.8% | 2.8% | 2.2% | 1.1% |

`S_STATIC` alone costs 59 instructions per LI averaged over the suite.
The shallow and deep backtracking helpers add another 55.

## 2. What a JIT removes mechanically

Two models are applied to the classification above (`analyze.py`):

* **S: specialised interpreter.**  The VMI bodies are inlined with
  constant operands, and mode flags become compile-time constants (code
  is invalidated when they change).  This removes dispatch, PC/operand
  decoding, nops, LD mode tests, half the intra-VMI jumps and half the C
  frames.  Copy-and-patch, or LLVM run over the existing VMI C code,
  gives about this.
* **R: S plus registers.**  This needs (1) one space reservation per
  *segment* (from clause entry or a call up to the next call), computed
  by the compiler, and (2) GC stack maps per call site instead of
  `walk_and_mark()` walking the VM code from the PC.  With both, GC and
  stack shifts can only start at segment starts, calls and slow-path
  out-calls.  Between those points values can live in machine registers:
  `UMODE` becomes control flow, the register file and C frames disappear,
  half the frame-slot traffic goes, and only one space check (~4
  instructions) and one alert/inference update (~3) remain per LI.

| model | instructions vs. now (geo mean) | range |
|---|---:|---|
| S | 1.20× fewer | 1.06 (sieve) … 1.36 (det) |
| R | 1.36× fewer | 1.09 (sieve) … 1.64 (nreverse) |

So removing the interpreter overhead gains at most about **1.4× in
instructions**, and less in cycles.  The pure Prolog programs get
1.3–1.6×.  Programs that spend their time in C get ~1.1×: sieve
(assert), fib, pingpong and moded_path (tabling), eval, zebra (unify
in C).

## 3. What native code achieves: other systems

Instructions and cycles relative to SWI-Prolog (geometric mean over
the programs each system runs; `queens_clpfd` excluded because the
clpfd libraries differ; YAP runs killed at 4 GB or 5 min excluded):

| system | kind | programs | instructions | cycles | IPC |
|---|---|---:|---:|---:|---:|
| SWI-Prolog | emulator | 34 | 1 | 1 | 4.66 |
| SICStus 4.8 | native (JIT) | 30 | **0.26** | **0.50** | 2.46 |
| Ciao | emulator | 30 | 0.66 | 0.79 | 3.95 |
| YAP | emulator | 30 | 0.90 | 0.97 | 4.38 |
| XSB | emulator | 31 | 1.26 | 1.15 | 5.13 |

Per program, see `tmp/vm-jit/compare.0.5.md`.  Some examples (instructions
per LI, SWI → SICStus): nreverse 262 → 39, qsort 558 → 104, tak 431 → 116,
prover 498 → 92, sieve 1200 → 1004, eval 734 → 554 (SICStus is slower
there).

Observations:

* **Native code removes ~75% of the instructions but gains only 2× in
  time.**  SWI-Prolog's VMIs consist of simple, independent instructions
  and run at an IPC of 4.7.  SICStus's native code is dense with
  dependent loads, stores and branches and runs at 2.5.  The remaining
  cost is memory traffic and branch prediction, not instruction count.
* **The mechanical model R (0.73× instructions) roughly reaches Ciao's
  level (0.66×), not SICStus's.**  Getting below that requires removing
  "work": dereferencing and tag tests on values whose type the compiler
  knows, clause selection compiled per predicate (the 24% group), and a
  call path that only stores what GC and the debugger need when they
  need it.  That is what SICStus does, and it is the code generator
  itself, not something that falls out of inlining the VMIs.
* Where the time is in C (assert, tabling, `copy_term/2`, bignums,
  unification of large terms), native systems are no faster.  SICStus is
  as fast on sieve and slower on eval.  XSB and YAP are about 4× faster on
  pingpong (tabling): that is the tabling engine, not the VM.

## 4. Assessment

| route | expected time gain (pure Prolog) | effort | risk |
|---|---|---|---|
| S: copy-and-patch / LLVM over VMI bodies | ~1.1–1.2× | medium | low: semantics unchanged |
| R: S + segment reservation + stack maps | ~1.2–1.4× | large | GC/shift invariants; all VMIs need reservation sizes |
| full native code generator (SICStus class) | ~2× | very large | debugger, GC, LUV, reload, W^X, platforms |

The cycle gains above scale the instruction gains by SICStus's ratio of
cycles to instructions; this is a guess until Step 2 measures it.

(1) and (2) are prerequisites for anything beyond S.  They also
help the interpreter: stack maps make GC independent of the VM code
layout.  The candidates D, E, G and H in `comparison.md` §6 attack the
same costs (clause selection, frame bookkeeping, argument moves,
`UMODE`) without a JIT.  For the interpreter they are probably worth
more per unit of effort than S.

## 5. Next

* **Step 2:** hand-write the code the R model assumes for `app/3` and
  `tak/4` (registers, one reservation, split modes, inlined clause
  selection), and the same plus type knowledge (SICStus style).
  Measure cycles, not only instructions: the IPC gap in §3 makes the
  instruction-based models above optimistic.
* **Step 3:** paper design and interpreter-only prototype of the
  segment reservation (1) and stack maps (2), cross-checked against
  `walk_and_mark()` under `gc_stress`.
