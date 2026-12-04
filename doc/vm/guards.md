# Clause selection on head and guards: how much real code needs it?

Status: **survey done**, nothing implemented.  The question is whether
supervisor instructions that select a clause on the head *and* on a
few tests at the start of the body (`var/1`, `atom/1`, `==`, `=<`,
..., usually followed by `!`) are worth building.  WAM systems get
part of this from `switch_on_term`.  The benchmarks hardly contain
the pattern (`tak/4` does), so this survey uses real code.

Measured 2026-12-02 on clause-select (d75866f44, which includes the
perfect-hash selection table).  Scripts and raw data are in
`tmp/vm-guard/` (not under version control).

## 1. Method

**Guards.**  A guard is a leading body goal that `try_fast_condition()`
(`pl-comp.c`) already accepts as a C_FASTCOND condition: the type
tests (`var/1` ... `callable/1`, plus `is_list/1`, `ground/1`, ...),
`==`/`\==`, standard-order comparisons, arithmetic comparisons, `X =
Term` on a head argument (compiled as head unification) and `\+` of
these.  They are grouped in three levels:

  - L0: none, the head only (plus a `!` directly after the head);
  - L1: type tests, `==`/`\==`, `=`/`\=` on head arguments;
  - L2: L1 plus arithmetic and standard-order comparisons.

**Static** (`guards.pl`, `report.pl`).  Read (never load) every source
file, translate DCG and SSU (`Head, Guard => Body` becomes `Head :-
Guard, !, Body`) and analyse each predicate with at least two clauses.
A predicate is *deterministic at level L* if every clause but the last
has a decidable head (no repeated variables) and either commits (`!`
directly after its level-L guards) or excludes all later clauses.  It
excludes them through different keys, disjoint type sets, complementary
comparisons (`X =< Y` against `X > Y`) or disjoint numeric intervals
(`fib(0,_)`, `N > 1`; `65 =< C, C =< 90` against `192 =< C, ...`).
*today* approximates current indexing: every pair of clauses has
different keys in some argument.  "moded" also accepts repeated head
variables (`append([], L, L)`): an upper bound.

**Dynamic** (branch `sel-stats`, commit 90be20055, build with
`-DO_SEL_STATS`; `selstats.pl`, `dynreport.pl`).  Counters per static
predicate:
  - `S_STATIC` calls and clause choicepoints created;
  - cuts that remove the predicate's own clause choicepoint, and
    whether the `!` comes directly after the guard;
  - retries, and whether the clause tried before the retry failed in the
    head, in the guard prefix (C_FASTCOND instructions and B_UNIFY_*
    after `I_ENTER`) or in the body.

The selection supervisor could skip a clause that fails in its head or
guard without a choicepoint.  It could also commit to a clause whose
guard is followed by `!`.  These "avoidable events" are counted against
all choicepoints plus retries.

## 2. Corpora

32 corpora, 125,422 predicates with at least two clauses that are not
dynamic and not only facts:
  - SWI-Prolog `library/`, `boot/` and packages;
  - plweb and swish (`~/site`);
  - the 194 git clones of the pack mirror (`~/site/plweb/data/pack/mirror/GIT`),
    with logicmoo and friends (31.6K predicates, mostly one author) kept apart;
  - Alpino, ErgoAI, chat80, APE, EYE, s(CASP), TerminusDB, Pharos,
    blipkit, DES, IMAT, thea, Aleph/ALE/cplint;
  - Logtalk, and the libraries of XSB, Ciao, YAP, SICStus, Quintus 3.2,
    the DEC-10 library, hProlog, Scryer, GNU Prolog and ECLiPSe.

## 3. Static result

Share of the multi-clause, non-fact predicates (full table:
`tmp/vm-guard/static-report.md`):

| corpus | preds | det today | guard in 1st clause | det with L0 (head+!) | det with L1 | det with L2 | L2 moded |
|---|---:|---:|---:|---:|---:|---:|---:|
| all | 125,422 | 32.5% | 16.5% | +7.7% | +13.6% | +14.8% | +21.5% |
| swilib | 3,522 | 31.9% | 26.9% | +9.1% | +19.0% | +20.1% | +27.3% |
| packs | 13,604 | 26.1% | 18.8% | +6.6% | +12.8% | +13.7% | +20.2% |
| alpino | 2,715 | 50.8% | 9.1% | +6.4% | +9.0% | +9.5% | +14.1% |
| ergoai | 2,291 | 25.6% | 24.4% | +11.3% | +20.2% | +21.0% | +28.7% |
| sicstus | 8,300 | 50.0% | 21.4% | +6.7% | +15.4% | +16.7% | +22.9% |
| eclipse | 6,413 | 34.5% | 27.6% | +8.0% | +26.6% | +28.2% | +38.2% |

The columns from L0 onwards are predicates that are *not* deterministic
today but would be at that level (cumulative).  So:

  - About **one in seven** multi-clause predicates becomes deterministic
    with head plus guard selection (L2), and up to one in five if
    repeated head variables are handled as well.
  - Type tests and `==` (L1) give almost all of it.  Arithmetic and
    standard-order comparisons add 1.2 points: 1,174 predicates use
    only arithmetic guards (`tak/4`, `fib/2`, character ranges) and
    31 only `@<`-style ones.
  - Half of the gain (L0) needs no guard evaluation at all: a clause
    `p(a, X) :- !, ...` followed by a catch-all is deterministic once the
    supervisor knows that the head of the first clause matches.
  - 3,962 clauses start with an if-then-else whose condition is a guard.
    That is already cheap (C_FASTCOND) and not counted here.

## 4. Dynamic result

Workloads (all `-O`):
  - Alpino `g_suite` limit(200), with `ill_typed=fail` (see §6);
  - the APE regression tests (`tests/test_ape.pl`);
  - chat80 `rtest_chats(30)`;
  - the CHR benchmarks (`generate_debug_info=false`, see §6; ta.chr no
    longer compiles);
  - clpfd: queens 8-40, SEND+MORE ×20 and a sudoku;
  - EYE: 88 `reasoning/` examples;
  - s(CASP): 6-queens, first model;
  - `xref_source/2` over `library/*.pl` and the HTTP package.

| workload | S_STATIC calls | chp/call | retry/call | retries failing in head | retries failing in guard | chps cut right after guard | **avoidable events** |
|---|---:|---:|---:|---:|---:|---:|---:|
| alpino | 75.5M | 0.39 | 0.46 | 38.7% | 12.7% | 17.5% | **35.7%** |
| ape | 22.5M | 0.47 | 0.77 | 34.8% | 23.5% | 15.7% | **42.2%** |
| chat80 | 1.7M | 0.53 | 0.50 | 26.9% | 11.3% | 23.7% | **30.8%** |
| chr | 14.6M | 0.98 | 0.18 | 5.0% | 40.1% | 4.0% | **10.4%** |
| clpfd | 1.4M | 0.20 | 0.23 | 2.8% | 34.8% | 36.9% | **37.3%** |
| eye | 83.9M | 0.52 | 0.63 | 19.2% | 37.2% | 29.6% | **44.3%** |
| s(CASP) | 1,596M | 0.63 | 0.55 | 36.9% | 0.8% | 2.0% | **18.6%** |
| xref | 8.6M | 0.70 | 0.93 | 37.4% | 9.8% | 32.2% | **40.7%** |

"avoidable events" = (chps cut directly after the guard + retries after
a head or guard failure) / (chps + retries).  Per-predicate tables:
`tmp/vm-guard/dyn-report.md`.

Observations:

  - **About 30-45% of the clause-selection events are avoidable** for
    most workloads.  CHR (10%) and s(CASP) (19%) are lower.  Static
    analysis misses part of this: `occurs:sub_var/2` (`X == T` against
    `compound(T), ...`) is not deterministic, but clause 1's guard fails
    almost always, so a supervisor that evaluates guards rarely needs a
    choicepoint.  The decision has to be made at run time, not only
    from a compile-time determinism proof.
  - **Head failures are as large as guard failures.**  In Alpino, APE,
    xref and s(CASP), 35-39% of the retries follow a clause whose
    *head* failed after indexing selected it:
    - deep structure: `gn_match/4`, 203M in s(CASP);
    - a second argument: `pldoc_wiki:take_line/3`,
      `grammar_words:word_capitalize/4`;
    - the wide Alpino grammar tables: `alpino_lc_in:lc_vc/46`, 5.3M.
    A supervisor that matches the whole simple head (functors and
    constants at any depth) before committing gets these too.  For the
    grammar tables, better multi-argument indexing is the better fix.
  - **Guards are type tests in practice.**  The hot guarded predicates
    test `var/nonvar/atom/atomic/compound/is_list` or `==`:
    - `hdrug_feature:eval_path/2`, `lists:flatten/3` and EYE's
      `labelvars/4`, `wt/1`, `wg/1`;
    - APE's `lexicon_interface` predicates, `clpfd:v_or_i/1`;
    - CHR's generated `X == Const, !` occurrences.
    Arithmetic guards are hot only for character classes
    (`chars:is_uppercase/1`, EYE's `pn_chars_base/1`) and in `tak`-like
    code.
  - **Our own system predicates are among the top entries** in nearly
    every workload:
    - `'$pi_head'/2`, whose first clause `var(PI), var(Head), error`
      fails its guard on every call;
    - `'$segments_to_atom'/2`, `length/2`, `'$select'/3`,
      `'$prefix_module'/4`, `'$compile_term'/5`, `'$valid_term'/1`;
    - `lists:member_var_/3`, `error:element_types_/2`.

## 5. Assessment

Worth doing, in this order:

1. **Head selection without a choicepoint (L0).**  Extend first-clause
   selection so that it decides, for the candidate clauses, whether the
   head matches without running it, for heads of distinct variables,
   constants and compounds thereof.  The supervisor then:
   - skips the clauses that cannot match;
   - commits to a clause that matches and starts with `!`;
   - creates a choicepoint only when two candidates may match.

   This covers the head failures above and the "head + !" half of the
   static gain.  It needs no new compilation of the body.  The matching
   code can be derived from the head VMIs or stored per clause as a
   small pattern (a "key path" list), next to the selection table of D.
2. **Type guards (L1)** on top of 1: per clause, record the leading
   guard tests on head arguments (type masks, `==` against a constant
   or another argument) and whether `!` follows.  At selection time,
   evaluate them on the dereferenced arguments.  This is a *runtime*
   filter: no exclusivity proof is needed.  It is the generalised
   switch-on-term: the type mask per argument can be tested with one
   tag lookup.  The C_FASTCOND set defines what is allowed.
3. **Arithmetic guards (L2)**: rarely hot outside `tak`-like code and
   character classes.  They need care: a comparison on an unbound or
   non-numeric argument must raise its error in the right clause, so the
   supervisor may only evaluate it when both sides are numbers and
   must otherwise fall back to the normal path.  Do it last, if at all.

Cheap and independent: rewrite the hot system predicates listed in §4
so that they need no clause choicepoint (e.g. `'$pi_head'/2` testing
`var(PI)` inside one clause).  That helps every workload now.

**Expected gain in time:** not measured yet.  In the earlier Alpino
profile, clause selection was about 16% of the time (`survey.md`).
Removing a third of the events is at most ~5% for Alpino if all events
cost the same.  Head failures in the wide grammar tables cost more than
average, and a cut choicepoint costs less.  A prototype of step 1 is
needed to get real numbers.

## 6. Side findings

  - Alpino fails on every sentence with upstream 815d55342 ("member/2
    raises a type error on a non-list"): it calls `member/2` on a
    `lex(...)` term.  `set_prolog_flag(ill_typed, fail)` restores the
    old behaviour.
  - CHR code carries `'chr debug_event'/1` calls between the guard and
    the `!` unless `generate_debug_info` is false.  `-O` does not change
    that.  Programs loaded as plain user code therefore run debug-
    instrumented CHR.  The guard/cut pattern of CHR only shows without
    them.

## 7. Benchmarks modelled after the survey

Before implementing, eleven larger benchmarks were added to `bench/`
(branch `guard-bench` of the bench submodule).  They use only ISO
built-ins, embed their input as facts and check their result with a
checksum.  Each is modelled after a kind of code found in the survey:

| program | modelled after |
|---|---|
| reader | Prolog tokeniser and operator precedence parser, 3,900 lines of library source |
| xref | `prolog_xref`: 3,750 clauses of 30 library files |
| nlp | Alpino/chat80: morphology, left-corner parser with feature structures, ranking |
| writer | `portray_clause/1` on the same 3,750 clauses |
| rules | EYE: semi-naive forward chaining over triples, AVL indexes |
| meta | s(CASP): meta-interpreter with loop check, negation, proof trees |
| chrlike | code generated by the CHR compiler (leq, primes, gcd) |
| json | JSON parse, report, normalise and write |
| compiler | compiler for a small Pascal-like language plus stack VM |
| symbolic | differentiation, simplification, sparse polynomials |
| datastruct | `library(rbtrees)`, heaps, union-find and `ordsets` in graph algorithms |

Selection statistics (`sel-stats` build) compared with the real
workloads of §4:

| workload | chp/call | retry/call | retries failing in head | retries failing in guard | chps cut right after guard | **avoidable events** |
|---|---:|---:|---:|---:|---:|---:|
| reader | 0.64 | 0.68 | 38.1% | 49.7% | 28.9% | **59.2%** |
| xref | 0.17 | 0.15 | 3.3% | 57.6% | 38.2% | **48.9%** |
| nlp | 0.45 | 0.46 | 22.1% | 22.0% | 26.0% | **35.0%** |
| writer | 0.46 | 0.62 | 3.8% | 74.8% | 45.1% | **64.2%** |
| rules | 0.20 | 0.15 | 40.2% | 19.0% | 35.9% | **45.9%** |
| meta | 0.46 | 0.23 | 16.3% | 30.1% | 33.8% | **37.9%** |
| chrlike | 0.65 | 0.33 | 2.8% | 9.7% | 25.5% | **21.1%** |
| json | 0.45 | 0.15 | 23.5% | 6.3% | 56.4% | **49.7%** |
| compiler | 0.28 | 0.23 | 64.7% | 18.8% | 32.6% | **55.9%** |
| symbolic | 0.82 | 1.10 | 42.3% | 56.1% | 57.4% | **80.9%** |
| datastruct | 0.14 | 0.22 | 96.9% | 0.6% | 8.6% | **63.7%** |

The mean is about 51%, above the 31-45% of the real workloads.  Real
workloads spend much of their time in system and library code, which
dilutes the figure; the benchmarks concentrate on the patterns.

  - `nlp`, `meta` and `rules` are in the range of the real workloads.
  - `chrlike` is low: CHR generated code selects with if-then-else.
  - `symbolic` is the extreme: `simp/2`, `d/3` and `term_size/3` start
    with a type test (`atomic/1`, `number/1`) followed by a cut, which
    hides the functor dispatch of the later clauses.
  - `datastruct` fails almost only in the head: `balance/6` of the
    red-black trees matches deep head patterns, `heap_meld/3` starts
    with `nil` clauses and a cut.
  - `writer` and `xref` are dominated by type dispatch on terms
    (`wterm/4`, `number_vars/3`, `walk_body/3`).
  - `reader` and the tokeniser of `compiler` skip layout one character
    at a time; character classes use tables, as in real tokenisers.

Time per run (seconds, one run of the whole suite pinned to one core;
the counts are calibrated to about 0.27 s for SWI-Prolog, like the
classic programs; – is a failure):

| system | reader | xref | nlp | writer | rules | meta | chrlike | json | compiler | symbolic | datastruct | boyer |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| SWI-Prolog -O | 0.28 | 0.26 | 0.24 | 0.21 | 0.23 | 0.20 | 0.22 | 0.23 | 0.22 | 0.25 | 0.25 | 0.28 |
| YAP 6.5 | 0.22 | 0.14 | 0.16 | – | 0.16 | 0.29 | 0.23 | 0.40 | 0.28 | 0.26 | 0.17 | 0.26 |
| SICStus 4.8 | 0.12 | 0.09 | 0.41 | 0.12 | 0.08 | 0.17 | 0.09 | 0.12 | 0.12 | 0.12 | 0.08 | 0.16 |
| XSB 5.1 | 0.27 | 0.46 | 0.40 | 0.36 | 0.50 | 0.24 | 0.20 | 0.26 | 0.23 | 0.30 | 0.29 | 0.43 |
| Ciao 1.25 | 0.18 | 0.17 | 0.58 | 0.23 | 0.13 | 0.15 | 0.21 | 0.18 | 0.18 | 0.19 | 0.14 | 0.24 |
| Trealla 3.15 | 1.73 | 1.03 | 1.01 | 1.72 | 1.17 | 1.16 | 1.40 | 1.58 | 1.34 | 1.39 | 1.14 | 1.76 |

GC: under the harness SWI-Prolog only collects in `reader` (0.03 s),
`xref` (0.03 s) and `writer` (0.005 s).  The other programs, including
`rules` which allocates about 20 MB per iteration, fit in the stacks
SWI-Prolog grows to before it collects.  SICStus collects in seven of
the eleven (up to 0.05 s).  To make GC part of the comparison the
programs would have to retain more data per iteration or run with
smaller initial stacks.

Portability notes:

  - YAP 6.5 crashes while expanding its stacks; run it with
    `yap -s 1000000`.  `writer` still crashes YAP's emulator.
  - XSB reads `X>>8 mod 7` as `X>>(8 mod 7)`; `port/tools/modularize.pl`
    now writes all clauses with fully embraced operators.  XSB cannot
    hold 2^31 or 2^63 as constants in compiled code, and its compiler
    corrupts memory on the 400-order JSON table loaded through a longer
    path (the benchmark uses 300 orders).
  - Ciao lacks `callable/1` and integer `^`.
  - Trealla needs 3.15.62 or later; older versions crashed, lost clauses
    of large tables and computed `-12 mod 7` as 5.
  - The SWI-Prolog used here reads `1/3` as a rational number, so data
    must not use `N/D` terms for fractions.
