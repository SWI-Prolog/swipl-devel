# Head-pattern clause selection (L0): design

Status: **steps 1-3 and the type guards (L1) implemented**
(2026-12-02): `src/pl-headsel.c`, the `S_HSEL_*` instructions in
`pl-vmi.c`, the retry in `next_clause_hsel()` (`pl-index.h`) and the
Prolog flag `head_selection`.  Results in §11, guards in §12.  Review decisions: compile the
selection into supervisor code, also use it while debugging, static
code only.  This is step 1
of the assessment in `guards.md` §5: select clauses on the whole head
instead of on the key of one argument, so that a call creates no
choicepoint for clauses whose head cannot match.  Type guards (L1) and
arithmetic guards (L2) are later steps.  This note fixes where the
selection happens, what it stores, and what may not change.

## 1. What happens today

`S_STATIC` calls `firstClauseVM()`.  For a clean static predicate,
`first_clause_static()` (`pl-index.h`) takes the fast path when:

  - the predicate is unindexed or has arity 0, or
  - the primary index argument is bound to an atom, small integer or
    compound, and the predicate has at most `min_clauses` (10) clauses,
    or
  - that argument is unbound and the indexes are fixed with no hash
    index.

With a bound primary argument the perfect-hash selection table
(87cc62a21, removed again once head selection made it redundant, see
§15) maps the key to the first matching clause and its first
alternative: a clause with the same key or a variable key.  If there is
an alternative, the call creates a choicepoint.  It does not matter
whether the alternative's head can match: `p(a, x)` followed by
`p(a, y)` creates one for the call `p(a, x)`.  A retry then runs
`p(a, y)`'s head and fails in it.  These are the "retries failing in
head" of `guards.md` §4: 27-39% of all retries in Alpino, APE, chat80,
xref and s(CASP).

Larger predicates go through the hash indexes.  They are not covered
here (see §7).

## 2. The proposal in one paragraph

When the supervisor of a static predicate with at most 32 clauses is
created, compile each clause's head into a small **pattern** (§4).
Then compile the patterns into a **decision tree** of supervisor
instructions that test argument types, constants and functors, also
below the first level.  Each leaf of the tree lists the clauses whose
head may match on that path.  The leaf runs the first of them and
creates a clause choicepoint only if there is a second.  If the first
clause certainly matches on that path and its body starts with `!`,
the leaf holds that clause only.

The head code of the selected clause still runs as today: the tree is
only a filter.

## 3. Compiled supervisor (decided)

The selection is compiled into the predicate's supervisor (`def->codes`),
as `S_LIST` does for its special case.  The gain is near certain, so
it is built as the final form at once instead of a data-driven
prototype.  Compiled code also avoids interpreting patterns on every
call.

**Instructions** (names provisional):

| instruction | operands | action |
|---|---|---|
| `S_SW_TYPE` | path, 5 targets | dereference the argument at `path`; jump on unbound, attributed variable, atom/small int, compound, other |
| `S_SW_CONST` | path, n, (key, target)*, default | jump on an atom or small integer |
| `S_SW_FUNCTOR` | path, n, (functor, target)*, default | jump on the functor of a compound |
| `S_CANDIDATES` | n, clause*, ... | run the first clause; if n > 1, push a clause choicepoint for the rest |
| `S_TRUSTME` | clause | (existing) run the only candidate |
| `S_FAIL` | | no clause matches |

A *path* is an argument number plus at most two sub-argument numbers.
The instruction walks it from the frame's arguments, so the tree needs
no registers.  Switches with many entries use a perfect hash; small
ones are linear.  The type switch
tests the variable cases first: they bind and match everything, so the
tree must not test deeper on that path.

**Retry.**  The choicepoint stays a `CHP_CLAUSE`, so GC, the debugger,
`prolog_choice_attribute/3` and cut need no change.  Its `cref` is the
next candidate.  Its `key` holds the remaining candidates as a bitmask
of offsets from `cref` in the clause chain, under a tag that no index
key uses (keys use the atom, functor and small integer tags).
`next_clause_static()` recognises the tag, follows `cref->next` to the
next set bit and shifts the mask.  So retries need no supervisor code,
and an old supervisor can be freed while choicepoints made by it still
exist.  `mark_alt_clauses()` walks the chain from `cref`, which covers
the candidates (it marks more than needed, which is safe).

If the definition is no longer clean at a retry (reconsult erased
clauses), the retry ignores the mask and scans all later clauses
visible in the frame's generation.  That is always correct; it only
loses the filtering.

**Size.**  The tree is built top-down: pick the path where the current
candidates differ most, emit a switch, and recurse per branch with the
candidates compatible with it.  Stop when a branch has at most one
candidate, when no path discriminates any more, or when the code budget
(a few words per clause) is used up.  Then emit a leaf with the current
candidates in clause order.  A leaf is always sound: it may hold too many
candidates, never too few.  Predicates for which the tree would not
improve on first-argument indexing keep today's supervisor.

**Debugger.**  As for indexing today, the tree is also used while
debugging (Jan: stepping through clause selection is annoying).  The
tracer then never shows a redo of a clause whose head cannot match.
`TRUST_CLAUSE` already adds the `CHP_DEBUG` choicepoint the tracer
needs.  `vm_list/1` must list the tree.

## 4. Patterns

A pattern is a short pre-order array of cells derived from the head
code (`H_ATOM`, `H_SMALLINT`, `H_FUNCTOR`, `H_LIST`, `H_RFUNCTOR`,
`H_VOID`, `H_VAR`, ...), one cell per argument and sub-argument:

| cell | meaning | match against a dereferenced argument |
|---|---|---|
| `ANY` | first occurrence of a variable, or beyond the size limit | yes |
| atom or small integer | constant | unbound: yes (binds); equal: yes; other: **no** |
| `FUNCTOR f/n` + n cells | compound | unbound: yes; functor `f/n`: match the n arguments; other: **no** |
| `MAYBE` | repeated variable, big integer, float, string | maybe |

The match result is **no**, **maybe** or **yes**.  It is **yes** only
if head unification is certain to succeed.  An attributed variable
argument turns every cell except `ANY` into **maybe**: binding it runs
`attr_unify_hook/2`, which may fail.

Limits: at most 32 cells per clause.  A deeper or larger head is cut
off with `ANY` and the clause is marked inexact (never **yes**).  The
`s(CASP)` case `gn_match/4` needs depth 3.  The cell limit is to be
tuned with the counters (§8).

Per clause the table also records whether the clause **commits**: its
body starts with `I_ENTER, I_CUT`, or it is an SSU `=>` clause without
a guard.

**SSU clauses** (`Head => Body`) match by subsumption: an unbound
argument against a constant or compound cell is **no**.  The clause's
SSU flags select the matcher variant.  A predicate mixes either no SSU
clauses or only SSU clauses.

## 5. Selection

Today a static predicate with more than 10 clauses and a bound primary
argument uses the hash indexes.  The tree replaces that for predicates
with up to 32 clauses, because the tree switches on the primary
argument as well.  Predicates with more clauses keep the hash indexes:
a large tree switching on deep paths costs more to build and to keep
than it saves.  The bitmask in the choicepoint key limits the tree to
predicates of at most about 60 clauses in any case.

On a path through the tree:
  - An argument that is unbound (not attributed) matches every cell
    below it: all candidates that are still in stay in, and a constant
    or functor cell counts as matched (it binds).
  - An attributed variable also keeps the candidates, but makes the
    clauses on that path inexact: binding runs `attr_unify_hook/2`,
    which may fail.
  - A clause is **exact** on a path if every non-`ANY` cell of its
    pattern was tested and matched, and the clause has no `MAYBE` cell.
    If the first candidate of a leaf is exact and commits, the leaf
    drops the other candidates.

## 6. What must not change

  - **Soundness.**  A **no** must only be returned if head unification
    certainly fails.  It is the only result that drops a clause.
    **yes** is only used together with a committing clause, to omit the
    choicepoint.
  - **Errors.**  Head unification raises no error in a linear head.
    `occurs_check=error` only applies to repeated variables, which are
    **maybe**.
  - **Debugger.**  The tree is used while debugging (§3).  To check:
    the coverage tool, and the `det/1` and `$/1` checks.  The latter
    can only see fewer choicepoints.
  - **Updates.**  Static code only.  Every change of the clause list
    already resets the supervisor (`setDefaultSupervisor()`).  An old
    supervisor lingers until no thread executes it, and choicepoints
    do not point into it (§3).  As for `S_TRUSTME` and `S_LIST`, the
    reset happens before the generation that changes the clauses is
    published, so the leaves need no visibility test and the switch
    needs no check that the definition is clean.  A tree is only
    built for a clean definition; when one becomes clean again (its
    last erased clause is reclaimed) its supervisor is reset, so the
    next call builds the tree.  Before, a reconsult (`make/0`) lost
    head selection for good: also because an unchanged reload left
    `P_RELOADING` set, which made the predicate unclean forever.
  - **Threads.**  A supervisor is immutable once installed.

## 7. Out of scope for this step

  - **Predicates with more than 32 clauses**.  These
    include the wide Alpino tables such as `lc_vc/46`, for which
    `guards.md` already recommends better multi-argument indexing.  §8
    shows that this leaves about half of Alpino's head failures, and
    few elsewhere.
  - **Guards (L1, L2).**  Extending a pattern with the type tests that
    follow the head (`var/1`, `atom/1`, ..., `==` against a constant)
    is the next step (done, §12).  The **yes**/**commits** logic is written so that
    "head plus guard" fits in: a guard test is one more cell with a
    **no**/**yes** answer.
  - **Body compilation.**

## 8. Measurement and tests

  - **Reach** (`tmp/vm-guard/split.pl` over the `sel-stats` data).
    This is the share of the retries failing in the head that happen
    in predicates with at most 10 clauses.  It is an upper bound for the
    static fast path: the counters do not record whether the primary
    argument was bound.

    | workload | head-fail retries | ≤ 10 clauses | ≤ 128 clauses |
    |---|---:|---:|---:|
    | alpino | 13.4M | 44% | 48% |
    | ape | 6.1M | 70% | 100% |
    | chat80 | 226K | 97% | 100% |
    | chr, clpfd | 140K | 100% | 100% |
    | s(CASP) | 325M | 100% | 100% |
    | xref | 3.0M | 96% | 98% |
    | the 11 benchmarks | 8.5M | 86-100%, except meta 4% | 96-100% |

    So step 1 reaches most head failures, except in Alpino (wide
    grammar tables) and in the `meta` benchmark, where the object
    program `cl/2` has more than 10 clauses.  Calls with an unbound
    primary argument to such predicates take the unindexed path
    (≤ 128 clauses) only when the indexes are fixed.
  - **Counters.**  Rebuild the `sel-stats` counters on top of the
    implementation, locally and never merged.  The "retries failing in
    head" for the static fast path must drop to near zero.
  - **Speed.**  Measure against the baseline in `tmp/vm-guard/base/`
    (§9), with the same script: instructions and time per program, with
    iterations backtracked (`bt`) and chained deterministically (`det`,
    so GC sees the garbage).  Report the 11 new programs and the classic
    suite separately, because the new set is biased towards these
    patterns.
  - **Correctness.**
    - `ctest`.
    - New tests: constants and compounds at depth, the unbound and
      unknown-key entries, attributed variables (`freeze/2` and a
      failing `attr_unify_hook/2`), a commit after **yes**, an inexact
      head, SSU clauses, debug mode and reconsult.
    - A `CHK_SECURE` cross-check: in a debug build, run the head of
      every dropped (**no**) clause anyway and assert that it fails.
      Then run the suite with it.

## 9. Baseline

clause-select e9e5c5209, `build/` (`-O`), `taskset -c 6`.  Each
program runs in a fresh process that loads only that program, so its
GC does not depend on the programs before it (see bench 935907a).
Script and data: `tmp/vm-guard/base/run.sh`,
`base.clause-select-e9e5c5209`.

The 11 programs from the survey:

| program | instr (G, det) | time bt | GC bt | time det | GC det | GCs det |
|---|---:|---:|---:|---:|---:|---:|
| reader | 5.85 | 0.240 | 0.9% | 0.284 | 11.0% | 17 |
| xref | 4.91 | 0.262 | 3.8% | 0.299 | 11.4% | 12 |
| nlp | 4.82 | 0.243 | 1.3% | 0.244 | 1.4% | 30 |
| writer | 4.70 | 0.204 | 3.3% | 0.252 | 14.1% | 11 |
| rules | 5.56 | 0.283 | 12.4% | 0.355 | 18.2% | 7 |
| meta | 5.10 | 0.200 | 0.0% | 0.210 | 3.3% | 8 |
| chrlike | 5.23 | 0.222 | 2.7% | 0.220 | 3.0% | 76 |
| json | 5.91 | 0.245 | 1.1% | 0.299 | 12.0% | 15 |
| compiler | 5.42 | 0.252 | 6.3% | 0.279 | 8.9% | 11 |
| symbolic | 5.66 | 0.267 | 6.6% | 0.268 | 6.2% | 79 |
| datastruct | 6.06 | 0.269 | 7.1% | 0.276 | 5.9% | 42 |
| **total** | **59.2** | **2.69** | **4.4%** | **2.99** | **9.2%** | |

The classic suite:

| program | instr (G, det) | time bt | GC bt | time det | GC det | GCs det |
|---|---:|---:|---:|---:|---:|---:|
| boyer | 6.93 | 0.297 | 8.8% | 0.290 | 6.0% | 20 |
| browse | 6.62 | 0.269 | 0.0% | 0.271 | 0.3% | 8 |
| chat_parser | 4.81 | 0.304 | 0.0% | 0.304 | 0.0% | 0 |
| crypt | 3.30 | 0.135 | 0.0% | 0.137 | 0.2% | 19 |
| derive | 8.55 | 0.259 | 0.2% | 0.342 | 23.9% | 4885 |
| fast_mu | 5.33 | 0.210 | 0.0% | 0.216 | 1.3% | 170 |
| flatten | 5.83 | 0.215 | 0.0% | 0.244 | 11.1% | 604 |
| log10 | 8.62 | 0.290 | 0.5% | 0.351 | 16.7% | 3749 |
| meta_qsort | 7.17 | 0.272 | 0.0% | 0.302 | 12.0% | 214 |
| mu | 7.84 | 0.257 | 0.0% | 0.303 | 15.4% | 158 |
| nand | 5.50 | 0.247 | 0.0% | 0.246 | 0.0% | 0 |
| nreverse | 10.02 | 0.413 | 0.0% | 0.453 | 11.1% | 970 |
| ops8 | 7.20 | 0.238 | 0.4% | 0.278 | 16.3% | 3059 |
| perfect | 3.08 | 0.121 | 0.0% | 0.119 | 0.3% | 19 |
| poly_10 | 5.71 | 0.227 | 10.2% | 0.232 | 9.8% | 72 |
| prover | 6.69 | 0.277 | 0.0% | 0.276 | 0.0% | 1 |
| qsort | 6.52 | 0.239 | 0.0% | 0.274 | 15.8% | 951 |
| queens_8 | 3.52 | 0.138 | 0.0% | 0.137 | 0.0% | 0 |
| query | 3.56 | 0.119 | 0.0% | 0.119 | 0.0% | 0 |
| reducer | 6.47 | 0.290 | 5.8% | 0.295 | 6.5% | 283 |
| sendmore | 2.06 | 0.078 | 0.0% | 0.078 | 0.0% | 0 |
| serialise | 6.68 | 0.252 | 0.0% | 0.271 | 6.9% | 526 |
| simple_analyzer | 5.53 | 0.261 | 0.0% | 0.280 | 4.2% | 131 |
| tak | 4.18 | 0.163 | 0.0% | 0.217 | 14.5% | 2 |
| times10 | 10.49 | 0.303 | 0.3% | 0.425 | 28.8% | 4730 |
| divide10 | 10.56 | 0.334 | 0.3% | 0.427 | 21.3% | 6984 |
| unify | 4.80 | 0.174 | 0.0% | 0.186 | 4.3% | 156 |
| zebra | 6.76 | 0.314 | 0.0% | 0.321 | 0.1% | 11 |
| sieve | 6.06 | 0.318 | 0.3% | 0.320 | 0.5% | 77 |
| queens_clpfd | 7.06 | 0.314 | 0.0% | 0.365 | 10.8% | 24 |
| pingpong | 4.68 | 0.191 | 0.0% | 0.192 | 0.0% | 0 |
| fib | 4.91 | 0.311 | 0.2% | 0.310 | 0.2% | 1 |
| moded_path | 5.05 | 0.325 | 0.0% | 0.324 | 0.0% | 2 |
| det | 7.51 | 0.257 | 0.0% | 0.284 | 0.0% | 0 |
| eval | 7.62 | 0.313 | 0.0% | 0.329 | 4.1% | 109 |
| **total** | **217.2** | **8.73** | **0.8%** | **9.52** | **8.3%** | |

"bt" backtracks over each iteration, as the harness does by default.
"det" chains the iterations as `call(Top), !` (harness option `--det`),
so garbage stays on the stacks until GC reclaims it.  Times are the
best of 5 CPU seconds.  Instructions are `instructions:u` in det mode,
the median of 3 runs minus a run with zero iterations.

With `det`, small classic programs whose live data is tiny collect
thousands of times: `divide10` 6,984 times, `derive` 4,885,
`times10` 4,730 (29% of its time) and `log10` 3,749.  That is a
collection every ~60 µs, which points at the GC trigger policy for a
small live set.  It is a separate issue from clause selection, but it
affects any comparison made in det mode.

## 10. Implementation steps

Each step is committed with its tests.
  1. Head patterns from the clause code, with a debug predicate that
     prints them.  Tests on the patterns.
  2. The tree compiler, the switch and leaf instructions, `vm_list/1`
     support, and the bitmask retry.  At this step no clause commits.
  3. Commit after `!` for exact first candidates.
  4. Counters (`sel-stats`, locally) and the baseline comparison.

## 11. Results

clause-select c5daef807 against the baseline e9e5c5209 (§9), same
script; per program in `tmp/vm-guard/base/cmp3.txt` (`cmp.sh`).

| suite | instructions | time bt | time det |
|---|---:|---:|---:|
| 11 new programs | −5.4% | −8.0% | −10.8% |
| 35 classic programs | −3.0% | −1.1% | −2.5% |

  - Largest gains: `rules` (−13.5% instructions, −36% time det),
    `compiler` (−9%, −18%), `xref` (−6%, −20%), `query`, `nand`,
    `qsort` and `chat_parser` (−10 to −13% instructions).  In det mode
    the gain in time is larger than in instructions: fewer
    choicepoints keep less data alive, so GC has less to do.
  - The first version (6e2a87d5f) regressed the `derive` family
    (`derive`, `log10`, `times10`, `divide10`, `ops8`) by 5-9%
    instructions.  Their `d/3` has about ten functors in the first
    argument and an output third argument that more clauses test.  The
    tree switched first on the unbound output argument, then searched
    the functors linearly.  Preferring the leftmost path that at least
    half as many candidates test as the best one, and perfect-hashing
    switches with more than four keys, turned this into −1%.
  - `mu` runs 8% fewer instructions but needs 5% more cycles (flag on
    against off, same binary), with more branch misses.  Its tree tests
    list elements two and three levels deep, so a call takes several
    data-dependent dispatches.  Walking consecutive switches in a loop
    inside one instruction did not help (tried, reverted).  Explained
    and fixed in §16: the outcomes of a switch shared one indirect jump.
  - `pingpong` (+18% time, 0% instructions) is the same with the flag on
    and off: code layout of the new binary, not selection.
  - Times of programs whose instructions hardly changed scatter by
    ±5% between binaries (layout).  Instructions are the reliable
    measure; times only for the larger changes.

Open:
  - ~~`mu`-like trees (see above).~~  Done, §16.
  - Rebuild the `sel-stats` counters on top of this, to see which
    avoidable events are left (§8).
  - ~~L1 guards (type tests after the head) as further tree tests.~~
    Done, §12.
  - Atoms in the switch tables are not registered.  Clauses hold them
    while the supervisor is current; a lingering old supervisor only
    compares them.

## 12. Type guards (L1)

6d87db2bc.  The guards that start a body become tests of the pattern,
until the first instruction that is not a guard:

  - `var/1`, `nonvar/1`, `integer/1`, `rational/1`, `float/1`,
    `number/1`, `atomic/1`, `atom/1`, `string/1`, `compound/1` and
    `callable/1`: a set of *classes* (`type(Classes)`).  The classes
    are var, attvar, text atom, other atom (including `[]`), integer,
    non-integer rational, float, string and compound.  `callable/1`
    also depends on the name of a compound (closure blobs), so it is
    marked approximate (`type_approx`): it excludes clauses, but never
    makes a match certain.
  - `==/2` and `\==/2` between a variable and an atom or small integer
    (`B_EQ_VC`, `B_NEQ_VC`): `eq(Value)`, `neq(Value)`.

The variable must be a head argument, or a variable of a head
structure no deeper than the head tests (`H_FIRSTVAR`, `H_LIST_FF`).
Guards on other variables end the scan.  The clause *commits* if the
guards are followed by `!`.

**Switch.**  A switch whose key is not in the table jumps on the class
of the subterm: seven class targets replace the old default target.
Keys come from head constants and functors and from `eq`/`neq` values.
Each table outcome (a key, or a class without a key) gets the clauses
whose tests at that path all accept it; outcomes with the same
candidates share a subtree.  The class is only computed if the class
targets differ (flag `HSEL_CLASSES` in the table header).  Computing
it unconditionally cost `mu` and the `derive` family up to 2.6%
instructions and 9% time, because `isTextAtom()` loads the atom.

**Leaf.**  A guard on a bound subterm was decided by the switch: head
unification cannot change the class or key of a bound term.  A guard
on an unbound subterm is decided only if the head binds no variable of
the call; otherwise the binding may reach the guarded variable through
a variable the call shares (`s6(Z,Z)` against `s6(X,b) :- var(X), !`).
Such a decided guard either excludes the clause or passes.  The first
candidate whose head match and guards are certain and that commits
ends the leaf; earlier uncertain candidates stay before it.

**Results** (`tmp/vm-guard/base/cmp4b.txt`, against step 3 c5daef807):

| suite | instructions | time bt | time det |
|---|---:|---:|---:|
| 11 new programs | −2.0% | −1.3% | −3.0% |
| 35 classic programs | −1.4% | −2.3% | −2.1% |

and against the baseline e9e5c5209 (no head selection):

| suite | instructions | time bt | time det |
|---|---:|---:|---:|
| 11 new programs | −7.3% | −9.1% | −13.5% |
| 35 classic programs | −4.4% | −3.4% | −4.5% |

  - Gains: `meta_qsort` −19% instructions, `flatten` −12%, `reducer`
    and `symbolic` −10%, `browse` −9%, `writer` −4%, `json` −3% (−13%
    time det), `boyer` −3%.  These dispatch on type tests (`atomic/1`,
    `var/1`, `compound/1`) before a cut.
  - Small losses: `poly_10` +1.2%, `mu` +1.1% (time unchanged),
    `chat_parser` and `eval` +0.8%; the rest within ±0.5%.  Reading the
    table header word and trees that test guard paths no call
    distinguishes.

Tests: `head_pattern` (guard patterns) and `head_select` (on/off
copies `s5`: type dispatch, `s6`: guards a head binding can reach,
`s7`: `==`/`\==`).  Mutations caught: excluding regardless of head
bindings, `[]` classified as text atom, ignoring guards on unbound
subterms (and two that break boot).  Not caught: `callable/1` treated
as exact (needs a compound named by a closure blob).

Open:
  - L2: arithmetic comparisons against constants (`X > 0`), rare in
    the survey (`guards.md`).
  - `==`/`\==` between two head variables and type tests on bodies
    that bind first (`X = f(Y), atom(Y)`) are not scanned.

## 12a. Arithmetic guards (L2)

Comparisons that start a body are tests too: `A_LT_VV` .. `A_EQ_VI`
(`<`, `>`, `=<`, `>=`, `=\=`, `=:=` between two variables, or a
variable and a small integer), rendered as `Path-cmp(Op, Value)`.
The value of a two-variable comparison is the path of the second
variable.  Order matters because arithmetic raises errors: after the
first arithmetic guard only comparisons on the same paths are
scanned, and a type guard after an arithmetic guard ends the scan.
A clause excluded by `X > 0` would otherwise lose the type error for
`X = a`.

The tree gets a node `S_HSEL_CMP_VI(Path, Int, Ord, True/False,
Other)` or `S_HSEL_CMP_VV(Path1, Path2, ...)`.  When both operands
are tagged integers it compares them and jumps to the true or false
child; otherwise (unbound, float, bigint, expression, ...) it goes to
*other*, which keeps the clauses as before, so floats, errors and
evaluation stay with the clause body.  Each node carries up to eight
*facts* (path, value, set of orderings) from the comparisons above
it.  They decide later guards (`N =< 5` false decides `N >= 6`) and
mark a clause dead when its guard is certainly false.  A switch key
that is a small integer decides `cmp` tests on that path statically.
When both operands are known small integers, *other* is unreachable
and shares the false child.

A comparison is tested only if it pays (`cmp_pays()`): both its
outcomes must exclude a clause, and one of them, possibly after more
comparisons (bounded lookahead of 64 nodes, no recursion), must leave
at most one clause.  Outcomes are judged as the leaves will be built:
arguments not seen bound are unbound.  The first version tested any
comparison that excluded something and lost on guards that exclude a
clause only in their rare outcome: `D > 0` in `meta` (+1.2%), the
loop end `Y < X` in `perfect` (+1.3%), `X >= 32, X < 127` in `json`
(+0.9%, the tree tested the guards and then still tried the clauses).
Two-variable comparisons are the main target (tak, qsort's
partition/4); comparisons to a constant pay when they split ranges
(`hex_val/2`-like code, `s37` in the tests).

Result (instruction counts, s15 = before, s16 = this, 46 programs):
geomean **−2.04%**; qsort −24.9%, tak −23.0%, unify −5.7%, flatten
−5.2%, reader −4.4%, nand −4.1%, simple_analyzer −3.7%, log10
−3.7%, fast_mu and ops8 −2.8%; worst +0.06% (queens_8).

## 13. Smaller trees and S_HSEL_KEY

d7d09529e … 7303349f5.

  - **No clean test per call.**  The supervisor is reset before a
    generation that changes the clauses is published (§6), so the root
    no longer checks that the definition is clean; `S_HSEL_ROOT` is
    gone.  A definition that becomes clean again resets its supervisor,
    so it gets its tree back after a reload (before, `make/0` lost head
    selection for good).  A reload that changed nothing left
    `P_RELOADING` set, making the predicate unclean for good; this is
    also a bug on master, where it disables the clean-definition
    shortcuts of clause indexing.
  - **Dead candidates.**  A node keeps only the clauses its leaf would
    run: clauses excluded by what is known, or following a clause that
    certainly commits, can not run below it and no longer steer the
    choice of the next switch.  The type dispatch test `s5` went from
    9 switches to 1.
  - **Shared leaves.**  Equal leaves are emitted once, so switches may
    jump backward.  Sharing equal switch subtrees on (candidates, known
    paths) found nothing: the duplicates seen in `s1` come from
    different knowledge that happens to give the same result.  Sharing
    them needs hash-consing of the emitted code (not done).
  - **S_HSEL_KEY(Path, Key, Unbound, Bound).**  A switch on at most one
    key whose bound classes share a target: a compare instead of a
    table walk, 5 codes instead of at least 15.  The four targets are
    packed as 32-bit offsets in two operands (VMIs have at most four).
    `d(X) :- ... ; d(0)` becomes "if X is bound and not 0, trust clause
    1, else try both" (11 codes in all).

**Results** (`tmp/vm-guard/base/cmp5.txt`, `cmp6.txt`):

| step | suite | instructions | time bt | time det |
|---|---|---:|---:|---:|
| smaller trees vs L1 | new | −0.5% | −0.3% | −0.2% |
|  | classic | −0.5% | −0.5% | −0.2% |
| S_HSEL_KEY vs smaller trees | new | −0.4% | −0.4% | −0.4% |
|  | classic | −0.7% | −0.7% | −0.4% |
| all vs baseline e9e5c5209 | new | −8.1% | −9.7% | −14.0% |
|  | classic | −5.5% | −4.6% | −5.1% |

S_HSEL_KEY gains: `mu` −4.9% instructions (−7% time; the L1 loss is
gone), `eval` −3.2%, `poly_10` −2.8%, `perfect` −2.7%, `boyer` −2.3%.
No program lost more than 0.6% instructions.  `pingpong` and
`nreverse` vary ±9% in time between runs with unchanged instructions
(code layout).

Open:
  - Hash-consing equal switch subtrees (`s1`: 12 clauses, 1328 codes).

## 14. Where the switch budget goes

The selection statistics of the survey (guards.md §4, `sel-stats`) were
rerun with head selection on and off in the same binary
(`SEL_STATS_NO_HSEL=1` turns the flag off before any tree is built).
They showed three predicates selecting *worse* than `S_STATIC`:
`alpino_lc:fail_connect/2` (+2.5M events), `bench:peep/4` (+0.56M)
and `'$import_all2'/6`.  The tree was built depth first with the
unbound case of each switch expanded first; large unbound subtrees used
up the budget (`HSEL_MAX_SWITCHES`), so the branches for bound
arguments, the way these predicates are called, became leaves with
several candidates.  Four changes:

  - **Order.**  Nodes are expanded breadth first, those with the fewest
    unbound arguments on their way first.
  - **Rare cases are leaves.**  The attributed-variable case (only
    separate from the unbound one when a clause commits) and the
    unbound case of an argument declared `+` by mode/1 are a leaf over
    the node's candidates.  `-` arguments were already not tested.
  - **Hot leaves.**  A leaf that holds several candidates because the
    budget ran out, while a test could still split them, is preceded by
    `S_HSEL_COUNT`, which counts its calls in the tree's table.  After
    1,000 calls the tree is rebuilt, giving the budget first to the
    nodes on the way to and below the hot leaves.  The hot leaves are
    kept in the table, so later rebuilds keep them, and are dropped with
    the tree when the clauses change.  At most 4 rebuilds and 8 hot
    leaves per tree.  A leaf is identified by its candidates and the
    (path, bound/unbound/attributed) tests on its way: the structure of
    the tree only depends on the clauses, so a rebuild finds the same
    nodes.  Counting only happens in leaves that could be split, and
    stops once they are.  *Removed again* (§15): once mode learning
    (headsel-modes.md) kept unbound arguments out of the tree, hot
    leaves no longer changed anything measurable.
  - **Repeated variables in outputs.**  Expanding more branches
    exposed switches on output arguments: `d(U*V,X,DU*V+U*DV) :- !` is
    called with the third argument unbound, but its head repeats `U`
    and `V` there, so it never counted as certain and the switch gained
    nothing.  Writing a repeated variable into an unbound argument
    cannot fail unless the occurs check is on.  Such a leaf is now
    `S_HSEL_OCCURS NoCheck Check`, which trusts the clause if
    `occurs_check` is false.

Selection events (choicepoints + retries) per call, head selection off
/ before / after these changes:

| workload | off | before | after |
|---|---:|---:|---:|
| alpino | 0.85 | 0.71 (-17%) | 0.65 (-24%) |
| ape | 1.24 | 0.74 (-40%) | 0.74 (-40%) |
| chat80 | 1.03 | 0.68 (-34%) | 0.67 (-35%) |
| chr | 1.16 | 1.04 (-10%) | 1.04 (-10%) |
| clpfd | 0.43 | 0.25 (-43%) | 0.25 (-43%) |
| eye | 1.15 | 0.69 (-40%) | 0.69 (-40%) |
| scasp | 1.19 | 0.87 (-27%) | 0.86 (-27%) |
| xref | 1.63 | 1.16 (-29%) | 1.14 (-30%) |
| bench reader | 1.31 | 0.85 (-35%) | 0.85 (-35%) |
| bench xref | 0.32 | 0.18 (-45%) | 0.18 (-45%) |
| bench nlp | 0.91 | 0.63 (-31%) | 0.63 (-31%) |
| bench writer | 1.07 | 0.30 (-72%) | 0.30 (-72%) |
| bench rules | 0.34 | 0.15 (-56%) | 0.15 (-56%) |
| bench meta | 0.67 | 0.43 (-35%) | 0.43 (-35%) |
| bench chrlike | 0.96 | 0.81 (-16%) | 0.81 (-16%) |
| bench json | 0.59 | 0.48 (-18%) | 0.47 (-21%) |
| bench compiler | 0.50 | 0.33 (-34%) | 0.25 (-50%) |
| bench symbolic | 1.94 | 0.66 (-66%) | 0.40 (-79%) |
| bench datastruct | 0.35 | 0.17 (-52%) | 0.06 (-83%) |

`fail_connect/2` and `peep/4` no longer select worse than `S_STATIC`;
the largest remaining regression is `tokenizer:expand_contracted_forms/2`
in APE (+9.5K events).  The gains of the hot leaves are in the
benchmarks whose calls leave arguments unbound: `datastruct` (−52% →
−83%), `symbolic` (−66% → −79%), `compiler` (−34% → −50%).

Benchmarks (`tmp/vm-guard/base/cmp7b.txt`, `build.core`, all four
changes against the commit before them):

| suite | instructions | time bt | time det |
|---|---:|---:|---:|
| new | −0.6% | −0.4% | +0.0% |
| classic | −1.7% | +1.7% | +1.0% |

Instructions drop most in the derive family (`times10` −13.9%,
`log10` −8.3%, `derive` −4.8%, `ops8` −2.7%), `fast_mu` (−9.0%) and
`symbolic` (−5.3%).  Yet the derive family runs 8-13% *slower* in bt
mode.  With head selection off, the two builds take the same cycles
for `log10`, so this is not code layout.  The tree for `log10` now
runs root switch → switch on the unbound output → `S_HSEL_OCCURS` →
`S_TRUSTME` where it ran root switch → `S_HSEL_TRY`; it executes fewer
instructions (−2.6%), but 15% more cycles at equal branch misses: the
switches form a chain of dependent loads (argument, table, target,
next instruction), about 19 cycles per call, which costs more than
the choicepoint they save.  `ops8` shows the same where the old leaf
did leave a choicepoint.

`log10.pl` declares `:- mode(d(+,?,-))`.  The measurement harness
(`prog.pl`) defined its own `mode/1`, so that directive failed in all
`base.*` runs (fixed now).  With the declaration in effect, argument 3
is not tested and `log10` takes 1.59G cycles, against 1.78G without it
and 1.55G before these changes.


Open:
  - Switches on arguments that calls leave unbound.  A switch only pays
    when calls bind the argument or when its unbound case is a better
    leaf, and as shown above even the latter may lose.  Learning which
    arguments are bound, like the hot leaves learn where the budget
    should go, is the next step.  Done: see headsel-modes.md, which
    records the variants tried and how they compare.
  - Non-linear heads (`'$prefix_module'/4`, `select3_/4`) and type
    tests followed by a cut in the body (`'$segments_to_atom'/2`) are the
    largest remaining sources of avoidable events.

## 15. What each part buys (2026-12-04)

Leave-one-out: one binary (fb9462cad plus temporary environment
switches), each part switched off on its own, against all parts on.
Same harness as §11 (`tmp/vm-guard/base/run-pl.sh`, results
`base.abl-*` and `base.abl2-*`, compare with `cmp.sh abl-all abl-X`).
Changes of a part switched off, so positive means the part helps:

| part off | instr classic | new | time bt classic | new | where it matters |
|---|---:|---:|---:|---:|---|
| all of head selection | +7.9% | +9.3% | +5.7% | +8.9% | |
| S_STATIC selection table (87cc62a21) | 0.0% | +0.1% | −0.3% | 0.0% | nothing |
| hot leaves (§14) | 0.0% | 0.0% | 0.0% | −0.1% | nothing (max +0.3%) |
| wait fused with a leaf (F1) | +0.1% | 0.0% | +0.3% | −0.8% | derive family +3..6% time |
| SSU trees (S1, S2) | +0.6% | 0.0% | +0.4% | −0.4% | `det` +19% instr, +28% time |
| perfect hash in switches | +1.2% | +0.5% | +0.3% | −0.6% | `log10`, `query`, derive +4..6% instr |
| `S_HSEL_KEY` (§13) | +1.0% | +0.4% | +1.2% | −0.3% | `mu` +9%, `eval` +7% time |
| mode learning (headsel-modes.md) | −0.2% | +0.1% | +2.6% | +0.7% | derive family +7..11% time |
| occurs leaves (§14) | +1.8% | +0.1% | +0.6% | −0.5% | `times10` +21%, `derive` +11% instr |
| type guards (§12) | +3.9% | +3.2% | +1.9% | +1.8% | broad |
| tests below the arguments | +3.0% | +3.8% | +1.1% | +3.6% | broad; new det +8.5% |

Selection statistics (guards.md §4) with hot leaves off: Alpino 0.60
events per call either way (75M calls; four predicates differ by
2-5K events, in both directions), `b_compiler` identical.  The
budget starvation that hot leaves fixed (`fail_connect/2`, `peep/4`)
came from switches on unbound arguments, which mode learning no
longer builds.

Removed: the selection table (fbbe21b62) and the hot leaves.  The
remaining parts each pay for themselves somewhere.  A case that hot
leaves did handle and that is left: `s13` in `test_headsel.pl`, whose
16 clauses are split on all five arguments, has its budget used up by
arguments 1-4 when the first call binds those, so later calls binding
only argument 5 get a leaf over all clauses.

## 16. Specialised key tests and one dispatch per outcome (2026-12-09)

Where clause selection goes now (callgrind, loop only, mean share of
the instructions over the 46 programs, `tmp/clause-sel/`): the `S_*`
supervisors and the index code take 17%, backtracking 6.4%.  The
largest are `S_HSEL_SWITCH` 3.5%, `S_TRUSTME` 2.5%, `S_LIST` 2.3%,
`S_HSEL_KEY` 2.0% (23% of `mu`), `deep_backtrack` 2.3% and
`retry_clause_choice` 2.0%.

`mu`'s trees chain four to six `S_HSEL_KEY` tests per call (see
`vm_list(rule3/2)`), and each decoded its path depth and the kind of
its key at run time: 35-70 instructions per test.

  - **Specialised `S_HSEL_KEY`.**  `S_HSEL_KEY1C` ... `S_HSEL_KEY3F`
    have the same operands, for a path of depth 1-3 and a constant (C)
    or functor (F) key; `S_HSEL_KEY` remains for a test without key.
    `emit_key()` picks the instruction; `isHselKeyOp()` covers all
    seven for the decompiler.  Instructions −0.60% geomean (`mu`
    −7.0%, `det` −2.3%, `poly_10` −2.2%, `boyer` −1.6%), none worse
    than +0.2%.
  - The first version made `mu` 7% *slower* in cycles at 5% fewer
    instructions (same binary, emitter switched by an environment
    variable).  Branch misses hardly changed, but indirect mispredicts
    went from 0.9M to 3.8-6.1M: the compiler had merged the dispatch of
    the unbound and the matching outcome into one `jmp *`, whose target
    then depends on the data.  With a distinct empty `asm` statement
    before each dispatch (`HSEL_DISPATCH_SITE()`), every outcome keeps
    its own indirect jump and the predictor learns each: 0.75M
    indirect mispredicts, `mu` 3-7% *faster* than the generic
    instruction.  Loop time, same binary, all 46 programs: −0.80%
    geomean (`mu` −4.7%, `nand` −2.7%, `boyer` −2.3%), worst +0.3%.
  - **One dispatch per outcome everywhere.**  `S_HSEL_SWITCH`
    (unbound, key in the list, key in the hash, class), the generic
    `S_HSEL_KEY` and `S_HSEL_CMP_VI`/`VV` (true, false, other) got the
    same treatment.  Instructions −0.07%.  Loop time against two
    builds of the baseline: −6.2% and −3.7% geomean.  Per program the
    two runs differ by up to ±5% (layout of the baseline binary); in
    both, `fast_mu` (−16%), `tak` (−11..13%), `symbolic`, `prover`,
    `unify`, `reader` and `simple_analyzer` (−8..12%) gain most, and
    nothing loses more than `sieve`/`fib` +2..3%.  The counters show the
    cause, not layout: `tak` (arithmetic guards) has 3.5x fewer
    indirect mispredicts (30M → 8.6M), `symbolic` 702M → 462M
    mispredicts in all, each with 8-9% fewer cycles at equal
    instructions.
  - The other supervisors already have one dispatch per outcome
    (`S_LIST`: 5 sites) or only one outcome.

So in this VM a data-dependent choice between successors must be a
branch to separate dispatches, never a computed target: the
conditional branches are predicted well, a shared indirect jump is
not.  This is probably what made `mu` slower in §11 and the derive
family in §14 (`log10`: equal branch misses, 15% more cycles for a
chain of switches).  The timings in those sections predate this.

## 17. S_LIST_FF (2026-12-10)

`S_LIST` (pl-supervisor.c, `listSupervisor()`) runs predicates with a
`[]` and a `[_|_]` clause.  For argument 0 it does the first head
instruction of the selected clause itself, but decided that per call:
test the argument number, `decode()` the first opcode, compare.  On
nreverse that was ~10 of ~46 instructions per call.

`S_LIST_FF <nilclause> <listclause>` is created instead if the switch is
on argument 0 and the clauses start with `H_NIL` and `H_LIST_FF` (the
common shape, e.g. `app/3`, `len/2`).  It needs no run-time check of
the clause code: `H_NIL` and `H_LIST_FF` have no `VIF_BREAK`, so no
break point replaces them, and fusing replaces their opcode by one that
runs the same instruction first while keeping the code after it at the
same positions (CHK_SECURE asserts the decoded opcode).

Results against d23ec3b8b, 46 programs:

  - Instructions: −0.45% geomean; nreverse −6.1%, queens_8 −1.7%,
    json −1.5%, writer −1.4%, reader −1.2%, mu −0.7%; worst fib +0.2%.
  - Loop time: nreverse −2.4%, json −1.2%, writer −1.2%, queens_8 0%.
    The geomean (−2.7%) is dominated by layout noise: programs that
    do not use `S_LIST` move by ±10%.

What remains of an `S_LIST_FF` call (~36 instructions) is mostly the
clause entry shared with `S_TRUSTME` (`TRUST_CLAUSE_PROLOG`: mode,
clause, local-stack top, stack check, debugger test; ~12) and the
dereference and type test of the argument.

### 17a. Clause entry without a C stack frame

`TRUST_CLAUSE_AT()` (S_TRUSTME, S_HSEL_*TRUST, S_CALLWRAPPER, ...) and
`TRUST_CLAUSE_PROLOG()` (S_LIST, S_LIST_FF) called `growLocalSpace()` on
their cold path, which made GCC give the instruction a C stack frame
(`sub`/`add %rsp`), and the debugger test was laid out as a taken branch.
Growing the stack and the debugger's choicepoint now are a tail call to
`trust_clause_slow`, which for the `S_LIST` variants runs the clause
from its start.  `S_TRUSTME`'s fast path went from 21 to 17
instructions.  All 46 programs use fewer instructions: −0.71% geomean
(det −3.1%, tak −1.6%, boyer −1.4%); loop time −1.4% geomean (noise
±5%).

Other hot instructions have such frames for their cold paths as well
(H_VAR, H_NIL, H_ATOM, B_FIRSTVAR, S_STATIC, I_CUT, ...): together the
entry `sub` costs ~0.8% of the executed instructions, so ~1.6% with the
`add`.  These are nearly free in cycles; not pursued.
