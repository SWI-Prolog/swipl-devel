# Tabling and trie performance: design notes

These notes record ideas for the tabling and trie implementation that
were implemented, rejected or delayed, with the measurements behind the
decisions.  Most of the work was done on the development branch
`S_TABLED` in October 2026 and is on master as squashed commits
(d99524f81 .. ed03c0231).  Commit hashes in these notes refer to
master.  Benchmarks are
from the [tabling benchmark suite](https://github.com/JanWielemaker/tabling_benchmarks).
Running `SWIPL=<build>/src/swipl ./test.sh` there stores the results as
`times-<version>.csv`.

| Topic | Status |
|-------|--------|
| [Answer trie compilation and discarding nodes](answer-compilation.md) | Implemented |
| [Trie node allocation and atom-GC](node-allocation.md) | Implemented, open issues |
| [Clause borrows the atoms of the trie](borrowed-clause-atoms.md) | Delayed (branch `trie-borrow-atoms`, not on master) |
| [Jumbo nodes for non-branching chains](jumbo-nodes.md) | Delayed |
| [Dropping intermediate tables](intermediate-tables.md) | Experimental (flag `table_drop_intermediate`) |
| [Tables as a cache](cache.md) | Proposal |
| [Comparison with XSB: 1000naiveReverse](xsb-comparison.md) | Analysis |
| [Overhead of creating a table](table-overhead.md) | Implemented, candidates open |
| [Running the leader of a new table in one frame](leader-frame.md) | Implemented |
| [Where the time goes: cost breakdown of the suite](cost-breakdown.md) | Analysis, candidates open |
| [Reinstalling a continuation as a whole](continuations.md) | Analysis; implemented for tabling |
| [Load stalls, cache misses and the frontend](cpu-stalls.md) | Analysis |
| [Tail-calling VMI functions](tailcall-vm.md) | Implemented |
| [Edges of the incremental dependency graph](idg-edges.md) | Implemented |
| [ErgoAI cyc150: where memory and time go](ergoai-cyc150.md) | Analysis, partly implemented |
| [Removing conditional answers during WFS simplification](wfs-answer-removal.md) | Fixed, one hazard open |
| [Which suspension gets which answer when](completion-order.md) | Implemented |
| [Tools for debugging tabled programs](debugging-tools.md) | Analysis, partly implemented |

Rejected alternatives are described in the document of the topic they
belong to.

## Measuring

  - Compare two builds with the same configuration.  A build without
    packages and one with packages differ by a constant number of
    instructions and by a few percent in cycles on some benchmarks,
    which is easily mistaken for an effect of a change.
  - Use the best of several runs; single runs of the short benchmarks
    vary by 5-30%.  Since commit 5ee0bf3 of the benchmark suite, go/0
    runs each benchmark at least 5 times (`RUNS`) and short benchmarks
    until they used 200ms, reporting the shortest time.  This excludes
    one-time costs of the first run such as growing the stacks (fib:
    -40%) and JIT clause indexes (mondial: -35%).  CSVs from before
    times-10.1.18-55-gd8f7149d4.csv are single runs.
  - Pin the process to a CPU (`PIN=6 ./test.sh`, `PIN=6 tools/cmp.sh`).
    On the AMD Ryzen AI Max+ 395 this reduced the mean difference
    between two runs of the suite from 12% to 3%.
  - A base build for comparison needs the packages (initialise the
    submodules of a git worktree from the local checkouts).
  - Code layout matters.  The cheaper insertion of unconditional
    answers (part of a88068028) executes 1.6% fewer instructions
    on 100pDblFstLoop, but needs 10% more cycles: L1 instruction cache
    misses went from 3.8M to 9.9M, in functions the commit did not
    change (`trie_insert_flat()`, `do_unify()`, `put_fastheap()`).
    Probably the same effect as the unexplained shuttle slowdown in
    [node-allocation.md](node-allocation.md).  Check
    `L1-icache-load-misses` before attributing a change in cycles to a
    change in the code.
  - Use `perf stat -e instructions:u,cycles:u` to distinguish more work
    from layout effects.
  - Atomic (locked) instructions are expensive when adding many new
    trie nodes: they wait for the pending stores of the new nodes.  In
    profiles their cost shows up on the next instruction, often in a
    different function than the one doing the atomic operation.
