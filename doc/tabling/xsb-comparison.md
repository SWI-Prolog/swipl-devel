# Comparison with XSB: 1000naiveReverse

Status: analysis (at c7a454f5c).  SWI-Prolog 41ms, XSB 15-17ms.

## Method

Both systems under `valgrind --tool=callgrind` and `perf stat`, running
the benchmark and a variant that skips `nrev/2`, both loaded the same
way.  The difference is the cost of `nrev/2`.  XSB 5.0.0, `-O3`.

| | SWI | XSB |
|-|----:|----:|
| Instructions | 774M | 439M |
| User cycles | 176M | 73M |
| L1 data load misses | 11.2M | 3.4M |
| Page faults | 20.9k | 19.6k |

The SWI cycles and misses include the `garbage_collect_atoms/0` calls
of the benchmark harness outside the timed part (atom-GC marking).

## Trie work is not slower

| | SWI | XSB |
|-|----:|----:|
| Insert and look up | 255M (`follow_node()` 157M, `trie_lookup_abstract()` 98M) | 291M (`new_btn()` 102M, `memset()` 79M, `variant_call_search()` 59M, `variant_answer_search()` 51M) |
| Cycle samples | 356 | 483 |

XSB spends much on allocating and clearing its nodes.

## Where SWI loses

  - **Compiling deep answer tries at completion** (flag
    `table_compile_threshold`), discarding their nodes, registering the
    clause atoms and returning the answer by running the clause: about
    190M instructions and 340 cycle samples, as many as XSB's emulator.
    Running the clause is the main source of L1 misses in the VM
    (`t_const` and undoing the trailed `TrieNextArg()` assignments,
    `__do_undo()`).  Without compiling at completion: 190M fewer
    instructions, 2.6M fewer L1 misses, but only 2-4% faster and 55% more
    memory with 12.6k more page faults.
  - **The engine**: untabled naive reverse of 1000 elements takes 6.2-6.9ms
    in SWI and 3.2ms in XSB.  About 3ms of the gap.
  - **Creating a table**: a new trivial table (`:- table p/1. p(_).`)
    costs 1.2-1.7us in SWI and 0.1us in XSB.  Only 1.5ms for the 1000
    tables of naive reverse, but dominant for benchmarks with many small
    tables (bintree18 creates 262k tables).

## Follow-up candidates

  - Reduce the cost of creating and completing a table (mostly Prolog
    code in `boot/tabling.pl`).  *Done* in d4dfa7403; see
    [table-overhead.md](table-overhead.md).
  - Return the single answer of a deep table without compiling it, or
    make the compiled trie code cheaper (no trailed frame assignments).
    *Done:* a leader with zero or one answer returns it directly
    (d4dfa7403) and the trie VM saves its state only at choice points
    (dd79d15cf).
  - Locality of the VM during tabled evaluation.
