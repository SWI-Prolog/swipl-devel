# Jumbo nodes for non-branching chains

Status: delayed in favour of [dropping intermediate tables](intermediate-tables.md).

## Idea

A jumbo node holds a sequence of keys of a non-branching chain of
nodes, costing 8 bytes per key rather than a 48-byte node (40 bytes
since fc7e0010d; the measurements below use 48).

## Measurements

A node is *absorbable* if it has a single child, no value and is not
pinned.  A jumbo is a maximal run of absorbable nodes plus the node that
ends it.  Measured at the end of the benchmarks, keeping all answer
nodes:

| Benchmark | Trie | Nodes | Absorbable | Longest run | Saved |
|-----------|------|------:|-----------:|------------:|------:|
| 1000naiveReverse | variant | 1.0M | 100% | 2,001 | 38 of 46Mb |
| 1000naiveReverse | answers | 1.0M | 100% | 2,001 | 38 of 46Mb |
| bintree18 | variant | 524k | 50% | 2 | 10 of 24Mb |
| bintree18 | answers | 4.8M | 0% | - | 0 of 222Mb |
| fib, pyramid, DoubleFirst | variant | | 50% | 2 | small |
| mondial | answers | 4.5k | 59% | 2 | 0.1Mb |
| recognize, shuttle, pingpong, testJoins | answers | | 0% | - | 0 |

Only list-shaped data benefits: naiveReverse and, in real programs,
tabled DCGs and other predicates whose variants carry the remaining
input.  These have quadratic variant tables.  Other answer tries
branch and every answer ends in a value node that must stay a real
node.

Estimated time gain for naiveReverse: 10-20% (trie work is about 25% of
the time).  A jumbo answer trie (8 bytes per key) would be smaller than
its compiled clause (about 16 bytes per key), so we could run these
tables from the trie instead of compiling them.

## Design notes

  - Insertion only creates new nodes as a suffix, so a jumbo of the
    right size can be allocated at once after collecting the remaining
    keys.  Growing in place is not needed.
  - Keep the last key in `node->key` and the preceding keys in front of
    the node.  On a split, the jumbo keeps its address (value nodes are
    referenced by worklists, delays and the IDG) and loses its first
    keys; a new node holds the common prefix.  Pinned start nodes stay
    real nodes.

## Costs

  - Variable-size objects in chunks: atom-GC scanning and per-chunk
    registration need size headers; reusing nodes needs a free list per
    size class.
  - All code that walks tries handles a key sequence: about 35 uses of
    `->key`, 27 of `->parent` and 60 child-walk calls.  This includes
    `trie_gen/2,3` choice points (node plus offset), compilation,
    `unify_trie_term()` (walks upward), pruning, subsumptive and
    size-abstracting lookups, attvar keys, monotonic tabling and the IDG.
  - Child lookup uses the first key of a jumbo (`child->key` for single
    children).
  - No jumbos in `TRIE_CONCURRENT` tries: splitting is incompatible with
    lock-free readers.  Two node formats from then on.
  - Risk of bugs in rarely exercised code (subsumptive, incremental).
