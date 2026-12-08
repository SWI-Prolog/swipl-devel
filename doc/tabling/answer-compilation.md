# Answer trie compilation and discarding nodes

Status: implemented (d994fe779), extended by 9dcabe86a, 1dac533c2 and
14ba39be3 (see [Later changes](#later-changes)).

## Lazy compilation

A completed answer trie used to be compiled into a clause for
`trie_gen_compiled/2` when it completed.  Tables that are never called
again after completion do not need the clause.  Now the leader of a
completed component returns its answers to its caller by enumerating
the trie (`done_leader/3` in `boot/tabling.pl`) and the trie is
compiled when the complete table is called again.

We still compile at completion if

  - the table is shared, abolished on completion or incremental (the
    trie may change while enumerating),
  - the answers are conditional (the clause holds the delays), or
  - the trie has at least `table_compile_threshold` nodes per answer
    (Prolog flag, default 32, thread-local).  The clause is about half
    the size of the nodes, which we can then discard at once.

The threshold trades time for memory.  1000naiveReverse: 72ms/65Mb with
32, 61ms/94Mb without the threshold.  The user did not want to choose,
hence the flag.  0 always compiles at completion.

## Discarding the nodes

If a table is private, not incremental and has no conditional answers,
the nodes of a compiled answer trie are discarded (`TRIE_DISCARDABLE`,
`TRIE_DISCARDED`).  The clause owns its atoms.  Predicates that need the
nodes restore them from the clause (`get_trie_nodes()`).

Memory per answer (at d994fe779) dropped from 119 to 79 bytes (table called once) or 40
bytes (called again).  For comparison, XSB uses 43-58 bytes per answer
and 298 bytes per variant (SWI: 479-627).

## Enumerating deep tries

`trie_gen/2,3` was slow on deep keys (7.3us at depth 100, 77us at depth
1000).  The choice stack now separates the choice points (24 bytes) from
the rarely needed branch state and pushes single-child nodes directly.
Now 2.6us and 25us, faster than compiling and running the clause at all
tested depths.

## Statistics

`table_statistics/0` must not count the values of discarded tries and
excludes them from `space_ratio`.

## Later changes

  - 9dcabe86a: an incremental table with a single answer is not
    compiled: generating a single answer is deterministic, so `S_TABLED`
    and `S_TRIE_GEN` unify it directly from the trie.
  - 1dac533c2: `compile_trie()` computes the exact code size in a first
    pass and compiles into a clause of that size, instead of into a
    growing buffer that is copied.  This halves the peak memory of
    compiling a large trie.
  - 14ba39be3: incremental tables discard their nodes as well;
    `prepare_reeval()` restores them from the clause.  Tables with an
    IDG are only discardable if they have no conditional answers and are
    never dropped as intermediate tables.
