# Trie node allocation and atom-GC

Status: implemented (f2e8afc2b, b5b2376f9), with open issues listed at
the end.  Since fc7e0010d a node is 40 bytes rather than 48: the delay
info of conditional answers moved to a separate table.

## Children representation

The children of a node used to be a separate 24-byte block for a single
child or a lock-free hash table (`TableWP`) for multiple children.  That
design aimed at lock-free concurrent writers, which proved incorrect.
It also cost about 85 instructions per hashed lookup and 64-128 bytes
per hashed child.

*Rejected: lock-free concurrent writers.*  Readers are lock-free.
Writers of tries with concurrent writers (`trie_new/1` and the shared
variant table, `TRIE_CONCURRENT`) lock the parent node using a pool of
256 striped mutexes.  A node has no children, a tagged pointer to a
single child or a block that is searched linearly up to 8 entries and
has an open-addressing index above that.

## Node chunks

Profiling 2000naiveReverse showed that `malloc()` itself was not the
problem: three locked instructions per new node (pool accounting,
`node_count`, atom reference count) were.

  - `node_count` and `value_count` are only updated atomically for
    `TRIE_CONCURRENT` tries: 309ms -> 248ms.
  - Tries without concurrent writers allocate nodes from chunks of 1Kb,
    doubling up to 16Kb, after allocating the first 8 nodes one by one
    (many tries are small or empty).  The pool is charged per chunk.
    Deleted nodes go to a free list; chunks are freed when the trie is
    cleared.  248ms -> 185ms.
  - Chunk sizes are powers of 2 in bytes.  Chunks of 1024 nodes (49Kb)
    did not match the tcmalloc size classes and cost 12% memory.

## Atom-GC marks trie keys

Chunk nodes do not register the atoms of their keys.  Atom-GC scans all
chunks, which are in a global list, after the stacks (like findall bags
and message queues).

  - While atom-GC is active, new keys are marked (a write barrier on
    `GD->atoms.gc_active`).
  - Atom-GC only takes the lock of the chunk list to fetch the head.
    Chunks freed while atom-GC is active become zombies that atom-GC
    frees when done, so atom-GC never reads freed memory.
  - Keys that are blobs, e.g., other tries, need no recursive marking:
    atom-GC finds them anyway.

1000naiveReverse: 44ms -> 40ms.

*Rejected: let each thread mark its own private tries at a safe point.*
This is how atom-GC worked long ago.  Reliably asking a thread to take
part in atom-GC is very hard, especially on Windows, and causes long
delays.  The current asynchronous conservative marking greatly improved
server response times.  Atom-GC must not block threads; it may use a
lock only if the thread updating the data holds it very briefly.

## Registering full chunks

Scanning all chunks costs time on every atom-GC (16ms for the 257Mb of
tables of 2000naiveReverse).  If atom-GC finds a chunk full that it also
found full in an earlier run, it registers the atom keys of the chunk
and no longer scans it (0.3ms per atom-GC afterwards).

  - Only full chunks are registered.  Only the owner adds nodes to a
    chunk, so a full chunk only changes by deleting a node or reusing a
    deleted node.  These and the registration hold the lock of the chunk
    list.  Normal insertion takes no lock.
  - `used` is incremented after the node is initialised, so atom-GC
    never reads an uninitialised key.
  - A node holds its index in the chunk in the upper 16 bits of its
    flags to find its chunk.  This keeps the node size on 32-bit builds.
  - Clearing a trie does not free chunk nodes one by one; registered
    chunks release their keys per chunk.

Costs about 13 instructions per node.

Deleting a node in a full chunk only takes the lock if an earlier
atom-GC found the chunk full (`scans` > 0) or registered it.  Otherwise
atom-GC cannot register it before a second complete atom-GC run; that
race can at worst leak an atom reference.  Reusing a node in a full
chunk always takes the lock: an unregistered key in a registered chunk
would be neither scanned nor registered.

## Returning empty chunks

Chunks count their live nodes.  If the free list of a trie holds more
nodes than the trie and twice as many as after the previous sweep, the
chunks without live nodes are freed, except for the newest.  Needed for
[dropping intermediate tables](intermediate-tables.md), which prunes
many variant paths.

## Open issues

  - The single chunk of a small table never becomes full and is scanned
    on every atom-GC.  Cheap per chunk, but the cost is proportional to
    the number of chunks if there are many small tables.
  - 50000shuttle and 20000shuttle got 5-12% slower with atom-GC marking
    (b5b2376f9) with the same number of instructions.  The extra cycles
    are in `put_fastheap()` and `do_unify()`, not in the trie code.
    Changing the alignment of the nodes in the chunk made no difference.
    Possibly a heap layout effect.  Unexplained.
  - Compiled answer tries still register their atoms, which is now the
    main `PL_register_atom()` cost of naiveReverse.  See
    [borrowed-clause-atoms.md](borrowed-clause-atoms.md).
