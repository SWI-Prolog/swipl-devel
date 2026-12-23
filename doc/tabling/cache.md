# Tables as a cache: `:- table p/2 as cache(Options)`

Status: proposal, nothing implemented.  Source: [Improving
tabling](https://swi-prolog.discourse.group/t/improving-tabling/10028).

## Problem

Tabling is often used to remember results (memoization).  Tables stay
until they are abolished, so this is of limited use if there is no bound
on the number of call variants: results of web requests, database
queries, parsed files, etc.  Exceeding `table_space` or
`shared_table_space` raises a resource error rather than making room.

A cache needs to drop individual call variants, and for data from outside
it needs an age limit.

## Proposal

    :- table fetch(_,_) as (cache([max_size(100 000 000), max_age(3600)]),
                            shared).

| Option | Meaning |
|--------|---------|
| `max_count(N)` | Keep at most N variants of the predicate |
| `max_size(Bytes)` | Limit the memory used for the tables of the predicate |
| `max_age(Seconds)` | A table that completed longer ago is not used |

Limits are per predicate, and for private tables per thread.  They are
soft: tables that are incomplete or cannot be dropped may exceed them.

### Which table to drop

Use the *clock* algorithm, an approximation of "least recently used".

  - Calling a complete table sets a *used* bit in the table.
  - If a table completes and its predicate exceeds a limit, visit its
    tables in a circle, starting where we stopped the last time.  If the
    bit is set, clear it.  Otherwise drop the table.  Stop if we are
    below the limit.  The table that just completed is never dropped.

The cost of a call to a complete table is testing and setting a bit.  For
shared tables, only write if the bit is not yet set, so threads that use
the same table do not compete for the cache line.  Predicates without
`cache` pay for one test of the table properties at most.

The circle needs a double linked list per predicate.  The links, the
completion time and the size are only needed for cached tables.  They go
into a struct that is allocated for these, not in each trie.

### Which tables can be dropped

  - The table must be complete.
  - It must not have conditional answers (WFS).  Tables that depend on
    these refer to them for simplification.
  - It must not be part of the incremental or monotonic dependency graph.
    Initially, `cache` combined with `incremental` or `monotonic` is an
    error.  Dropping such a table means that tables that depend on it are
    no longer updated, or must be invalidated.

Goals that are still reading a dropped table are not affected.  They run
the compiled answer clause, which atom-GC reclaims after the last reader.

### Size

`trie->bytes` only counts nodes allocated from the pool.  A cache holding
web pages has a few nodes and large strings.  So we must add the indirect
data (strings, big integers) and the compiled clause.  We can compute this
once, when the table completes.  Text in atoms cannot be counted, as atoms
are shared with the rest of the system.

### Age

Compare the completion time when calling a complete table.  If it is too
old, treat the table as abolished and evaluate it again.  This needs the
time for each call to a table with `max_age`, not for others.

## Shared tables

Data from outside is typically needed by all threads, e.g., in a web
server.  So `cache` must support shared tables.  These have an advantage
for this: if two threads need the same missing result, the second waits
for the first rather than fetching it as well.

What works already: abolishing a shared table while other threads read
it.  Three threads that verify they get all 20,000 answers while a fourth
abolishes the table every 2 milliseconds did not find an error.

What must be solved:

  - **Dropping a shared table does not release all memory.**  It is made
    empty, but its trie and its path in the variant table remain.  Using
    100,000 variants of a predicate with one answer:

    |         | Bytes per table | Left after dropping |
    |---------|----------------:|--------------------:|
    | private | 352 | 0.5 |
    | shared  | 383 | 303, and one atom |

    abolish_shared_tables/0 does not release this either.  So a cache for
    an unbounded number of keys still grows.  We must remove the variant.  The problem is a thread that found the trie in
    the variant table, but did not yet claim it.  A possible solution:
    while holding the shared table lock, mark the trie as *removed* and
    delete it from the variant table.  A thread that claims a table that
    is marked starts over with looking up the variant.  The trie itself is
    an atom, so atom-GC can reclaim it.

    This leaves the nodes for the key.  Readers walk the variant table
    without a lock.  Therefore, trie_delete() only removes the value and
    not the nodes if a trie is referenced, which is always the case for
    the shared variant table.  Releasing the nodes requires knowing that
    no thread is using them, as we do for replaced blocks (`lingering`).
    **This is the part to find out before we start.**  Only removing the
    trie may be good enough as a first version.

  - The list of tables and the counts per predicate need a lock.
    Completing a shared table already takes the global lock for shared
    tables, so dropping tables can use this too.  The time we hold it must
    be limited: visit a limited number of tables and release the memory
    after releasing the lock.

  - Only drop a table that has no owner (`atrie->tid == 0`).  Now,
    abolishing a table that is owned by another thread schedules it for
    being abolished on completion.  The cache should skip it.

  - On a deadlock between threads that evaluate shared tables, one starts
    over.  So a goal with side effects may run twice.  This is not new,
    but more relevant if tables are used for calling external services.

## Alternative: a cache in an engine

An engine has its own private tables.  Sending the key to an engine and
getting the answer works now, and with `cache` for private tables this
gives a bounded cache that is shared between threads.

| Call to a complete table | Time |
|--------------------------|-----:|
| private | 23 ns |
| shared | 32 ns |
| via an engine | 270 ns |

The overhead is irrelevant if computing the result is slow.  The problem
is that an engine handles one request at a time.  While it waits for a
slow web server, all other threads wait, also for results that are in the
cache.  One could use several engines and select one by the hash of the
key, but that only makes this less likely.  In addition, all answers are
copied, and predicates with several answers need a protocol.

So this is a good solution if results are fast to compute or there are few
threads, and it can be a small library.  It does not replace shared
tables.

## What a cache does not do

  - It does not notice that the source of the data changed.  Either add
    something to the key that changes too, use `max_age` or abolish the
    table.  A clause reference is an example of a key that is *not* good
    enough: if a file is reloaded, unchanged clauses keep their
    reference while their line changes.
  - An exception is not cached: the next call tries again.  Failure *is*
    cached, as a table without answers.  A predicate that fetches data
    should thus raise an exception if it cannot get the data.

## Delayed or rejected

  - **Using frequency** (`tiny_lfu`): protects a cache against a scan over
    many keys that are used once.  It needs a sketch of counts per
    predicate.  Consider this if we have a program where the clock
    algorithm performs poorly.
  - **Using cost** (`cost(Pred)`): we could measure the time or inferences
    for creating a table, as `table_drop_intermediate` does (see
    [intermediate-tables.md](intermediate-tables.md)), and give an
    expensive table more rounds of the clock.  This needs no user
    predicate.
  - **A predicate that decides on the options for each call**
    (`dynamic_config`): this must be called for each access.  A predicate
    that calls either the cached version or the normal one does the same.
  - **Limit as a fraction of free memory**: "free memory" is not well
    defined with overcommit and containers.  The user can compute a value.

## Steps

 1. Options, administration and the clock for private tables:
    `max_count` and `max_size`.
 2. `max_age`.
 3. Remove variants from the shared variant table.  This is useful without
    `cache`: abolish_shared_tables/0 has the same problem.
 4. `cache` for shared tables.

Step 3 has the highest risk.  If we want shared tables, it is best to
start with a small experiment for this step.

## Open questions

  - Should the limits apply to the predicate or can several predicates
    share a limit?
  - Should there be a default limit for `cache([])`?
  - Do we want statistics (hits, misses, dropped)?  `O_TRIE_STATS` counts
    calls per table, but these counts are lost with the table.
