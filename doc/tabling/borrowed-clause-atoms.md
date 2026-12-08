# Clause borrows the atoms of the trie

Status: delayed.  Implemented on branch `trie-borrow-atoms` (7995c3aac,
not on master), based on the trie before atom-GC marked trie keys.

This is about the atoms in the *keys*.  The atom (handle) of the answer
trie itself is a different matter: since 2125e7114 a private table only
gets one when Prolog asks for a handle, and since cc3f74fa5 that handle
is a thread-local blob.

## Idea

A compiled answer trie registers all atoms of its clause.  If the nodes
are discarded right after compilation, this costs a registration per
key in the clause plus a release per key in the nodes.

For private set tries, the clause instead *borrows* the atoms of the
nodes (`TRIE_CLAUSE_BORROWS`):

  - If the nodes are discarded, their references move to the clause.
  - If the clause is discarded while the nodes stay (modification,
    re-evaluation, abolish), it registers its atoms first, so
    `freeClause()` remains correct.
  - Only for set tries, where each `T_ATOM` and `T_TRY_ATOM` is the key
    of exactly one node.  Map tries and values (records) also produce
    `T_ATOM`.  If a value node has children, these are not compiled and
    the clause does not borrow.
  - Shared and concurrent tries register as before: another thread may
    discard the clause.

## Why delayed

With atom-GC marking the keys of chunk nodes, the nodes hold no atom
references to hand over.  The idea carries over in a different form:
atom-GC marks the clause through `trie->clause` as long as the trie holds
it, and a clause that leaves the trie registers its atoms.  This needs a
way for atom-GC to find the tries that hold such clauses.

In 2000naiveReverse (after b5b2376f9), registering the clause atoms is
most of the remaining `PL_register_atom()` time.
