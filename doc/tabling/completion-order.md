# Completion: which suspension gets which answer when

Status: implemented.  Motivated by OpenRuleBench, where open transitive
closure (`tc`), same generation (`sg`) and `wine` were 5-8 times slower
than XSB.

`'$tbl_wkl_work'/7` combines a cluster of A answers with a cluster of S
suspensions.  It used to pass each answer to all suspensions before
moving to the next answer.

## By suspension

In `tc(X,Y) :- par(X,Z), tc(Z,Y)` using call subsumption, 1,000,000
answers meet 50,000 suspensions, 50 per answer.  Passing an answer to its
suspensions reads another suspension and adds the answer to another part
of the trie for every step: about 1,300 cycles per step, most waiting for
the L3 cache or memory.  In a profile this shows up as failed store to
load forwarding in `unify_trie_term()` (`Mark()`) and `nextClause()`,
because such a load waits for all older instructions to complete.
Removing the stalls themselves does not help.

Passing a suspension all its answers uses the same suspension and the
same part of the target trie again and again.  It is also the order in
which a consumer of XSB gets its answers.  If the suspensions have an
instance (call subsumption) this needs the answers for a suspension.
`aindex_create()` indexes the answer cluster on the paths of the index of
the suspension cluster.  This is only worthwhile if there are enough
answers: we need at least 8 and one for every 4 suspensions.

If the continuation is not empty, what it does typically depends on the
answer: `par(Y,Z1)` in `sg(X,Y) :- par(X,Z), sg(Z,Z1), par(Y,Z1)`.  With
few suspensions these stay in the cache anyway and going by answer keeps
the clauses for `Z1` there too.  Going by suspension makes variant `sg`
with one argument bound 20% slower at the same number of instructions,
with 5 times more L3 fills.  So we do so only if the continuation is
empty (see below) or there are at least 256 suspensions.

## Sharing the continuation

`'$tbl_wkl_work'/7` creates a new copy of the suspension for each answer
and backtracking into it discards the copy.  If the current suspension
gets more answers, i.e., when going by suspension or if there is only one
suspension (left recursion), it delivers the copy with the source
skeleton unbound and binds its last argument.  `'$tbl_wkl_answer'/3` then
enumerates the answers and backtracking into it preserves the copy.  If
there is only one answer the additional cost is an inlined `var/1` test.

Conditional answers, tnot/1, attributed variables and answers for which
we must test that they match use a new copy.

As a result, answers may share the terms of the continuation.  Changes
made using `nb_setarg/3` to a term created *before* calling the tabled
goal are thus visible when continuing with the next answer, as they are
without tabling.  Which answers share a copy depends on scheduling, so
programs should not rely on it.

## Empty continuations

  - A call answered by an incomplete more general table suspended on the
    general return skeleton and unified it with its own instance after
    being resumed.  Now it suspends on the instance, so there is nothing
    to do after resuming.
  - If the tabled call is the last call of the clause, the continuation
    is empty and resuming it only adds an instance of the target skeleton
    to the target table.  `wkl_forward()` does this without returning to
    Prolog.  If the answer and target are flat, `forward_map` tells how
    the keys of the answer make those of the target and an existing
    answer is found without creating a term.

Conditional answers, delays, attributed variables, tnot/1 and answer
subsumption use the normal path.

## Calling a subsumed goal

wine makes 3.4M calls that are answered by a more general table.
`'$tbl_subsumed_table'/5` does so for flat calls to private tables that
are not incremental or monotonic in one foreign call instead of about
ten.  The skeleton consists of the arguments of the call that are unbound
in the table, so no term is copied.
