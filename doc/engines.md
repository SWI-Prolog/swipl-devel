# What an engine shares with the thread that runs it

Status: design, 2026-12-23.  Nothing is implemented.  Decided: sharing is
opt-in, is with the thread the engine is *attached* to and changes are visible to
that thread.

An engine is a thread without an OS thread: it has its own `PL_local_data`.
Code that moves a goal to an engine therefore finds a different context.  This
note lists what is not shared, what we could share and what that takes.  It was
triggered by [explaining tabled goals](ddebug/tabling.md), which wants to run
a goal again in an engine because of its private tables: what must *not* be
shared depends on the application as well.

## Current state

Measured with master at f8f7c4a09.

| State | Engine sees | Changes by the engine |
|-------|-------------|-----------------------|
| Thread-local clauses | none | own clauses |
| Prolog flags | copy, made when it is created | own copy |
| Global variables | none | own variables |
| Private tables | none | own tables |
| Transaction, snapshot | the database without the changes made by the caller | written to the global database: an `assertz/1` in an engine **survives** the caller's `snapshot/1` |
| `current_output` | copy, made when it is created | `with_output_to/2` in the caller does not capture its output |
| `thread_self/1`, message queue | the engine and its own queue | |
| Mutex held by caller | locked by another thread: `with_mutex/2` **deadlocks** | |
| `call_with_time_limit/2` in caller | not seen: `engine_next/2` on a goal that loops **does not stop** | |
| `call_with_inference_limit/3` in caller | not seen: does not count | |

The bold ones are more serious than missing data.  The deadlock and time limit
hang the thread and do not need a choice: no program wants this.

## The attached thread does not run

While `engine_next/2` runs, the calling thread waits in a foreign predicate.
We say that the engine is *attached* to this thread.  Its stacks do not change
and it does not run GC.  So the engine can read and write the data of this thread
without locks.  Changes made by the engine are visible to the thread when
`engine_next/2` returns, as if it had called the goal itself.

An engine can be created by one thread and resumed by another, and different
threads can take turns.  Shared state is always that of the thread it is
attached to *now*, so it may change between two answers.  If the engine calls
another engine that shares, this uses the same thread.

The guarantee only holds while the engine is attached.  This matters for state
that a *suspended* engine holds on to, see thread-local predicates.

## Item by item

### Thread-local predicates

`localDefinition()` finds the clauses in a table indexed by the id of the
thread (`LD->thread.info->pl_tid`).  Sharing is using the id of the attached
thread, stored in a field of `LD` that is set when the engine is resumed.  This
does not slow down the lookup.  Clauses that the engine adds belong to the thread.

A suspended engine can have frames and choice points in clauses of the thread.
Then the thread runs again:

  - `localClauseGC()` removes erased clauses after scanning only the stack of
    its own thread.  It must also scan suspended engines that have such frames,
    or not run as long as there are any.
  - The definitions are destroyed when the thread ends, while the engine may
    live on.
  - The engine may be resumed by another thread.  New calls then use the
    clauses of the new thread, but backtracking continues in the clauses of the
    old one, which may be running.  This is not safe.

**Proposal**: an engine that shares clauses remembers the thread it was attached
to if it has called shared predicates.  Resuming it from another thread is a
permission error, as is resuming it after this thread ended.  An engine that
did not call shared predicates can move freely.

### Prolog flags

The data is `LD->prolog_flag` (304 bytes: table, bit mask, some values and a
cache), and values in `LD->arith`, `LD->tabling` and `LD->table_flags`.  Access is on
hot paths, so an indirection is not attractive.  As only one of the two runs,
we can copy the struct in when attaching and back when detaching.  `engine_next/2`
now takes 0.23 us; copying 2x304 bytes is small compared to that.  The flag table
itself is then shared by pointer, so the engine must not have its own copy.

An engine that sets, e.g., `occurs_check` for itself and suspends halfway leaves
it changed for the thread.  This follows from sharing and is documented.  A
suspended engine holds no references to flags, so it can move between threads.

### Global variables

Values are terms on the global stack of the owner.  A term on one stack
cannot refer to another stack: GC, stack shifts and trailing all assume a
single stack.  So variables cannot be shared, but values can be copied.

  - *Reading.*  If the engine has no value for a key, copy it from the thread.
    The caller's stack is stable, so we can copy directly.  Cost: `nb_getval/2`
    takes 0.26 us for any term, a copy of a list of 100,000 `f(a)` takes about
    2 ms.  Doing this for each access is not acceptable, so the copy must be
    kept, and then it does not see later changes by the caller.  Unless we keep
    a generation for each variable and copy again if it changed.
  - *`nb_setval/2` in the engine.*  Can be passed to the caller, by copying to
    its stack while running with its `LD`, as we already do to return an answer.
  - *`b_setval/2` in the engine.*  Must be undone if the engine backtracks,
    while the caller may continue or backtrack itself in between.  There is no
    sensible meaning.  Keep it local.
  - *Destructive assignment* of a value (`nb_setarg/3`, or unifying a variable in
    it) is not seen by the other.  Copies also lose attributes with identity,
    such as constraints with the caller's variables.

So this is never transparent.  Atomic values are the simple case: no copying
and no identity.  Proposal: read-only access by name, chosen when creating the
engine, e.g., `globals([k1,k2])`, copied then.  This is what a program can do
itself by passing the values in the goal, so the added value is small: only
for libraries that use global variables internally.  Lowest priority.

### Transactions and snapshots

Sharing means using the generations and the tables of changed clauses and
predicates (`LD->transaction`) of the attached thread.  The engine must be resumed
in the transaction in which it started or be abandoned.  Until we have this,
updating the database in an engine that is resumed in a transaction should
probably be an error, as it silently escapes from isolation.

### Tables

Private tables could be shared like thread-local clauses, but incomplete
tables belong to the component (SCC) that is being evaluated, on the
stacks of the caller.  Sharing completed tables read-only is possible.  For the
debugger we want the opposite: an engine that has none.

### Time limits, inference limits, signals

`call_with_time_limit/2` signals the thread that called it.  That thread
waits for the engine and does not look at its signals.  A signal for a thread
that runs an engine must be processed by the innermost engine.  An exception it
raises ends the engine and is passed on by `engine_next/2`.  The inferences of
the engine should be added to the caller, and its remaining limit should apply.

### Mutexes

A recursive mutex compares the owner to the current thread, which is the engine.
It should use the OS thread or the attached thread.  Releasing is the difficult part: an
engine that suspends while it holds a mutex then leaves it locked by the attached thread.

### Output

`current_output` should follow the attached thread if the engine did not set it itself.

## Interface

An option for `engine_create/4`, naming what is shared with the attached thread:

    engine_create(T, G, E, [share([thread_local, flags])])

No sharing remains the default, as an engine that is used as a coroutine or an
agent wants its own state.  Time limits and mutexes are not options but fixes.

## Proposed order

  1. Time and inference limits, and mutexes.  These are bugs in practice.
  2. `share([thread_local])`: useful, and small except for clause GC.
  3. `share([flags])`.
  4. Database updates in a transaction: error first, sharing later.
  5. Output.
  6. Global variables, if there is a real use.

For debugging tabled goals, 2 and 4 matter: a goal that is run again must see
the same clauses.

## Open

  - Do we agree on the error if an engine that called shared thread-local
    predicates is resumed by another thread?
