# What an engine shares with the thread that runs it

Status: proposal, 2026-12-23.  Nothing is implemented.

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

## The caller does not run

While `engine_next/2` runs, the caller waits in a foreign predicate.  Its
stacks do not change, and it does not run GC.  So the engine can safely read
and, with care, write the data of its caller without locks.

This is only true for the thread that *runs* the engine.  An engine can be
created by one thread and resumed by another, and different threads can take
turns.  So we must choose:

  - **Runner**: shared state is that of the caller of `engine_next/2`.
    Always safe during the call, but it may change between calls.
  - **Creator**: always the same state.  Only safe if the creator is also the
    runner, so resuming the engine from another thread must be an error.

State that is only used while running (time limits, mutex ownership, output)
should follow the runner.  State that the engine can hold on to between two
calls (clauses, transactions) needs the creator.

## Item by item

### Thread-local predicates

`localDefinition()` finds the clauses in a table indexed by the id of the
thread (`LD->thread.info->pl_tid`).  Sharing is using another index: that of
the creator, or of *its* creator if this is an engine that shares as well.
This does not slow down the lookup if the index is a field of `LD`.

What makes this less trivial is that a suspended engine can have choice points
and frames in clauses that belong to the creator.

  - `localClauseGC()` of the creator removes erased clauses after scanning
    only its own stack.  It must also scan the engines that share its
    definitions, or skip collection as long as there are any.
  - Definitions are destroyed when the thread ends.  A sharing engine that
    still exists must be destroyed first or lose access.
  - Hence: creator, and an error if another thread resumes the engine.

### Prolog flags

The data is `LD->prolog_flag` (304 bytes: table, bit mask, some values and a
cache), and values in `LD->arith`, `LD->tabling` and `LD->table_flags`.  Access is on
hot paths, so an indirection is not attractive.  As only one of the two runs,
we can copy the struct in when resuming and back when suspending.  `engine_next/2`
now takes 0.23 us; copying 2x304 bytes is small compared to that.  The flag table
itself is then shared by pointer, so the engine should not have its own copy.

Which direction?  Changes in the caller should reach the engine: the current
copy is a snapshot at an arbitrary moment.  Changes in the engine reaching the
caller is what a normal call does, but an engine that sets, e.g., `occurs_check`
for itself and suspends halfway leaves it changed.  So this must be an option.

### Global variables

Values are terms on the global stack of the owner.  A term on one stack
cannot refer to another stack: GC, stack shifts and trailing all assume a
single stack.  So variables cannot be shared, but values can be copied.

  - *Reading.*  If the engine has no value for a key, copy it from the caller.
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

Sharing means using the caller's generations and its tables of changed clauses
and predicates (`LD->transaction`).  The engine must then finish or be abandoned
before the transaction ends, and must not be resumed after it.  Until we have this,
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
It should use the OS thread or the runner.  Releasing is the difficult part: an
engine that suspends while it holds a mutex then leaves it locked by the runner.

### Output

`current_output` should follow the runner if the engine did not set it itself.

## Interface

An option for `engine_create/4`, naming what is shared with the creator:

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

## To decide

  1. Do we agree on the creator for clauses, with an error for other threads?
  2. Do changes of flags by the engine go back to the caller?
  3. Is sharing opt-in, or should thread-local clauses be shared by default?
