# Lazy loading of .qlf files and saved states: design options

Status: steps 1, 2, 3 and 5 of the plan are done; 4 is skipped.  Starting
point is the work by Pieter Van den Abeele: PRs #1708-#1711 and the paper "Lazy
loading of Quick Load Files in SWI-Prolog" (draft, January 2027).

**Contents**

  - [Goals](#goals)
  - [Measurements](#measurements)
  - [Pieter's design](#pieters-design)
  - [Option 1: file layout](#option-1-file-layout)
  - [Option 2: what to create when attaching](#option-2-what-to-create-when-attaching)
  - [Option 3: access to the file](#option-3-access-to-the-file)
  - [Option 4: large predicates](#option-4-large-predicates)
  - [Semantics](#semantics)
  - [Saved states and boot.prc](#saved-states-and-bootprc)
  - [Proposed plan](#proposed-plan)
  - [Decisions](#decisions)

## Goals

  - Attach *all* .qlf files and saved states lazily, with no option to
    ask for it and no difference the user can see.
  - Load a normal predicate as a whole on its first call.
  - Do not load a large fact table as a whole to answer one query, and
    make that first query fast.
  - The format may change completely.  Files may become somewhat larger,
    not several times.

## Measurements

Made on 2027-01-01 at 40ad276bc on an AMD Ryzen AI Max+ 395.  Times of
individual predicates include some overhead of the instrumentation.

### Normal code: most of it is never called

| Program | Predicates loaded | Called | Clauses in memory | Decoding | Of which for called predicates |
|---|---|---|---|---|---|
| `swipl -g halt`, boot file | 1523 | 28% | 1044 Kb | 3.0-4.6 ms | 1/3 |
| `clpfd`, small puzzle (9 files) | 967 | 14% | 844 Kb | 2.4 ms | 0.7 ms |
| `http_server`, start a server (36 files) | 1468 | 5% | 1048 Kb | 3.1 ms | 0.2 ms |
| `prolog_xref` + `prolog_colour`, xref a file (18 files) | 1078 | 24% | 820 Kb | 2.0 ms | 0.6 ms |

  - Predicates are small: the median is about 450 bytes in memory and
    the 90th percentile 1.3 Kb.  The largest one (`run_propagator/2` of
    clpfd, 150 Kb) takes 0.33 ms to load.  *No* rule predicate we have
    needs partial loading.
  - Clauses take about 4 times more space in memory than in the file.

### Decoding is not the main cost of loading libraries

Share of the instructions of the whole process, `callgrind`:

| | `-g halt` (102M) | `http_server` (435M) |
|---|---|---|
| Decoding predicates (`loadPredicate()`) | 24% | 10% |
| First call: head selection (`hsel_build()`) | 17% | 17% |
| Inflating the state | 5% | 1% |
| Converting file names to the locale (`PL_mb_text()`) | not measured | 19% |
| Converting file names back (`mbrtowc()`) | not measured | about 11% |

Instructions are not time: `callgrind` counts copying large blocks as
many instructions, while the hardware does this fast.  Measured in
cycles, head selection is 8% for `http_server`.  Copying less and
computing the paths only once reduced the instructions by 4% and the time
by about 1%.  This is not worth the additional code.

Startup takes 15 ms and loading `http_server` 37 ms in total.  So, lazy
loading can win roughly 2-3 ms in both cases and avoids creating 75-95%
of the clauses.  That is worth having, but for libraries, finding the
files is at least as important:

  - Converting file names is now fast for ASCII (7d9c158b9).  This
    reduced the instructions for `http_server` by 33% and the time by
    about 10%.
  - Loading `http_server` still does 1,604 `access()` calls that fail,
    notably as `library(http/...)` is searched for in the directory of
    each package.  To be done later.

### Large fact tables

One million facts `phone(n1, f1, 1)`, source 28.6 Mb, .qlf 31.9 Mb:

| | Now | Prototype table |
|---|---|---|
| Load | 360-410 ms | 0.02 ms |
| First lookup, 1st argument | 205 ms | 0.02 ms |
| First lookup, 3rd argument | 90 ms | 0.005 ms |
| The same, file not in the OS cache | | 9 ms and 3.5 ms |
| Memory for facts and atoms (process growth) | 224 Mb | 31 Mb, shared file pages |
| Memory for the two indexes | 117 Mb | 16 Mb, shared file pages |
| Building one index in memory | 90-205 ms | 7 ms |

The prototype is a 60 line C program that maps a file with an atom
table, rows of 32-bit symbol numbers and two hash indexes (47.5 Mb in
total).  It shows what the data structure can do.  It does not include
calling from Prolog, unification, or creating atoms for the answers.

## Pieter's design

  - The traditional file stays as it is.  An optional directory at the
    end holds the offset of each symbol and a list of *regions*: the
    offset, symbol count and clause count of each deferred predicate.
  - A flag in `PROC_DEFINED` makes a deferred predicate defined.
    `S_VIRGIN` loads it on the first call.  Inspection loads it first.
  - Facts that are ground are split into pages of 1,024 clauses.  The
    compiler selects one key.  Pages are loaded into private modules and
    a dispatcher calls the goal in each page that may have the key.  If
    this becomes too expensive, the predicate is loaded as a whole.
  - Must be requested, both for compiling and for loading.

The first-call mechanism and the analysis of what must load a predicate
first are sound and I propose to reuse them, as well as the tests.  What
I would change:

| Issue | Consequence | Proposal |
|---|---|---|
| Symbols are defined inside clauses | Needs symbol offsets and jumping between clauses | Separate symbol table |
| Predicates are in the middle of other statements | A directive that is not recognised, or `use_module`, makes predicates eager or drops the directory | Separate statements from bodies |
| Keeps the file open, limited number | Fails if the file is changed in place; falls back to eager | Keep small files in memory |
| First indexed call builds a trie of all keys | 65 of 95 ms for the first call on 400k facts | Index that is searched in the file |
| One key; other calls load everything | First call on another argument costs as much as now | Any argument |
| Pages are clauses in private modules | No memory saved for what is loaded; dispatch through Prolog | Table without clauses |
| Policy in Prolog (720 lines), based on time | Cannot be used for boot; not reproducible | In C, and no policy needed |

## Option 1: file layout

  - **A. Traditional file + directory** (Pieter).  Old versions can read
    it.  This has no value to us, as the version and VM signature
    usually change anyway.
  - **B. Sections** (proposed).
  - **C. Clauses in their memory layout**, with a list of places to
    relocate.  Files grow by about a factor 4.  Resolving atoms,
    functors and procedures remains, and that plus allocation and
    administration is more than half of the instructions of
    `loadPredicate()`.  As only the called predicates are decoded, there
    is little left to win.  Rejected.

Layout B:

    header      magic, version, VM signature, path, section sizes, checksums
    sources     files, times, hashes, includes, dependencies
    symbols     count, size of each symbol, definitions
    statements  what the loader runs, in order
    blocks      size, checksum and number of bodies of each block
    bodies      clauses of the predicates, in blocks
    tables      large fact tables (option 4)

  - **Symbols** are referred to by number and resolved when first used.
    The loader keeps an array from number to atom, functor, etc.  The
    atoms of predicates that are never called are not created.
  - **Statements** are executed in order, as now.  `P` does not hold the
    clauses, but the predicate, its flags, the number of clauses, the
    source file and the block, offset and size of the body.
  - **Bodies** hold the clauses as now, except that the source file is
    only stored if it changes.  The first is in the statement, such that
    attaching does not need the body.
  - **Blocks** hold bodies up to about 16 Kb.  A larger body has its own
    block.  A block is verified, decompressed and freed as a unit.
  - Everything about the sources is at the start, so checking whether a
    file is up to date and loading it can use one read.  Now this opens
    the file twice.

Keeping the statements in order solves **directives**.  A directive sees
exactly the predicates that precede it, as now.  If it calls one, that
one is loaded.  The compiler does not need to understand directives.  If
a predicate is not together in the file (`discontiguous`, or a directive
between its clauses), it simply has more `P` statements, each with its
own body.

*Size* (implemented): all library .qlf files together shrink by 2.7%,
`boot.prc` grows by 3.2% and the 1M facts shrink by 16%.  Storing the
*size* of each symbol (mostly 1 byte) instead of a 32-bit offset was worth
about 8%.  The loader turns these into offsets when it opens the file.
Further savings come from storing the line number as the difference to
the previous clause, the source file only if it changes and no type for
references if only one type is possible.

*Checksums* are kept for each section and block, such that reading only
the sources or module of a file verifies what it reads.  Mapped blocks
can be verified when first used.  This processes 8 bytes at a time.

*Writing*: the sections are collected in memory and written by
`$qlf_close`.  For huge fact files we can write bodies to the file
directly and add the other sections at the end, with their offset in a
trailer.

## Option 2: what to create when attaching

  - **A. A definition for each predicate, without clauses** (proposed).
    `current_predicate/1`, import, export, redefinition checks and
    procedure GC work unchanged.  Costs about 200 bytes and two hash
    table additions for each predicate.
  - **B. Nothing.**  The module refers to the file and we search there if
    a predicate is not found.  Attaching costs the same for any file,
    but every lookup and every enumeration of a module's predicates must
    know about it.  Can be added later if measurements show A is too
    slow.

With A, a definition gets a list of *pending bodies*: file, offset, size,
clause count and the generation at which it was attached.

  - `P_QLF_PENDING` is part of `PROC_DEFINED`, so the predicate is
    defined.
  - On the first call, `S_VIRGIN` loads the pending bodies, holding a
    lock on the definition, and then selects the supervisor as usual.
    We do not really need a separate `S_QLFLAZY`: calling a predicate
    that already has a supervisor is not affected at all.
  - Loading creates the clauses with the generation of attaching.  They
    look as if they have always been there, also for transactions and
    snapshots that are active.  This combines with `def->loaded`
    (40ad276bc).
  - A list allows for multifile predicates: if another file adds
    clauses, the body is appended, preserving the order.  Adding a
    clause using assert loads the pending bodies first.

Dynamic and multifile predicates are 4-13% of the predicates.  They can
be lazy too, but I propose to start loading these immediately.

**Everything that looks at clauses** must load the pending bodies.  This
is the main risk.  `pl-proc.c` and `pl-index.c` have about 160 lines that
access the clause list and other files about 35, though many can only be
reached after a call.  Proposal: access the list only through an inline
function that checks the flag in debug mode, and run the complete test
suite in a mode where *every* predicate is pending.  The number of
clauses, flags, file and line must be available without loading, such
that `predicate_property/2` and the cross referencer do not load all
code.

## Option 3: access to the file

| | Memory | File replaced | File changed in place | Windows | WASM |
|---|---|---|---|---|---|
| Keep open, seek (Pieter) | none | ok | wrong code | replacing may fail | ok |
| Map the file | shared | ok | wrong code or crash (truncated) | replacing fails | no |
| Read into memory | file size | ok | ok | ok | ok |

Proposed: **read normal files into memory and close them**.  The 36 files
of `http_server` are 260 Kb together, less than the clauses we avoid.
The copy can be freed when all its predicates are loaded.  The code only
sees an address and a size.  Only files with large tables are mapped,
from some size, say 1 Mb.  Notes:

  - `qcompile/1` must always write a new file and rename it.
  - Windows does not allow replacing a mapped file.  Possibly rename the
    old file first.  To be verified.
  - Without `mmap()` (WASM) we read the file, and a table still saves
    decoding and most of the memory.
  - Checksum: verify the whole file if we read it.  For mapped files,
    verify all but the tables, or we must read them after all.

## Option 4: large predicates

Only predicates that are huge need partial loading.  In practice these
are facts.  Large rule predicates are loaded as a whole: 400k facts
decode in 120 ms, so even 10,000 rules take some milliseconds.

  - **A. Pages in private modules** (Pieter).  See above.
  - **B. Partial clause list.**  The file holds an index from key to
    clause numbers.  A call loads the clauses for its key and adds these
    to the normal predicate.  Supports any clause, including rules.
    Needs clause lists with holes, which touches the most delicate code
    we have: clause indexing, clause GC and logical update view.  What
    has been used takes 280 bytes per fact, as now.
  - **C. Fact tables** (proposed).  Rows are not clauses at all.

### Fact tables

Applies to predicates with many facts whose arguments are all atomic and
have the same type in each fact, except for NULL (see below).  This is *exo-compilation* as in
BigYAP, see `strategy.md`, section 5.  BigYAP stores static facts with
atoms and integers as rows of tagged words.  We differ in using typed
columns, NULL and, later, supporting updates.

#### Columns and types

Each argument is an array (column) of a type that is fixed for the table:

| Type | Stored as | Bytes |
|---|---|---|
| Integer | 64-bit integer, or smaller if all values fit | 1, 2, 4 or 8 |
| Float | double | 8 |
| Atom | number in the dictionary of the table (file) or atom table (memory) | 4 |
| String | number in the dictionary of the table | 4 |

  - The type is derived from the facts.  There are no declarations.
    Anything else, such as big integers, mixed types or compound terms,
    makes the predicate use clauses.
  - As a column is one array, a cell is found as `base + row*width`, and
    a huge table in a file can be mapped and used as is.
  - Rows that are added at runtime go to another table, see "Updates": the
    mapped part is never written.
  - Later: if an argument always is a compound with the same functor and
    atomic arguments, e.g., `date(Y,M,D)`, store it as three columns.

*NULL*: a column may have a bitmap (one bit per row, as Apache Arrow) that
tells which cells have no value.  The column says what such a cell means:

  - **A variable.**  `phone(jan, _)`: a variable that appears once in the
    fact.
  - **A constant.**  One specific value that does not have the type of
    the column, e.g., `null`, `unknown` or `''` in a column of integers.

Both are derived from the facts and behave exactly as the clause would.
So, a fact table remains transparent.  A column that needs both, or two
different constants, does not fit.  Sources that have a NULL, such as
Arrow or a database, can choose the mapping.  Note that neither is the
NULL of SQL: a variable matches everything and a constant matches itself,
while in SQL NULL is not equal to anything.

For a constant, NULL is just another key for an index.  For a variable,
the NULL rows match *any* key and must be merged with the rows for the
key in the order of the rows.  If there are many, the index is useless
and we do not create it, as for clauses now.

*Columns or rows?*  A Prolog call typically finds one row and needs most
of its arguments, which suggests rows.  The difference is small though:
fetching a random row of 6 arguments from 10 million takes 190 ns from
columns and 160 ns from rows.  If only two arguments are used, columns
win (137 against 161 ns), as they do for a scan without index (1.5
against 6.5 ms).  Columns have no alignment issues if the widths differ
and match Apache Arrow.

#### Calling

  - A supervisor `S_FACTS` translates the instantiated arguments, finds
    the rows and unifies the remaining arguments.  It leaves no choice
    point after the last match, as now.
  - If a value does not have the type of the column, or is an atom that is
    not in the dictionary, only NULL can match.
  - **Indexes** work as now: created when a call needs them, for any
    combination of arguments, but as two arrays of row numbers, which
    takes 7 ms per million rows.  Each table has its own indexes.  Large
    tables have one index in the file, see step 6.
  - Atoms in answers are created when needed and remembered for
    the dictionary.

#### Updates

*Design for step 7.  This replaces the earlier plan to append rows to the
table, see "Rejected" below.*

**A table is a clause.**  The clause list of a predicate may hold a
*segment*: a special clause that represents a table.  For example:

    clause, clause, segment (1M rows), clause, segment (2K rows), clause

The code of this clause is an instruction that enumerates the rows that
match, as `S_FACTS` does now.  This gives us, without new code:

  - The order of the solutions, `asserta/1`, and rules or facts that do not
    fit the table.
  - The logical update view: the segment has the `created` and `erased`
    generations of a clause, which apply to all its rows.
  - Removing the table by clause GC.

**New facts are normal clauses.**  `assertz/1` and `asserta/1` do not
change, nor do asserting in a transaction, events and incremental
tabling.  A *merge* replaces a run of adjacent clauses by a segment.

**A retracted row gets a clause.**  We can already create the clause for a
row, for clause references.  `retract/1` and `erase/1` create this clause
and then work on it as they do now.  The segment has a bitmap of rows that
have such a clause.  For these rows, visibility is decided by the clause.
So, transactions, which administrate changes by clause and use
`clause.tr_erased_no`, work on rows without change.  If no goal can see an
erased row, clause GC marks the row as dead in a second bitmap and frees
the clause.  The table itself is never modified and can thus be mapped.

Retracting all rows using `retractall/1` with unbound arguments can erase
the segment instead, if nobody needs to know about the individual clauses
(no transaction, events or incremental tabling).

##### Merging

*Done*.  Clause GC merges, normally in the `gc` thread:

  1. Find a run of adjacent clauses and segments.  The clauses must fit a
     table, be older than any running goal or transaction and not be erased.
     Do nothing if more than 1/4 of them have a clause reference.
  2. Create the table.  This does not need locks: clauses do not change.
     Rows of old segments that are dead are not copied.
  3. Lock the predicate and replace the run by the new segment in one step.

This is not an update: there is no new generation and
`last_modified_generation` does not change.  Goals that are running continue
in the old clauses and segments, which are freed by clause GC when these goals
are done.

A merge starts if there are at least `fact_table_merge_threshold` (10,000)
clauses in the run that are not in a table, and at least half the number of rows
of the segments in the run.  So, each fact is copied a few times at most.  A
segment is also rewritten if more than half of its rows are dead.

`assertz/1` asks for clause GC if there are enough clauses.  If clauses cannot
be merged, it asks again after their number doubled.

The difficult case is a goal or transaction that retracts one of the old
clauses, e.g., `retract/1` that is retried after the merge or a transaction
that started before it.  Old clauses have the flag `CL_MERGED` and know their
row.  Who wants to erase or reference such a clause first makes it the clause
of the row (`CL_ROW`).  So, there is only one clause for a fact, the clause
reference remains valid, and two transactions that retract the same fact
conflict as they do for normal clauses.  Similarly, a row of an old segment is
redirected to its row in the new segment (`movedRow()`).

Changes that happen while creating the table (step 2) are found in step 3: the
clauses that were erased or referenced become row clauses.  Adding a clause
inside the run or removing clauses cancels the merge.  Operations that need the
real clauses disable merging (`disableMergeFacts()`).

##### Consequences

  - Memory is only saved after merging and the next clause GC.  A program
    that asserts 10M facts temporarily needs the clauses (144 bytes for
    `d(Int,Atom,Int)`) of what is not yet merged.
  - Predicates that change all the time, such as queues and counters, should
    not be merged.  They typically do not reach *N*.  In addition, we count
    the rows that are retracted one by one.  Clauses are only merged if there
    are at least four times as many.
  - A program that keeps the references of many clauses, e.g., from
    `assertz/2`, does not use tables.
  - A table that was created by merging refers to atoms by their handle, as
    clauses do.  Using the text, as we do in files, saved no memory: the
    atoms are needed as soon as the facts are used.
  - Code that walks the clause list must handle a segment: `clause/2`,
    `nth_clause/3`, `retract/1`, counting, indexing, saving, destroying and
    checking.  The fallback is, as for static code, to convert the table to
    clauses.
  - A segment matches any key in a clause index.  Each segment has its own
    indexes.  A call is deterministic if the last row matches and no later
    clause does.
  - Thread-local predicates do not use tables.

##### Rejected: append rows to the table

`assertz/1` could add a row and avoid the clause.  This requires:

  - Generations for each new row.  We cannot use the number of rows at some
    generation, because the order of the clauses and the order of their
    generations may differ if multiple threads assert: these are decided
    under different locks.
  - A new implementation for transactions, events and incremental tabling.
  - New chunks if a value does not fit the type or width of a column.  A
    merge knows all values.

It saves (part of) the 220-285 ns for `assertz/1` and the temporary memory.
If that matters, it can be added later as bulk loading.

##### Steps

  - **7a-1** *Done*.  Segments in the clause list, created when loading
    dynamic facts from a .qlf file.  Calling and adding clauses uses the
    table.  Anything else converts the segment to clauses
    (`expandSegments()`).
  - **7a-2** *Done*.  `clause/2`, `nth_clause/3`, retract and erase on rows,
    including in transactions.  Does not convert the table.
  - **7b** *Done*.  Merging clauses and segments into a new segment, without
    the dead rows.  Without merging segments, 1M facts ended in 8 tables and
    calls were 8 times slower than using clauses.
  - Possibly: use the same representation for static predicates, replacing
    the hidden predicate.  Then multifile predicates can use tables as well.

The segment clause runs in the frame of the predicate (`I_FACTS`,
`I_FACTS_REDO`), using space after the arguments for its state.  So, there
is no hidden predicate as for static code.

Replacing a segment by clauses is not an update.  The clauses get the
generations of the segment and replace it in the list in one step.  Goals
that are running the segment continue in the table and find the next clause
through the old segment, which is freed when they are done.  Merging does the
same.

We do not create a segment when loading in a transaction, reloading a file,
or if the predicate is multifile, tabled (incremental) or has event hooks.

Results for 1M facts `d(Int,Atom,Int)`.  Times include 32 ns for the loop:

| | Table | Clauses |
|---|---|---|
| Load | 4.4 ms | 139 ms |
| Memory, including an index | 18 Mb | 202 Mb |
| Call on first argument | 90 ns | 210 ns |
| Same after adding 100,000 clauses | 158 ns | 210 ns |
| Enumerate | 29 ns | 29 ns |
| `assertz/1` | 256 ns | 275 ns |
| `clause/2` on first argument | 177 ns | 290 ns |
| `clause/3`, creating the reference | 465 ns | 355 ns |
| First `retract/1` (7a-1: 117 ms) | 0.04 ms | 0.01 ms |
| `retract/1` on first argument | 460 ns | 475 ns |
| `retractall/1` on first argument | 530 ns | 430 ns |
| `retract/1` in a transaction | 880 ns | 700 ns |
| Call on first argument, one row retracted | 103 ns | 180 ns |
| Same, 300,000 rows retracted | 122 ns | 190 ns |
| `retractall/1`, all rows | 30 ms | 200 ms |
| Private memory, 300,000 rows retracted | 36 Mb | 176 Mb |

Results for asserting 1M facts `d(Int,Atom,Int)` with and without merging (best
of 3).  With merging, about 20% of the facts are still clauses at the end:

| | Merge | No merge |
|---|---|---|
| `assertz/1`, 1M | 0.61 s | 0.61 s |
| Size of the predicate | 34-39 Mb | 144 Mb |
| Resident memory of the process | 82-85 Mb | 175 Mb |
| Enumerate | 36 ms | 61 ms |
| First call on first argument | 44 ms | 135 ms |
| 1M calls on first argument | 0.23 s | 0.16 s |
| 100,000 times `retract/1` on first argument | 90 ms | 39 ms |
| `retractall/1`, all rows | 27 ms | 176 ms |

Private memory excludes the .qlf file (18 Mb), which is mapped.

A row is retracted by creating the clause for the row, which is then
retracted as any other clause.  So, the clause tells at what generations the
row is visible and may be used by transactions.  These clauses are not in the
clause list, but in a hash table of the fact table (`CL_ROW`).  A bitmap
tells for which rows we must look at the clause.  If no goal can see a
retracted row, clause GC deletes the clause.  After that the row is dead: its
bit is set and it has no clause.

`retractall/1` on all rows erases the segment in one step if there are no
event hooks, the predicate is not incrementally tabled and we are not in a
transaction.

If the segment is converted, the clauses that exist for rows are used in the
clause list.  Thus, references remain valid.  Between using these clauses and
updating the clause list no thread may erase a row, because goals that start
at that moment use the table and do not see that.  See `adoptFactRows()`.

What still converts the table: `'$clause'/4` if it must enumerate the clauses
(variable names), `copy_predicate_clauses/2`, setting a break point, saving a
state, reloading the file and making the predicate static.

Each step is tested using *N* = 0, merging as soon as possible and by
comparing random updates from concurrent threads and transactions with the
same program that does not use tables.

##### Baseline

Dynamic facts as clauses, `d(Int,Atom,Int)`, 1M facts.  Times include 30-45
ns for the loop:

| Operation | Time |
|---|---|
| `assertz/1` | 217-285 ns |
| Call on first argument | 168 ns |
| Enumerate | 28 ns |
| `clause/3` | 148 ns |
| `retract/1` on first argument | 389-407 ns |
| `assertz/1` in a transaction | 330 ns |
| `retract/1` in a transaction | 717 ns |
| Memory | 144 bytes per fact, without indexes |

#### When to use a table

Either (1) start with a table for any predicate whose facts fit, or (2)
use clauses up to *N* facts and a table after that.  These are the same
design: (1) is (2) with N=0.  So, we implement (2) with N as a flag.

  - Arguments for N > 0: the first N facts provide the types, where the
    first fact alone is a guess; small predicates and predicates used as
    a global variable are not affected at all.
  - N=0 is used for testing: it runs the complete test suite on tables.
    It also allows for measuring which N is best, and whether N=0 is good
    enough to drop the alternative.
  - Going from clauses to a table needs no conversion.  The first N
    clauses are simply the list *before* the table.  Thus, running goals
    and clause references are not affected.  Each call must then look in
    both.  Clause GC can move these clauses to the table if no goal or
    reference uses them.
  - Loading a file knows all facts, so it creates a table immediately if
    there are more than N.

Applies to static and dynamic predicates.

#### Arrow and MonetDB

Future targets are to use data in Apache Arrow format or from MonetDB as a
fact table without copying, and to hand our tables to them.  This does
not need to be implemented now, but the layout should not make it
impossible.  The details of both must be verified against their
documentation before we fix the file format.

| | Arrow | MonetDB |
|---|---|---|
| Numbers | array, little endian | array |
| NULL | bitmap, 1 is valid | reserved value of the type, e.g., the smallest integer |
| Text | UTF-8 data + offsets, or a dictionary + numbers | offsets into a heap with strings |
| Chunks | record batches, all with the same types and widths | one array |
| Sharing memory | C data interface: pointers and a release function | embedded library |

Consequences for our design:

  - All access goes through a *column descriptor*: type, width, address,
    the way NULL is represented (none, bitmap or reserved value) and what
    NULL means in Prolog (variable or constant).  Nothing else may depend
    on how the data is stored.
  - The data of a chunk may be owned by somebody else.  It is never
    modified and has a function to release it.
  - Use the layout of Arrow if we have a choice: the bitmap has its
    meaning and bit order, and arrays are aligned at 64 bytes.
  - An atom column is an Arrow dictionary.  This requires the texts for
    the column to be together, as UTF-8 with an array of offsets, instead
    of in the symbol table of the file, which also holds functors, etc.
    So, a table has its own dictionary that can be shared by its columns.
    Creating the atom when it is needed remains the same.
  - Integer widths that differ between chunks are not possible in Arrow.
    Exporting such a table must copy the narrow chunks.  A table in a
    file has one width for each column.
  - Arrow and MonetDB have more types, notably dates, times, decimals and
    booleans.  Column types must be extensible.
  - Indexes remain ours: two arrays of row numbers, next to data that may
    be somebody else's.
  - Files use the byte order of the machine that created them.  A machine
    with the other byte order swaps the bytes while loading and thus cannot
    map the tables.

#### Costs

It is a new type of predicate, next to clauses and foreign code.  The
debugger, profiler, `listing/1`, `predicate_property/2`, tabling
(incremental) and garbage collection of atoms must know about it.

## Semantics

  - Errors in a body, such as an invalid instruction, appear on the first
    call.  The checksum should make this practically impossible.
  - A blob that cannot be loaded, now an error when loading, also appears
    on the first call.  To be decided: load predicates with blobs
    immediately.
  - Reloading a file compares clauses, and thus loads its pending bodies
    first.  Unloading a file drops them.
  - `qsave_program/2` and `qcompile/1` including other files must load
    all pending bodies, or copy them.
  - Atom GC must see the atoms a file has resolved.
  - `statistics/2` on clauses and codes reports what is loaded.
  - *Loading* never runs Prolog code, so it is safe in any thread and
    while holding the lock on the definition.

## Saved states and boot.prc

These use the same loader, so most of this applies as is.

  - States can be huge, so they stay compressed.  One compressed stream
    does not allow for random access.  Inflating all to memory undoes
    much of what we win.  Therefore we compress *inside* the file and
    store the member uncompressed in the zip.  Attaching inflates the
    sections; the first call to a predicate inflates its block.  This
    costs hardly any space: 126 Kb to 129 Kb for boot.prc and 947 Kb to
    1,002 Kb for a state with many libraries.

    Predicates that are likely called together, such as those called when
    starting, should be in the same blocks.  This is not done.  The same
    option can be used for .qlf files, which are not compressed.
  - Tables are also compressed in blocks.  They are inflated by chunk and
    column when needed, and not mapped.  Indexes compress badly, so they
    are left out and created when needed.
  - System predicates are also visited by code that enumerates all
    predicates when starting.  This must not load them.
  - Resources linked into the executable (`PL_set_resource_db_mem()`)
    and WASM are already in memory.

## Proposed plan

Each step is useful by itself and can be measured.

 1. Fast conversion of ASCII file names.  *Done* (7d9c158b9).
 2. New file layout with sections, still loading everything.  Includes
    boot.prc and saved states.  *Done*.  Loading takes the same time as
    before for `halt`, `clpfd` and `http_server`.
 3. Pending bodies for static predicates: libraries, boot.prc and states.
    *Done*.  Compared to loading
    everything using the same binary (user cycles):

    | | All | Pending | |
    |---|---|---|---|
    | halt | 35.9M | 30.3M | -16% |
    | clpfd | 70.4M | 59.0M | -16% |
    | http_server | 126.0M | 111.5M | -12% |

    As implemented:

      - A definition has at most one pending body.  Anything that adds
        clauses loads the pending ones first.
      - Creating the clauses may create modules and procedures, and thus
        needs their locks.  So we first decode the body holding a lock on
        the file and then add all clauses at once holding `L_PREDICATE`.
      - The data of the file keeps references to atoms and source files,
        but not to modules and procedures.  That would stop module GC.
      - After loading the file, its sources and statements are freed.
        The symbols remain until all bodies are loaded.
      - A block is freed when all its bodies are loaded.  Otherwise a file
        with many facts remains in memory due to one predicate that is
        never called.
      - States are compressed.  A block is inflated on first use and then
        remains inflated until it is freed.
      - Loaded immediately: dynamic and multifile predicates, predicates
        that (had) clauses, including reloading a file, predicates with
        clauses owned by more than one file, predicates with blobs for
        which loading may fail and `catch/3`.

    Testing: `scripts/test-qlf-pending` runs the core tests with the test
    programs loaded from source and from .qlf files with pending predicates.  The main risk is code that checks for
    clauses to see whether a predicate (hook) is defined: that silently
    ignores a pending predicate.  Use `isImplemented()`.

    Saved states, comparing blocks to loading everything from the same
    file (user cycles, private memory after starting):

    | | Eager | Pending | Eager | Pending |
    |---|---|---|---|---|
    | 16 libraries | 148M | 84M | 24.4 Mb | 16.6 Mb |
    | same, 300K facts, 3K rules | 351M | 97M | 74.4 Mb | 20.1 Mb |

    Inflating by block rather than all at once is good for 8% of the
    time of the first, 28% of the second and 8% for plain `swipl`.
 4. Dynamic and multifile predicates, if measurements show a gain.
    *Skipped*: after loading `http_server` these have 873 clauses, where
    step 3 avoids loading 5,182 clauses at about 3,300 cycles each.  So
    we win at most 2.5%, and less because some of these are asserted.
    Large dynamic predicates are handled by step 7.
 5. Fact tables for static predicates loaded from .qlf.  Any change to
    the predicate converts it to clauses.  *Done*, see `src/pl-facts.c`.

      - The flag `fact_table_threshold` applies when *creating* the file.
      - The predicate remains pending.  Calling, `clause/2,3`, `rule/2,3`,
        `nth_clause/3` and most predicate properties use the table.  All
        other access to the clauses converts the entire table.  The table
        then lingers until clause GC.
      - The reference for a row is a normal clause reference.  We create
        the clause for this row, which is not in the clause list of the
        predicate.  Converting the table uses the existing clauses, such
        that references remain valid and equal.  If the reference is
        garbage collected, so is the clause.  If the predicate is unloaded,
        the reference refers to an erased clause.
      - Calling uses the supervisor `S_FACTS`.  There are three levels:

          1. `quickFacts()`: up to four instantiated and four output
             arguments on columns that only hold atoms and integers.
          2. `startFacts()`: any columns, except for output to strings,
             if the output arguments are distinct plain variables.
          3. A non-deterministic foreign predicate for the remainder, e.g.,
             attributed variables, and if we are debugging or profiling.
      - If there are more rows, the first two place their state (plan, next
        row and keys) after the arguments, followed by a `CHP_JUMP` choice
        point that continues at `S_FACTS_REDO`.  This reuses the choice
        point for the next row.  It can switch to the foreign predicate,
        which only needs the next row.
      - The first call for an instantiation pattern creates a *plan* that
        holds the index to use and the input and output columns.
      - Atoms are translated to the dictionary by their text only once.
        Next, they are found using a hash table on the atom handle.
      - Indexes are created on demand, on a column or a combination.
      - Not in a table: arity 0 or above 64, arguments that are compound,
        big integers (including 64 bit integers that do not fit in a
        tagged integer), rationals or variables shared between arguments,
        columns with mixed types.  Dynamic, multifile, thread local and
        `det` predicates and predicates with meta arguments always use
        clauses.
      - A table in a file has the byte order of the machine that created it.
        If this is not ours, we convert it in memory (`swapFactImage()`).

    Memory after the first call and time for the first call.  1,000
    predicates with three arguments (integer, atom, integer):

    | Rows | Clauses | Table | Clauses | Table |
    |---|---|---|---|---|
    | 1 | 0.7 Kb | 2.4 Kb | 0.7 us | 1.0 us |
    | 4 | 1.5 Kb | 2.5 Kb | 3.0 us | 1.0 us |
    | 8 | 2.5 Kb | 2.6 Kb | 10.7 us | 1.0 us |
    | 16 | 4.2 Kb | 2.9 Kb | 17.3 us | 1.1 us |
    | 64 | 18.2 Kb | 4.4 Kb | 17.7 us | 1.4 us |

    Calls take a little longer (ns, without the loop that makes the call):

    | Rows | 1st arg | Table | 2nd arg | Table | Enumerate, per row | Table |
    |---|---|---|---|---|---|---|
    | 16 | 3 | 11 | 53 | 62 | 9 | 13 |
    | 64 | 10 | 16 | 62 | 67 | 9 | 13 |
    | 1,000 | 15 | 16 | 61 | 65 | 10 | 14 |
    | 100,000 | 18 | 40 | 112 | 130 | 10 | 13 |

    The time for the 2nd argument includes creating the atom to look for.
    With 100,000 rows, the table needs more cache lines: the hash table, the
    next row, the key and the output are in different arrays.

    Memory breaks even at 8 rows, so the default is 8.  The image is
    aligned to 64 bytes per column.  This makes the file larger than
    using clauses below about 64 rows.  Loading a file with 1M facts
    takes 6 ms and the process uses 26 Mb after using the facts.
    Using `clause/2,3` on 1M facts, memory after this 34 Mb (table) and
    233 Mb (clauses):

    | | Clauses | Table |
    |---|---|---|
    | 100,000 `clause/2`, 1st argument | 27 ms | 18 ms |
    | 100,000 `clause/3`, 1st argument | 35 ms | 48 ms |
    | Enumerate `clause/2` | 92 ms | 68 ms |
    | Enumerate `clause/3` | 179 ms | 365 ms |

    Loading `halt`, `clpfd` and `http_server` takes the same time using
    no tables, the default or threshold 0.

    Testing: the full test suite passes using a system that is built with
    `-DFACT_TABLE_THRESHOLD=0`.  `scripts/test-qlf-pending swipl jobs 0`
    does this for the test programs themselves.
 6. Mapped files and indexes in the file.

      - Mapped files: *done*.  Files from the size in the flag
        `qlf_map_threshold` (1 Mb) are mapped.  The wic state and each fact
        table hold a reference to the map.  Large blocks are aligned at 64
        bytes.  Not for Windows (cannot replace a mapped file), WASM and
        states (compressed).
      - Verification: *done*.  The flag `qlf_verify` is one of `auto` (when
        loading, for blocks of a mapped file on first use), `load` or
        `never`.  `qlf_verify/1` verifies a file.
      - A dropped or converted table is freed by clause GC.
      - Indexes: *done*.  Tables from 100,000 rows (`FACTS_STORE_INDEX`)
        store one index, on the first argument for which an index is
        useful.  Smaller tables create it faster than we can notice and
        states do not store it as it compresses badly.  Other indexes are
        created on demand.
      - Links in an index are 32 bits of which the top bit tells that a
        row is the only one with this hash (`heads`) or that the next row
        has the same key (`next`).  Rows with the same key follow each
        other.  This avoids access to memory to find that there are no
        more answers.  A table has at most 2^31 rows.
      - Creating an index first distributes the rows over parts that fit
        in the cache.

    Loading a file with 10M facts, 148 Mb without and 262 Mb with index:

    | | Read | Mapped | Mapped, `never` |
    |---|---|---|---|
    | Load | 103 ms | 0.19 ms | 0.17 ms |
    | First call, on 1st argument | 4 ms | 63 ms | 4 ms |
    | Same, if the index is not in the file | 225 ms | 225 ms | 220 ms |
    | Private memory after this call | 281 Mb | 32 Mb | 32 Mb |
    | Same, if the index is not in the file | 282 Mb | 134 Mb | |

    Using a column that has no index in the file takes 220-290 ms for the
    first call.  Finding a random row in a table with 100,000 rows takes
    about the same time as for clauses (was twice as slow).

    Testing: the full test suite passes if the system is built with
    `-DQLF_MAP_THRESHOLD=0`.
 7. Fact tables for dynamic predicates: segments, updates, transactions.
    *Done*, see "Updates".
 8. Store the head selection code in the body instead of computing it on the
    first call.  *Skipped*.  Building these trees takes 5.5% of the time for
    loading `http_server` and 3.5% for `halt` and `clpfd`, which is the
    maximum we can win.  It requires code to save and restore the trees and
    larger files, while the best tree depends on which arguments are bound in
    the calls and thus on how a library is used.  Instead, we made building
    the trees cheaper, which saves 1.5% for `http_server`.
 9. Possibly: store the assessment of the arguments of large static
    predicates, which decides on the clause indexes.  This is small (about 6
    bytes per argument).  Measured for 200,000 clauses with 4 arguments that
    cannot use a table:

    | First call | Time |
    |---|---|
    | Any, loads the clauses | 53 ms |
    | On the first argument, assess and create the index | 7.7 ms |
    | On an argument that is not worth an index, only assess | 4.4 ms |

    So, this saves about 4 ms for each argument that is used, after the 53 ms
    for loading the clauses.  Assessing all predicates takes about 0.7% of
    the time for loading `http_server` and `clpfd`.  *Dropped*.

## Comparison using large datasets

Compared to the version without these changes, both using a PGO build
(2027-01-02).

OpenRuleBench, 134 cases that take less than 5 seconds.  Numbers are new/old,
so lower is better:

| Group | CPU time |
|---|---|
| recursion | 0.97 |
| large joins | 0.99 |
| compound | 1.01 |
| stratified, nonstratified | 1.05 |
| lubm, wordnet | 1.10 |
| indexing | 1.60 |
| All | 1.06 |
| All, except for indexing | 1.01 |

The geometric mean of the peak memory is 0.78.  The time for `indexing` is
caused by retracting 1M facts one by one from a merged table.  With merging
disabled, the cases we checked take the same time as the old version.

Alpino:

| | Old | New |
|---|---|---|
| Start saved state | 0.22 s, 280 MB | 0.07 s, 158 MB |
| Start from .qlf files | 0.26 s, 271 MB | 0.13 s, 156 MB |
| Idem, and parse one sentence | 0.37 s, 505 MB | 0.27 s, 427 MB |
| Parse 200 sentences | 12.0 s, 657 MB | 12.0 s, 622 MB |

Using a dynamic predicate with 50,000 facts as a queue for 1M steps takes 2.0
seconds and 1.7 seconds without merging.

## Decisions

Jan, 2027-01-01:

 1. The layout need not be compatible with older versions.
 2. Large facts use a new type of predicate (4C).
 3. This is automatic, for static and dynamic predicates.
 4. Saved states, including boot.prc, stay compressed.
 5. The type of a column is fixed.  Columns support NULL, which maps to a
    variable or constant.
 6. The number of clauses before using a table is a flag.  0 is valid.
    The default is probably a low number.
 7. Skip step 4.
 8. Step 7: a table for a dynamic predicate is a segment in the clause list
    and clauses are merged into segments.
 9. Step 7: the minimal number of clauses to merge is a flag.
10. Step 7: a clause reference may prevent merging the clause.
11. Skip step 8 (2027-01-02).
12. Drop step 9 (2027-01-02).
13. Merging is enabled by default, but not for predicates from which many
    facts were retracted (2027-01-02).
14. Lazy loading is always enabled (2027-01-02).
15. Tables in files use the byte order of the machine that creates the file.
    Other machines convert them while loading (2027-01-02).

Open:

 1. The default for this flag.  Measurements suggest 8, see step 5.
