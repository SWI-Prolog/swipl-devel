# Optional QLF directory

The ordinary QLF is authoritative. Its header, QLF version, VM signature,
statements, clauses, dependency records and source marks are unchanged.
This extension neither stores a second set of clauses nor changes how
the VM executes them. An eager reader stops at the end of the part.
Source inspection finds the original source marks relative to EOF.

`qcompile(File, [directory(true)])` requests a directory for an eligible
single-source module. The compiler omits it if no predicate benefits.
The default, `directory(false)`, skips collecting predicate and symbol
positions and writes an ordinary QLF, just like `qcompile/1`.
Rebuilds must opt in again. Plain non-module files and multi-source files
use the ordinary loader.

The four-byte marker `QLD1` means **Quick Load Directory, version 1**.
The version applies only to the directory. It is independent of
`PL_QLF_VERSION` and `PL_REC_VERSION`. A missing or unknown marker selects
ordinary eager loading.

## Wire layout

Offsets are absolute, zero-based **byte** positions, never character or
word counts. `u32` and `u64` are unsigned integers of respectively four
and eight bytes, most significant byte first. There is no alignment
padding. `T[n]` denotes exactly `n` repetitions.

```
file      = ordinary-QLF-through-end-of-part caller-imports* dependencies [directory] marks
marks     = source-offset:u32[n] n:u32
directory = abi:u32 count:u32 delta[count] record hash:u64 start:u64 "QLD1"
```

1. Read `n` from the final four bytes. `m = file_size - 4 - 4*n` is the
   start of the source marks. The four bytes immediately before `m` are
   the candidate ASCII marker `QLD1` (`51 4c 44 31` in hex).
2. The footer starts at `m-20`. `start` points to the first byte of
   `abi`. The external `record` occupies every byte between the last
   delta and the footer. It is not NUL terminated.
3. External references (XRs) have implicit, one-based IDs in definition
   order, including nested definitions. `position[i]` points to the
   defining tag of XR `i`, never to an `XR_REF`. Positions must increase
   strictly, be positive and precede `start`. They let a later record
   refer to a symbol introduced by a skipped predicate.
4. The XR count and positions stop at the **root part's** closing `X`.
   `qcompile/2` can still emit `I` records for imports into its caller.
   These do not belong to the loaded module. If the directory counts
   their XRs, the reader checks the trailing `I` records for the expected
   XR kinds and positions without performing the imports. Other unmatched
   XRs are errors.

Each `delta[i] = position[i] - position[i-1]`, with `position[0] = 0`.
Encode the positive difference in minimal groups of seven bits, least
significant group first. Set bit 7 **only on the final byte**. There is
no zigzag transformation: 1, 127 and 128 encode as `81`, `ff` and `00 81`
in hex. One to nine bytes suffice. Neither a decoded delta nor an
accumulated position may exceed `INT64_MAX`. The reader bounds the count,
record and every addition against the bytes remaining in the file.

`hash` is 64-bit FNV-1a over the **encoded** bytes from `start` through
the last byte of `record`, inclusive. Start at `0xcbf29ce484222325`; for
each octet `b`, set `h = ((h xor b) * 0x100000001b3) mod 2^64`. This
detects accidental damage to the directory, including packed indexes.
It does not cover the VM stream or source marks, authenticate a file or
make loading untrusted Prolog code safe.

## Directory entries and clause ranges

`record` is `PL_record_external()` of the ground, acyclic term
`directory(Module, Regions)`. Regions are nonempty, ordered by file
position and non-overlapping. Each entry is:

```
region(Name/Arity, Kind, span(At, XR, Rows), End, Next, Plan)
Kind = static | dynamic
Plan = predicate | pages(Columns, PageCount, Data)
```

`At` points at the first `C` of the predicate. `End` is the byte **after**
its terminating `X`. `XR` and `Next` are the numbers of XR definitions
before `At` and `End` respectively. `Rows` is the exact positive number
of clauses. Predicate identity, both XR boundaries and the enclosing
byte range must match the VM stream. Whole-predicate reads must end
exactly at the terminator. Independent pages contain consecutive ground
facts in original order, with at most 1,024 clauses each.

`Columns` contains one-based argument numbers. `Data` is the octet string
from `fast_term_serialized(Pages, Data)` for a list of `PageCount` terms
`page(PageAt, PageXR, Count, Keys)`. Each key is a list of atomic values
in column order. The first page starts at `(At, XR)`; page counts sum to
`Rows`. Keys select pages, not individual clauses. The loader leaves
the postings packed until a keyed lookup needs them.

## Compiler and reader responsibilities

`'$qlf_page_candidates'/3` reports
`mark(Name,Arity,Count,At,XR,End,Next,NativeBytes,ReferenceBytes)`.
Nonfinal marks stop at the next `C`. The last two fields measure the
space for the native clauses and the encoded XR deltas, respectively.
The Prolog planner groups consecutive marks. It considers a predicate
only if the encoded clauses plus their native size cost more than one
stream buffer plus the reference bytes. The planner passes the resulting
`directory/2` to `'$qlf_write_directory'/1`. The marks are not stored
as a second directory.

`'$qlf_directory'/2` checks the binary envelope, decodes the offsets and
external record, and rewinds the same stream. Closing the stream releases
the directory and cached symbols, even on a failed load.

`load_files(File, [loading(lazy)])` requests lazy loading independently
of compilation. Loading remains eager by default, even with a directory.
For lazy loading, Prolog validates the term, selects the policies and
passes the original regions to `'$qlf_mount'/4`. The QLF decoder checks the
byte and XR boundaries before skipping clauses. It returns the predicates
that required eager loading. `'$qlf_load_page'/4` resumes at a checked
`span(At,XR,Count)`. `'$qlf_commit_ranges'/3` accounts only for clauses
installed in the owner module, never for cached pages or failed reads.

Reconsult first finishes the old definitions one predicate at a time,
releasing each page lock as soon as its native clauses are ready.
The reader checks the replacement's part, predicate boundaries and import
tail on the same stream before starting the consult. This pass
does not execute directives or decode the bodies of deferred ranges.
It does not validate every cold clause: an error in an unused body can
still surface on first use. The loader stages the policies under their
page and stream locks before skipping any clauses. Definitions with
wrappers or live clauses not owned by the reconsult use ordinary clause
loading in the same pass. New callers wait for the policies to be ready;
existing readers keep their pinned pages. After-load initialization runs
once, with the stream locks released and the module available for calls.

## Compatibility and limits

The four directory ABI bytes, in file order, are `PL_REC_VERSION`, the
size of a Prolog word in bytes, `sizeof(wchar_t)` and flags. The flags
are bit 0 for big-endian, bit 1 for GMP, bit 2 for LibBF, otherwise zero.
Both external records and `fast_term_serialized/2` depend on SWI-Prolog's
record representation, including word size, wide characters and number
representation. They are not a portable interchange format. Recompile
on the destination to get a native directory.

An incompatible directory ABI produces a warning before eager loading.
If a recognised directory is malformed, a clause range is invalid or a
clause is truncated, the loader reports an error, not an empty predicate.
`load_files/2` propagates `error(qlf_format_error(File, Message), _)`
unless a more specific exception is pending. A failed initial file load
discards the partially installed user source so that `if(not_loaded)`
can retry a repaired file. This does not undo arbitrary directive side
effects. An invalidated open generation raises
`existence_error(qlf_generation, Stream)`.

* Directory offsets are limited by signed 64-bit stream operations.
  XR IDs, clause counts and the original VM fields are not widened.
  The reader needs memory for the XR table and directory. The current
  external-record encoder uses an `int` code length; the writer omits the
  directory if the record itself exceeds `INT_MAX` bytes. A large VM
  stream does not imply a large directory.
* EOF source marks still store **four-byte offsets** and a nonnegative
  signed 32-bit count. This reader treats offsets as unsigned and seeks
  using 64-bit positions. Old readers using signed offsets may fail source
  inspection above `INT32_MAX`. A mark for a late include or dependency
  above `UINT32_MAX` cannot be represented; compilation raises
  `representation_error(qlf_source_mark)` instead of wrapping. A file may
  be larger than 4 GiB if every marked source record starts within range.
* Lazy mounting needs a loader-owned, seekable binary stream with an
  unused close hook. The boot loader disables character-position tracking
  before the probe. Supplied streams and loads inside a transaction or
  snapshot use the ordinary reader. Large files require a backend and
  filesystem with working large-file size, tell and seek operations
  (`Ssize`, `Stell64`, `Sseek64`); a backend limited to a 32-bit `long`
  cannot seek past its own limit.
* Admission reserves a slot before a file can retain its stream. The cap
  is the smaller of `qlf_max_open_files` (default 128) and half the soft
  `RLIMIT_NOFILE` (64 slots if the OS limit is unavailable). A high newly
  allocated descriptor may further restrict admission. At capacity new
  files load eagerly, leaving the existing generations alone.
* Each read uses the original open stream, not a reopened pathname.
  Size and, where available, descriptor modification time are checked.
  Publish immutable files by atomic replacement. POSIX rename/unlink
  generally preserves existing open generations; other systems may deny
  replacement of an open file. Close or materialize the old mount first
  on such systems. Never edit or truncate a mounted file in place: time
  resolution and races prevent reliable detection of every such write.
