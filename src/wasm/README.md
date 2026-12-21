# WASM Specific code

This directory contains the WASM specific code.   For building the WASM
version, see https://www.swi-prolog.org/build/WebAssembly.md.

## Benchmarking

Using node.js, we  can benchmark from the build directory  in the same
way as we can benchmark any version.

    node src/swipl.js -O ../bench/run.pl -s 10

Omit `-s 10` to run the full iteration counts (`run(1)`).  Use `--csv`
and add the `time` and `gc` columns for each program.  To check the
answers instead of timing them, use `--verify`.

To benchmark  inside the browser,  we can  compile the benchmark  to a
self contained .qlf file using these commands in the `bench` directory:

    swipl port/tools/modularize.pl --dir=port/programs/swi \
          --include-all=include_all.pl programs/*.pl
    swipl -Dstatic --no-threads -O qlf compile --include run.pl

Next, we can symlink run.qlf from  this directory.  After that, we can
run from the WASM build directory

    swipl ../src/wasm/server.pl

And open the indicated URL.  Run the WASM shell and run

    ?- ['http://localhost:8080/wasm/bench.qlf'].
	?- set_prolog_flag(heartbeat, 1000000).
	?- run(0.1).

### Tiered compilation

WASM engines first compile functions with a baseline compiler and
replace them with optimized code in the background.  V8 (Node.js,
Chrome) has no on-stack replacement for WASM: a function uses its
optimized code from its next call.  The default VM is a single large
function that would run a long query as baseline code until it
completes, which is about 2.5 times as slow.  Therefore the VM calls
`'$vm_reenter'/0` every 1M inferences (`O_VM_REENTER`, see
src/pl-incl.h), which yields to PL_next_solution(), which calls the VM
again.  The engine then uses the optimized code if it is ready.  With
Emscripten 7.0.4 and Node 24, bench/ `run(1)` takes 18.3 sec with and
46.7 sec without re-entering the VM, against 18.2 sec if all code is
optimized beforehand.  The re-entry costs nothing measurable.

To compare VM variants without the effect of tiering, disable the
baseline compiler:

  - Node.js and Chrome: `node --no-liftoff`,
    `chromium --js-flags=--no-liftoff`
  - Firefox: set `javascript.options.wasm_baselinejit` to `false` in
    `about:config`

### VM variants

By default the WASM version compiles the VM as a single function using
a `switch`.  `-DWASM_TAIL_CALL=ON` compiles each VM instruction into a
function that calls the next using a guaranteed tail call
(`-mtail-call`, requiring Chrome 112, Firefox 121, Safari 18.2 or
Node 20).  Before the switch changes below, bench/ `run(1)` took the
following times relative to the switch (Emscripten 4.0.15 unless noted):

| Engine                       | Tail calls |
|------------------------------|-----------:|
| Node 22 (`--no-liftoff`)     |       140% |
| Chromium 155 (`--no-liftoff`)|       162% |
| Firefox 158 (Ion only)       |       120% |
| Node 24 (`--no-liftoff`), Emscripten 7.0.4 | 132% |

`-DVMI_FUNCTIONS=ON` without tail calls returns to a dispatch loop for
each instruction and is 14 times slower than the switch (Emscripten
7.0.4).  Label addresses (`goto *p`) are compiled into a switch by
Clang and make no difference.

### Switch dispatch and fused instructions

The switch VM uses `VMI_FUSE_LEVEL=max` by default.  Set
`-DVMI_FUSE_LEVEL=0` for a smaller VM, or `-DVMI_FUSE_LEVEL=max` to
update a build directory that cached the old default of `0`.

Previously, `mkvmi` generated switch cases for fused instructions but
only the address-based VM rewrote clauses to use them.  The switch now
dispatches on the fused opcode while `decode()` returns the first
instruction of the chain for the debugger, GC and saved code.  The
remaining instructions keep their positions and the VM signature does
not change.  See `FUSE()` in pl-vmi.c and `fuseClauseCodes()` in pl-comp.c.

Fetching the next opcode before jumping to the switch avoids a nested
loop for resuming a breakpoint.  Inlining the common call path avoids
another dispatch through the entry point shared with the first call
of a query.  See `O_WASM_SWITCH` in pl-wam.c and pl-vmi.c.

Compared with 485284f31 on an Apple M1 Max, the median total time for
all 46 programs including GC fell from 29.855 to 22.277 seconds (-25.4%).
The geometric mean speedup using the best time per program was 1.33x.
These measurements used three interleaved runs per build of
`node src/swipl.js -O ../bench/run.pl --csv` with Node 24.22.3 (default
tiering) and Emscripten 7.0.4 (`-Os -DNDEBUG`).  The Node `swipl.wasm`
grew from 1,712,588 to 1,824,543 bytes (+6.5%, without PCRE or utf8proc).

### Compiler and Emscripten options

Measured before the switch dispatch changes above, with Emscripten
7.0.4 and Node 24, bench/ `run(1)`, best of 3 per program, geometric
mean relative to `-O3 -DNDEBUG` with `-O2` for
pl-wam.c (the defaults until December 2026).  "Tiered" is a run with
the baseline compiler enabled, both with `O_VM_REENTER`.  Sizes are of
src/swipl.wasm.

| Options                          | Optimized | Tiered | .wasm |  brotli |
|----------------------------------|----------:|-------:|------:|--------:|
| `-O3 -DNDEBUG`, pl-wam.c `-O2`   |      100% |   100% | 2.56M |    715K |
| `-O3 -DNDEBUG`, pl-wam.c `-Os`   |       94% |    93% | 2.55M |    714K |
| `-O2 -DNDEBUG`, pl-wam.c `-Os`   |       96% |    97% | 2.52M |    701K |
| `-Os -DNDEBUG` (default)         |       95% |    95% | 2.19M |    655K |
| `-Oz -DNDEBUG`, pl-wam.c `-Os`   |      101% |   101% | 2.05M |    624K |
| `-Oz -DNDEBUG`                   |      124% |   116% | 2.03M |    622K |
| `-O3`, pl-wam.c `-O2` (assert()) |       96% |    96% | 2.59M |    732K |
| `-Os`, (assert())                |       98% |   100% | 2.23M |    672K |
| pl-wam.c `-O1`                   |      118% |   119% | 2.63M |    740K |

Without effect (within 1%): `-flto` (but 23% larger), `-msimd128`,
`-sMALLOC=mimalloc` (3% larger) or `emmalloc`, `-DWASM_EXCEPTIONS=ON`
with legacy or exnref (`-sWASM_LEGACY_EXCEPTIONS=0`) exceptions.  The
optimization level of pl-wam.c can be set separately using
`-DWASM_VM_OPT_FLAGS=-O2`.

### WASM64

`-sMEMORY64=1` (requires Chrome 133, Firefox 134 or Node 24; not
supported by Safari) compiles and links, but the resulting system
fails to compile its boot file.  The JavaScript interface
(src/wasm/prolog.js) assumes 32-bit pointers.
