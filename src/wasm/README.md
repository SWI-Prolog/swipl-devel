# WASM Specific code

This directory contains the WASM specific code.   For building the WASM
version, see https://www.swi-prolog.org/build/WebAssembly.md.

## Benchmarking

Using node.js, we  can benchmark from the build directory  in the same
way as we can benchmark any version.

   node src/swipl.js -O ../bench/run.pl -s 10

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
Node 20).  With optimized code, bench/ `run(1)` takes (Emscripten
4.0.15) relative to the switch:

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

Fused instructions (`VMI_FUSE_LEVEL`, see `FUSE()` in pl-vmi.c) do not
help.  Relative to all fused instructions (`max`), Emscripten 7.0.4,
Node 24, `-Os`:

| VMI_FUSE_LEVEL | Optimized | Tiered | .wasm |  brotli |
|----------------|----------:|-------:|------:|--------:|
| max            |      100% |   100% | 2.19M |    655K |
| 4              |      100% |    99% | 2.19M |    655K |
| 3              |      101% |    99% | 2.18M |    654K |
| 2              |      104% |   104% | 2.15M |    651K |
| 1              |      108% |   107% | 2.13M |    648K |
| 0 (default)    |       98% |    97% | 2.12M |    647K |

The effect is not monotonic, probably because V8's register allocation
and code layout for the VM function change with the number of cases.
Re-measure after changing the VM.

### Compiler and Emscripten options

Measured with Emscripten 7.0.4 and Node 24, bench/ `run(1)`, best of 3
per program, geometric mean relative to `-O3 -DNDEBUG` with `-O2` for
pl-wam.c (the defaults until December 2026).  "Tiered" is a run with
the baseline compiler enabled, both with `O_VM_REENTER`.  Sizes are of
src/swipl.wasm.

| Options                          | Optimized | Tiered | .wasm |  brotli |
|----------------------------------|----------:|-------:|------:|--------:|
| `-O3 -DNDEBUG`, pl-wam.c `-O2`   |      100% |   100% | 2.56M |    715K |
| `-O3 -DNDEBUG`, pl-wam.c `-Os`   |       94% |    93% | 2.55M |    714K |
| `-O2 -DNDEBUG`, pl-wam.c `-Os`   |       96% |    97% | 2.52M |    701K |
| `-Os -DNDEBUG` (default, fused)  |       95% |    95% | 2.19M |    655K |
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
