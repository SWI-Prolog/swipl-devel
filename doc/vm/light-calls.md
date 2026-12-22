# Light calls: simple foreign predicates without a frame

Status: **implemented** (I_CALLLIGHT).  Measured 2026-12-08 on master
(5ee141d4c + this work), `build/` (VMI_FUNCTIONS, -O3).  Scripts and
raw data are in `tmp/light/` (not under version control).

## 1. Idea

A deterministic foreign call normally costs about 129 instructions
of overhead: I_CALL creates a frame, I_FCALLDETVA opens a foreign
frame and saves the registers, and I_FEXITDET/I_EXIT leave both.
For builtins such as compare/3, functor/3 or succ/2 this is more than
the work itself.  I_CALLLIGHT calls such predicates without a local
frame, saving 49 instructions per call.

## 2. Design

  - **Marking.**  A kernel builtin is tagged `PL_FA_LIGHT` in its
    PRED_DEF (internal, `pl-builtin.h`).  `builtin_pred_flags()` turns
    this into `P_LIGHT` only for VARARGS predicates that are not
    nondeterministic, transparent or meta.  The contract: det or
    semidet, no callback into Prolog (PL_call*(), PL_handle_signals(),
    hooks, print_message), no blocking, no use of the environment frame
    or context module.  Debug builds assert that neither
    PL_open_query() nor handleSignals() runs during a light call.
  - **Compiling.**  A body call in the clause's own module is compiled
    to `I_CALLLIGHT proc` if the target is P_LIGHT, or if it is still
    undefined and `system` has a P_LIGHT definition (non-ISO system
    predicates are imported on their first call).  A last call becomes
    I_CALLLIGHT + I_EXIT: LCO buys nothing as no frame is created.
    The Prolog flag `vmi_builtin` (false in debug mode) disables this.
  - **Runtime gate.**  I_CALLLIGHT continues as I_CALL if
    `LD->alerted` is set (debugger, profiler, signals, wakeup, limits,
    ...) or if `codes[0]` is not S_LIGHT.  Light VARARGS predicates get
    an S_LIGHT supervisor (same body as I_FCALLDETVA).  Wrapping,
    redefinition and a local definition replace that supervisor, so the
    opcode check replaces the old P_LIGHT and I_FCALLDETVA tests.
  - **GC and shift safety.**  This reuses the mechanism of the break
    hook: `LD->query->next_environment` points at the pushed
    arguments, the registers are saved with ARGP past the arguments,
    and an FLI frame is pushed above them.  GC marks the arguments as
    new arguments and the shifter relocates `next_environment`.  So
    light predicates may allocate, create term references and grow the
    stacks.
  - **Errors.**  `LD->light_call` holds the running definition, which
    PL_error() uses as context.  If the call raises an exception, the
    handler `light_call_frame` creates the frame after the fact (the
    arguments are still in place) and handles the result as
    I_FEXITDET does, so backtraces and the exception port are
    unchanged.  If the predicate leaves through `longjmp()` (O_THROW:
    PL_throw(), a stack overflow or a GMP allocation failure), the
    handler in PL_next_solution() resets `LD->light_call` and
    `next_environment`.
  - **Context.**  The predicate gets the normal det foreign context
    (`control`, `context` and `predicate` are set).

## 3. Selecting predicates

The candidates were checked with a call-graph analysis
(`tools/light-check.py`, using GCC's `-fcallgraph-info` on a
`build.cg` build; see the script's header).  Run it after changing a
light predicate or the functions it calls.  For every det foreign kernel predicate it searches
the paths from its C function to a forbidden function: anything that
calls Prolog, handles signals, prints messages, does stream or system
I/O, waits, exits, makes an indirect call, or reads the environment
frame or context module (also in the PRED_IMPL body).  Reviewed
exceptions are in `tools/light-safe.txt`, e.g., PL_error() (uses
`LD->light_call`), GC (knows the light-call state), crash diagnostics,
blob compare/acquire hooks and the CVT_WRITE branch of PL_get_text()
(the analysis rejects predicates that use CVT_WRITE).  296 predicates
pass.

Tagged (103) are the user-level ones that are called often:

  - Terms: compare/3, ==/2, \==/2, @</2, @=</2, @>/2, @>=/2, ?=/2,
    =@=/2, \=@=/2, partial_compare/3, functor/3, functor/4, =../2,
    compound_name_arity/3, compound_name_arguments/3, same_term/2,
    setarg/3, nb_setarg/3, nb_linkarg/3, ground/1, nonground/2,
    acyclic_term/1, cyclic_term/1, unifiable/3,
    unify_with_occurs_check/2, copy_term/2, copy_term/4,
    copy_term_nat/2, copy_term_nat/4, duplicate_term/2,
    size_abstract_term/3, term_hash/2, term_hash/4, variant_hash/2,
    variant_sha1/2.
  - Text: atom_length/2, string_length/2, char_code/2, atom_codes/2,
    atom_chars/2, number_codes/2, number_chars/2, number_string/2,
    atom_number/2, name/2, atom_string/2, string_codes/2,
    string_chars/2, text_to_string/2, string_bytes/3,
    get_string_code/3, split_string/4, atomic_list_concat/2,3,
    upcase_atom/2, downcase_atom/2, string_lower/2, string_upper/2,
    collation_key/2, sub_atom_icasechk/3.
  - Arithmetic: succ/2, plus/3, divmod/4,
    nth_integer_root_and_remainder/4, rational/3, bounded_number/3,
    float_class/2, float_parts/4.
  - Lists: is_list/1, sort/2, sort/4, msort/2, keysort/2.
  - Attributes, global variables, flags: get_attr/3, put_attr/3,
    del_attr/2, get_attrs/2, put_attrs/2, del_attrs/1, b_setval/2,
    nb_setval/2, nb_linkval/2, nb_delete/1, get_flag/2, set_flag/2.
  - Dicts: is_dict/2, dict_create/3, dict_same_keys/2, get_dict/5,
    put_dict/3, put_dict/4, del_dict/4, select_dict/3, :</2, >:</2,
    b_set_dict/3, nb_set_dict/3, nb_link_dict/3.
  - Other: get_time/1, file_base_name/2, file_directory_name/2,
    file_name_extension/3.

Rejected, among others:

  - is/2 and the arithmetic comparisons (without `-O`),
    term_variables/2,3, numbervars/4, term_singletons/2: handle
    signals while walking large terms.
  - \=/2, subsumes_term/2: run attribute wakeup.
  - nb_getval/2, b_getval/2: call `exception/3` for an undefined
    variable.  File-system predicates: call the IRI hook.
  - instance/2: uses the generation of the environment frame (the
    caller's in a light call); deterministic/1: inspects the parent
    frame.
  - Type tests and =/2: already compiled to VMIs.

## 4. Measurements

Instructions per iteration of a tail-recursive loop, outputs are
fresh variables (`tmp/light/mb`):

| loop                         | normal | light |
|------------------------------|-------:|------:|
| `compare(O, N, 42)`          |    346 |   297 |
| `compare(O, f(a,b), f(a,c))` |    779 |   730 |
| `functor(+T, Nm, Ar)`        |    362 |   313 |
| `functor(F, foo, 3)`         |    480 |   431 |
| `succ(N, S)`                 |    272 |   223 |
| `atom_length(hello, L)`      |    344 |   295 |
| `N @> -1`                    |    217 |   168 |
| `f(N) == f(N)`               |    574 |   525 |
| `T =.. L`                    |    948 |   899 |
| `sort([c,a,b], L)`           |   1622 |  1573 |

Bench suite (103 predicates): -0.32% instructions (geometric mean),
39 of 46 programs improve, best -2.2% (datastruct), worst +0.01%.

I_CALLLIGHT itself costs about 74 instructions, about 40 of which make
the call GC-safe (next_environment, FLI frame, register save/load).

S_LIGHT (2026-12-22, `build.check-native`, Apple M1 Max, VMI_FUNCTIONS,
-O3 -march=native): the I_CALLLIGHT gate dropped the `P_LIGHT` load and
bit test.  On ARM64 that is two instructions (`ldrb` + `tbz`);
`instr_S_LIGHT` is a single branch to `instr_I_FCALLDETVA`.  CPU times
of the light-call loops (5e6 iterations, best of 7) stayed within noise
of the pre-S_LIGHT run, e.g. `compare/3` on integers 0.110 s either
way and `succ/2` 0.065 s.  That matches the survey note that removing
a few VMI instructions does not show in timings unless it breaks a
stall.

## 5. Rejected

  - **Forbidding GC and shifts during a light call** would save about
    20-25 instructions, but needs a space check before each call, a
    space reserve for errors (whose size is unbounded) and excludes
    any predicate that can allocate (functor(-,+,+), atom_codes/2,
    bigints).  A contract that is easily broken by later changes.
  - **Skipping the register reload when nothing moved**, also as a
    general change for all SAVE/LOAD_REGISTERS pairs: GC rewrites
    `registers.argp` as well, so it needs a counter that every GC and
    shift maintains, for 1-2 instructions per (mostly cold) site.
  - **Popping dead trail entries at deterministic exit**: a net loss
    of 0.15% on the suite; void arguments are rare for these calls.
  - **Dropping the `codes[0]` check**: the supervisor is replaced in
    about 10 places (wrapping, locking, ...), so the check stays.

## 6. Open

  - Public `PL_FA_LIGHT` for user foreign predicates (old calling
    convention; would need an arity switch).
