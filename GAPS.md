# backend-tv: missing and incomplete support

Baseline for comparison: a 2026-12-15 RV64 run over LLVM's
`CodeGen/Generic`, `CodeGen/RISCV`, and `Transforms` tests (175,340
functions, `logs-rv64/`) gave 75,716 correct, 43,336 failed-to-prove
(18,828 of them SMT timeouts), 40,265 unsupported, 13,680 llc aborts
(mostly other targets' intrinsics and type legalization failures), 2,006
wall-clock timeouts, 307 incorrect, and 29 Alive2 errors. Most of the
incorrect results are false alarms that are still being triaged. The
most common reasons for rejecting a function were non-zero address spaces
(4,211), `bfloat` vectors without Zvfbfmin (3,936), `fpexcept.strict`
(2,632), non-IEEE denormal modes (1,818), unsupported vector element types
(1,786), and `fsrmi` (1,261, see 2.C).

A 2026-12-15 AArch64 run over `CodeGen/Generic`, `CodeGen/AArch64`, and
`Transforms` (164,620 functions, `logs-aarch64/`) gave 65,378 correct,
26,682 failed-to-prove (15,239 of them SMT timeouts, 5,559 "source is
always UB", see 4.A), 64,653 unsupported, 7,046 llc aborts, 457 wall-clock
timeouts, 397 incorrect, 6 segfaults (5 in llc's `WinCFGuard`), and 1
Alive2 error. Most incorrect results are false alarms (1.A items 4–6, 3.A,
5.C); four looked like real LLVM bugs. The most common reasons for
rejecting a function were scalable vectors (10,965), vector arguments or
returns that aren't 8 or 16 bytes (7,094), non-zero address spaces
(4,237), unsupported vector element types (3,696), unsupported
instructions (2,334; 3.C lists the ones still missing), non-IEEE denormal
modes (1,816), and
backend-introduced libcalls (1,471, see 1.E).

A 2026-12-26 run over the same directories (`sweep-20261226-181238/`) gave:

| | RV64 | AArch64 |
|---|--:|--:|
| functions | 176,429 | 165,535 |
| correct | 79,765 | 67,599 |
| failed-to-prove | 41,351 | 25,261 |
| of those, SMT timeouts | 17,033 | 13,677 |
| unsupported | 40,341 | 64,840 |
| llc aborts | 13,715 | 7,089 |
| wall-clock timeouts | 1,009 | 444 |
| incorrect | 218 | 295 |
| segfaults | 1 | 6 |
| Alive2 errors | 29 | 1 |

Of the 513 incorrect results, 43 (7 RV64, 36 AArch64) look like real LLVM
bugs, so don't count these as false alarms:

- `sitofp`/`uitofp` to `bfloat` rounds twice (6, RV64: `fcvt_bf16_*`;
  `queue_of_bugs/bf16-bug.ll`)
- `fcmp nsz` + `select` (9, AArch64: `fcsel-zero.ll`, `max_oge`;
  `queue_of_bugs/aarch64-fcmp-nsz-select-zero.ll`)
- `copysign` on `half` quiets SNaNs (18, AArch64: `copysign` tests)
- `maxnum` with one non-NaN operand is assumed not to return NaN, but it can
  if the other is an SNaN (5, AArch64:
  `InstSimplify/floating-point-compare.ll`)
- `freeze i1 undef` read as two different values (2, AArch64:
  `InstCombine/freeze.ll:or_select_multipleuses*`)
- `fshr` of vectors by an undef amount (1 on each target:
  `InstCombine/fsh.ll:fshr_undef_shift_amount_vec`)
- a load from a constant global hoisted above a call that may not return (1,
  AArch64: `ConstraintElimination/implied-by-bounded-memory-access.ll:load_global_may_noreturn_dom_bb`)

Most of the rest are false alarms: 1.A items 4-8, 1.B (`byval`), 1.F, 5.C,
5.O, and a `ptrmask` bug in the Alive2 core that has since been fixed. About
36 weren't explained at the time.

A 2026-12-28 run (`sweep-20261228-213241/`) used `--global-isel`, so most of
its numbers can't be compared with those above. It gave 599 incorrect results
(274 RV64, 325 AArch64). 116 of them look like real LLVM bugs, all specific to
GlobalISel (`queue_of_bugs/*gisel*.ll`):

- `select` + `fcmp` turned into fmin/fmax (23 RV64, 47 AArch64)
- one undef read as several values (5 RV64, 12 AArch64)
- returned `bfloat` not NaN-boxed (27 RV64)
- out-of-bounds stack load for a poison `extractelement` index (1 AArch64)
- x0 assumed to survive a call whose FP argument is `returned` (1 AArch64)

The other 483 look like false alarms. They were grouped by the pattern of the
failure rather than one at a time, so the counts are approximate:

| Cause | RV64 | AArch64 | Where |
|---|--:|--:|---|
| indirect call through a loaded pointer | 73 | 76 | 1.A.4 |
| load widened past the end of an object | 0 | 36 | 1.A.5 |
| weak or externally initialized constant | 4 | 4 | 1.A.6 |
| private global renamed | 24 | 22 | 1.A.7 |
| constant that only the source uses | 0 | 1 | 1.A.8 |
| allocation functions | 57 | 54 | 1.A.9, 1.A.10, 1.A.11 |
| callee returns a pointer to a local | 4 | 5 | 1.A.10 |
| pointer turned into an integer, or back | 3 | 6 | 1.A.11, 3.A |
| out-of-bounds stack pointer passed to a callee | 1 | 1 | 1.A.12 |
| `byval` only at the call site | 0 | 10 | 1.B |
| `va_copy` | 1 | 4 | 1.B |
| library function gains attributes, or is folded | 4 | 5 | 1.D |
| function named after a libcall | 22 | 12 | 1.F |
| undef or poison FP value not NaN-boxed | 17 | 0 | 2.A |
| alignment inference | 3 | 11 | 5.C |
| `speculatable` or `range` ignored | 0 | 8 | 5.O |
| `undef` stored to memory | 3 | 3 | 5.O |
| `memory(...)` on a `memcpy` call ignored | 2 | 2 | 5.O |
| stack pointer or integer constant returned | 1 | 1 | 5.O |
| minimum `objectsize` | 0 | 3 | 5.O |

Each of those sections has a reduced example. Unless its text says otherwise,
an example fails on both targets, with and without `--global-isel`.

# Part 1: Shared by both targets

## 1.A Bugs and soundness holes

1. **Calls are matched to source calls via debug line info.** When codegen
   merges calls (tail merging, or a switch whose cases all call the same
   function), the merged call gets line 0 and debug info can't say which
   source call it came from.

   - Merged calls whose candidates disagree are still rejected, e.g.
     `call @g(i8 signext %a)` merged with `call @g(i8 %b)`.
   - A merged indirect call is rejected if the function also makes any
     direct call, because a direct call can be emitted as an indirect one
     through the GOT.
   - If either case turns out to matter: give every call with the same
     facts the same line number and make the column unique. LLVM keeps the
     line when it merges two locations on the same line.
   - With `--asm-input`, a call is rejected if the source calls it might
     stand for disagree, even when its `.loc` names one of them.
   - "can't locate corresponding source-side call instruction" ended 159
     functions in the 2026-12-15 AArch64 run.

2. **The fallback stack is too small for large alignments.** When neither
   codegen nor the CFI gives a fixed frame size, the lifter allocates
   `fallbackStackBytes` (2048) below the entry SP. Rounding SP down to a
   2048-byte or larger boundary can then land below the block, so passing the
   address to a callee is a false alarm: "Source is more defined than target".
   Seen in `caller_no_realign2048` and `caller_no_realign4096` in
   `CodeGen/RISCV/stack-realignment.ll`, where `"no-realign-stack"` makes llc
   allocate the over-aligned alloca dynamically. On AArch64, passing an
   `align 2048` alloca to a callee fails the same way.

3. **Alive2 core soundness holes** that backend-tv exposes: a returned
   stack pointer's offset is unconstrained in asm mode (5.A), and local
   memory passed to a callee is neither compared nor havocked (5.B).

   A tail call that passes the callee a pointer to memory below SP verifies
   because of the second hole (`below-sp-tail-call-arg`, XFAIL on both
   targets). The lifter could instead reject pointer arguments below SP, but
   that might reject correct code that passes a dangling pointer.

   Separately, stack memory that a call doesn't preserve (below SP, and the
   outgoing argument slots) is clobbered only where the lifter can work out
   SP statically (`backend_tv/mc2llvm_stack.cpp`). Functions that realign SP
   or have a variable-sized frame can still rely on it surviving.

Items 4–6 were found in the 2026-12-15 AArch64 run over the LLVM test
suite. The examples for items 4 and 6 fail on RV64 too; the one for item 5
verifies there.

4. **An indirect call through a function pointer loaded from memory gives a
   false alarm** (82 of the run's 397 "incorrect" results). The lifter loads
   the pointer as `i64` and calls through `inttoptr`, and the call is UB in
   the target: "Source is more defined than target". Calling a pointer that
   arrives as an argument verifies.
   ```llvm
   @p = external global ptr
   define void @f() {
     %fp = load ptr, ptr @p
     call void %fp()
     ret void
   }
   ```
   A related false alarm: when the target's optimizer finds out which function
   is called, the direct call has the callee's attributes, but the source's
   indirect call doesn't (`LICM/scalar-promote-unwind.ll`):
   ```llvm
   declare void @g() willreturn memory(none)
   define void @f() {
     %s = alloca ptr
     store ptr @g, ptr %s
     %fp = load ptr, ptr %s
     call void %fp()
     ret void
   }
   ```
   It isn't yet known whether the fix belongs in the lifter (load a `ptr`)
   or in Alive2's handling of calls through `inttoptr` pointers.
5. **Loads widened past the end of an object give false alarms** (47
   results). For `load <3 x i8>, ptr %p, align 4` llc emits `ldr s0, [x0]`,
   which reads 4 bytes from a 3-byte object. That can't fault, since the
   access stays inside one aligned 4-byte granule, but the lifted load is
   out of bounds, so the target is UB. The same happens for `<3 x i16>`
   (align 8), `<5 x i8>`, `<6 x i32>`, `<12 x i16>` and so on. Stores are
   emitted at the exact width, so this is only a modeling problem. The
   lifter could treat an over-read that stays inside the access's alignment
   as reading poison bytes rather than as UB.
   ```llvm
   define i8 @f(ptr %p) {
     %l = load <3 x i8>, ptr %p, align 4
     %a = extractelement <3 x i8> %l, i32 0
     %b = extractelement <3 x i8> %l, i32 2
     %r = add i8 %a, %b
     ret i8 %r
   }
   ```
6. **The target uses the initializer of a constant global that the source
   can't rely on** (12 results). For `weak constant` and
   `externally_initialized constant` globals, the source treats the
   contents as unknown, but the lifted target's copy has the initializer,
   so loads give "Value mismatch".
   ```llvm
   @c = weak constant i32 42
   define i32 @f() {
     %r = load i32, ptr @c
     ret i32 %r
   }
   ```

Items 7 and 8 were found in the 2026-12-26 runs, and fail on both targets.

7. **A `private` global whose name doesn't start with a dot is lifted as a
   different global** (up to 41 results, both targets together). The assembler
   name of `@A` is `.LA`, but `mc2llvm::demangle` only undoes the `.L` prefix
   when a dot follows it (`.L.str`). The lifted code then uses a new global
   `@.LA`, so passing the address to a call gives "Source is more defined than
   target". With `internal` instead of `private` this verifies. Whether a
   symbol is a mangled private global should be decided by looking it up in
   the source module, since `.LA` could also be a name of its own.
   ```llvm
   @A = private constant i32 7
   declare void @g(ptr)
   define void @f() {
     call void @g(ptr @A)
     ret void
   }
   ```
8. **A constant global that only the source reads has unknown contents in the
   target** (3 results). If llc folds the loads of `@c` away, the
   target function no longer refers to `@c`, and Alive2 doesn't initialize the
   block there. A pointer argument that points to `@c` then reads different
   values on the two sides: "Value mismatch". This is the reverse of item 6.
   Seen in `InstCombine/memcmp-constant-fold.ll` and
   `InstCombine/ptr-replace-alloca.ll`.
   ```llvm
   @c = private constant i8 7
   define i1 @f(ptr %p) {
     %a = load i8, ptr %p
     %b = load i8, ptr @c
     %r = icmp eq i8 %a, %b
     ret i1 %r
   }
   ```
   This also explains `JumpThreading/lvi-load.ll:_Z3fooPN4llvm5ValueE` ("Source
   and target don't have the same return domain"). Its constants are used only
   in a block that llc removes, and it verifies if they have no initializers.

Items 9-12 were reduced from the 2026-12-28 run.

9. **Attributes are lost when a call is lifted.** The lifted call to an
   allocation function doesn't have the source call's `allocsize`, so it's UB
   in the target: "Source is more defined than target". Seen in
   `InstCombine/allocsize.ll`, `malloc-free.ll`, `objsize.ll` and
   `Attributor/heap_to_stack_gpu.ll`.
   ```llvm
   declare ptr @g(i64) allocsize(0)
   define void @f() {
     %r = call ptr @g(i64 8)
     ret void
   }
   ```
   For `operator new`, it's `nonnull` that is missing, so the target's call can
   return null: "Value mismatch" here, and "Source is more defined than target"
   if the pointer is passed to a constructor (`GlobalDCE`'s `make_*` tests).
   ```llvm
   declare nonnull ptr @_Znwm(i64)
   define ptr @f() {
     %r = call ptr @_Znwm(i64 8)
     ret ptr %r
   }
   ```
   For `free`, it's `nofree` (`malloc-free.ll:test15`):
   ```llvm
   declare void @free(ptr)
   define void @f(ptr %p) {
     call void @free(ptr %p) nofree
     ret void
   }
   ```
10. **A callee that returns a pointer to a local it was given.** An unknown
    callee can return any escaped local block, but the block it returns in the
    source isn't mapped to the matching block in the target, whose blocks have
    other numbers and offsets. Seen in
    `Attributor/value-simplify-pointer-info.ll:may_access_after_return*` and
    `InstCombine/compare-alloca.ll:consistent_fold2`. This is "Value mismatch":
    ```llvm
    declare ptr @g(ptr)
    define i1 @f() {
      %a = alloca i32
      %p = call ptr @g(ptr %a)
      %r = icmp eq ptr %p, %a
      ret i1 %r
    }
    ```
    Passing the returned pointer to another call instead gives "Source is more
    defined than target". It happens with `malloc` blocks too
    (`Attributor/noalias.ll`):
    ```llvm
    declare noalias ptr @malloc(i64)
    declare ptr @g(ptr returned)
    define ptr @f(i64 %n) {
      %p = call ptr @malloc(i64 %n)
      %r = call ptr @g(ptr %p)
      ret ptr %r
    }
    ```
11. **Pointers that pass through integers.** Alive2 doesn't treat a pointer
    made by `inttoptr` as equal to a pointer to the block at that address.
    When only one side has the `inttoptr`, that gives a false alarm. Loading
    registers as `ptr` might fix some of these, but see 5.P.

    - A pointer to a local that is reloaded from a stack slot
      (`GCOVProfiling/linezero.ll`), "Source is more defined than target". 3.A
      has the same problem with stack arguments.
      ```llvm
      declare ptr @g(ptr)
      define void @f() {
        %a = alloca i8
        %s = alloca ptr
        store ptr %a, ptr %s
        %p = load ptr, ptr %s
        %x = call ptr @g(ptr %p)
        %q = load ptr, ptr %s
        %y = call ptr @g(ptr %q)
        ret void
      }
      ```
    - The reverse, where only the source has the `inttoptr`
      (`InstCombine/callsite_nonnull_args_through_casts.ll`):
      ```llvm
      declare void @g(ptr)
      define void @f() {
        %a = alloca i32
        %i = ptrtoint ptr %a to i64
        %p = inttoptr i64 %i to ptr
        call void @g(ptr %p)
        ret void
      }
      ```
    - A `malloc` pointer reloaded from a global, "Value mismatch"
      (`Inline/alloc-token.ll`). This fails only on RV64 with
      `--global-isel`; otherwise llc doesn't emit the reload.
      ```llvm
      declare ptr @malloc(i64)
      @g = global ptr null
      define ptr @f(i64 %n) {
        %m = call ptr @malloc(i64 %n)
        store ptr %m, ptr @g
        %r = load ptr, ptr @g
        ret ptr %r
      }
      ```
    - Two stores merged into one, through a loaded pointer
      (`GlobalOpt/storepointer.ll:store`). In the source, each store can hit a
      different block if the two blocks are adjacent. The merged store would
      cross from one into the other, so it's UB. Fails on AArch64, and times
      out on RV64.
      ```llvm
      @G = external global ptr
      define void @f() {
        %p = load ptr, ptr @G
        store i32 1, ptr %p, align 4
        %q = getelementptr i8, ptr %p, i64 4
        store i32 2, ptr %q, align 4
        ret void
      }
      ```
12. **An out-of-bounds pointer to a local, passed to a callee.** The source's
    alloca and the target's stack frame have different sizes, so an offset that
    is outside the alloca doesn't compare equal to the corresponding offset in
    the frame: "Source is more defined than target"
    (`SimplifyCFG/speculate-with-offset.ll:no1`).
    ```llvm
    declare void @g(ptr)
    define void @f(i64 %n) {
      %a = alloca [4 x i64]
      %p = getelementptr i64, ptr %a, i64 %n
      call void @g(ptr %p)
      ret void
    }
    ```

## 1.B ABI / calling convention

- **Aggregates:** struct and array arguments and returns are rejected, both in
  the function being verified and at call sites. That covers Clang's
  `[2 x i64]` small structs and HFA `[4 x float]`.
- **Pass-by-reference:** `byval` is rejected; `sret` on the source function is
  rejected by Alive2's own IR translation (5.J).
  - **Bug:** at a call, only the callee's declaration is checked for `byval`
    (`backend_tv/mc2llvm.cpp`), not the call site. If only the call site has
    it, the call is lifted with the wrong arguments: the lifter doesn't know
    that the pointer's target was copied to the stack and that no register was
    used. This gives false alarms (19 results in the 2026-12-26 runs, e.g.
    `InstCombine/byval.ll:add_byval`). The call should be rejected.
    ```llvm
    declare void @g(ptr)
    define void @f(ptr %p) {
      call void @g(ptr byval(i64) %p)
      ret void
    }
    ```
- **Varargs:** definitions and calls are rejected, as is `va_arg`.
  - `llvm.va_copy` in a function that isn't itself variadic is lifted, but
    Alive2 doesn't model the source's reads and writes of the two `va_list`s.
    The target's loads and stores are then UB: "Source is more defined than
    target" (`arm64-variadic-aapcs.ll:test_va_copy`).
    ```llvm
    define void @f(ptr %d, ptr %s) {
      call void @llvm.va_copy(ptr %d, ptr %s)
      ret void
    }
    ```
- **FP types:** `fp128` is rejected on both targets. Vectors of `bfloat` are
  rejected on RV64 unless the function has Zvfbfmin (through
  `"target-features"`): without it llc splits them into scalars.
- **Vectors of pointers** are rejected on both targets (4.D).
- **Target configuration:** only ELF psABI targets with 64-bit pointers are
  accepted (not Darwin or Windows), except with `--asm-input`. The test suite
  always passes `-mtriple` (and `-mattr=+rva23u64` on RV64), so PIC code and
  other code models are not exercised there. The target-specific
  consequences are in 2.B and 3.B.

Plain alive-tv accepts `fp128`, aggregate arguments and returns, and vararg
calls, so only backend-tv's own checks block these.

## 1.C IR features rejected before lifting

Atomics and fences, volatile, dynamic alloca, scalable alloca,
invoke/personality (exceptions), `llvm.thread.pointer`,
`blockaddress`/`indirectbr`, non-zero address spaces, GC/stackmap intrinsics,
hwasan, operand bundles, `llvm.debugtrap`/`llvm.ubsantrap`, constrained FP
intrinsics whose rounding mode isn't the default, and `thread_local`
variables the function can reach (directly, through a constant expression,
or through another global's initializer or an alias).

The AArch64 run also hit these: coroutines and coroutine intrinsics (307
functions), `llvm.objc.*` intrinsics (253), the `swifterror`,
`swiftasync` and `swiftself` attributes (94), and functions with
`available_externally` linkage (32), which llc doesn't emit. Some
rejections come from Alive2's IR translation rather than from backend-tv:
byte types, some metadata kinds, and metadata-typed arguments (5.O).

backend-tv strips `noalias` parameters, `!tbaa`, `!tbaa.struct`, `!noalias`
and `!alias.scope` from the source, with a warning, so the facts they carry
are never checked (4.B, 5.E).

## 1.D Source intrinsics Alive2 doesn't model

See 5.G. On the backend-tv side, the target module's optimizer adds libcall
attributes the source doesn't have (`pow` gets `memory(errnomem: write)`).

That gives a false alarm when Alive2 doesn't know the source's call as a
library function, for instance because of `"no-builtins"`: "Source is more
defined than target" (`GlobalOpt/global-constructor-no-builtins.ll:bar`,
`InstCombine/may-alias-errno.ll:may_alias_errno_nobuiltin`).

```llvm
declare float @sinf(float)
define float @f(float %x) "no-builtins" {
  %r = call float @sinf(float %x)
  ret float %r
}
```

`fgets` fails the same way without `"no-builtins"`
(`LoopRotate/preserve-mssa.ll:read_line`):

```llvm
declare ptr @fgets(ptr, i32, ptr)
define void @f(ptr %b, ptr %s) {
  %r = call ptr @fgets(ptr %b, i32 8, ptr %s)
  ret void
}
```

The optimizer can also replace the target's call with an equivalent operation.
Here `ldexp(x, 5)` becomes `x * 32`, while the source's call can return
anything: "Value mismatch" (`test_libcall` in `PlaceSafepoints/libcall.ll` and
`RewriteStatepointsForGC/libcall.ll`).

```llvm
declare double @ldexp(double, i32)
define double @f(double %x) {
  %r = call double @ldexp(double %x, i32 5) memory(none)
  ret double %r
}
```

## 1.E Backend-introduced libcalls

Any call that llc creates and the source doesn't contain fails with "global
symbol not found":

- i128 division (`__divti3`, `__udivti3`)
- i128↔FP conversions (`__floattidf`, `__fixunssfti`, `__fixsfti`,
  `__floatuntidf`)
- `frem` (`fmodf`)
- `ldexp` on `double`
- `llvm.clear_cache` (`__clear_cache` on AArch64, `__riscv_flush_icache` on
  RV64)

The AArch64 run had 1,471 of these. Most are libm calls that llc emits
for FP intrinsics with no instruction: `frexpf` (181), `fmodf`/`fmod`
(221), `exp2f`/`exp2` (130), `logf`, `log2f`, `log10f` and their double
versions, `sinf`, `cos`, `tanf`, `atan2f`, the hyperbolic (except `coshf`)
and inverse trig functions, and `__powisf2`/`__powidf2` for `llvm.powi`. Others:

- `__safestack_unsafe_stack_ptr` (58, SafeStack)
- `__arm_get_current_vg` (39, SME)
- `__emupac_autda` (10, emulated pointer authentication)
- `__llvm_memset_element_unordered_atomic_1` (10)

## 1.F Other modeling gaps

- **FP environment** isn't modeled. The lifters assume the default rounding
  mode (RV64 treats `rm=dyn` as RNE), keep subnormals (AArch64 FPCR.FZ and
  FZ16 clear), assume FPCR.DN and AH are clear, and ignore exception flags. On
  AArch64 this covers FPCR/FPSR, including QC saturation updates. RV64
  allocates an `FCSR`, but no instruction can reach it (see 2.D). Code that
  would break these assumptions is rejected: `MSR`/`MRS` of FPCR (so
  `llvm.set/get.rounding` and inline asm), any write or read of
  `frm`/`fflags`/`fcsr`, constrained intrinsics with a rounding mode other
  than `round.tonearest`, a `denormal_fpenv` other than IEEE (including
  `dynamic`, and a non-IEEE mode for `float` only), and, since FP exceptions
  aren't modeled (5.I), constrained intrinsics with `fpexcept.strict` or
  `fpexcept.maytrap`.
- **Jump tables** are lifted only for the default code model and
  relocation model: RV64's absolute `.word .LBB…` entries, and AArch64's
  compressed `.byte`/`.hword` entries and `-O0`'s `.word .LBB…-.Ltmp`
  ones. A code label's address is an unknown base plus its offset in the
  function; on RV64 the base is confined to the small code model's ±2 GiB,
  so the sign extension of an entry is checked wherever the code may sit.
  A branch through a table becomes a `switch` on the address, checked at
  run time, so which branches dispatch (a dataflow over the machine code)
  affects only what verifies, not soundness. Not supported:
  - PIC tables (RV64 `.word .LBB…-.LJTI…`), the medium and large code
    models (RV64 `.quad`, a table in `.text`, AArch64 `movz/movk
    :abs_gN:`), and a table address that's spilled to the stack. These are
    rejected, or the branch is lifted as an indirect tail call, which then
    fails to find a source call.
  - BTI (`bti j` targets, `br x16/x17`) and Zicfilp landing pads.
  - Functions of more than 1 MiB.
- **Merged globals** are rejected. llc's GlobalMerge pass combines globals
  into `.L_MergedGlobals`, which Alive2 reports as "Unsupported
  interprocedural transformation: non-constant global variable
  @.L_MergedGlobals is introduced in target" (46 functions in the 2026-12-15
  RV64 run). backend-tv could probably turn global merging off when it runs
  llc.
- **Huge read-only globals:** a constant global that the target reads is
  rejected ("Unsupported constant") when any array in its lifted
  initializer is over Alive2's size limit (5.M). Writable globals of any
  size are fine: their initializers aren't translated.
- **`.set`, `.equ`, and `sym = value`**: using a symbol that one of these
  assigns is rejected.
- **`.uleb128`, `.sleb128`, and `.org`** in a section that's loaded are
  rejected rather than modeled.
- **Solver scalability:** see 5.F.
- **Pseudo-probes** (`.pseudoprobe` directives and the `.pseudo_probe`
  section, from SampleProfile's pseudo-probe instrumentation) are rejected
  with a confusing "the label '' clashes with a name the lifter uses" (20
  functions in the AArch64 run). backend-tv could ignore the directives.
- **A function named after a libcall** is confused with it. In
  `InferAlignment/memintrinsics.ll` the function under test is called
  `memcpy`, so the `bl memcpy` that llc emits for its `llvm.memcpy` is
  lifted as a recursive call, with a poison argument.
  ```llvm
  define void @memset(ptr %p, i64 %n) {
    call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 %n, i1 false)
    ret void
  }
  ```
  A declaration with the wrong signature is enough
  (`InstCombine/memset-1.ll:malloc_and_memset_intrinsic`):
  ```llvm
  declare void @memset(ptr)
  define void @f(ptr %p, i64 %n) {
    call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 %n, i1 false)
    ret void
  }
  ```

## 1.G Tooling and code structure

- Thoroughly audit the boundary between shared / not shared code and figure
  out what we can do better.
- Thoroughly audit the code that processes data items, there's much potential
  for mischief in mixed symbolic / concrete data.
- Rig `llvm-reduce` to work as a fuzzer.
- Write a script that finds instructions the lifter handles but has no test
  for.

# Part 2: RV64 only

The target is fixed to `riscv64-unknown-linux-gnu`, `+rva23u64`, LP64D.

## 2.A Bugs and soundness holes

No soundness holes known. False alarm:

- **An undef or poison FP value isn't NaN-boxed.** GlobalISel leaves the
  register alone when it returns or passes undef or poison, and the lifter then
  asserts that the register's arbitrary contents are NaN-boxed: "Source is more
  defined than target". This fails only with `--global-isel`. For `double` the
  check is wrong regardless: the value fills the 64-bit register, but the lifter
  checks the unused upper half of its 128-bit backing store.
  ```llvm
  define double @f() {
    ret double undef
  }
  ```
  For `float` and narrower types, the psABI requires NaN-boxing and doesn't
  mention undef or poison (they aren't C values), so whether to exempt them
  needs a decision. Arguments fail too
  (`HoistZeroCostConditionalValues/AMDGPU/speculation-attributes.ll`):
  ```llvm
  declare void @g(float)
  define void @f() {
    call void @g(float poison)
    ret void
  }
  ```

## 2.B ABI / calling convention

- **One profile and ABI:** RVA23U64 with LP64D. RV64GC, LP64/LP64F, and
  targets without V are never exercised.
- **Calling conventions:** only C and `riscv_vector_cc`. Unlike AArch64,
  `fastcc` is rejected, as are `preserve_most/all`, `tailcc`, `ghccc`.
- **Integers wider than 128 bits** are passed and returned by reference, which
  is rejected (`i256` arguments, `i1024` returns). AArch64 handles `i256`.
- **Vectors** are passed in v8–v23 register groups (masks in v0). Rejected:
  - vectors passed by reference once those registers run out (e.g. nine
    `<vscale x 4 x i32>` arguments)
  - fixed vectors bigger than an LMUL=8 group at the current VLEN
    (`<64 x i32>` at VLEN=128)
  - element types other than `i1`, `i8`–`i64`, `half`, `float`, `double`
    (e.g. `<4 x i7>`, `<2 x i128>`), and `bfloat` without Zvfbfmin
  - fixed-length masks (`<N x i1>`), which the psABI does not cover; scalable
    masks are fine
  - RVV tuple types (`target("riscv.vector.tuple", …)`), which are what the
    segment load/store intrinsics use
- **Half precision:** vector `half` arithmetic needs Zvfh, which RVA23U64
  lacks, so without `+zvfh` it is rejected. `vfredusum`/`vfwredusum` aren't
  lifted at any width.

## 2.C RVV modeling

- **One VLEN per run:** VLEN = 64 × vscale (`--single-vscale`, default 2, so
  VLEN=128). Checking several VLENs waits on the multi-vscale work (5.K).
  A function whose `"target-features"` require a larger VLEN (`+zvl256b`
  and up) is rejected (854 functions in the 2026-12-15 run, 753 of them
  LoopVectorize tests). backend-tv should raise vscale to match.
- **vtype is tracked statically**, as the set of settings that can reach each
  point. Vector instructions are not lifted where vtype is unknown: after
  `vsetvl` (register form), after a call, and where a path from either of
  these, or from the function's entry, merges with others.
- `vstart` isn't modeled.
- **Vector FP rounding hits unsupported CSR writes.** Plain IR such as
  `llvm.floor/ceil/round/roundeven.v4f32` makes llc emit
  `fsrmi`/`fsrm` around a conversion, and `llvm.nearbyint` emits
  `frflags`/`fsflags`. Both fail with "Unsupported instruction:
  CSRRWI/CSRRS". `trunc`, `rint`, and `lrint` don't use these, but they
  time out. This is the biggest single instruction gap: `fsrmi` blocked
  1,261 functions in the 2026-12-15 run, about 1,200 of them in
  `CodeGen/RISCV/rvv`, with modes 0, 2, 3, and 4 (RNE, RDN, RUP, RMM).
  Supporting it means modeling `frm` as state, as `vxrm` already is, and
  having the FP lifting honor it.

## 2.D Missing instructions (RVA23U64)

### Hit by plain IR

- CSR access beyond the vector CSRs (`vl`, `vtype`, `vlenb`, `vxrm`,
  `vxsat`, `vcsr`):
  - `frm`, `fflags`, and `fcsr`: vector rounding (2.C),
    `llvm.get.rounding`, `llvm.set.rounding`
  - `cycle`, `time`, and `instret`: `llvm.readcyclecounter`

### Mostly reached via inline asm or target intrinsics

- `AUIPC` with anything but `%pcrel_hi`, such as `%got_pcrel_hi`, which PIC
  code uses; `JAL` with a link register other than `x0`
- `FENCE`, `FENCE.TSO`, `FENCE.I`, and `PAUSE` (which is a `FENCE`
  encoding)
- `LR`/`SC` and every AMO (Zaamo, Zacas, Zabha)
- `ECALL`
- `CBO.*` (Zicbom, Zicboz), `WRS.NTO/STO` (Zawrs)
- `MOP.R`/`MOP.RR`/`C.MOP` (Zimop, Zcmop), and with them the Zicfiss
  shadow-stack and Zicfilp landing-pad sequences
- RVV fault-only-first loads (`vleNff.v`, `vlsegNeNff.v`), `vfrec7.v`,
  `vfrsqrt7.v` (at any width)

### Beyond RVA23U64

Reachable with per-function `"target-features"` or `.option arch`.

- `vghsh`/`vgmul` time out even on concrete inputs. The GCM multiply is
  unrolled as 128 bit-serial steps; a clmul-and-reduce formulation might be
  cheaper.
- SEW = 64 for `vsha2*` is accepted even when only Zvknha is enabled.

Unsupported:

- Zcmt (`CM_JT/CM_JALT`): these jump through a table addressed by the JVT
  CSR, which the linker builds; llc never emits them, and the table is not
  visible to backend-tv.
- vendor extensions (XThead*, XSf*, XQci, XAndes, …)

## 2.E Tooling

- There is no formally derived source of semantics to check against; the
  Sail RISC-V model would be the obvious candidate.

# Part 3: AArch64 only

## 3.A Bugs and soundness holes

No soundness holes known. False alarms:

- **A pointer to a local passed on the stack.** For a call's ninth and later
  integer or pointer arguments, the lifter loads the stack slot as `i64` and
  uses `inttoptr`, and the call is UB in the target: "Source is more defined
  than target". A pointer that arrived as an argument verifies in the same
  position, and so does a pointer to a local passed in a register. Seen in
  `CodeGen/Generic/2003-05-28-ManyArgs.ll`. Loading the slot as a `ptr` might
  fix it, but see 5.P. The example fails on RV64 too.
  ```llvm
  declare void @g(i64, i64, i64, i64, i64, i64, i64, i64, ptr)
  define void @f() {
    %p = alloca i64
    call void @g(i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0, i64 0,
                 ptr %p)
    ret void
  }
  ```
- See also 1.A items 4–6, found by the 2026-12-15 AArch64 run.

## 3.B ABI / calling convention

- **Returns too large for x0–x7** (e.g. `i1024`, returned via x8) are
  rejected.
- **Vector arguments:** only 8- and 16-byte vectors. `<3 x i32>`, `<2 x i8>`
  and any `<N x i1>` are rejected, so `masked.load` with a mask argument fails.
- **FP types:** vector arithmetic on `half` and `bfloat` is promoted to f32
  lanes, which is slow for the solver (5.F).
- **Calling conventions:** only C and fast. No `aarch64_vector_pcs` (different
  callee-saved registers), `preserve_most/all`, `swiftcc`, `tailcc`, `ghccc`.
- **Other platforms:** Darwin's ABI (packed stack args, caller-extended
  i8/i16, reserved x18) and Windows are rejected (1.B); big-endian is
  never exercised.

## 3.C Missing instructions (base A64 + AdvSIMD)

### Hit by plain IR at `-mcpu=generic` (confirmed by probes)

- `FMULX` (`neon.fmulx`), scalar and vector
- `FRECPE/FRECPS/FRSQRTE/FRSQRTS/FRECPX` (`neon.frecpe` etc.), scalar and
  vector. `FRECPE`/`FRSQRTE` also come from `fdiv fast` with the
  `"reciprocal-estimates"` function attribute
- `XPACLRI` (`llvm.returnaddress`, and the `mcount` calls that
  EntryExitInstrumenter inserts)
- return-address signing from function attributes (no target feature); see
  PAC below
- `ADRP`/`ADD :lo12:` of a code label ("global symbol not found"). PAuth-LR
  return signing needs this as well as PAC: before authenticating, it puts
  the address of the label after the signing instruction in x16 (35 functions
  in the AArch64 run, e.g. `Inline/inline-sign-return-address.ll`)

Untested: `SQDMULH`/`SQRDMULH` and `SQDMULL/SQDMLAL/SQDMLSL` are lifted but
have no tests, because `smul.fix.sat` times out (5.F). The saturating and
rounding register shifts are only tested with a constant shift amount.

### Mostly reached via inline asm or target intrinsics

- `CMTSTv1i64`, `TRN/UZP` for `.2s/.2d`, `UMOVvi64_idx0`
- `LD2R/LD3R/LD4R`
- literal loads (`LDRWl/Xl/SWl/Sl/Dl/Ql`); `LDTR/STTR`
- exclusives and acquire/release (`LDXR/STXR/LDAXR/STLXR/LDAR/STLR/CLREX`),
  `DMB/DSB/ISB`
- `MRS`/`MSR` beyond NZCV: FPCR and FPSR (`llvm.get/set.rounding`),
  `TPIDR_EL0`, cycle counter (`llvm.readcyclecounter`), `MSR` pstate
  immediates
- `SYS`/`DC`/`IC`, `HLT`/`UDF`/`SVC`
- all of PAC, including the `hint #N` spellings that llc uses below Armv8.3.
  Rejected on purpose; worth modeling only to run on code built with
  `-mbranch-protection`. A model would be small: signing the entry LR gives
  an arbitrary tag that depends on the key and SP, and authenticating
  asserts that LR holds that tag

### Feature-gated (reachable with a `"target-features"` attribute)

LSE (`CAS`/`SWP`/`LDADD`…), RCPC `LDAPR`, CRC32, CSSC (`ABS/CNT/CTZ/SMAX/UMIN`
scalar), `USDOT`/`SUDOT` (i8mm), FlagM
(`RMIF/SETF/CFINV`), `FRINT32/64`, FP16 `FMULX`/`FRECPE`/`FRSQRTE` and
friends, BF16 `BFDOT`/`BFMLAL*`/`BFMMLA`, `FCMLA/FCADD`, AES/SHA. SVE
and SME are not modeled at all.

- MOPS (`SETP/SETM/SETE`, `CPYFP/CPYFM/CPYFE`, `CPYP/CPYM/CPYE` and their
  variants): planned as one memset/memcpy/memmove per prologue-main-epilogue
  triple (Xd and, for CPY, Xs advanced by Xn; Xn zeroed; NZCV havocked).
  The Arm pseudocode is in the local copy of the ISA specification; this
  machine has no MOPS hardware to check against.
- MTE (`IRG`, and with it `ADDG/SUBG`, `STG/ST2G/STZG`, `LDG`, `GMI`): left
  unsupported on purpose. `IRG` puts a random tag in bits 59:56 of a pointer,
  so lifting it needs a model of top-byte-ignore addressing: loads and
  stores through a tagged pointer must reach the same object as the untagged
  one, and Alive2's pointers have no such bits. Lifting `IRG` alone (as a
  havoc of the tag bits) would make every later access through the result
  look out of bounds.

### Still missing from the 2026-12-15 AArch64 run (`logs-aarch64/`)

Opcodes that failed with "Unsupported instruction" when backend-tv was run
over llvm/test/Transforms, CodeGen/AArch64 and CodeGen/Generic, and that
aren't lifted yet. The count in parentheses is the number of functions. This
is a lower bound: only the first unsupported instruction of a function is
reported, and functions rejected before lifting (unsupported types, ABI)
never get here.

- Return-address stripping, 50 functions:
  `XPACLRI` (50)
- Pointer authentication (function attributes, `+v8.3a`,
  `llvm.aarch64.hint`, inline asm), 12 functions:
  `AUTIA1716` (2), `PACIA1716` (1), `PACIBSPPC` (1), `RETAA` (1),
  `RETAB` (7)
- `FMULX`, 39 functions:
  `FMULX32` (3), `FMULX64` (5), `FMULXv1i32_indexed` (5),
  `FMULXv1i64_indexed` (5), `FMULXv2f32` (2), `FMULXv2f64` (2),
  `FMULXv2i32_indexed` (5), `FMULXv2i64_indexed` (5), `FMULXv4f32` (2),
  `FMULXv4i32_indexed` (5)
- Reciprocal estimate/step, 25 functions:
  `FRECPEv1i32` (2), `FRECPEv1i64` (2), `FRECPEv2f32` (2),
  `FRECPEv2f64` (2), `FRECPEv4f32` (2), `FRECPSv2f32` (1),
  `FRECPSv2f64` (1), `FRECPSv4f32` (1), `FRECPXv1i32` (1),
  `FRECPXv1i64` (1), `FRSQRTEv1i32` (1), `FRSQRTEv1i64` (1),
  `FRSQRTEv2f32` (1), `FRSQRTEv2f64` (1), `FRSQRTEv4f32` (1),
  `FRSQRTS32` (1), `FRSQRTS64` (1), `FRSQRTSv2f32` (1), `FRSQRTSv2f64` (1),
  `FRSQRTSv4f32` (1)
- Exclusives
  (`llvm.aarch64.ldxr`/`stxr`/`ldaxr`/`stlxr`/`ldxp`/`stxp`/`clrex`), 41
  functions:
  `CLREX` (1), `LDAXPX` (1), `LDAXRB` (2), `LDAXRH` (2), `LDAXRW` (2),
  `LDAXRX` (2), `LDXPX` (1), `LDXRB` (2), `LDXRH` (2), `LDXRW` (3),
  `LDXRX` (2), `STLXPX` (1), `STLXRB` (2), `STLXRH` (2), `STLXRW` (2),
  `STLXRX` (2), `STXPX` (3), `STXRB` (2), `STXRH` (2), `STXRW` (2),
  `STXRX` (3)
- Barriers (`llvm.aarch64.dmb`/`dsb`/`isb`, speculative load hardening), 19
  functions:
  `DMB` (14), `DSB` (4), `ISB` (1)
- System and miscellaneous
  (`llvm.aarch64.sys`/`svc`/`hvc`/`hlt`/`chkfeat`/`range.prefetch`; `LDTRBi`
  only from inline asm), 28 functions:
  `CHKFEAT` (1), `HLT` (1), `HVC` (5), `LDTRBi` (2), `RPRFM` (1), `SVC` (6),
  `SYSxt` (12)
- Feature-gated (`+mops`, `+mte`), 2 functions (see above):
  `IRG` (1), `SETP` (1)
- SVE/SME, from fixed-length SVE code (`+sve` or `vscale_range` on functions
  with fixed vectors), 1778 functions:
  `ADD_ZI_B` (1), `ADD_ZI_D` (1), `ADD_ZI_H` (1), `ADD_ZI_S` (1),
  `ADD_ZZZ_S` (1), `AND_ZI` (4), `CNTD_XPiI` (6), `DUPM_ZI` (6),
  `DUP_ZI_B` (1), `DUP_ZI_D` (4), `DUP_ZI_H` (1), `DUP_ZI_S` (2),
  `DUP_ZR_B` (3), `DUP_ZR_D` (3), `DUP_ZR_H` (3), `DUP_ZR_S` (3),
  `DUP_ZZI_Q` (9), `EOR_ZI` (4), `FDUP_ZI_D` (1), `FDUP_ZI_H` (1),
  `FDUP_ZI_S` (1), `INDEX_II_B` (5), `INDEX_II_D` (8), `INDEX_II_H` (4),
  `INDEX_II_S` (12), `LDR_ZXI` (48), `MOVPRFX_ZZ` (7), `MUL_ZI_B` (1),
  `MUL_ZI_D` (1), `MUL_ZI_H` (1), `MUL_ZI_S` (1), `ORR_ZI` (2),
  `PTRUE_B` (193), `PTRUE_D` (539), `PTRUE_H` (383), `PTRUE_S` (490),
  `RDSVLI_XI` (2), `RDVLI_XI` (2), `SMAX_ZI_B` (1), `SMAX_ZI_D` (1),
  `SMAX_ZI_H` (1), `SMAX_ZI_S` (1), `SMIN_ZI_B` (1), `SMIN_ZI_D` (1),
  `SMIN_ZI_H` (1), `SMIN_ZI_S` (1), `STR_TX` (1), `SUB_ZI_B` (1),
  `SUB_ZI_D` (1), `SUB_ZI_H` (1), `SUB_ZI_S` (1), `UMAX_ZI_B` (1),
  `UMAX_ZI_D` (1), `UMAX_ZI_H` (1), `UMAX_ZI_S` (1), `UMIN_ZI_B` (1),
  `UMIN_ZI_D` (2), `UMIN_ZI_H` (1), `UMIN_ZI_S` (1)

## 3.D Tooling and code structure

- Give the lifter a proper per-instruction API. Instructions are already
  split across the `arm2llvm_*.cpp` files, but there's no clean interface.
- Reject more unsupported input before running llc, so that llc doesn't
  hit an assertion first. In the AArch64 run:
  - SVE intrinsics on fixed-length types, in a function without SVE,
    trip `AArch64Subtarget::getMaxSVEVectorSizeInBits()` or
    `getSVEVectorSizeInBits()` (71 functions)
  - "streaming SVE functions require SME" (126)
  - `va_arg` trips "automatic va_arg instruction only works on Darwin"
    in `LowerVAARG` (7), although 1.B says `va_arg` is rejected
  - `ptrauth` operand bundles with a key other than IA/IB trip an
    assertion in `LowerCall` (3)

# Part 4: Toward autovectorized code

A work plan, from a 2026-12-08 experiment: 36 small C loops of the kinds
the vectorizers handle (saxpy, integer and FP reductions, dot product, SAD,
conditional loads and stores, gather, strided and interleaved accesses,
widening and narrowing, int↔FP conversions, reversal, SLP straight-line
code, struct copy). Each was compiled with `clang -O3 -fno-unroll-loops`
(RV64 with `-march=rva23u64`) and run through backend-tv. Only SLP kernels
verified: two on RV64 and one on AArch64. Every RV64 vectorized loop was
"failed-to-prove" because of the `vp.*` intrinsics; the AArch64 loops timed
out.

The sections are in the order that unblocks the most.

## 4.A Loops time out (both targets; fix this first)

- **Vectorized loops with an unknown trip count time out on AArch64.** For
  example, `for (int i = 0; i < n; i++) a[i] += b[i];` with `restrict`
  pointers times out at 40 s, both without unrolling and with source and
  target unrolled by 5. The cause isn't known.
- **Loops are never unrolled by default** (`--src-unroll`/`--tgt-unroll`
  default to 0). A loop that must run 4 times is reported as "Source function
  is always UB". Vectorized loops have a vector body, a remainder loop and
  runtime alias checks, so backend-tv needs a default unroll policy. In the
  2026-12-15 AArch64 run, 5,559 functions ended this way, 2,398 of them
  from LoopVectorize tests (most have trip counts in the hundreds).

## 4.B Aliasing facts are stripped (both targets)

Codegen that relies on the facts backend-tv strips (1.C) isn't exercised. The
fix belongs in the Alive2 core (5.E).

## 4.C RV64: Alive2 semantics for VP/EVL intrinsics

The loop vectorizer's RISC-V output uses EVL tail folding. 26 of the 29 RV64
kernels that vectorized are blocked by this. The fix belongs in the Alive2
core (5.D).

## 4.D Vectors of pointers (both targets)

Gather and scatter kernels (`masked.gather`, `masked.scatter`) are rejected
("only vectors of integers, half, bfloat, float, and double are supported").
RV64 already lifts RVV indexed loads and stores; only the IR-side type check
blocks them.

## 4.E Fast-math FP reductions (both targets)

`vector.reduce.fadd` with `reassoc` is rejected on purpose on RV64 ("unordered
floating-point reductions are not supported"), because the rounded result
depends on the order of evaluation. AArch64 has the same problem with
`FADDP`. Supporting this needs Alive2 semantics (5.H).

## 4.F Longer term

- Vector FP is expensive for the solver even outside loops (5.F).

# Part 5: Changes to Alive2 Core

These items can't be fixed in `backend_tv/` or `tools/backend-tv.cpp`; they
need changes to Alive2 itself (`ir/`, `smt/`, `llvm_util/`, `tools/transform.cpp`,
and so on). Per AGENTS.md, check with the user before starting any of
them. Soundness holes come first, then the rest ordered by how much they
unblock; for the FP16 work, 5.F and 5.H matter most.

Asm mode is the target-side memory and value semantics that backend-tv turns
on with `config::tgt_is_asm`: `Transform::preprocess` sets `FnAttrs::Asm` on
the target, and `isAsmMode()` checks it. 5.A–5.C and 5.L come from an
asm-mode audit (2026-12-08; reproducers re-run 2026-12-15). In its
reproducers the `.ll` file is the source and the `.s` file is handwritten
target assembly:

```sh
# or -mtriple=aarch64-unknown-linux-gnu
build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
  --asm-input=X.s X.ll
```

A call in an `--asm-input` file is matched to the source by debug line:
`.file 1 "foo.ll"` declares the file, and `.loc 1 N 0` comes just before the
call, where N is the call's 1-based instruction index in the source function.

## 5.A Asm mode: a returned stack pointer's offset is unconstrained

False approval. `Pointer::refined` in asm mode compares local blocks with
`at_least_same_offseting(p1l, p2l, /*any_stack=*/true)`, which is just `true`
for stack blocks: it drops the block-size and offset equality that non-asm
mode requires. So any pointer derived from the target's stack refines a
returned source alloca, even one far outside the frame. The caller can see
the difference by comparing the returned address, for example against a live
global's address.

```llvm
; lp4.ll                                # lp4.s (RV64)
define ptr @f() {                       f:
  %a = alloca i64                         addi a0, sp, 2000
  ret ptr %a                              ret
}
```

This verifies. So do `li t0, ±100000; add a0, sp, t0`; `li a0, 12345` is
rejected. In plain alive-tv, `src` returning `%a` against `tgt` returning
`getelementptr i8, ptr %a, i64 100000` is a value mismatch, but verifies with
`--tgt-is-asm`.

## 5.B Calls: local memory passed to a callee is neither compared nor havocked

False approvals. They reproduce in plain alive-tv, with or without
`--tgt-is-asm`, but backend-tv hits them often, because codegen regularly
passes stack slots to callees.

- **The callee's view isn't compared.** `FnCallInput::refinedBy` compares
  pointer arguments with `Pointer::fninputRefined`, which looks at the
  pointee's contents only for `byval` arguments, and memory with
  `Memory::refined`, which covers non-local blocks only. So a local passed to
  a callee can hold different contents in source and target. This verifies
  even though `g` sees 6 instead of 5:
  ```llvm
  declare i64 @g(ptr)
  define i64 @src() {                     define i64 @tgt() {
    %a = alloca i64                         %a = alloca i64
    store i64 5, ptr %a                     store i64 6, ptr %a
    %r = call i64 @g(ptr %a)                %r = call i64 @g(ptr %a)
    ret i64 %r                              ret i64 %r
  }                                       }
  ```
  The backend-tv form: the source stores 5 to an alloca and passes it to
  `g`, and the asm stores 6 (`li t0, 6; sd t0, 0(sp); mv a0, sp; call g`).
- **Callee writes to escaped locals aren't modeled.** `Memory::mkCallState`
  havocs non-local memory only (`TODO: handle havoc of local blocks`), so a
  local passed to a callee is assumed unchanged after the call. This
  verifies:
  ```llvm
  declare void @g(ptr)
  define i64 @src() {                     define i64 @tgt() {
    %a = alloca i64                         %a = alloca i64
    store i64 5, ptr %a                     store i64 5, ptr %a
    call void @g(ptr %a)                    call void @g(ptr %a)
    %v = load i64, ptr %a                   ret i64 5
    ret i64 %v                            }
  }
  ```
  The backend-tv form: the asm keeps the argument `x` in the slot it hands
  to `g`, and reloads it after the call (`sd a0, 0(sp); mv a0, sp; call g;
  ld a0, 0(sp)`) against a source that returns `%x`.
- **A returned `malloc` block's contents aren't compared.** `src` storing
  `i64 0` and `tgt` storing `i64 1` to a `malloc(8)` block that each
  returns verifies. There is no backend-tv reproducer yet.

## 5.C Asm mode rejects correct code

- **Alignment inference makes correct unaligned target accesses UB.**
  `Transform::preprocess` walks the source and target CFGs in lockstep.
  For each target load or store, it raises the alignment to the minimum
  alignment of source accesses of the same width in the matching block,
  without checking that the target uses the same address. On AArch64,
  `ldur w0, [x0, #1]; ret` against a source that builds the same value from
  two `align 4` loads at `%p` and `%p+4` is rejected: "Source is more defined
  than target". The lifter emits `align 1`, but Alive2's printed target has
  `align 4`. With the second source load at `align 1`, it verifies.
  This also happens when llc expands an `align 1` `memcpy`, `memset` or
  `memcmp` in a function that has another, aligned, access of the same width.
  Seen in the 2026-12-26 AArch64 run in `MemCpyOpt/form-memset.ll:test3`,
  `DeadStoreElimination/OverwriteStoreBegin.ll:write0to7_2`,
  `SROA/vector-promotion.ll:test4`, and
  `InstCombine/memcmp-constant-fold.ll:memcmp_4bytes_one_unaligned_i8`.
  This one fails only on AArch64:
  ```llvm
  define void @f(ptr %p) {
    store i32 0, ptr %p, align 4
    %q = getelementptr i8, ptr %p, i64 4
    call void @llvm.memset.p0.i64(ptr align 1 %q, i8 0, i64 11, i1 false)
    ret void
  }
  ```
  An alignment can also come from an access to a local. This fails on AArch64,
  and on RV64 with `--global-isel` (`SROA/readonlynocapture.ll:memcpyed`):
  ```llvm
  define i32 @f(ptr %p) {
    %a = alloca i32
    call void @llvm.memcpy.p0.p0.i64(ptr align 4 %a, ptr align 1 %p, i64 4,
                                     i1 false)
    %r = load i32, ptr %a, align 4
    ret i32 %r
  }
  ```
  Successors are also paired by position (`src_bb->targets()` zipped with
  `tgt_bb->targets()`), which can pair unrelated blocks when the CFGs differ.

## 5.D VP/EVL intrinsics (4.C, 1.D)

Alive2 treats these as unknown calls, so the loop vectorizer's EVL
tail-folded loops, the usual shape of RVV loops, end in "failed-to-prove":

- `experimental.get.vector.length`
- the `vp.*` and `experimental.vp.*` intrinsics, except `vp.merge` and
  `vp.{s,u}{div,rem}`; 5.G ranks the most common. Reductions such as
  `vp.reduce.fadd` are also affected

`get.vector.length` is the tricky one. LangRef makes it nondeterministic:
- 0 when `%cnt` is 0, otherwise at least
  `ceil(%cnt / ceil(%cnt / %max_lanes))`
- at most `%max_lanes`
- non-increasing from one loop iteration to the next

Dropping the non-increasing rule would make the source too permissive, and
so would approve too much.

## 5.E `noalias` parameters and `!tbaa.struct` (4.B, 1.C)

Alive2's IR translation rejects both, which is why backend-tv strips them
from the source (1.C). The `ParamAttrs::NoAlias`
flag exists but has no semantics for parameters. Giving it a meaning would
let backend-tv keep the facts and check codegen that relies on them.

## 5.F Solver scalability (1.F, 3.B, 3.C, 4.F)

- These time out on both targets: `mul i128`, `smul.with.overflow.i64`,
  and a 16-byte align-1 `memcpy` (on RV64 it ran out of memory at 300 s).
  So does a struct-copy `memcpy`.
- On RV64, `double` `sqrt`, `half` arithmetic, and `lround` need more than
  30 s but finish within 300 s. `<2 x i64>` `sdiv`, `fptosi`/`sqrt`/`fma` on
  small FP vectors, and several scalable FP operations time out at 30 s.
- AArch64 `double` `sqrt` times out at 60 s. 8-lane `half` arithmetic and vector
  FMA/FDIV/FSQRT time out at 300 s, 4-lane `half` arithmetic is usually too
  slow, and even 4-lane `float` FADD/FMUL take minutes.
- `smul.fix.sat`, even on one `i16`, times out in plain alive-tv against
  an equivalent expansion, so `SQDMULH`/`SQDMULL` can't be tested.
- In asm mode, a load from memory that an unknown call may have written times
  out, even when source and target are identical. This one gets no answer in
  170 s with `build/alive-tv --tgt-is-asm`, but verifies at once without
  `--tgt-is-asm`, or without the call:
  ```llvm
  declare void @g(ptr)
  define i8 @src(ptr %p) {                define i8 @tgt(ptr %p) {
    call void @g(ptr %p)                    call void @g(ptr %p)
    %v = load i8, ptr %p                    %v = load i8, ptr %p, align 1
    ret i8 %v                               ret i8 %v
  }                                       }
  ```

A cheaper encoding of FP operations, or of NaN propagation, would help most.

## 5.G Other intrinsics and library calls Alive2 doesn't model (1.D)

These are lifted fine, but Alive2 treats them as unknown calls in the source,
so the answer is always "failed-to-prove":

- generic vector intrinsics: `stepvector`, and those in the table below
- FP reductions (5.H)
- target intrinsics (`llvm.riscv.*` except `orc.b`, `llvm.aarch64.*`)
- `returnaddress`, `frameaddress`, `stacksave`/`stackrestore`
- libm calls

### Most common in the RV64 run

Ranked from the 2026-12-21 RV64 run (`logs-rv64/`, 176,174 functions), in
which 17,786 functions ended in "failed-to-prove" with at least one unknown
call listed as an approximation. For 17,128 of them it was the only one.
These are the most common ones still unmodeled. Type overloads are merged,
and so are RVV masked and unmasked forms.

- **Blocked**: functions where the intrinsic is reported
- **Sole**: those where it is the only blocker reported. For math
  intrinsics this includes functions where the matching libcall (e.g.
  `pow`) is also unknown, so both would need support.

| # | Intrinsic | Blocked | Sole | Test files |
|--:|---|--:|--:|--:|
| 1 | `llvm.riscv.vloxei` | 506 | 506 | 7 |
| 2 | `llvm.riscv.vluxei` | 506 | 505 | 11 |
| 3 | `llvm.riscv.vadd` | 483 | 267 | 17 |
| 4 | `llvm.vp.load` | 311 | 268 | 21 |
| 5 | `llvm.experimental.vp.strided.load` | 253 | 253 | 7 |
| 6 | `llvm.riscv.vsoxei` | 224 | 224 | 4 |
| 7 | `llvm.riscv.vsuxei` | 222 | 222 | 4 |
| 8 | `llvm.type.test` (rejected, see 5.O) | 201 | 201 | 105 |
| 9 | `llvm.masked.load` | 169 | 155 | 27 |
| 10 | `llvm.riscv.vle` | 160 | 143 | 15 |
| 11 | `llvm.riscv.vsub` | 158 | 155 | 8 |
| 12 | `llvm.riscv.vsetvli` | 157 | 121 | 10 |
| 13 | `llvm.ldexp` | 156 | 138 | 15 |
| 14 | `llvm.riscv.vrgather.vx` | 152 | 150 | 4 |
| 15 | `llvm.vector.insert` | 145 | 136 | 12 |
| 16 | `llvm.vector.extract` | 143 | 129 | 15 |
| 17 | `llvm.riscv.vmerge` | 142 | 100 | 11 |
| 18 | `llvm.experimental.vp.reverse` | 140 | 125 | 11 |
| 19 | `llvm.riscv.vsll` | 139 | 136 | 7 |
| 20 | `llvm.riscv.vlse` | 138 | 137 | 8 |
| 21 | `llvm.riscv.vand` | 138 | 135 | 8 |
| 22 | `llvm.riscv.vsadd` | 138 | 135 | 8 |
| 23 | `llvm.riscv.vor` | 134 | 131 | 4 |
| 24 | `llvm.riscv.vsaddu` | 134 | 131 | 4 |
| 25 | `llvm.riscv.vxor` | 134 | 131 | 4 |
| 26 | `llvm.riscv.vmsge` | 133 | 133 | 2 |
| 27 | `llvm.riscv.vsra` | 132 | 129 | 3 |
| 28 | `llvm.riscv.vsrl` | 132 | 129 | 3 |
| 29 | `llvm.riscv.vmsgeu` | 131 | 131 | 1 |
| 30 | `llvm.riscv.vror` | 131 | 128 | 2 |
| 31 | `llvm.pow` | 131 | 82 | 21 |
| 32 | `llvm.riscv.vrol` | 130 | 128 | 2 |
| 33 | `llvm.riscv.vslideup` | 130 | 126 | 10 |
| 34 | `llvm.riscv.vslidedown` | 127 | 123 | 7 |
| 35 | `llvm.vp.store` | 125 | 118 | 12 |

- 1,352 functions are blocked only by VP intrinsics (5.D). This and the table
  leave out the 638 blocked only by `vp.{s,u}{div,rem}`, which are now modeled.
  Those with elements wider than `i8` tend to time out instead.
- `llvm.riscv.*` accounts for 12,182 functions, spread over 208 intrinsics.
- Not in the table: 2,513 functions, almost all RVV segment loads, that are
  rejected on calls using `riscv.vector.tuple` (2.B). They need that type as
  well as the intrinsics.
- The counts are upper bounds: Alive2 only lists approximations that affected
  the counterexample it found, and a function may still time out or hit
  another blocker once the intrinsic is modeled.

### Most common in the AArch64 run

Ranked from the 2026-12-21 AArch64 run (`logs-aarch64/`, 165,307 functions),
in which 4,417 functions ended in "failed-to-prove" with at least one unknown
call. Another 750 were rejected on an unsupported intrinsic. These are the top
40 of 277 intrinsics; the columns are as in the RV64 table.

| # | Intrinsic | Blocked | Sole | Test files |
|--:|---|--:|--:|--:|
| 1 | `llvm.type.test` (rejected) | 201 | 201 | 105 |
| 2 | `llvm.ldexp` | 149 | 127 | 16 |
| 3 | `llvm.aarch64.neon.smull` | 136 | 136 | 10 |
| 4 | `llvm.pow` | 127 | 83 | 23 |
| 5 | `llvm.aarch64.neon.umull` | 126 | 126 | 10 |
| 6 | `llvm.aarch64.neon.sqdmull` | 102 | 49 | 7 |
| 7 | `llvm.aarch64.neon.sabd` | 99 | 99 | 7 |
| 8 | `llvm.aarch64.neon.uabd` | 78 | 77 | 7 |
| 9 | `llvm.vector.partial.reduce.add` | 73 | 73 | 5 |
| 10 | `llvm.aarch64.neon.sqadd` | 63 | 11 | 12 |
| 11 | `llvm.experimental.constrained.frem` (rejected) | 57 | 57 | 14 |
| 12 | `llvm.aarch64.neon.fcvtzs` | 57 | 24 | 5 |
| 13 | `llvm.experimental.noalias.scope.decl` (rejected) | 56 | 56 | 20 |
| 14 | `llvm.aarch64.neon.sqsub` | 56 | 10 | 9 |
| 15 | `llvm.aarch64.neon.sqrdmulh` | 52 | 18 | 4 |
| 16 | `llvm.aarch64.neon.srshl` | 47 | 35 | 2 |
| 17 | `llvm.convert.from.arbitrary.fp` (rejected) | 44 | 44 | 2 |
| 18 | `llvm.vector.reduce.fadd` | 44 | 44 | 12 |
| 19 | `llvm.aarch64.neon.urshl` | 44 | 32 | 3 |
| 20 | `llvm.masked.load` | 44 | 31 | 15 |
| 21 | `llvm.type.checked.load` (rejected) | 41 | 41 | 29 |
| 22 | `llvm.vector.extract` | 39 | 39 | 6 |
| 23 | `llvm.aarch64.neon.st2` | 39 | 34 | 7 |
| 24 | `llvm.experimental.convergence.entry` (rejected) | 38 | 38 | 21 |
| 25 | `llvm.experimental.memset.pattern` | 37 | 37 | 9 |
| 26 | `llvm.cos` | 37 | 31 | 16 |
| 27 | `llvm.aarch64.neon.sshl` | 35 | 34 | 2 |
| 28 | `llvm.launder.invariant.group` | 34 | 34 | 16 |
| 29 | `llvm.powi` | 33 | 31 | 7 |
| 30 | `llvm.aarch64.neon.st2lane` | 32 | 32 | 4 |
| 31 | `llvm.aarch64.neon.st3` | 32 | 30 | 4 |
| 32 | `llvm.aarch64.neon.st4` | 32 | 30 | 5 |
| 33 | `llvm.aarch64.neon.st3lane` | 30 | 30 | 3 |
| 34 | `llvm.aarch64.neon.st4lane` | 30 | 30 | 3 |
| 35 | `llvm.assume` with operand bundles (rejected) | 30 | 30 | 11 |
| 36 | `llvm.vector.shuffle` | 29 | 29 | 3 |
| 37 | `llvm.masked.store` | 29 | 17 | 11 |
| 38 | `llvm.experimental.widenable.condition` | 28 | 28 | 6 |
| 39 | `llvm.aarch64.neon.srhadd` | 27 | 27 | 5 |
| 40 | `llvm.exp10` | 27 | 27 | 3 |

- `llvm.aarch64.*` accounts for 2,210 functions, spread over 140 intrinsics.
  `smull`, `umull`, `sabd` and `uabd` block about 440 of them, nearly always
  as the only blocker, and need only simple integer semantics.
- 1,187 of the 4,417 are blocked only by library calls (`strnlen`, `wcslen`,
  `memchr`, ...), not intrinsics.
- 11,022 functions are rejected earlier for scalable vectors, so the
  intrinsics they need aren't counted.
- As for RV64, the counts are upper bounds.

## 5.H FP reductions (4.E, 1.D)

Alive2 treats `vector.reduce.fadd` and `vector.reduce.fmul` as unknown
calls, ordered or not, even with `fast` and on `<4 x half>`. So reductions
that llc lowers to `faddp` always end in "failed-to-prove".

- Ordered reductions need only the sequential semantics.
- With `reassoc`, they need semantics that allow any order of association.

## 5.I FP exceptions (1.F)

Neither side models FP exception flags or traps. Modeling them would let
backend-tv accept the constrained intrinsics it now rejects for this reason
(1.F), and would catch miscompiles that change only which exceptions are
raised.

## 5.J `sret` on the source function (1.B)

Rejected by Alive2's IR translation: plain `alive-tv` reports an Alive2
error on `define void @f(ptr sret([4 x i64]) %p)`.

## 5.K Checking several VLENs (2.C)

Alive2 checks scalable vectors at one concrete vscale
(`config::vscale_value`, set by `--single-vscale`). Checking several VLENs
in one run needs a symbolic vscale in the core; the alternative is for
backend-tv to run once per VLEN.

## 5.L Asm-mode audit: unresolved cases

These timed out (once even with a 10-minute SMT limit), so it is unknown
whether asm mode handles them correctly:
- the source stores an alloca's address to argument memory, and the target
  stores an SP-derived address
- the source returns `ptrtoint` of an alloca, and the target returns an
  SP-derived integer

## 5.M Large arrays (1.F)

`llvm_type2alive` rejects array types with more than 100 × 1024 elements
(`llvm_util/utils.cpp`), and constant aggregates are translated element by
element, so a large read-only global can't be used. backend-tv lifts
`.zero`/`.space`/`.fill` runs as `[N x i8]` arrays, so for zero-filled runs
a cheaper encoding of `zeroinitializer` would be enough.

## 5.N Crashes and SMT errors on valid input

The crash reproducers are `queue_of_bugs/alive2-crash-*.ll`; each crashes
plain `build/alive-tv <file>`.

- **`allockind("alloc")` without `allocsize`**
  (`alive2-crash-allockind-no-allocsize.ll`). The returned block seems to
  have no valid size expression. When a counterexample is printed,
  `Memory::print` evaluates it and fails
  `smt/expr.cpp:134 isValid()`; otherwise the result is "ERROR: Invalid
  expr". This is behind most of the ~25 "Invalid expr" results in each run
  (strdup/strndup, custom allocators in DeadStoreElimination, e.g.
  `Transforms/DeadStoreElimination/zeroed-missing.ll`), and the crash in
  `InstCombine/malloc-free-mismatched.ll:no_family` and
  `malloc-free.ll:indirect_alloc_cmp`.
- **Only the target's calls return `noalias`**
  (`alive2-crash-call-noalias-mismatch.ll`). With two calls,
  `FunctionExpr::add` fails its assertion (`smt/exprs.cpp:249`) in
  `mkLocalDisjAddrAxioms`, from `mkFnRet`. With one call the result is
  "ERROR: Invalid expr", probably the same bug.
- Not yet reduced: "SMT Error: unclassified exception" (5 AArch64
  functions, in SLPVectorizer tests and `InstCombine/fmul-sqrt.ll`).
- **`sitofp` from `i1` and `fptosi` to `i1`**, scalar or vector, give "SMT
  Error: invalid extract application" (66 RV64 and 6 AArch64 functions in the
  2026-12-26 runs). `uitofp` from `i1` is fine. Both failing cases use
  `expr::sint2fp` on a 1-bit value (`fptosi` uses it for its overflow check),
  so Z3's signed conversion from a 1-bit bitvector is the likely culprit; Z3
  bug 24 in `BugList.md` is a crash in the same conversion. Converting via a
  wider integer would probably avoid it (not tried). Plain `build/alive-tv`
  fails on:
  ```llvm
  define float @src(i1 %x) {
    %r = sitofp i1 %x to float
    ret float %r
  }
  define float @tgt(i1 %x) {
    %r = sitofp i1 %x to float
    ret float %r
  }
  ```

## 5.O IR that Alive2's translation rejects or loses

Seen in the 2026-12-15 AArch64 run:

- **Byte types** (`b8`, `b16`, `b32`, `b64`, `b128`, and odd widths):
  "Unsupported type: b32" and so on, 379 functions (`bitextract`/
  `bitinsert`, GVN byte conversions).
- **Metadata kinds** that `llvm2alive.cpp` rejects ("Unsupported metadata:
  N", 845 functions). By kind: `!callsite` (161), custom (non-fixed) kinds
  (159), `!invariant.load` (71), `!memprof` (66), `!invariant.group` (64),
  `!fpmath` (60), `!annotation` (58), `!llvm.access.group` (45),
  `!mem.cache_hint` (34), `!make.implicit` (26), `!alloc_token` (21),
  `!nofpclass` (20), `!captures` (12), `!callee_type` (10),
  `!pcsections`, `!mmra`, `!DIAssignID`, `!noalias.addrspace`,
  `!inline_history`, `!llvm.mem.parallel_loop_access`, `!nofreeobj`,
  `!call_target`. Most of these could be dropped rather than rejected.
- **Metadata-typed arguments**: "Unsupported type: metadata" (589
  functions). These come from constrained intrinsics with no non-strict
  model (`constrained.frem`, `powi`, `sin`, `cos`, ...; constrained
  `fadd`/`fptosi`/`fptrunc` with default modes do verify),
  `llvm.type.test`/`type.checked.load`/`public.type.test`,
  `llvm.read_register`/`write_register`, `llvm.convert.to/from.arbitrary.fp`,
  and `llvm.allow.runtime.check`/`allow.ubsan.check`. The message is
  misleading: it is the intrinsic that isn't supported.
- **Lost facts** (false alarms, "Source is more defined than target"):
  - a `range(...)` attribute on a call argument seems to be dropped. For
    8 ≤ len ≤ 16, llc emits two overlapping 8-byte stores, which is correct
    (`PreISelIntrinsicLowering/AArch64/bounded-memset.ll:range_min_8`). Fails
    on AArch64, and times out on RV64.
    ```llvm
    define void @f(ptr %p, i64 %n) {
      call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 range(i64 8, 17) %n,
                                    i1 false)
      ret void
    }
    ```
  - `speculatable` on a callee isn't honored, so llc hoisting the call out
    of a branch is a false alarm (`SimplifyCFG/speculate-call.ll`,
    `fold-branching-into-predecessor.ll`). This fails only on AArch64:
    ```llvm
    declare i32 @g() speculatable memory(none)
    define i32 @f(i1 %c) {
      br i1 %c, label %a, label %b
    a:
      %v = call i32 @g()
      br label %b
    b:
      %r = phi i32 [ %v, %a ], [ 0, %0 ]
      ret i32 %r
    }
    ```
- **Storing `undef`** (false alarms, "Mismatch in memory"): llc drops the store,
  but Alive2 doesn't accept the old contents of memory as a value of the undef.
  - `store i7 undef`: Alive2 expects the byte's top bit to be zero afterwards
    (`InstCombine/store.ll:store_of_nonbyte_undef`). `store i8 undef` verifies.
    ```llvm
    define void @f(ptr %p) {
      store i7 undef, ptr %p
      ret void
    }
    ```
  - `memset` with an undef byte, for more than one byte
    (`InstCombine/memset.ll:memset_undef`). If the undef is one value that all
    the bytes share, dropping the `memset` would be wrong; LangRef should
    settle that before this is fixed.
    ```llvm
    define void @f(ptr %p) {
      call void @llvm.memset.p0.i64(ptr %p, i8 undef, i64 2, i1 false)
      ret void
    }
    ```
- **`memory(...)` on a `memcpy` call is ignored** (false alarm, "Mismatch in
  memory"). llc drops a `memcpy` that claims not to write memory, but Alive2
  still does the copy (`MemCpyOpt/memcpy.ll:memcpy_memory_none`, and
  `memcpy-to-memset.ll:test_i32x3_memory_read` with `memory(read)`). The solver
  can need more than 15 s.
  ```llvm
  define void @f(ptr %d, ptr %s, i64 %n) {
    call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 %n, i1 false) memory(none)
    ret void
  }
  ```
- **Returning either a stack pointer or a small integer constant** (false
  alarm, "Value mismatch"). Asm mode normally accepts any returned stack
  pointer (5.A), but not when the pointer is merged with one that isn't based
  on a block (`InferAddressSpaces/NVPTX/nullptr.ll:pr171890`). It verifies with
  `ptr null` or a pointer argument in place of `%n`.
  ```llvm
  define ptr @f(i1 %c) {
    %a = alloca i16, align 2
    %n = getelementptr i8, ptr null, i64 1
    %r = select i1 %c, ptr %a, ptr %n
    ret ptr %r
  }
  ```
- **Minimum `llvm.objectsize` of a pointer that may be out of bounds** ("Value
  mismatch", AArch64 only). LLVM folds this to 3. Alive2 says that it's 0 when
  the offset is -10. LLVM may be the one that's wrong: its test has "FIXME: Is
  3 really correct for %objsize_min here?"
  (`LowerConstantIntrinsics/builtin-object-size-idxsize.ll`).
  ```llvm
  define i64 @f(i1 %c) {
    %a = alloca [5 x i8]
    %o = select i1 %c, i64 2, i64 -10
    %p = getelementptr i8, ptr %a, i64 %o
    %r = call i64 @llvm.objectsize.i64.p0(ptr %p, i1 true, i1 true, i1 false)
    ret i64 %r
  }
  ```

## 5.P Asm mode: loading a pointer from mismatched pointer bytes gives the wrong address

False alarms and false approvals. When every byte loaded by a `ptr` load is
a pointer byte, the load returns the pointer that the first byte came from,
even if the bytes come from different pointers or are in the wrong order.
In asm mode the result should be the address that the bytes spell out, which
is what an integer load of the same bytes gives.

The cause is the pointer case of the code in `ir/memory.cpp` that turns
loaded bytes into a value. It checks that the bytes line up
(`byte_offset_np`), but only uses that to make the result poison. That's
right for LLVM IR, but asm mode then sets `non_poison = true`, which discards
the check and keeps the first byte's pointer. A likely fix (not tried) is to
use the address assembled from the bytes (`int_cast_offset`) in asm mode when
they don't line up, as already happens when some byte isn't a pointer byte.

The smallest test, `ld_split_min.ll`. The bad bytes are in the caller's
memory:

```llvm
define i64 @src(ptr %s) {
  %r = load i64, ptr %s, align 1
  ret i64 %r
}

define i64 @tgt(ptr %s) {
  %q = load ptr, ptr %s, align 1
  %r = ptrtoint ptr %q to i64
  ret i64 %r
}
```

`ld_split.ll` doesn't depend on the initial memory. It stores two pointers
side by side and loads across the boundary between them (pointers are 16 bits
to keep the counterexample small):

```llvm
target datalayout = "e-p:16:16:16"
define ptr @src(ptr %p, ptr %p2) {
  %s = alloca [4 x i8], align 2
  %s1 = getelementptr i8, ptr %s, i16 1
  %s2 = getelementptr i8, ptr %s, i16 2
  store ptr %p, ptr %s
  store ptr %p2, ptr %s2
  %a = load i16, ptr %s1, align 1
  %q = inttoptr i16 %a to ptr
  ret ptr %q
}
define ptr @tgt(ptr %p, ptr %p2) {
  %s = alloca [4 x i8], align 2
  %s1 = getelementptr i8, ptr %s, i16 1
  %s2 = getelementptr i8, ptr %s, i16 2
  store ptr %p, ptr %s
  store ptr %p2, ptr %s2
  %q = load ptr, ptr %s1, align 1
  ret ptr %q
}
```

Both should verify with `build/alive-tv --tgt-is-asm <file>`, but give
"Value mismatch". Without `--tgt-is-asm` they are correctly rejected, since
the target's load is poison.

It also approves wrong code. This target verifies against a source that does
the same stores and returns `%s`, although it returns half of one copy of
`%s` followed by half of the other:

```llvm
define ptr @tgt(ptr %s) {
  %s4 = getelementptr i8, ptr %s, i64 4
  %s8 = getelementptr i8, ptr %s, i64 8
  store ptr %s, ptr %s, align 1
  store ptr %s, ptr %s8, align 1
  %q = load ptr, ptr %s4, align 1
  ret ptr %q
}
```

With the last load done as `load i64` and `inttoptr`, it is rejected.

Until this is fixed, backend-tv can't replace an `i64` load that feeds an
`inttoptr` with a `ptr` load. `inttoptr` makes Alive2 slow, and loads feed
nearly all of the `inttoptr` instructions (not counting constant expressions)
still left in the lifted code for our tests. Loading a `ptr` is also one of
the possible fixes for 1.A item 4.
