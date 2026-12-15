# backend-tv: missing and incomplete support

Two surveys, both from 2026-12-08 on the `arm-tv` branch, brought up to date
on 2026-12-13 by re-running the reproducers below and reading the commits
since.

**AArch64** was surveyed with `ENABLE_ASLP=OFF`, so everything here is about
the classic lifter. Method:

- compared the ~1450 opcodes the lifter handles against LLVM's
  `AArch64GenInstrInfo.inc`
- read the ABI and support-check code
- ran backend-tv one file at a time on about 225 small probe functions (no lit
  runs)

**RV64** method:

- ran the preprocessor over the `riscv2llvm*.cpp` files so that the opcode
  macros expand, then compared the case labels against LLVM's
  `RISCVGenInstrInfo.inc`, keeping only the extensions in RVA23U64 or close
  to it
- read the ABI, support-check, and RVV code
- ran backend-tv on about 250 probe functions, with `-smt-to=30000`, and
  re-ran the timeouts at 300 s. Also ran 33 of them on AArch64 to sort
  shared problems from target-specific ones, and re-ran the soundness
  reproducers in `tests/riscv-tv/soundness`

The document has four parts: problems shared by both targets, then
RV64-only, then AArch64-only, then a work plan for supporting autovectorized
code, which draws on the other three. Within each section, items are ordered
by how much they matter for verifying code that `llc` actually emits.

# Part 1: Shared by both targets

## 1.A Bugs and soundness holes

1. **Calls are matched to source calls via debug line info.** When codegen
   merges calls (tail merging, or a switch whose cases all call the same
   function), the merged call gets line 0 and debug info can't say which
   source call it came from.

   Done (2026-12-12):
   - Source instructions are numbered from 1, so line 0 means "unknown".
     Before, line 0 named the first source instruction: a merged call
     either failed to lift, or silently took the attributes of an unrelated
     first call (a false alarm on RV64, an Alive2 crash on AArch64).
   - When debug info doesn't name a call to the same callee,
     `findSourceCall` collects every source call the asm call could have
     come from. If they agree on everything the lifter reads from a source
     call (type, calling convention, and the extension, `sret`, `inreg`,
     `noreturn` and `memory` attributes), it uses any one of them.
     Otherwise it stops with an error. The GAPS reproducer and the AArch64
     8-case switch (`madd` + `bl g`) now verify (`tests/*/calls/merged-*`).
   - The AArch64 lifter now copies a call site's `memory(...)` attribute
     onto the lifted call, as RV64 already did. Without it, a source call
     with `memory(none)` crashed Alive2 (`tests/*/calls/call-memory-none`).

   Remains:
   - Merged calls whose candidates disagree are still rejected, e.g.
     `call @g(i8 signext %a)` merged with `call @g(i8 %b)`.
   - A merged indirect call is rejected if the function also makes any
     direct call, because a direct call can be emitted as an indirect one
     through the GOT.
   - If either case turns out to matter: give every call with the same
     facts the same line number and make the column unique. LLVM keeps the
     line when it merges two locations on the same line.

2. **Realigned frames give false alarms.** An over-aligned alloca makes the
   prologue realign SP (AArch64 `and sp, x9, #-64`, RV64 `andi sp`). The
   lifted SP then comes from an integer and has no provenance, so passing a
   stack address to a callee is UB in the target. Both targets report
   "Source is more defined than target":
   ```llvm
   declare void @g(ptr)
   define void @f() {
     %p = alloca i32, align 64
     call void @g(ptr %p)
     ret void
   }
   ```

3. **Optimizing the target deletes loads that would fault.** Lifted loads are
   ordinary LLVM loads, and O3 runs before the comparison, so a load whose
   result is unused disappears. `ld zero, 0(a0)` then validates even when
   `a0` is null. This is still a false approval
   (`tests/riscv-tv/soundness/dead-load`). The code is shared; only RV64 was
   tested.

4. **Data emitted into sections was laid out wrong.** Fixed 2026-12-13
   (`global-align` and `global-layout` now get counterexamples):
   - an alignment directive inside a global now emits its padding bytes,
     or is rejected when the global's own alignment doesn't determine them
   - globals are lifted as packed LLVM structs, so a pointer at an
     unaligned offset stays where the assembly put it. This also makes
     packed source globals such as `<{ i8, ptr }>` verifiable; before, they
     failed Alive2's source/target size check.

   Remaining: as a stopgap, symbolic values narrower than a pointer are rejected
   (`global-width`). See `tests/riscv-tv/soundness/README.md`.
   Symbolic data of the form `sym+c` and `sym-c` is now lifted with its
   offset; any other expression is rejected.

## 1.B ABI / calling convention

- **Aggregates:** struct and array arguments and returns are rejected, both in
  the function being verified and at call sites. That covers Clang's
  `[2 x i64]` small structs and HFA `[4 x float]`.
- **Pass-by-reference:** `byval` is rejected; `sret` on the source function is
  rejected (by Alive2's own IR translation).
- **Varargs:** definitions and calls are rejected, as is `va_arg`.
- **FP types:** `fp128` is rejected on both targets. AArch64 accepts `half`
  and `bfloat`, scalar and in 8- and 16-byte vectors. RV64 accepts scalar
  `half` (see 2.B) and scalar `bfloat`: at
  RVA23U64, llc promotes `bfloat` to f32 and calls `__truncsfbf2` or
  `__truncdfbf2` for `fptrunc`, which are modeled on compiler-rt; with
  Zfbfmin it uses `fcvt.bf16.s` and `fcvt.s.bf16` (see 2.D). Vectors of
  `bfloat` are rejected on RV64 unless the function has Zvfbfmin (through
  `"target-features"`): without it llc splits them into scalars.
- **Vectors of pointers** are rejected on both targets, so `masked.gather` and
  `masked.scatter` can't be verified.
- **Stack arguments:** incoming stack arguments capped at 32 slots (256 bytes,
  `numStackSlots`).
- **Target configuration is hard-coded:** triple, data layout, CPU, and
  features (`tools/backend-tv.cpp`), overriding the input's triple. The
  `TargetMachine` always uses the static relocation model and the default
  code model, so the `"PIC Level"` and `"Code Model"` module flags are
  silently ignored (on RV64, both still give `lui`/`ld`). PIC code and other
  code models are never exercised. Plan: use the input's triple and data
  layout by default, with a flag to force the default for bitcode that has no
  target info. The target-specific consequences are in 2.B and 3.B.

## 1.C IR features rejected before lifting

Atomics and fences, volatile, dynamic alloca, scalable alloca,
invoke/personality (exceptions), `llvm.thread.pointer`,
`blockaddress`/`indirectbr`, non-zero address spaces, GC/stackmap intrinsics,
hwasan, operand bundles, `llvm.debugtrap`/`llvm.ubsantrap`, and constrained FP
intrinsics whose rounding mode isn't the default.

Alive2's IR translation rejects `noalias` parameters and `!tbaa.struct`
metadata, so backend-tv strips both from the source function (2026-12-13),
along with `!tbaa`, `!noalias` and `!alias.scope`, and prints a `WARNING:`
for each kind it removes. This is sound, because it only makes the source more
defined, but the stripped facts are not checked (see 4.B).

`thread_local` variables are rejected only when the function can reach
them: directly, through a constant expression, or through another
global's initializer or an alias. An unrelated TLS variable elsewhere in
the module no longer blocks verification.

## 1.D Source intrinsics Alive2 doesn't model

These are lifted fine, but Alive2 treats them as unknown calls in the source,
so the answer is always "failed-to-prove":

- `masked.load`, `stepvector`, ordered `vector.reduce.fadd`
- `vp.load`, `vp.store`, and `experimental.get.vector.length`. This
  matters a lot for RV64: the loop vectorizer's EVL tail-folded loops, the
  usual shape of RVV loops, can't be proven (`vp.add` is fine)
- target intrinsics (`llvm.riscv.*`, `llvm.aarch64.*`)
- `returnaddress`, `frameaddress`, `stacksave`/`stackrestore`
- libm calls such as `pow`. Separately, the target module's optimizer adds
  libcall attributes the source doesn't have (`pow` gets
  `memory(errnomem: write)`).

## 1.E Backend-introduced libcalls

Any call that llc creates and the source doesn't contain fails with "global
symbol not found":

- i128 division (`__divti3`)
- i128↔FP conversions (`__floattidf`, `__fixunssfti`, `__fixsfti`,
  `__floatuntidf`)
- `frem` (`fmodf`)
- `ldexp`
- `llvm.clear_cache` (`__clear_cache` on AArch64, `__riscv_flush_icache` on
  RV64)

`sincos`/`sincosf` are handled (2026-12-12): a call to either stands for the
source's `llvm.sin` and `llvm.cos` calls, or its `llvm.sincos`, which is
split into those two before comparison.
## 1.F Other modeling gaps

- **FP environment** isn't modeled. The lifters assume the default rounding
  mode (RV64 treats `rm=dyn` as RNE), keep subnormals (AArch64 FPCR.FZ and
  FZ16 clear), assume FPCR.DN and AH are clear, and ignore exception flags. On
  AArch64 this covers FPCR/FPSR, including QC saturation updates. RV64
  allocates an `FCSR`, but no instruction can reach it (see 2.D). Code that
  would break these assumptions is rejected (2026-12-14,
  `tests/{arm,riscv}-tv/fp-env`): `MSR`/`MRS` of FPCR (so
  `llvm.set/get.rounding` and inline asm), any write or read of
  `frm`/`fflags`/`fcsr`, constrained intrinsics with a rounding mode other
  than `round.tonearest`, and a `denormal_fpenv` other than IEEE (including
  `dynamic`, and a non-IEEE mode for `float` only), and, since FP exceptions
  aren't modeled, constrained intrinsics with `fpexcept.strict` or
  `fpexcept.maytrap` (2026-12-14). The 25 tests that used `fpexcept.strict`
  only to stop llc from folding the instruction away are now asm-input
  tests that keep llc's original assembly.
- **Jump tables** are rejected, so a dense switch can't be verified.
  - AArch64 needs 13 or more dense cases at generic to get a table, and
    the error is "unsupported relocatable expression emitted into section
    '.rodata'".
    BR is otherwise always treated as a tail call.
  - RV64 got one with 16 cases. Its entries are absolute `.word .LBB…`, and
    the error is "unsupported 4-byte symbolic value emitted into section
    '.rodata'".

  Either way, support needs symbolic register contents, since the branch
  target is a value loaded from the table.
- **Solver scalability.**
  - Any function with a loop is slow or times out, because of an asm-mode
    slowdown in Alive2 (see 4.A).
  - These time out on both targets: `mul i128`, `smul.with.overflow.i64`,
    and a 16-byte align-1 `memcpy` (on RV64 it ran out of memory at 300 s).
  - On RV64, scalar `sqrt`, `half` arithmetic, and `lround` need more than
    30 s but finish within 300 s. `<2 x i64>` `sdiv`, `fptosi`/`sqrt`/`fma` on
    small FP vectors, and several scalable FP operations time out at 30 s.
  - AArch64 `sqrt` times out at 60 s.

## 1.G Tooling and code structure

- Thoroughly audit the boundary between shared / not shared code and figure
  out what we can do better.
- Thoroughly audit the code that processes data items, there's much potential
  for mischief in mixed symbolic / concrete data (see 1.A.4).
- Rig `llvm-reduce` to work as a fuzzer.
- Write a script that finds instructions the lifter handles but has no test
  for.

## 1.H Already working on both

Calls with arguments in registers and on the stack, i128 arguments, indirect
and tail calls, calls to `sym+c`, globals and constant tables (including
self-referencing initializers and `sym±c` offsets folded into address
operands, such as `:lo12:g+8` and `%lo(g+8)`), `memcpy`/`memset`/`memmove`
libcalls, `sincos`, frames larger than 2048 (and 64 KiB) bytes, stack
protectors, source-side inline asm. The stack size comes from the code
generator's `MachineFrameInfo`, recorded by a pass that runs right after
prologue/epilogue insertion. It falls back to the CFI (for `--asm-input`, and
for frames with scalable or variable-sized objects), and then to 2048 bytes.
Stored `i1` values are constrained: a hand-written store of 3 for `store i1
true` is rejected with a memory mismatch on both targets.

# Part 2: RV64 only

The target is fixed to `riscv64-unknown-linux-gnu`, `+rva23u64`, LP64D.

## 2.A Bugs and soundness holes

1. **`vset{i}vli` picks `vl` independently each time.** With AVL between
   VLMAX and 2×VLMAX, the spec lets the implementation choose `vl`, but the
   same AVL and VLMAX always give the same `vl`. The lifter lets each
   `vsetivli` choose on its own. In the target this is a false alarm
   (`tests/riscv-tv/extensions/v/vsetvli-deterministic`); in source-side
   inline asm it is a false approval
   (`tests/riscv-tv/inline-asm/vsetvli-deterministic-wrong`). Both tests are
   XFAIL. The planned fix is a shared uninterpreted function for
   speculatable pure calls.

Fixed (2026-12-13): **control running off the end of the function**, as
when RV64's llc keeps `beqz a0, .LBB0_2` pointing at an empty label at the
end for an `unreachable` block. The lifter used to reject this with
"Assembly falls through past the end of the function". Now it lifts it as a
call to an opaque function, `__backend_tv_fell_off_function_end`, so the
code verifies only where the source is UB. A plain `unreachable` would be
unsound, since the target is optimized before the comparison and the
branch to it could be folded away; a trap would wrongly match a source
trap (`tests/riscv-tv/branch/branch-to-*`, `fallthrough-*`). The lifter is
shared, so AArch64 gets this too. A final conditional branch whose untaken
path leaves the function with no block after it is still rejected with the
old error, and so is falling out of inline asm.

Fixed (2026-12-13): `unimp` (what llc emits for `llvm.trap`), `c.unimp`,
`ebreak` and `c.ebreak` are lifted as a trap followed by `unreachable`, and
any code after them is unreachable (`tests/riscv-tv/misc/trap*`,
`*-then-code`, `ebreak-wrong-branch`).

Fixed (2026-12-13): **the base register of a `%lo(sym)` operand was
ignored**, so `addi a0, zero, %lo(g)` validated as returning `@g`. Now
`lui %hi(sym)` writes a per-symbol unknown value, and every `%lo(sym)`
user asserts that its base register holds that value. `reloc-base` now
gets a counterexample, and `tests/riscv-tv/loads/hi-lo-*` cover a wrong
base register, a wrong symbol, and one `%hi` shared by two `%lo`s. The
tag ignores the offset, so a carry mismatch between `%hi(sym)` and
`%lo(sym+c)` isn't caught.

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
  - RVV tuple types (`target("riscv.vector.tuple", …)`), which are what the
    segment load/store intrinsics use
- **Half precision:** scalar `half` works (Zfhmin promotes to f32, and `+zfh`
  arithmetic lifts too). Vector `half` arithmetic needs Zvfh, which RVA23U64
  lacks: without `+zvfh` it is rejected with a clear error, and with it the
  vector FP instructions lift at SEW = 16 (`tests/riscv-tv/extensions/zvfh`).
  `vfredusum`/`vfwredusum` and `vfrsqrt7`/`vfrec7` aren't lifted at any width.

## 2.C RVV modeling

- **One VLEN per run:** VLEN = 64 × vscale (`--single-vscale`, default 2, so
  VLEN=128). Checking several VLENs waits on the multi-vscale work.
- **vtype is tracked statically.** Vector instructions are not lifted where
  vtype is unknown: after `vsetvl` (register form), after a call, and where
  paths with different settings merge.
- `vstart` isn't modeled.
- **Vector FP rounding hits unsupported CSR writes.** Plain IR such as
  `llvm.floor/ceil/round/roundeven.v4f32` makes llc emit
  `fsrmi`/`fsrm` around a conversion, and `llvm.nearbyint` emits
  `frflags`/`fsflags`. Both fail with "Unsupported instruction:
  CSRRWI/CSRRS". `trunc`, `rint`, and `lrint` don't use these, but they
  time out.

## 2.D Missing instructions (RVA23U64)

Base ISA (including `UNIMP`/`EBREAK`), Zicbop prefetches (lifted as no-ops),
Zba/Zbb/Zbs/Zicond, M, F/D/Zfhmin/Zfa (plus Zfh and Q), and the
compressed forms (uncompressed before lifting) are complete. V is complete
except for the items listed below.

### Hit by plain IR

- CSR access beyond the vector CSRs (`vl`, `vtype`, `vlenb`, `vxrm`,
  `vxsat`, `vcsr`):
  - `frm`, `fflags`, and `fcsr`: vector rounding (2.C),
    `llvm.get.rounding`, `llvm.set.rounding`
  - `cycle`, `time`, and `instret`: `llvm.readcyclecounter`

### Mostly reached via inline asm or target intrinsics

- `AUIPC`, so `lla`/`la` and every medany/PIC address computation; `JAL`
  with a link register other than `x0`
- `FENCE`, `FENCE.TSO`, `FENCE.I`, and `PAUSE` (which is a `FENCE`
  encoding)
- `LR`/`SC` and every AMO (Zaamo, Zacas, Zabha)
- `ECALL`
- `CBO.*` (Zicbom, Zicboz), `WRS.NTO/STO` (Zawrs)
- `MOP.R`/`MOP.RR`/`C.MOP` (Zimop, Zcmop), and with them the Zicfiss
  shadow-stack and Zicfilp landing-pad sequences
- RVV fault-only-first loads (`vleNff.v`, `vlsegNeNff.v`), `vfrec7.v`,
  `vfrsqrt7.v` (`vfncvt.rod.f.f.w` is lifted since 2026-12-14)

### Beyond RVA23U64

Per-function `"target-features"` do reach the assembler: RISC-V assembly
carries `.option arch, +…` for each function (and since 2026-12-14 the
lifter also parses with the function's features, as on AArch64). So
these fail later, at lifting, with "Unsupported instruction". Zbc
(`CLMUL/CLMULH/CLMULR`) and Zbkb (`BREV8`, `PACK`, `PACKH`, `PACKW`) are
lifted (2026-12-13); llc emits them from plain IR (`llvm.clmul`,
`bitreverse`, shift-and-or idioms) when a function enables the extension
(`tests/riscv-tv/extensions/zbc`, `zbkb`), and so is Zfbfmin
(`FCVT.BF16.S`, `FCVT.S.BF16`; 2026-12-14,
`tests/riscv-tv/extensions/zfbfmin`). Still missing:

- Zbkx (`XPERM4/8`)
- scalar and vector crypto (Zk*, Zvk*: AES, SHA, SM3/SM4, `VGHSH`, `VGMUL`)
- Zvbc (`VCLMUL`), Zcmp/Zcmt (push/pop, table jumps)
- (done 2026-12-14: Zvfbfmin conversions and Zvfbfwma, `tests/riscv-tv/extensions/zvfbf*`)
- vendor extensions (XThead*, XSf*, XQci, XAndes, …)

`fp128` is rejected at the IR level even though the Q instructions are lifted.

## 2.E Tooling

- There is no second, formally derived source of semantics like ASLp; the
  Sail RISC-V model would be the obvious candidate.

## 2.F Already working

RV64I/M, `llvm.trap`, `llvm.prefetch`, Zba/Zbb/Zbs, Zbc/Zbkb, Zicond, compressed
instructions, F/D/Zfhmin/Zfa (including `fli`, `fround`, `fminm`, `fcvtmod`),
and NaN-boxing checks on FP registers. FP arguments that spill to GPRs or the
stack are handled. Most of V: integer, fixed-point (`vxrm`/`vxsat`), FP,
masks, permutes, reductions, and unit-stride, strided, indexed, segment, and
whole-register memory accesses. Also Zvbb/Zvkb and Zvfhmin. Fixed and scalable
vectors are passed in RVV register groups, and `riscv_vector_cc` callee-saved
registers are checked. `vp.add`, `vector.splice`, and `interleave2` work at
the IR level. Every SP write is checked for 16-byte alignment, and every
return checks SP, ra, gp, tp, s0–s11 and fs0–fs11. Nonstandard codegen
attributes (shadow call stack, `interrupt`, `naked`, patchable entries, stack
probing, save-restore, CFI, kcfi) are rejected with clear errors.

# Part 3: AArch64 only

## 3.A Bugs and soundness holes

1. **SP alignment isn't checked at SP-based loads and stores.** It is checked
   at calls and returns, but a function that makes no call can misalign SP and
   access memory through it, which faults on Linux. The RV64 lifter already
   asserts 16-byte alignment every time SP is written; doing the same here
   would fix this.

Fixed (2026-12-14):
- **Per-function `"target-features"` and `"target-cpu"` now reach the MC
  asm parser.** llc honored them, but the lifter parsed with the default
  features only, so any instruction from an extension (`crc32b`, `udot`,
  CSSC, FP16, …) failed with "AsmParser failed". The lifter now builds its
  subtarget from the same CPU and features llc used, so these get as far as
  lifting (`tests/arm-tv/unhandled/crc-target-{features,cpu}`).

Fixed (2026-12-13):
- **SVE/scalable types no longer abort the tool.** llc used to die (exit
  134) on `llvm.vscale` and on any scalable vector it had to lower. They
  are now rejected before codegen with "scalable vectors and llvm.vscale
  are not supported on AArch64" (`tests/arm-tv/unhandled/sve-*`). Unused
  scalable arguments still get the calling convention model's message.
- **A `brk` followed by more instructions** gave "Lifted module is broken".
  The code after it is now lifted into an unreachable block, on the classic
  path and (untested, since ASLP is off here) the ASLP path
  (`tests/arm-tv/misc/brk-*`).

## 3.B ABI / calling convention

- **Returns too large for x0–x7** (e.g. `i1024`, returned via x8) are
  rejected.
- **Vector arguments:** only 8- and 16-byte vectors. `<3 x i32>`, `<2 x i8>`
  and any `<N x i1>` are rejected, so `masked.load` with a mask argument fails.
- **FP types:** `half` and `bfloat` work at default features, both scalar and
  as 4- and 8-element vectors (arguments, returns, calls, loads, stores, lane
  moves, and inline asm with `r` or `w`). Vector arithmetic on them is
  promoted to f32 lanes, and 4 lanes is usually too slow for the solver.
  Scalar FADD/FSUB/FMUL/FDIV/FNMUL, FSQRT, FCVT, FCVTXN, the FMADD family,
  FRINT*, by-element FMLA/FMLS/FMUL, vector FCVTL/FCVTN/FCVTXN and
  FMIN/FMAX, and vector FP arithmetic (`lift_vec_fp`) return exactly the
  NaN the Arm pseudocode does (FPCR.DN/AH/FZ clear). With `+fullfp16`,
  every scalar `H` form of those instructions, plus FABS, FNEG, FCMP/FCMPE,
  FCCMP/FCCMPE, FCSEL, FMIN/FMAX(NM), FMOV (register and immediate), and
  the `v4f16`/`v8f16` forms of the vector ones, are lifted (2026-12-14,
  `tests/arm-tv/fullfp16`). 8-lane `half` arithmetic and vector
  FMA/FDIV/FSQRT time out.
- **Calling conventions:** only C and fast. No `aarch64_vector_pcs` (different
  callee-saved registers), `preserve_most/all`, `swiftcc`, `tailcc`, `ghccc`.
- **Other platforms:** because of the hard-coded target (1.B), Darwin's ABI
  (packed stack args, caller-extended i8/i16, reserved x18), Windows and
  big-endian are never exercised.

## 3.C Missing instructions (base A64 + AdvSIMD)

### Hit by plain IR at `-mcpu=generic` (confirmed by probes)

Scalar FP:
- `FCVTAS/AU`, `FCVTMS/MU`, `FCVTNS/NU`, `FCVTPS/PU` (`lround`, floor+fptosi)
- fixed-point `FCVTZS`/`FCVTZU`/`SCVTF`/`UCVTF #fbits`
- `UCVTFv1i32/v1i64`, all `FCVTZU` SIMD-scalar forms
- scalar `FCMEQ/GE/GT` (`FCMEQ64` etc.)
- `FCCMPE`, `FMOV{X,D}DHighr`

Vector FP:
- `FDIV`, `FSQRT`, `FABS`, `FABD`
- `FMLA/FMLS` (vector and by element), `FMUL` by element, `FMULX`
- `FADDP` (vector and scalar pairwise; blocks `reduce.fadd`)
- all vector `FRINT*`
- vector `FCVTZS/FCVTZU/SCVTF/UCVTF`
- `FACGE/FACGT`, `FRECPE/FRECPS/FRSQRTE/FRSQRTS/FRECPX`

Saturating and rounding integer SIMD:
- `SQXTUN`
- `SQSHRN/UQSHRN/SQRSHRN/UQRSHRN/SQSHRUN/SQRSHRUN`
- `SQABS/SQNEG`, `SUQADD/USQADD`
- `SQSHL/UQSHL/SQSHLU/SQRSHL/UQRSHL`
- `SQDMULH/SQRDMULH/SQDMULL/SQDMLAL/SQDMLSL` (`smul.fix.sat` hits these)
- `SRSHL/URSHL/SRSHR/URSHR/SRSRA/URSRA`
- `SQADD/UQADD v1i8/v1i16`

Scalar integer:
- `CLS` (W/X and vector)
- `ADR`

Other:
- `LDNP`/`STNP` (non-temporal accesses)
- `XPACLRI` (`llvm.returnaddress`)

### Mostly reached via inline asm or target intrinsics

- `TBX`, `PMUL/PMULL`, `URECPE/URSQRTE`, `CMGEv1i64rz`, `CMTSTv1i64`,
  `TRN/UZP` for `.2s/.2d`, `UMOVvi64_idx0`
- `LD2/3/4` and `ST2/3/4` single-lane; `LD2R/LD3R/LD4R`
- `LD1/ST1` with 2–4 registers: only `.1d/.2d` arrangements exist, and none
  have post-index forms
- literal loads (`LDRWl/Xl/SWl/Sl/Dl/Ql`); `LDTR/STTR`
- exclusives and acquire/release (`LDXR/STXR/LDAXR/STLXR/LDAR/STLR/CLREX`),
  `DMB/DSB/ISB`
- `MRS`/`MSR` beyond NZCV: FPCR and FPSR (`llvm.get/set.rounding`),
  `TPIDR_EL0`, cycle counter (`llvm.readcyclecounter`), `MSR` pstate
  immediates
- `SYS`/`DC`/`IC`, `HLT`/`UDF`/`SVC`
- PAC beyond `PACIASP`/`AUTIASP` (treated as no-ops): `RETAA/RETAB`,
  `BRAA`/`BLRAA`, general `PACIA`/`AUTIA`

### Feature-gated (reachable with a `"target-features"` attribute)

LSE (`CAS`/`SWP`/`LDADD`…), RCPC `LDAPR`, CRC32, CSSC (`ABS/CNT/CTZ/SMAX/UMIN`
scalar), dotprod (`SDOT/UDOT/USDOT`), v8.1 `SQRDMLAH/SQRDMLSH`, FlagM
(`RMIF/SETF/CFINV`), `FRINT32/64`, FP16 `FMULX`/`FRECPE`/`FRSQRTE` and
friends (the common FP16 forms are lifted, see 3.B), BF16 `BFDOT`/`BFMLAL*`/
`BFMMLA` (`BFCVT`/`BFCVTN`/`BFCVTN2` are lifted), `FCMLA/FCADD`, AES/SHA, MOPS. SVE and SME are not modeled at all.

## 3.D Tooling and code structure

- Give the lifter a proper per-instruction API. Instructions are already
  split across the `arm2llvm_*.cpp` files, but there's no clean interface.
  (The `instrs_32`/`instrs_64`/`instrs_128` tables are gone as of
  2026-12-12. The RV64 lifter got the same split into `riscv2llvm_int`,
  `_float`, `_vector`, `_vector_fp` and `_insns`.)

## 3.E Already working

Integer scalar ALU and flags, most of NEON integer arithmetic, permutes,
reductions, interleaved `LD2-4/ST2-4` (whole register), calls with up to 8
GPR/FPR arguments plus stack, i256 arguments, `fastcc`, `llvm.trap`,
scalar `FRINTZ/N/I`, the `X`-register `rx64` add/sub forms, BTI,
`PACIASP`, GOT, `PRFM`. Every return checks SP, FP, LR, x19–x28 and the low
halves of v8–v15 against their entry values.

# Part 4: Toward autovectorized code

A work plan, from a 2026-12-08 experiment: 36 small C loops of the kinds
the vectorizers handle (saxpy, integer and FP reductions, dot product, SAD,
conditional loads and stores, gather, strided and interleaved accesses,
widening and narrowing, int↔FP conversions, reversal, SLP straight-line
code, struct copy). Each was compiled with `clang -O3 -fno-unroll-loops`
(RV64 with `-march=rva23u64`) and run through backend-tv.

- **As compiled:** almost nothing verifies; 25 of 36 kernels on each target
  stopped at `noalias`. backend-tv now strips it, with a warning (4.B).
- **With `noalias` stripped from copies** (what backend-tv now does itself):
  - RV64: only two kernels with real vector code verify, both SLP. Every
    vectorized loop is "failed-to-prove" because of the `vp.*` intrinsics.
  - AArch64: only one SLP kernel verifies. The loops time out, or hit
    missing NEON instructions or an assertion failure.

The sections are in the order that unblocks the most.

## 4.A Loops time out (both targets; fix this first)

- **Asm mode is very slow when the source and target CFGs don't match block
  for block**, which is always the case once a loop is involved. Plain
  alive-tv reproduces it:
  ```llvm
  ; src                              ; tgt
  define void @f(ptr %a) {           define void @f(ptr %a) {
    br label %l                        store i32 0, ptr %a, align 1
  l:                                   ret void
    store i32 0, ptr %a              }
    ret void
  }
  ```
  - `alive-tv --tgt-is-asm` takes 10.7 s on this pair. It takes 0.13 s
    without `--tgt-is-asm`, and 0.13 s with it when the target has the same
    two blocks.
  - With `i8` instead of `i32`, or with the target's default alignment, it
    still takes 5–6 s.
  - A 2-iteration loop compared against straight-line asm times out at
    120 s in backend-tv; the same pair takes 0.1 s in normal alive-tv mode.
  - A 4-iteration scalar or `<4 x i32>` loop times out on both targets.
    Re-checked 2026-12-13 with `--src-unroll=4 --tgt-unroll=4`: a loop
    storing `i32 0` to `a[0..3]` now verifies (AArch64 11 s, RV64 88 s),
    but the same loop with 2 iterations still times out at 120 s on both.
    The plain alive-tv pair above still takes 9.7 s with `--tgt-is-asm`
    and 0.01 s without it.
  - The source-to-target alignment inference in `tools/transform.cpp`
    (around line 1920) and the asm-mode paths in `ir/pointer.cpp` are the
    first suspects; this hasn't been confirmed.
- **Loops are never unrolled by default** (`--src-unroll`/`--tgt-unroll`
  default to 0). A loop that must run 4 times is reported as "Source function
  is always UB". Vectorized loops have a vector body, a remainder loop and
  runtime alias checks, so backend-tv needs a default unroll policy.

## 4.B Aliasing facts are stripped (both targets)

Done (2026-12-13): `noalias` parameters and `!tbaa.struct` metadata are
stripped from the source, with a warning, so `restrict` code and struct
copies get past the IR check. A struct-copy `memcpy` still times out (1.F).

Remaining: since llc never sees the stripped facts, codegen that relies on
them isn't exercised. The proper fix is to give `noalias` parameters a
meaning in Alive2: the `ParamAttrs::NoAlias` flag exists but has no
semantics for parameters.

## 4.C RV64: Alive2 semantics for VP/EVL intrinsics

The loop vectorizer's RISC-V output uses EVL tail folding. 26 of the 29 RV64
kernels that vectorized end in "failed-to-prove" because the source
contains intrinsics that Alive2 treats as unknown calls:

- `experimental.get.vector.length`
- `vp.load`, `vp.store`, `vp.merge`
- `vp` arithmetic and reductions (seen: `vp.sdiv`, `vp.reduce.fadd`;
  `vp.add` is already modeled)
- `experimental.vp.strided.load`, `experimental.vp.reverse`

`get.vector.length` is the tricky one. LangRef makes it nondeterministic:
- 0 when `%cnt` is 0, otherwise at least
  `ceil(%cnt / ceil(%cnt / %max_lanes))`
- at most `%max_lanes`
- non-increasing from one loop iteration to the next

Dropping the non-increasing rule would make the source too permissive, and
so would approve too much.

## 4.D Vectors of pointers (both targets)

Gather and scatter kernels are rejected ("only vectors of integers, half,
bfloat, float, and double are supported"). RV64 already lifts RVV indexed loads and
stores; only the IR-side type check blocks them. See also 1.B.

## 4.E AArch64 lifter gaps hit by vectorized code

- **Missing instructions** (see also 3.C):
  - `FADDP`: fast-math float reductions
  - vector `FCVTZS`/`SCVTF`: int↔float loops
  - `FMLA` by element: saxpy
- Fixed: the `UABAL` assertion failure (the 128-bit accumulator was read at
  the 64-bit sources' width) that the SAD kernel hit. The old
  `uabal v0.4s, v1.4h, v2.4h` reproducer now verifies on both targets;
  the regression test is `tests/arm-tv/vectors/uabal/UABALv8i8_v8i16`.

## 4.F Fast-math FP reductions (both targets)

`vector.reduce.fadd` with `reassoc` is rejected on purpose on RV64 ("unordered
floating-point reductions are not supported"), because the rounded result
depends on the order of evaluation. AArch64 will hit the same problem as
soon as `FADDP` is lifted. Supporting this needs Alive2 semantics that allow
any order of association.

## 4.G Longer term

- **RV64 checks one VLEN per run** (VLEN=128 by default; see 2.C).
  Vectorized code works for any VLEN, and clang marks it
  `vscale_range(2,1024)`, so it should be checked at several. This waits on
  the multi-vscale work.
- **AArch64 SVE isn't modeled at all**; it is rejected cleanly (3.A).
  Generic AArch64 doesn't use it, but `-march=armv9-a` and Neoverse targets
  do.
- **Vector FP is expensive for the solver even outside loops:** small-vector
  `fptosi`, `sqrt`, and `fma` time out on RV64 at 30 s (1.F).
- **A loop that calls `sqrt`** (math-errno is on by default, so llc emits
  `fsqrt` plus a fallback call) used to fail call matching (1.A.1). That
  is fixed; even without a loop, scalar `sqrt` still times out (1.F).

