# AArch64 backend-tv: missing and incomplete support

Survey from 2026-12-08, done on the `arm-tv` branch with `ENABLE_ASLP=OFF`, so
everything here is about the classic lifter. Method:

- compared the ~1450 opcodes the lifter handles against LLVM's
  `AArch64GenInstrInfo.inc`
- read the ABI and support-check code
- ran backend-tv one file at a time on about 225 small probe functions (no lit
  runs)

Items are ordered by how much they matter for verifying code that `llc`
actually emits.

## A. Bugs and soundness holes

1. **Per-function `"target-features"` never reach the MC asm parser.** llc
   emits `crc32b`, `udot`, `cpyfp`, CSSC instructions, and then parsing fails
   with "instruction requires: crc". No extension can be tested, even with a
   function attribute.
   ```llvm
   define i32 @f(i32 %a, i8 %b) "target-features"="+crc" {
     %e = zext i8 %b to i32
     %r = call i32 @llvm.aarch64.crc32b(i32 %a, i32 %e)
     ret i32 %r
   }
   ```

2. **SVE/scalable types abort the tool** (exit 134, LLVM fatal error inside
   llc) instead of failing with a clean `ERROR:`. Happens for `llvm.vscale` and
   for `<vscale x …>` arguments.

3. **Calls are matched to source calls via debug line info**, so when codegen
   merges calls, lifting fails ("can't locate corresponding source-side call
   instruction"). Trigger: an 8-case switch where each case calls `@g(i32 K)`;
   llc turns it into a single `madd` + `bl g`.

4. **A `brk` followed by more instructions breaks lifting.** Every `brk`
   becomes trap+`unreachable`, so anything after it in the same block lands
   after a terminator. llc only emitted this for `llvm.debugtrap`, which is now
   rejected, so it can now only come from hand-written or inline asm.

5. **SP alignment isn't checked at SP-based loads and stores.** It is checked
   at calls and returns, but a function that makes no call can misalign SP and
   access memory through it, which faults on Linux. A stronger option would
   be to assert 16-byte alignment every time SP is written.

6. **The store side of `i1` isn't constrained.** When the ARM code stores an
   `i1`, we should check that the byte it writes is 0 or 1. The load side is
   handled (commit b5a7c0bd). Not yet re-probed.

7. **Realigned frames give false alarms.** An over-aligned alloca makes the
   prologue realign SP with `and sp, x9, #-64`. The lifted SP then comes
   from an integer and has no provenance, so passing a stack address to a
   callee is UB in the target. RV64's `andi sp` does the same. Reproducer:
   ```llvm
   declare void @g(ptr)
   define void @f() {
     %p = alloca i32, align 64
     call void @g(ptr %p)
     ret void
   }
   ```

## B. ABI / calling convention

- **Aggregates:** struct and array arguments and returns are rejected, both in
  the function being verified and at call sites. That covers Clang's
  `[2 x i64]` small structs and HFA/HVA `[4 x float]`.
- **Pass-by-reference:** `byval` is rejected; `sret` on the source function is
  rejected (by Alive2's own IR translation). Returns too large for x0–x7 (e.g.
  i1024, returned via x8) are rejected.
- **Varargs:** definitions and calls are rejected, as is `va_arg`.
- **Vector arguments:** only 8- and 16-byte vectors. `<3 x i32>`, `<2 x i8>`
  and any `<N x i1>` are rejected, so `masked.load` with a mask argument fails.
- **FP types:** only `float` and `double`. `half`, `bfloat` and `fp128` are
  rejected outright, which makes the existing `FCVT*H` handlers unreachable
  from IR.
- **Calling conventions:** only C and fast. No `aarch64_vector_pcs` (different
  callee-saved registers), `preserve_most/all`, `swiftcc`, `tailcc`, `ghccc`.
- **Stack arguments:** incoming stack arguments capped at 32 slots (256 bytes,
  `numStackSlots`).
- **Target is hard-coded** to `aarch64-unknown-linux-gnu`, overriding the
  input's triple. Darwin's ABI (packed stack args, caller-extended i8/i16,
  reserved x18), Windows and big-endian are never exercised. Plan: use the
  input's triple and data layout by default, with a flag to force the
  default for bitcode that has no AArch64 target info.

## C. IR features rejected before lifting

Atomics and fences, volatile, dynamic alloca, invoke/personality (exceptions),
`thread_local`, `blockaddress`/`indirectbr`, non-zero address spaces,
GC/stackmap intrinsics, hwasan, operand bundles.

## D. Backend-introduced libcalls

Any call that llc creates and the source doesn't contain fails with "global
symbol not found":

- i128 division (`__divti3`)
- i128↔FP conversions (`__floattidf`, `__fixunssfti`)
- `frem` (`fmodf`)
- `ldexp`
- `llvm.sincos`
- `__clear_cache`

Separately, the target module's optimizer adds libcall attributes the source
doesn't have (`pow` gets `memory(errnomem: write)`).

## E. Missing instructions (base A64 + AdvSIMD)

### Hit by plain IR at `-mcpu=generic` (confirmed by probes)

Scalar FP:
- `FRINTZ`/`FRINTN`/`FRINTI` (`trunc`, `roundeven`, `nearbyint`)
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
- `FCVTL/FCVTL2/FCVTN/FCVTN2/FCVTXN` (vector `fpext`/`fptrunc`)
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
- `ADDXrx64`, `ADDSXrx64`, `SUBSXrx64` (`SUBXrx64` is handled; stack probing
  triggers this)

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
  `TPIDR_EL0`, cycle counter, `MSR` pstate immediates
- `SYS`/`DC`/`IC`, `HLT`/`UDF`/`SVC`
- PAC beyond `PACIASP`/`AUTIASP` (treated as no-ops): `RETAA/RETAB`,
  `BRAA`/`BLRAA`, general `PACIA`/`AUTIA`

### Feature-gated (also blocked by A.1)

LSE (`CAS`/`SWP`/`LDADD`…), RCPC `LDAPR`, CRC32, CSSC (`ABS/CNT/CTZ/SMAX/UMIN`
scalar), dotprod (`SDOT/UDOT/USDOT`), v8.1 `SQRDMLAH/SQRDMLSH`, FlagM
(`RMIF/SETF/CFINV`), `FRINT32/64`, FP16 arithmetic (every `H`/`v4f16`/`v8f16`
form), BF16, `FCMLA/FCADD`, AES/SHA, MOPS. SVE and SME are not modeled at all.

## F. Other modeling gaps

- **FPCR/FPSR** not modeled: the lifter assumes the default environment; QC
  (saturation flag) updates are ignored.
- **Jump tables** rejected ("unsupported relocatable expression emitted into
  '.rodata'"). Needs ≥13 dense cases at generic to get one; BR is otherwise
  always treated as a tail call. Supporting them needs symbolic register
  contents (the branch target is a value loaded from the table).
- **Solver timeouts** (not lifter bugs; the lifted IR is clean): scalar `fma`,
  `<1 x double>` fdiv, 64-byte inline memcpy, i128 mul,
  `smul.with.overflow.i64`, vector udiv/sdiv by constant, vector ctpop, double
  pointer loads (`tests/arm-tv/unhandled/double-indirect-*`).

## G. Tooling and code structure

- Rig `llvm-reduce` to work as a fuzzer.
- Give the lifter a proper per-instruction API. Instructions are already
  split across the `arm2llvm_*.cpp` files, but there's no clean interface.
- Stop using `instrs_32`/`instrs_64`/`instrs_128` (`arm2llvm.h`); get operand
  widths from the register numbers in each instruction instead.
- Write a script that finds instructions the lifter handles but has no test
  for.

## Already working

Integer scalar ALU and flags, most of NEON integer arithmetic, permutes,
reductions, interleaved `LD2-4/ST2-4` (whole register), calls with up to 8
GPR/FPR arguments plus stack, i128/i256 arguments, tail calls, BTI, `PACIASP`,
globals, GOT, constant pools. The stack size comes from the code generator's
`MachineFrameInfo`, recorded by a pass that runs right after prologue/epilogue
insertion. It falls back to the CFI (for `--asm-input`, and for frames with
scalable or variable-sized objects), and then to 2048 bytes. Every return checks SP, FP, LR, x19–x28 and the
low halves of v8–v15 against their entry values.
