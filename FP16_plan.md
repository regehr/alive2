# 16-bit floating point (`half` and `bfloat`) in backend-tv

Goal: `half` and `bfloat` on both AArch64 and RV64, scalar and vector.
Alive2 itself already supports both types, so all of the work is in
backend-tv.

## Where things stand

- **RV64:** scalar `half` works: Zfhmin, plus Zfh arithmetic with a
  `"target-features"` attribute. NaN-boxing (`updateFPReg`, `isNaNBoxed`)
  works at any width, the `F*_H` register views are wired up, and the
  Zvfhmin conversions lift. Scalar `bfloat` at RVA23 (promoted to f32,
  with the `__trunc{s,d}fbf2` libcalls) works as of 2026-12-14, and so does
  Zfbfmin (2026-12-14). Missing: vector `bfloat` instructions, and vector
  `half` arithmetic (Zvfh).
  Vector `bfloat` arguments, returns, loads and stores work with
  `+zvfbfmin` (2026-12-14).
- **AArch64:** as of 2026-12-14, scalar `half` and `bfloat` work at
  default features (arguments, returns, calls, conversions, compares,
  loads and stores, and promoted arithmetic; `half` `fadd` times out).
  As of 2026-12-14, so do 4- and 8-element vectors of them (arguments,
  returns, calls, loads, stores, lane moves, conversions, and inline asm).
  Vector arithmetic is promoted to f32 lanes and usually times out at 4
  lanes. With `+fullfp16`, the scalar `H` forms and the `v4f16`/`v8f16`
  forms are lifted natively (2026-12-14), and the scalar ones verify
  quickly. The H forms that plain-IR probing found missing are lifted too
  (2026-12-15, see Phase 2).
- **Done (2026-12-14):** per-function `"target-cpu"`/`"target-features"`
  now reach the MC asm parser (the old GAPS 3.A.1), so `+fullfp16` and
  `+bf16` code parses on AArch64.

- **Target selection (2026-12-14):** backend-tv now picks its target the
  way llc does. Tests turn on an extension with a `"target-features"`
  attribute on the function (or `-mattr` in TEST-ARGS; `-mattr` is appended
  to the function's features), and the lifter's `STI` is
  `TM.getSubtargetImpl(*srcFn)`, so the asm parser and `checkFeatures` see
  the same features llc used. RV64 now requires LP64D, and AArch64 requires
  FP and NEON; `-asm-input` skips those checks. Synthesized helpers
  (`createBFloatTrunc`) copy srcFn's target attributes so that they still
  inline.

What llc emits for some small samples:

| | AArch64 generic | AArch64 +fullfp16,+bf16 | RV64 rva23u64 | RV64 +zfh,+zfbfmin,+zvfh,+zvfbfmin |
|---|---|---|---|---|
| `half` scalar | `fcvt` to f32, then back | `fadd h0,h0,h1` | `fcvt.s.h` to f32 | `fadd.h` |
| `bfloat` ext | `shll v.4s, v.4h, #16` | same | `fmv.x.w`/`slli`/`fmv.w.x` | `fcvt.s.bf16` |
| `bfloat` trunc | rounding done with integer ops | `bfcvt` | `call __truncsfbf2` | `fcvt.bf16.s` |
| `<4 x half>` | `fcvtl`/`fcvtn` | `fadd v.4h` | `vfwcvt`/`vfncvt` | `vfadd` at e16 |
| `<4 x bfloat>` | `shll`, then `addhn` to round | `bfcvtn` | split into scalars, returned through memory | `vfwcvtbf16`/`vfncvtbf16` |

## Phase 0: Shared infrastructure

- [x] AArch64 per-function target features reach the asm parser.
- [x] **Telling `half` from `bfloat`.** Done 2026-12-14 (`FPFormat` in
      `mc2llvm.h`). `getFPType(bits)`,
      `getVecTy(..., isFP)`, `getZeroFPVec` and `getBitWidth` (`mc2llvm.h`)
      map a width to a type, so 16 always means `half`.
  - Add an explicit FP-format parameter that defaults to IEEE, so the
    existing ~25 call sites keep working.
  - Add `isBFloatTy` to `getBitWidth`, and allow 16 in `getZeroFPVec`.
  - Only BF16 instructions and ABI-typed values need to ask for `bfloat`
    explicitly.
- [x] **Type gating.** Done 2026-12-14.
  - `arm2llvm::checkTypeSupport` and `checkShortVectorTy` accept `half`
    and `bfloat`, scalar and vector.
  - AArch64 inline asm (`asmGroupSize`) accepts 16-bit FP scalars in `r`
    and `w`, and vectors of them in `w`, as llc does.
  - RV64: `checkVectorElt` (now a member), a new `checkRetSupport`, and
    `badType` accept `bfloat` vectors only when the function has Zvfbfmin
    (`STI->checkFeatures("+zvfbfmin")`), and otherwise reject them with
    "vectors of bfloat need Zvfbfmin". `CCAssigner` takes a matching
    `rvvBF16` flag (via `mc2llvm::newCC()`), since only with Zvfbfmin are
    they passed in RVV register groups. `readVectorRet` now bitcasts to
    the IR element type instead of `getVecTy(16, …, isFP)`, which meant
    `half`.
- [x] **ABI model.** `CCAssigner` (`abi.cpp`) handles scalar 16-bit FP
      types; abi-difftest agrees with llc on both targets (2026-12-14). The
      script doesn't generate vector types at all, so vector elements are
      still unchecked.
  - Add `half` and `bfloat` to `FP_TYPES`, and to the vector element types,
    in `backend_tv/scripts/abi-difftest.py`.
  - Run it on both targets.
- [x] **Libcall model for `__truncsfbf2`.** Done 2026-12-14, along with
      `__truncdfbf2` (`createBFloatTrunc`). No spec defines the helpers
      (`riscv-rtabi.adoc` is a stub), so they follow compiler-rt bit for bit;
      the result is NaN-boxed in `fa0` per the psABI. This exposed an LLVM
      double-rounding bug in `sitofp i32 to bfloat`
      (`tests/riscv-tv/bfloat/sitofp-i32-double-rounding.riscv.ll`). RV64
      at RVA23 calls these helpers for every `fptrunc` to `bfloat`.
  - The body is not a plain `fptrunc`: for NaN inputs it produces
    compiler-rt's exact bits, including passing a `float` sNaN with zero
    low bits through unquieted.
  - The `or` with `0xffff0000` after the call is not a guard against the
    callee: it is `splitValueIntoRegisterParts` boxing the caller's own
    `bfloat` return value.
- [x] **Tests.** Done 2026-12-14, except for the extensions that aren't
      lifted yet.
  - New test directories: `tests/arm-tv/half`, `tests/arm-tv/bfloat` and
    `tests/riscv-tv/bfloat` so far. `tests/riscv-tv/extensions/zfbfmin`
    and the `+fullfp16`/`+bf16` ones come with those extensions.
  - Flipped the tests that expected rejection:
    `arm-tv/abi/arg-half-unsupported` and
    `arm-tv/unhandled/{half,bfloat}-unused-arg` were replaced by
    `arm-tv/abi/{arg-half,half-unused-arg,bfloat-unused-arg}`;
    `arm-tv/unhandled/FMOVSWr-1.aarch64.aarch64.ll` now passes where it
    is; `riscv-tv/abi/bfloat-unused-arg` was flipped in place.
  - Rewrote `arm-tv/instructions/FCVTHSr-1`, `FCVTSHr-1`, `FCVTHDr-1`,
    `FCVTDHr-1` and `FCVTZUUWHr-1` to use real `half`.

## Phase 1: Core changes

### AArch64

- [x] Arguments, returns and call results for 16-bit scalars and for
      `<4/8 x half|bfloat>` (`arm2llvm.cpp`: function entry, `doReturn`,
      call lowering). Done 2026-12-14: the existing code was already
      width-generic, and `tests/arm-tv/{half,bfloat}` (`vec-*`) cover it.
  - Read the low 16 bits of Q *n*.
  - For a stack argument, load an i16 from its 8-byte slot.
  - For a call result, store only 16 bits and leave the rest of Q unknown.
- [x] Confirm that `enforceSExtZExt` is a no-op for 16-bit FP values. It
      pads them to 64 bits with unknown bits, which is right: AAPCS64
      leaves the rest of the register unspecified.
- [ ] `readFromVecOperand` and `getIndexedFPElement` take an FP-format
      argument for 16-bit lanes. Only the BF16 by-element instructions
      (`BFMLAL*` by element, `BFDOT` by element) would need it, so it waits
      for them.
- [x] Inline asm: allow 16-bit FP with the `w` constraint (and `r`).
      Done 2026-12-14 (`tests/arm-tv/inline-asm/{half,bfloat}-*`).
- [x] Decide how to model FPCR.FZ16, and FPCR.AH if any BF16 instruction
      depends on it. Decided 2026-12-14: assume FPCR is all defaults (RNE;
      FZ, FZ16, DN, AH clear), and reject code that could break that:
      `MSR`/`MRS` FPCR (already rejected; now tested), RV64 `frm`/`fflags`/
      `fcsr` accesses (already rejected; now tested), constrained intrinsics
      other than `round.tonearest` (already rejected), and, new, a
      `denormal_fpenv` other than IEEE (`mc2llvm::checkSupport`). Tests in
      `tests/{arm,riscv}-tv/fp-env`. Also rejected since then:
      `fpexcept.strict` and `fpexcept.maytrap`, since FP exceptions aren't
      modeled (see GAPS 1.F). Re-check AH when lifting BF16
      instructions, since BFCVT and friends depend on it in newer specs.
- [x] Check the AArch64 NaN-propagation and default-NaN handling at 16 bits.
  - Done 2026-12-14 for FADD/FSUB/FMUL/FDIV/FNMUL, FSQRT, FCVT and FCVTXN,
    at every width: `armProcessNaNs`, `armDefaultNaN`, `armConvertNaN`
    and `armConvertRoundOdd` in `arm2llvm_float.cpp`, from the ASL with
    FPCR.DN/AH/AHP/FZ/FZ16 clear. Lifting to plain LLVM FP operations gave
    nondeterministic NaNs and false alarms (`tests/arm-tv/bfloat/fadd`).
  - Vector FCVTL/FCVTN/FCVTXN use the same helpers (2026-12-14).
  - Done 2026-12-14 for the FMADD family and by-element FMLA/FMLS
    (`armMulAdd`, from `FPMulAdd`: the addend is checked first, and 0 * inf
    + qNaN gives the default NaN), FRINT* (`FPRoundInt`: FPProcessNaN), and
    by-element FMUL. The NaN-rule tests are asm-input tests with constant
    inputs (`tests/arm-tv/fullfp16/f*nan*`, `fp/fmadd-s-*`,
    `fp/frintx/frintx-s-snan`).
  - Vector FP arithmetic: done 2026-12-14 (`lift_vec_fp`), see below.
  - The ASL used is ASLp's copy of the v8.6 (2019-12) spec, in the nix
    store (`.../share/asli/mra_tools/arch/arch.asl`); the paths in AGENTS.md
    don't exist on this Linux machine.

### RV64

- [x] `bfloat` scalars use the `F*_H` register views and the existing
      NaN-boxing. Only the FP type a read produces depends on the
      instruction. Done 2026-12-14: only the Zfbfmin conversions read or
      write a 16-bit register as `bfloat` (`liftFCvtFP`'s format arguments);
      everything else at RVA23 moves `bfloat` bits through integer or `half`
      views, which is exact.
- [x] Copy the `half` ABI tests (`half-gpr-*`, `nanbox-*-half*`) for
      `bfloat`. Done 2026-12-14 (`tests/riscv-tv/abi/*bfloat*`).
- [x] Vector `bfloat`: allow it only where Zvfbfmin makes it legal, and
      reject it with a clear error otherwise. Done 2026-12-14
      (`tests/riscv-tv/bfloat/vec-*`).

## Phase 2: Instructions

### AArch64, default features (reachable as soon as Phase 1 is done)

- [x] `FCVTL`/`FCVTL2`/`FCVTN`/`FCVTN2` for `4h`/`8h`, and for `2s`/`4s`,
      which were missing too. Done 2026-12-14 (`lift_fcvt_vec`,
      `tests/arm-tv/fp/fcvt-vec`). Only the single-instruction forms fit in
      the lit time budget: a 4-lane `fpext <8 x half>` to memory, or a
      two-step `fptrunc <4 x double> to <4 x half>`, times out at 60 s.
- [x] `SHLL`/`SHLL2`, used to widen `bfloat`: already lifted
      (`tests/arm-tv/bfloat/vec-fpext-v4`).
- [x] `lift_fcvt_3` (`arm2llvm_float.cpp`), which is still a TODO. Removed
      2026-12-14: the H forms of FCVT now go through `lift_fcvt_4`.
- [x] Scalar `FCVTXN` (round to odd), which llc uses for `fptrunc double to
      bfloat` and `sitofp to bfloat`. Done 2026-12-14. This needed an Alive2
      fix: `llvm.fptrunc.round` ignored its rounding mode
      (`tests/alive-tv/fp/fptrunc-round-towardzero*`).
- [x] Vector `FCVTXN`/`FCVTXN2`. Done 2026-12-14, in `lift_fcvt_vec`.
      Verified by hand but too slow for lit: llc's
      `fptrunc <2 x double> to <2 x bfloat>` takes over 60 s (passes with
      `-smt-to=300000`), and an asm-input variant using `fcvtxn2` takes 52 s.
- [x] H-register loads, stores and lane moves. Checked 2026-12-14: nothing
      was missing. 188 probes (`half` and `bfloat`, with and without
      `+fullfp16,+bf16`) covered `ldr`/`ldur`/`str h` with immediate, scaled
      register, `sxtw` and pre-index addressing, stack arguments, `ld1`/`st1`
      lane, `ld1r`, `dup`, `mov` lane forms, `fmov` to and from W, `fcsel h`,
      and variable-index extract/insert through the stack; all verify except
      a post-increment load through a pointer that is itself loaded and
      stored back, which times out the same way for `float` and `i16`.
      Tests: `tests/arm-tv/fullfp16/hreg-*`, including four wrong-asm tests
      showing Alive2 catches a quieted NaN payload, wrong lanes and a wrong
      offset.

### AArch64 `+fullfp16`

- [x] H forms of the scalar FP instructions. Done 2026-12-14
      (`tests/arm-tv/fullfp16`): every probe verifies in seconds, unlike
      the promoted forms at default features. `FCCMPE{S,D}rr` were missing
      too and were added.
  - arithmetic: `FADD`, `FSUB`, `FMUL`, `FDIV`, `FMADD`/`FMSUB`, `FNM*`,
    `FABS`, `FNEG`, `FSQRT`
  - compare and select: `FCMP`, `FCCMP`, `FCSEL`
  - min/max and rounding: `FMIN*`, `FMAX*`, `FRINT*`
  - conversions and moves: `SCVTF`, `UCVTF`, `FCVTAS` and friends,
    `FMOVHi`
- [x] `v4f16`/`v8f16` vector forms, then the by-element and across-vector
      forms (`FMAXNMV` and friends). Done 2026-12-14. A new `lift_vec_fp`
      (`arm2llvm_fp_vec.cpp`) takes the arrangement from the opcode's name
      (`splitVecFPName`) and lifts FABS, FNEG, FSQRT, FRINT*, FADD, FSUB,
      FMUL, FDIV, FABD, FADDP (vector and scalar pairwise), FMLA/FMLS, and
      by-element FMUL/FMLA/FMLS for 4h, 8h, 2s, 4s and 2d, all with the Arm
      NaN rules. It replaces `lift_vec_fpbinop` and `lift_vec_fneg`, so
      vector FADD/FSUB/FMUL/FNEG on f32/f64 now have the Arm NaN rules too,
      and FDIV, FABS, FSQRT, FRINT*, FMLA/FMLS, FABD, FADDP and by-element
      FMUL/FMLA/FMLS, which weren't lifted at all for f32/f64, are. FCM*,
      FMIN/FMAX(NM), FMINP/FMAXP(NM) (and the scalar `v2i16p` forms),
      FMINV/FMAXV(NM), FCVT*, SCVTF/UCVTF and FMOV (immediate) got the 16-bit
      forms. Tests: `tests/arm-tv/fullfp16/vec-*`, `fp/vec-ops`,
      `fp/vec-nan`; the existing 1,344 vector and FP tests still pass.
  - Solver time: all 8-lane `half` arithmetic, and FMA, FDIV and FSQRT at any
    vector shape, time out at 300 s. Lit only has the forms that verify in
    under 30 s. `llvm.vector.reduce.fadd` can't be proven, since Alive2
    doesn't model it.

- [x] Forms found by probing plain IR with `+fullfp16` (45 small
      functions). Done 2026-12-15:
  - SIMD-scalar H conversions `FCVT{A,M,N,P,Z}{S,U}v1f16` and
    `{S,U}CVTFv1i16` (`fptosi.sat.i16.f16`, `uitofp` of a loaded `i16`).
  - Fixed-point conversions to and from H: `FCVTZ{S,U}S{W,X}Hri`,
    `{S,U}CVTFS{W,X}Hri`, and the `v4i16_shift`/`v8i16_shift` vector forms.
    The f32/f64 lifting (convert, then scale by 2^±fbits) is not exact for
    half, where 2^-16 is subnormal and an integer like 65520 overflows
    before it is scaled down. FPToFixed now scales in float, and FixedToFP
    converts exactly in a wider type (float for 16-bit lanes, double for W,
    fp128 for X), scales, and rounds once.
  - By-element `FMUL`/`FMLA`/`FMLS` on H (`v1i16_indexed`).
  - `FACGE`/`FACGT` at every width, scalar and vector, which were missing for
    f32/f64 too and which llc emits for `fcmp` of two `fabs`. The scalar
    `FCMEQ/GE/GT` (`FCMEQ16/32/64`) and `FCM*v1i*rz` forms came along.
  - Tests: `tests/arm-tv/fullfp16` (new: `fptosi-sat-i16`, `scvtf-*`,
    `fcvtzs-fixed`, `vec-facg-*`, `fac-fcm-scalar*`, `fmla-h-lane`, ...) and
    `tests/arm-tv/fp/vec-facg*`. The vector fixed-point conversions from
    plain IR time out, so they have asm-input tests with constant inputs.
  - Not lifted, at any width: `FMULX`, `FRECPE/FRECPS/FRSQRTE/FRSQRTS/FRECPX`.

### AArch64 `+bf16`

- [x] `BFCVT`, `BFCVTN`/`BFCVTN2`. Done 2026-12-14 (`lift_bfcvt`,
      `lift_fcvt_vec`; `tests/arm-tv/bf16`). In the v8.6 ASL, `FPConvertBF`
      is an ordinary conversion: FPCR's rounding mode, subnormals kept with
      FZ clear, and NaNs through `FPConvertNaN` (sign and top of payload
      kept, quieted). FPCR.AH doesn't appear in it, since that spec predates
      FEAT_AFP/EBF16; with AH assumed clear, newer specs agree. A 4-lane
      `fadd <4 x bfloat>` and `fptrunc <2 x double>` time out; an
      `fptrunc <8 x float>` through memory gave a Z3 "unclassified
      exception", so BFCVTN2 is tested with asm input.
- [ ] `BFMLALB`/`BFMLALT`, `BFDOT`, `BFMMLA`. These are lower priority,
      since only intrinsics reach them.

### RV64

- [x] Zfbfmin: `FCVT.BF16.S`, `FCVT.S.BF16`. Done 2026-12-14
      (`tests/riscv-tv/extensions/zfbfmin`). The Zfbfmin chapter gives no
      NaN rule of its own, so the F chapter's default applies: a NaN result
      is the canonical NaN (0x7fc0 for BF16). With Zfbfmin, `sitofp i32 to
      bfloat` is correct (llc rounds to odd first). `fadd bfloat` times out
      at 120 s.
- [x] Zvfbfmin: `VFWCVTBF16.F.F.V`, `VFNCVTBF16.F.F.W`. Done 2026-12-14
      (`liftVFCvt` with `fmt16 = BFloat`; `tests/riscv-tv/extensions/zvfbfmin`).
      SEW must be 16 (other values are reserved, and rejected); a NaN result
      is canonical (0x7fc0), unlike AArch64's BFCVTN, which keeps the
      payload. `fptrunc` from double goes through `vfncvt.rod.f.f.w`, which
      was missing and is now lifted for every width (`FToFRod`, using
      `createRoundOddTrunc`, now shared with AArch64's FCVTXN;
      `tests/riscv-tv/extensions/v/vfncvt-rod*`); the 2-lane llc test of that
      path takes over 60 s.
- [x] Zvfbfwma: `VFWMACCBF16` (`.vv`/`.vf`). Done 2026-12-14
      (`liftVFWidenMulAdd` with `narrow = BFloat`). llc only emits `.vv`
      (it splats a scalar first), and even 2 lanes takes about 60 s, so the
      lit tests are asm-input tests with constant inputs
      (`tests/riscv-tv/extensions/zvfbfwma`), which also check the operand
      roles and the NaN-boxing of the `.vf` scalar.
- [x] Zvfh. Done 2026-12-14. `checkVFWidth` now accepts 16 bits when
      `+zvfh` is on (it still rejects f16 arithmetic under Zvfhmin alone,
      `tests/riscv-tv/extensions/v/vf-half-arith*` and
      `zvfh/vfadd-no-zvfh*`). The lifters were already width-generic, and
      90 probes (2 and 4 lanes, plus scalable) found no wrong results:
      arithmetic, sign injection, min/max, compares, sqrt, every int<->f16
      conversion (single, widening from i8, narrowing from i32), f16->f32/f64,
      widening add, moves, splat, merge, slide1up, reductions. FMA (`vfmadd`,
      `vfnmadd`, `vfwmacc`) and f64->f16 time out even at 2 lanes, and Alive2
      doesn't model `vector.reduce.fadd`, so those have asm-input tests with
      constant inputs: fused vs unfused rounding, operand roles, the canonical
      NaN (0x7e00), NaN-boxing of the `.vf` scalar at 16 bits, ordered vs
      reassociated sums, and round-to-odd avoiding double rounding on
      f64->f16 (`tests/riscv-tv/extensions/zvfh`, 53 tests).
- [x] Audit the Zfa `.h` forms. Done 2026-12-14. `fminm.h`, `fmaxm.h`,
      `fltq.h` and `fleq.h` had no dispatch case and were unsupported; they
      now share the `.s`/`.d` lifters. `fli.h`, `fround.h` and `froundnx.h`
      already lifted; the `fli` table matches the spec for half (entry 29,
      2^16, loads +inf; entries 2 and 3 are subnormal). Tests in
      `tests/riscv-tv/extensions/f`: bit-exact `fminm_h`/`fmaxm_h` over all
      inputs, `fround_h_rdn`, `froundnx_h`, `fltq_h`/`fleq_h`, three wrong
      variants, and `zfa-*-half` llc tests.

## LLVM bugs found so far

- RV64, no Zfbfmin: `sitofp i32 to bfloat` rounds twice (`fcvt.s.w`, then
  `__truncsfbf2`). `tests/riscv-tv/bfloat/sitofp-i32-double-rounding`.
- AArch64, no `+bf16`, `LowerFP_ROUND` (`AArch64ISelLowering.cpp:~5146`):
  for a double source the rounding bias is added to NaNs too, corrupting
  their payloads (`tests/arm-tv/bfloat/fptrunc-double-nan-payload`); for a
  float source that `isKnownNeverSNaN`, a quiet NaN can even become -0.0
  (`tests/arm-tv/bfloat/fptrunc-qnan-becomes-zero`).

- AArch64 `+fullfp16`, `AArch64InstrInfo.td` (~line 7761): the
  `f16 -> i32 -> f16` round trip (`fptosi`, then `sitofp`) becomes
  `fcvtzs h0, h0` / `scvtf h0, h0`, which saturate to 16 bits, so -33440.0
  comes back as -32768.0
  (`tests/arm-tv/fullfp16/fptosi-sitofp-i16-saturates`). The unsigned
  pattern is fine, since no half reaches 65536.
- AArch64 `+fullfp16`: `sitofp`/`uitofp` to `half` followed by a multiply
  (or divide) by 2^-fbits becomes `scvtf h0, w0, #fbits`, but the IR rounds
  twice and can overflow: 65520 becomes +inf in the IR, 16384.0 in the asm
  (`tests/arm-tv/fullfp16/scvtf-fixed-overflow`). The patterns are the
  `SWHri`/`SXHri` ones in `IntegerToFPScalarPats` (`AArch64InstrInfo.td`)
  and `BaseIntegerToFP` (`AArch64InstrFormats.td`); the f32/f64 versions
  are fine.

## Risks

- **Solver time.** GAPS already records that RV64 `half` arithmetic takes
  30–300 s, so expect timeouts. Keep the tests small.
- **NaN rules differ between the targets.** RV64 produces canonical NaNs;
  AArch64 propagates NaNs and has a default-NaN mode. Both apply to 16-bit
  lanes, and BF16 has quirks of its own.
- **ASLp is off in this build.** The ASLp path is not covered by this plan.

## Documentation

- [ ] Update GAPS.md as each item lands: 1.B (FP types), 2.B (half
      precision), 2.D (BF16 extensions), 3.B (FP types), 3.C (FP16 and
      BF16).

## Suggested order

1. The `getFPType` format refactor and the abi-difftest additions.
2. `half`/`bfloat` scalars on AArch64 at default features, plus `SHLL` and
   `FCVTL`/`FCVTN`.
3. `__truncsfbf2` and Zfbfmin on RV64.
4. AArch64 `+fullfp16` scalar instructions, then the vector forms.
5. AArch64 `+bf16`, then RV64 Zvfh, Zvfbfmin and Zvfbfwma.
