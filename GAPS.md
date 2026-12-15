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

The document has five parts: problems shared by both targets, then
RV64-only, then AArch64-only, then a work plan for supporting autovectorized
code, which draws on the other three. Part 5 collects the items that can only
be fixed by changing the Alive2 core (code outside `backend_tv/` and
`tools/backend-tv.cpp`). The other parts point to it where those items used to
be. Within each section, items are ordered by how much they matter for
verifying code that `llc` actually emits.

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
   tested. Dead stores go the same way (see 4).

4. **Writes into the caller's frame are invisible.** The lifter's stack
   block puts entry SP 256 bytes below the end of the block
   (`numStackSlots` 8-byte slots for stack-passed arguments). The block is
   target-local, so Alive2 never compares its contents, and the target can
   clobber its caller's frame even when the function has no stack
   arguments. Against `define void @f() { ret void }`, the RV64 asm
   `sd zero, 200(sp); ret` verifies (re-checked 2026-12-15), both at the
   default O3 and with `--optimize-tgt=sroa`. A store at `300(sp)`, past the
   end of the block, is reported as UB under `--optimize-tgt=sroa`, but O3
   deletes it as a dead store (see 3).

5. **Alive2 core soundness holes** that backend-tv exposes: a returned
   stack pointer's offset is unconstrained in asm mode (5.A), and local
   memory passed to a callee is neither compared nor havocked (5.B).

## 1.B ABI / calling convention

- **Aggregates:** struct and array arguments and returns are rejected, both in
  the function being verified and at call sites. That covers Clang's
  `[2 x i64]` small structs and HFA `[4 x float]`.
- **Pass-by-reference:** `byval` is rejected; `sret` on the source function is
  rejected by Alive2's own IR translation (5.K).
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
- **Target configuration:** backend-tv now picks the target the way llc
  does (`tools/backend-tv.cpp`): `-mtriple` overrides the module's triple,
  the data layout comes from the triple, `-mcpu`/`-mattr` apply as in llc,
  and the module's `"Code Model"` flag is honored. Only ELF psABI targets
  with 64-bit pointers are accepted (not Darwin or Windows), except with
  `--asm-input`. The test suite always passes `-mtriple` (and
  `-mattr=+rva23u64` on RV64), so PIC code and other code models are still
  not exercised there. The target-specific consequences are in 2.B and 3.B.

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
defined, but the stripped facts are not checked (see 4.B and 5.F).

`thread_local` variables are rejected only when the function can reach
them: directly, through a constant expression, or through another
global's initializer or an alias. An unrelated TLS variable elsewhere in
the module no longer blocks verification.

## 1.D Source intrinsics Alive2 doesn't model

Moved to 5.H. Lifting them is not the problem: Alive2 treats them as unknown
calls in the source, so the answer is always "failed-to-prove".

One related problem is on the backend-tv side: the target module's optimizer
adds libcall attributes the source doesn't have (`pow` gets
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
  aren't modeled (5.J), constrained intrinsics with `fpexcept.strict` or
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
- **Solver scalability:** moved to 5.G (and the loop slowdown to 5.C).

## 1.G Tooling and code structure

- Thoroughly audit the boundary between shared / not shared code and figure
  out what we can do better.
- Thoroughly audit the code that processes data items, there's much potential
  for mischief in mixed symbolic / concrete data (it already produced the
  section-data layout bug fixed on 2026-12-13).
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
  VLEN=128). Checking several VLENs waits on the multi-vscale work (5.L).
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

None known. (Done 2026-12-15: every load and store whose base register is
SP now checks that SP is 16-byte aligned, as the ISA's `CheckSPAlignment()`
does, before any offset or writeback is applied. Before, only calls and
returns checked it, so a function with no call could misalign SP and access
memory through it, which faults on Linux. Tests:
`tests/arm-tv/asm-input/misaligned-sp-*` and `aligned-sp-odd-offset`.)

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
  `tests/arm-tv/fullfp16`). So are (2026-12-15) the SIMD-scalar H
  conversions (`FCVT{A,M,N,P,Z}{S,U}v1f16`, `{S,U}CVTFv1i16`), fixed-point
  conversions to and from H (`#fbits`, scalar and `4h`/`8h`), by-element
  `FMUL`/`FMLA`/`FMLS` on H, and `FACGE`/`FACGT` and the scalar
  `FCMEQ/GE/GT/LE/LT` at every width. 8-lane `half` arithmetic and vector
  FMA/FDIV/FSQRT time out (5.G).
- **Calling conventions:** only C and fast. No `aarch64_vector_pcs` (different
  callee-saved registers), `preserve_most/all`, `swiftcc`, `tailcc`, `ghccc`.
- **Other platforms:** Darwin's ABI (packed stack args, caller-extended
  i8/i16, reserved x18) and Windows are rejected (1.B); big-endian is
  never exercised.

## 3.C Missing instructions (base A64 + AdvSIMD)

### Hit by plain IR at `-mcpu=generic` (confirmed by probes)

FP (rechecked 2026-12-15 with asm probes; the rest of the old list is
lifted, at every width including half):
- `FMULX`, `FRECPE/FRECPS/FRSQRTE/FRSQRTS/FRECPX`, scalar and vector

Saturating and rounding integer SIMD: done (2026-12-15,
`backend_tv/arm2llvm_sat_vec.cpp`). Every base AdvSIMD form of `SQXTUN`,
`SQSHRN/UQSHRN/SQRSHRN/UQRSHRN/SQSHRUN/SQRSHRUN`, `SQABS/SQNEG`,
`SUQADD/USQADD`, `SQSHL/UQSHL/SQSHLU` (immediate),
`SQSHL/UQSHL/SQRSHL/UQRSHL/SRSHL/URSHL` (register),
`SRSHR/URSHR/SRSRA/URSRA`, `SQDMULH/SQRDMULH`, and
`SQDMULL/SQDMLAL/SQDMLSL` is lifted: vector, "2", scalar, and by-element.
So are `SQADD/UQADD/SQSUB/UQSUB` on `v1i8`/`v1i16`. Tests:
`tests/arm-tv/instructions/{SQXTUN,SQSHRN,UQSHRN,SQRSHRUN,SQNEG,SQABS,SUQADD,USQADD,SQSHL,SQSHLU,URSHR,SRSRA,URSHL,SQADDv1i8,UQSUBv1i16}*`.
The multiplying ones lift but can't yet be checked: `smul.fix.sat`, even
on one `i16`, times out in plain alive-tv against an equivalent expansion
(5.G), so there are no tests for `SQDMULH` or `SQDMULL`. The register
shifts by a symbolic amount are only tested with a constant shift.

Other:
- `LDNP`/`STNP` (non-temporal accesses)
- `XPACLRI` (`llvm.returnaddress`)

Done: `CLS` (W/X and vector). Since 2026-12-15, `ADR` of a global plus
an offset, which llc emits under the tiny code model
(`tests/arm-tv/instructions/ADR-*`). `ADR` of a code label is still
rejected ("global symbol not found"), which matters for jump tables (1.F).
Also `FMOV{X,D}DHighr` (`fmov x0, v0.d[1]` and back), which turned out not
to be reachable from plain IR: LLVM has no selection pattern for them, so
only inline asm and `--asm-input` produce them
(`tests/arm-tv/instructions/FMOV*Highr*`).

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
  for block**, which is always the case once a loop is involved. This needs
  a change to the Alive2 core: see 5.C.
- **Loops are never unrolled by default** (`--src-unroll`/`--tgt-unroll`
  default to 0). A loop that must run 4 times is reported as "Source function
  is always UB". Vectorized loops have a vector body, a remainder loop and
  runtime alias checks, so backend-tv needs a default unroll policy.

## 4.B Aliasing facts are stripped (both targets)

Done (2026-12-13): `noalias` parameters and `!tbaa.struct` metadata are
stripped from the source, with a warning, so `restrict` code and struct
copies get past the IR check. A struct-copy `memcpy` still times out (5.G).

Remaining: since llc never sees the stripped facts, codegen that relies on
them isn't exercised. The fix belongs in the Alive2 core (5.F).

## 4.C RV64: Alive2 semantics for VP/EVL intrinsics

The loop vectorizer's RISC-V output uses EVL tail folding. 26 of the 29 RV64
kernels that vectorized end in "failed-to-prove" because the source
contains VP/EVL intrinsics that Alive2 treats as unknown calls. The fix
belongs in the Alive2 core (5.E).

## 4.D Vectors of pointers (both targets)

Gather and scatter kernels are rejected ("only vectors of integers, half,
bfloat, float, and double are supported"). RV64 already lifts RVV indexed loads and
stores; only the IR-side type check blocks them. See also 1.B.

## 4.E AArch64 lifter gaps hit by vectorized code

None of the instructions the 2026-12-08 experiment found missing still
are: `FADDP` (fast-math float reductions), vector `FCVTZS`/`SCVTF`
(int↔float loops) and `FMLA` by element (saxpy) are all lifted (checked
2026-12-15). Any others are listed in 3.C.

## 4.F Fast-math FP reductions (both targets)

`vector.reduce.fadd` with `reassoc` is rejected on purpose on RV64 ("unordered
floating-point reductions are not supported"), because the rounded result
depends on the order of evaluation. AArch64 has the same problem
now that `FADDP` is lifted. Supporting this needs Alive2 semantics (5.I).

## 4.G Longer term

- **Vector FP is expensive for the solver even outside loops:** small-vector
  `fptosi`, `sqrt`, and `fma` time out on RV64 at 30 s (5.G).
- **A loop that calls `sqrt`** (math-errno is on by default, so llc emits
  `fsqrt` plus a fallback call) used to fail call matching (1.A.1). That
  is fixed; even without a loop, scalar `sqrt` still times out (5.G).

# Part 5: Changes to Alive2 Core

These items can't be fixed in `backend_tv/` or `tools/backend-tv.cpp`; they
need changes to Alive2 itself (`ir/`, `smt/`, `llvm_util/`, `tools/transform.cpp`,
and so on). Per AGENTS.md, check with the user before starting any of
them. Soundness holes come first, then the rest ordered by how much they
unblock; for the FP16 work, 5.G and 5.I matter most.

Asm mode is the target-side memory and value semantics that backend-tv turns
on with `config::tgt_is_asm`: `Transform::preprocess` sets `FnAttrs::Asm` on
the target, and `isAsmMode()` checks it. 5.A–5.D and 5.M come from an
asm-mode audit (2026-12-08; reproducers re-run 2026-12-15). In its
reproducers the `.ll` file is the source and the `.s` file is handwritten
target assembly:

```sh
build/backend-tv --backend=riscv64 --asm-input=X.s X.ll   # or --backend=aarch64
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

Fixed 2026-12-11 (`969cc9cf`, `tests/alive-tv/asm/uninit-*`): uninitialized
target memory used to read as a fixed 0 in asm mode, so code that combined
stack garbage with a real value verified. It now holds arbitrary bytes.

## 5.B Calls: local memory passed to a callee is neither compared nor havocked

False approvals. They reproduce in plain alive-tv, with or without
`--tgt-is-asm`, but backend-tv hits them often, because codegen regularly
passes stack slots to callees.

- **The callee's view isn't compared.** `FnCallInput::refinedBy` compares
  pointer arguments with `Pointer::fninputRefined` (`TODO: check block
  value`), and memory with `Memory::refined`, which covers non-local blocks
  only. So a local passed to a callee can hold different contents in source
  and target. This verifies even though `g` sees 6 instead of 5:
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

## 5.C Asm mode is slow when the CFGs differ (4.A, 1.F)

Any function with a loop is slow or times out. Plain alive-tv reproduces it:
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
  (around line 1920; also wrong, see 5.D) and the asm-mode paths in
  `ir/pointer.cpp` are the first suspects; this hasn't been confirmed.

## 5.D Asm mode rejects correct code

- **Alignment inference makes correct unaligned target accesses UB.**
  `Transform::preprocess` walks the source and target CFGs in lockstep.
  For each target load or store, it raises the alignment to the minimum
  alignment of source accesses of the same width in the matching block,
  without checking that the target uses the same address. On AArch64,
  `ldur w0, [x0, #1]; ret` against a source that builds the same value from
  two `align 4` loads at `%p` and `%p+4` is rejected: "Source is more defined
  than target". The lifter emits `align 1`, but Alive2's printed target has
  `align 4`. With the second source load at `align 1`, it verifies.
  Successors are also paired by position (`src_bb->targets()` zipped with
  `tgt_bb->targets()`), which can pair unrelated blocks when the CFGs differ.
- **Memory returned by a call lacks the sub-byte zero-extension axiom.**
  Initial memory gets an axiom that bytes holding a sub-byte value are
  zero-extended (`mkSubByteZExtStoreCond` in `Memory::mkNonlocalValAxioms`),
  which lets an unmasked `lbu`/`ldrb` verify against `load i1`. Memory after
  an unknown call doesn't get it, so llc's own output for this fails with
  "smt tactic failed to show goal to be sat/unsat (incomplete quantifiers)"
  on both targets:
  ```llvm
  declare void @g(ptr)
  define i64 @f(ptr %p) {
    call void @g(ptr %p)
    %v = load i1, ptr %p
    %z = zext i1 %v to i64
    ret i64 %z
  }
  ```
  Without the call it verifies, as do sub-byte loads and stores of i1, i3,
  i9, i17 and i33. A handwritten target that adds `andi a0, a0, 1` after the
  `lbu` verifies too.

## 5.E VP/EVL intrinsics (4.C, 1.D)

Alive2 treats these as unknown calls, so the loop vectorizer's EVL
tail-folded loops, the usual shape of RVV loops, end in "failed-to-prove":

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

## 5.F `noalias` parameters and `!tbaa.struct` (4.B, 1.C)

Alive2's IR translation rejects both, so backend-tv strips them from the
source, and llc never sees the facts they carry. The `ParamAttrs::NoAlias`
flag exists but has no semantics for parameters. Giving it a meaning would
let backend-tv keep the facts and check codegen that relies on them.

## 5.G Solver scalability (1.F, 3.B, 3.C, 4.G)

- These time out on both targets: `mul i128`, `smul.with.overflow.i64`,
  and a 16-byte align-1 `memcpy` (on RV64 it ran out of memory at 300 s).
- On RV64, scalar `sqrt`, `half` arithmetic, and `lround` need more than
  30 s but finish within 300 s. `<2 x i64>` `sdiv`, `fptosi`/`sqrt`/`fma` on
  small FP vectors, and several scalable FP operations time out at 30 s.
- AArch64 `sqrt` times out at 60 s. 8-lane `half` arithmetic and vector
  FMA/FDIV/FSQRT time out at 300 s, 4-lane `half` arithmetic is usually too
  slow, and even 4-lane `float` FADD/FMUL take minutes.
- `smul.fix.sat`, even on one `i16`, times out in plain alive-tv against
  an equivalent expansion, so `SQDMULH`/`SQDMULL` can't be tested.

A cheaper encoding of FP operations, or of NaN propagation, would help most.

## 5.H Other intrinsics and library calls Alive2 doesn't model (1.D)

These are lifted fine, but Alive2 treats them as unknown calls in the source,
so the answer is always "failed-to-prove":

- `masked.load`, `stepvector`
- FP reductions (5.I)
- target intrinsics (`llvm.riscv.*`, `llvm.aarch64.*`)
- `returnaddress`, `frameaddress`, `stacksave`/`stackrestore`
- libm calls such as `pow`

## 5.I FP reductions (4.F, 1.D)

Alive2 treats `vector.reduce.fadd` and `vector.reduce.fmul` as unknown
calls, ordered or not, even with `fast` and on `<4 x half>`. So reductions
that llc lowers to `faddp` always end in "failed-to-prove".

- Ordered reductions need only the sequential semantics.
- With `reassoc`, they need semantics that allow any order of association.
  Until then backend-tv rejects them on RV64.

## 5.J FP exceptions (1.F)

Neither side models FP exception flags or traps, so backend-tv rejects
constrained intrinsics with `fpexcept.strict` or `fpexcept.maytrap`.
Modeling exceptions would let it accept them, and would catch miscompiles
that change only which exceptions are raised.

## 5.K `sret` on the source function (1.B)

Rejected by Alive2's IR translation: plain `alive-tv` reports an Alive2
error on `define void @f(ptr sret([4 x i64]) %p)` (checked 2026-12-15).
`sret` at call sites is handled by the lifters.

## 5.L Checking several VLENs (2.C)

Alive2 checks scalable vectors at one concrete vscale
(`config::vscale_value`, set by `--single-vscale`). Checking several VLENs
in one run needs a symbolic vscale in the core; the alternative is for
backend-tv to run once per VLEN.

## 5.M Asm-mode audit: checked, and still open

No problem was found in:
- freezing in place of poison: on function return
  (`State::returnValCached`), on call results, and in `AssumeVal`
- source parameter attributes such as `range` carried over to the target,
  where they become frozen `!range` assumes
- target stores through integer-derived pointers, which are tracked, and
  memory mismatches reported
- returning `select c, null, %alloca`
- sub-byte loads and stores in real llc output on both targets, apart from
  the post-call case in 5.D
- passing a stack pointer that the target builds with integer arithmetic to
  a call: the `isLogical` check in `fninputRefined` didn't trigger

The asm-mode pointer-load path in `bytesToValue` can't be reached from
backend-tv: the lifter always loads `i64` and converts it with `inttoptr`,
and never emits `load ptr`.

Unresolved, because they timed out (once even with a 10-minute SMT limit):
- the source stores an alloca's address to argument memory, and the target
  stores an SP-derived address
- the source returns `ptrtoint` of an alloca, and the target returns an
  SP-derived integer

## Not core, despite appearances

Checked 2026-12-15:
- **`fp128`, aggregate arguments and returns, and vararg calls** are accepted
  by plain alive-tv; backend-tv's own checks reject them (1.B). (An earlier
  list said Alive2 rejects `fp128`; it doesn't.)
- **The `vset{i}vli` determinism bug** (2.A.1) needs no new Alive2
  machinery: two calls with the same arguments to a `memory(none)`
  function already return the same value in plain alive-tv. The lifter
  could lift `vsetivli`'s choice of `vl` as such a call.
- **Realigned frames** (1.A.2) and **dead faulting loads** (1.A.3) look
  fixable in the lifter (for example, lifting the realignment as
  `llvm.ptrmask` on SP) and in backend-tv's target pipeline.
