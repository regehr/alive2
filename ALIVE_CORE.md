# Things to add to the Alive2 core

Limitations found while working on backend-tv that can only be fixed in
Alive2 itself. Section numbers refer to GAPS.md.

1. **`llvm.vector.reduce.fadd` and `fmul`.** Alive2 treats them as unknown
   calls, even with `fast` and on `<4 x half>`, so reductions that llc
   lowers to `faddp` always end in "failed-to-prove".

2. **FP exception flags and traps.** Neither side models them, so with
   `fpexcept.strict` a miscompile that only changes which exceptions are
   raised would go undetected. backend-tv now rejects `fpexcept.strict` and
   `fpexcept.maytrap`; modeling exceptions would let it accept them.

3. **Solver cost of FP vectors.** 8-lane `half` arithmetic and vector
   FMA/FDIV/FSQRT time out at 300 s, and even 4-lane `float` FADD/FMUL take
   minutes. A cheaper encoding of FP operations, or of NaN propagation, would
   help most here.

4. **Asm-mode slowdown when the CFGs don't match** (GAPS 4.A). A trivial
   src/tgt pair whose control flow is shaped differently takes 10.7 s with
   `--tgt-is-asm` and 0.13 s without. This is why any loop times out.

5. **Semantics for `noalias` parameters** (GAPS 4.B). The
   `ParamAttrs::NoAlias` flag exists but has no semantics for parameters.
   backend-tv strips them now, so code that relies on them isn't checked.

6. **VP/EVL intrinsics** (GAPS 4.C): `experimental.get.vector.length`,
   `vp.load`/`vp.store`/`vp.merge`, `vp` arithmetic and reductions (such as
   `vp.sdiv` and `vp.reduce.fadd`), `experimental.vp.strided.load` and
   `experimental.vp.reverse`. These block 26 of the 29 RV64 loop-vectorizer
   kernels that vectorized.

7. **Other unmodeled intrinsics** (GAPS 1.D): `masked.load`, `stepvector`,
   ordered `vector.reduce.fadd`, `stacksave`/`stackrestore`,
   `returnaddress`/`frameaddress`, and libm calls such as `pow`.

8. **`sret` on the source function, and `fp128`.** Both are rejected by
   Alive2's IR translation.

Items 1 and 3 matter most for the FP16 work (FP16_plan.md).
