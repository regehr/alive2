; The source always returns false: maxnum(%x, 1.5) is at least 1.5 or a NaN,
; and "ole" is false for NaN. For an SNaN %x, the target returns true.
;
; llc -mtriple=aarch64 emits fmaxnm, fcmp, "cset w0, le". fmaxnm returns a NaN
; if an operand is an SNaN (LangRef allows that for maxnum), and "le" is true
; for unordered. An ordered compare needs "ls".
;
; SelectionDAG::isKnownNeverNaN says that FMINNUM/FMAXNUM isn't NaN if either
; operand isn't, which is wrong if the other one can be an SNaN. riscv64
; verifies, since fmax.s returns the number.
;
; Already reported: https://github.com/llvm/llvm-project/issues/238134
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu <this file>
; which reports "Value mismatch"
;
; found in InstSimplify/floating-point-compare.ll, maxnum_ole_large_max_constant

define i1 @f(float %x) {
  %m = call float @llvm.maxnum.f32(float %x, float 1.5)
  %c = fcmp ole float %m, 1.0
  ret i1 %c
}
