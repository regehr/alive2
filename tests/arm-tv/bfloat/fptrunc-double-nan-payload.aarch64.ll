; CHECK: 1 incorrect transformations

; an LLVM bug: without +bf16, AArch64ISelLowering's LowerFP_ROUND narrows a
; double with fcvtxn and then adds the rounding bias, but unlike the float
; case it never selects the quieted NaN instead, so the bias carries into a
; NaN's payload. e.g. 0x7ff054000c90000d: fcvtxn gives 0x7fc2a000, and the
; result is 0x7fc3, a payload fptrunc can't produce

define bfloat @f(double %a) {
  %r = fptrunc double %a to bfloat
  ret bfloat %r
}
