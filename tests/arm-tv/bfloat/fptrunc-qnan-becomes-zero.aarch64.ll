; CHECK: 1 incorrect transformations

; an LLVM bug: without +bf16, AArch64ISelLowering's LowerFP_ROUND skips its
; NaN handling for a float that isKnownNeverSNaN, such as an fadd result,
; but a quiet NaN still gets the rounding bias added. fadd of the sNaN
; 0x7fbf8000 is 0x7fff8000, and 0x7fff8000 + 0x8000 = 0x80000000, so the
; NaN becomes -0.0

define i1 @f(float %a, float %b) {
  %s = fadd float %a, %b
  %r = fptrunc float %s to bfloat
  %c = fcmp uno bfloat %r, %r
  ret i1 %c
}
