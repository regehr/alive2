; CHECK: 1 incorrect transformations

; an LLVM bug: llc converts to float with fcvt.s.w and then calls
; __truncsfbf2, rounding twice. for 0x08480002, the first rounding drops the
; low bits and leaves a tie, which the second rounds to even: 0x4d04, where
; the correctly rounded result is 0x4d05. (AArch64 avoids this by rounding
; to odd with fcvtxn before the final rounding)

define bfloat @f(i32 %a) {
  %r = sitofp i32 %a to bfloat
  ret bfloat %r
}
