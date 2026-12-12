; CHECK: 1 correct
; BFXIL of the full 32-bit width (BFMWri immr=0, imms=31) copies w1

define i32 @f(i32 %a, i32 %b) {
  ret i32 %b
}
