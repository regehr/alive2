; CHECK: 1 correct
; BFXIL of the full 64-bit width (BFMXri immr=0, imms=63) copies x1

define i64 @f(i64 %a, i64 %b) {
  ret i64 %b
}
