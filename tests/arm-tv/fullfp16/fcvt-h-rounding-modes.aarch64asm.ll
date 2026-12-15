; the scalar SIMD&FP forms at half precision, on 2.5 or -2.5: fcvtas 3,
; fcvtns 2, fcvtms -3, fcvtpu 3, each in one 16-bit lane
define i64 @f() "target-features"="+fullfp16" {
  ret i64 1125887022071811
}
